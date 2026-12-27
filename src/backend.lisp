(in-package #:tui-backend-tty)

;;; The backend proper. Everything OS-specific goes through the %OS-*
;;; functions of unix.lisp or windows.lisp (one of them is loaded).
;;;
;;; Invariant: (%ACTIVE B) ⇔ (%SAVED B) holds the state saved at start, the
;;; terminal is in the raw state derived from it, B's exit hook is on
;;; SB-EXT:*EXIT-HOOKS* and B counts once in *WATCHERS*. Every way out of a
;;; failed start, every BACKEND-STOP of an active B and the exit hook leave
;;; the terminal equal to the saved state and undo the hook and watcher.

(defclass tty-backend (tui:tui-backend)
  ((input :initarg :input :initform nil :reader tty-backend-input
          :documentation "Unix: input fd (NIL = 0). Windows: console input handle
(NIL = GetStdHandle(STD_INPUT_HANDLE), CONIN$ when that is NULL/invalid).")
   (output :initarg :output :initform nil :reader tty-backend-output
           :documentation "Unix: output fd (NIL = 1). Windows: console output handle
(NIL = GetStdHandle(STD_OUTPUT_HANDLE), CONOUT$ when that is NULL/invalid).")
   (stderr :initarg :stderr :initform nil :reader tty-backend-stderr
           :documentation "File for standard error while the backend owns the
terminal, or NIL to leave it alone.")
   (active :initform nil :accessor %active
           :documentation "True between a successful BACKEND-START and BACKEND-STOP.")
   (in :initform nil :accessor %in :documentation "Input fd / handle resolved at start.")
   (out :initform nil :accessor %out :documentation "Output fd / handle resolved at start.")
   (owned :initform '() :accessor %owned
          :documentation "Handles opened by start (Windows CONIN$ / CONOUT$), closed by stop.")
   (saved :initform nil :accessor %saved
          :documentation "Terminal state saved at start: termios octets or console modes + code pages.")
   (saved-stderr :initform nil :accessor %saved-stderr
                 :documentation "What %OS-REDIRECT-STDERR gave at start, or NIL.")
   (exit-hook :initform nil :accessor %exit-hook
              :documentation "The closure this backend pushed onto the exit hooks, or NIL.")
   (watching :initform nil :accessor %watching
             :documentation "True while this backend counts in *WATCHERS*.")
   (resize-seen :initform 0 :accessor %resize-seen :type fixnum
                :documentation "*RESIZE-GENERATION* as last seen by BACKEND-READ.")
   (read-state :initform (list nil) :reader %read-state
               :documentation "Per-OS read state (Windows: a pending high surrogate).")
   (wake-lock :initform (bt2:make-lock :name "tty-wake") :reader %wake-lock
              :documentation "Guards WAKER and WOKEN.")
   (waker :initform nil :accessor %waker
          :documentation "What BACKEND-WAKE signals and the read waits on, while started.")
   (woken :initform nil :accessor %woken
          :documentation "True from a wake until a BACKEND-READ returns."))
  (:documentation "The real controlling terminal: raw mode + SIGWINCH on Unix,
console VT mode on Windows. Restores the saved terminal state on BACKEND-STOP,
on any unwind out of RUN-TUI, and from an exit hook."))

(defun make-tty-backend (&key input output stderr)
  "→ a TTY-BACKEND on INPUT / OUTPUT (default: standard input and output).
STDERR, a pathname or native namestring: while the backend owns the terminal,
what the process and its children write to standard error is appended to that
file instead of drawn over the screen. Nothing touches the terminal until
BACKEND-START."
  (make-instance 'tty-backend :input input :output output :stderr stderr))

(defun tty-backend-active-p (backend)
  "True while BACKEND holds the terminal (started and not yet stopped)."
  (and (%active backend) t))

(defun tty-available-p (&key input output)
  "True when INPUT and OUTPUT (default: standard input and output) are both
terminals, i.e. BACKEND-START would not signal TTY-NOT-A-TERMINAL. Never
signals for a non-terminal."
  (multiple-value-bind (in in-owned) (%os-open input :input)
    (unwind-protect
         (multiple-value-bind (out out-owned) (%os-open output :output)
           (unwind-protect
                (and (%os-terminal-p in) (%os-terminal-p out) t)
             (when out-owned (%os-close out))))
      (when in-owned (%os-close in)))))

(defun terminal-size (&key output)
  "→ (values cols rows) of the terminal on OUTPUT (default: standard output), or
NIL when that is not a terminal or does not know its size. Needs no started
backend."
  (multiple-value-bind (out owned) (%os-open output :output)
    (unwind-protect
         (when (%os-terminal-p out)
           (multiple-value-bind (cols rows) (%os-size nil out)
             (when (and (plusp cols) (plusp rows))
               (values cols rows))))
      (when owned (%os-close out)))))

;;; ------------------------------------------------------------------
;;; Resize watcher: one SIGWINCH handler shared by all active backends,
;;; installed by the first start and put back by the last stop. The handler
;;; only bumps a generation counter; BACKEND-READ waits in short slices and
;;; returns empty when the counter moved.

(declaim (type fixnum *resize-generation* *watchers*))
(defvar *resize-generation* 0)
(defvar *watchers* 0)
(defvar *previous-sigwinch* nil
  "What STACK-PROCESS:GET-SIGNAL gave when the watcher was installed.")
(defvar *watch-lock* (bt2:make-lock :name "tui-backend-tty sigwinch"))

(defconstant +read-slice+ 0.05d0
  "Longest single wait in BACKEND-READ, in seconds (the brief allows 0.1).")

(defun %note-resize (signum)
  (declare (ignore signum))
  (setf *resize-generation* (logand (1+ *resize-generation*) most-positive-fixnum)))

(defun %install-watcher ()
  (bt2:with-lock-held (*watch-lock*)
    (when (= 1 (incf *watchers*))
      #-(or windows win32)
      (when (stack-process:signals-supported-p)
        (setf *previous-sigwinch* (stack-process:get-signal :winch))
        (stack-process:set-signal :winch #'%note-resize))))
  nil)

(defun %remove-watcher ()
  (bt2:with-lock-held (*watch-lock*)
    (when (and (plusp *watchers*) (zerop (decf *watchers*)))
      (let ((previous (shiftf *previous-sigwinch* nil)))
        (when previous
          (stack-process:set-signal :winch previous)))))
  nil)

;;; ------------------------------------------------------------------
;;; Exit hook

(defun %install-exit-hook (b)
  (when (stack-process:exit-hooks-supported-p)
    (setf (%exit-hook b)
          (stack-process:add-exit-hook (lambda () (when (%active b) (%teardown b))))))
  nil)

(defun %remove-exit-hook (b)
  (let ((hook (shiftf (%exit-hook b) nil)))
    (when hook
      (stack-process:remove-exit-hook hook)))
  nil)

;;; ------------------------------------------------------------------
;;; Standard error off the screen (the :STDERR option)

(defun %flush-stderr ()
  "Text still in a Lisp buffer belongs to where standard error points now."
  (dolist (stream (list *error-output* #+sbcl sb-sys:*stderr*))
    (handler-case (finish-output stream)
      (stream-error () nil))))

(defun %redirect-stderr (b)
  (let ((file (tty-backend-stderr b)))
    (when file
      (with-simple-restart (continue "Start with standard error as it is.")
        (%flush-stderr)
        (let ((saved (%os-redirect-stderr
                      (uiop:native-namestring
                       (merge-pathnames (if (stringp file)
                                            (uiop:parse-native-namestring file)
                                            file))))))
          (setf (%saved-stderr b) saved
                (%in b) (%os-screen (%in b) saved)
                (%out b) (%os-screen (%out b) saved))))))
  nil)

(defun %restore-stderr (b)
  (let ((saved (shiftf (%saved-stderr b) nil)))
    (when saved
      (%flush-stderr)
      (%os-restore-stderr saved)))
  nil)

;;; ------------------------------------------------------------------
;;; Lifecycle

(defun %teardown (b)
  "Undo whatever BACKEND-START did, in reverse order. Never signals.
→ NIL, or (values code operation) when restoring the terminal failed while
it is still a terminal (a hung-up terminal has nothing left to restore)."
  (setf (%active b) nil)
  (%remove-exit-hook b)
  (when (%watching b)
    (setf (%watching b) nil)
    (%remove-watcher))
  (let ((saved (shiftf (%saved b) nil))
        (in (%in b)) (out (%out b)))
    (multiple-value-prog1
        (when saved
          (multiple-value-bind (code operation) (%os-restore in out saved)
            (and code (%os-terminal-p in) (values code operation))))
      (%restore-stderr b)
      (%remove-waker b)
      (dolist (h (shiftf (%owned b) '()))
        (%os-close h)))))

(defun %resolve-handles (b)
  "Open the input and output (Windows may open CONIN$ / CONOUT$)."
  (multiple-value-bind (in in-owned) (%os-open (tty-backend-input b) :input)
    (when in-owned (push in (%owned b)))
    (multiple-value-bind (out out-owned) (%os-open (tty-backend-output b) :output)
      (when out-owned (push out (%owned b)))
      (setf (%in b) in (%out b) out))))

(defmethod tui:backend-start ((b tty-backend) &key alt-screen mouse)
  (declare (ignore alt-screen mouse))   ; RUN-TUI writes those sequences itself
  (when (%active b)
    (error 'tui:tui-backend-error :cause "tui-backend-tty: backend already started"))
  (let ((done nil))
    (unwind-protect
         (progn
           (%resolve-handles b)
           ;; 1. Checks, input first; nothing has been changed yet.
           (unless (%os-terminal-p (%in b))
             (error 'tty-not-a-terminal :stream :input :cause "input is not a terminal"))
           (unless (%os-terminal-p (%out b))
             (error 'tty-not-a-terminal :stream :output :cause "output is not a terminal"))
           (%redirect-stderr b)
           (%install-waker b)
           ;; 2. Save. 3. Raw. 4. Resize watcher. 5. Exit hook. 6. Active.
           (let ((saved (%os-save (%in b) (%out b))))
             (setf (%saved b) saved)
             (%os-enter-raw (%in b) (%out b) saved))
           (%install-watcher)
           (setf (%watching b) t
                 (%resize-seen b) *resize-generation*)
           (%install-exit-hook b)
           (multiple-value-bind (cols rows) (%os-size (%in b) (%out b))
             (setf (%active b) t done t)
             (values cols rows)))
      ;; Rollback: RUN-TUI's BACKEND-STOP is a no-op while not active, so a
      ;; partial start undoes itself here and the original condition goes on.
      (unless done (%teardown b)))))

(defmethod tui:backend-stop ((b tty-backend))
  ;; A never-started (or already stopped) backend has nothing to restore.
  ;; RUN-TUI calls this from its cleanup even when BACKEND-START failed.
  (when (%active b)
    (multiple-value-bind (code operation) (%teardown b)
      ;; Everything else is undone before the failure is reported.
      (when code (%sys-error operation code))))
  nil)

(defun %require-active (b operation)
  (unless (%active b)
    (error 'tui:tui-backend-error
           :cause (format nil "tui-backend-tty: ~(~A~) on a backend that is not started"
                          operation))))

;;; ------------------------------------------------------------------
;;; Wakes. WOKEN outlives a stop, so a wake while the terminal is away (or not
;;; taken yet) ends the first read after the next start. Whatever makes a read
;;; return uses the wake up: the caller looks at its messages after every read,
;;; and a wake left over would make the next read look like a timeout, on which
;;; RUN-TUI takes a half-received escape sequence for the Escape key.

(defun %install-waker (b)
  (let ((waker (%os-make-waker)))
    (bt2:with-lock-held ((%wake-lock b))
      (setf (%waker b) waker)
      (when (%woken b) (%os-signal-waker waker))))
  nil)

(defun %remove-waker (b)
  (bt2:with-lock-held ((%wake-lock b))
    (let ((waker (shiftf (%waker b) nil)))
      (when waker (%os-close-waker waker))))
  nil)

(defun %use-up-wake (b)
  (bt2:with-lock-held ((%wake-lock b))
    (when (%waker b) (%os-clear-waker (%waker b)))
    (setf (%woken b) nil))
  nil)

(defmethod tui:backend-wake ((b tty-backend))
  "End the current BACKEND-READ, or the next one when none is running."
  (bt2:with-lock-held ((%wake-lock b))
    (unless (%woken b)
      ;; Signal first: a thread stopped in between leaves a wake too many, not
      ;; one that never arrives.
      (when (%waker b) (%os-signal-waker (%waker b)))
      (setf (%woken b) t)))
  nil)

(defmethod tui:backend-read ((b tty-backend) &key timeout)
  "→ octets, an empty vector on timeout, after a wake or when a resize arrived,
NIL at EOF."
  (%require-active b :read)
  (let ((deadline (and timeout
                       (+ (get-internal-real-time)
                          (round (* timeout internal-time-units-per-second))))))
    (loop
      (when (/= (%resize-seen b) *resize-generation*)
        (setf (%resize-seen b) *resize-generation*)
        (%use-up-wake b)
        (return (%empty)))
      (let ((slice (if deadline
                       (min +read-slice+
                            (max 0 (/ (- deadline (get-internal-real-time))
                                      internal-time-units-per-second)))
                       +read-slice+)))
        (ecase (%os-wait (%in b) (%waker b) slice)
          (:input (return (prog1 (%os-read (%in b) (%read-state b))
                            (%use-up-wake b))))
          (:wake (%use-up-wake b)
                 (return (%empty)))
          ((nil) (when (and deadline (>= (get-internal-real-time) deadline))
                   (%use-up-wake b)
                   (return (%empty)))))))))

(defmethod tui:backend-write ((b tty-backend) octets)
  (%require-active b :write)
  (%os-write (%out b) octets)
  nil)

(defmethod tui:backend-size ((b tty-backend))
  "→ (values cols rows), queried from the terminal on every call."
  (%require-active b :size)
  (%os-size (%in b) (%out b)))
