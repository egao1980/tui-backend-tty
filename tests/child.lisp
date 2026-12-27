;;; Loaded by the child Lisp the tests start (on a pty, or with stdin not a
;;; terminal). Not part of the test system's compiled components.
;;;
;;; The child runs a probe program on TUI-BACKEND-TTY and appends one
;;; readable form per line to a report file: (KEY . PLIST). The terminal
;;; state is read with an oracle independent of the backend: `stty -g` /
;;; `stty -a` on Unix, GetConsoleMode on CONIN$ / CONOUT$ on Windows.

(defpackage #:tui-backend-tty/child
  (:use #:cl)
  (:local-nicknames (#:tui #:tui-protocol) (#:tty #:tui-backend-tty))
  (:export #:main #:tty-state))
(in-package #:tui-backend-tty/child)

(defvar *report* nil "Report file namestring.")
(defvar *last-view* nil)

(defun report (key &rest plist)
  (let ((line (with-standard-io-syntax
                (let ((*package* (find-package :keyword))
                      (*print-readably* nil))
                  (prin1-to-string (cons key plist))))))
    (with-open-file (s *report* :direction :output :if-exists :append
                                :if-does-not-exist :create :external-format :utf-8)
      (write-line line s))))

;;; ------------------------------------------------------------------
;;; Terminal state oracle

#-windows
(defun stty (arg)
  ;; :INPUT :INTERACTIVE = stty inherits our stdin, the terminal under test.
  (string-trim '(#\Space #\Tab #\Newline #\Return)
               (uiop:run-program (list "stty" arg) :input :interactive :output :string
                                                   :error-output nil :ignore-error-status t)))

#-windows
(defun tty-state ()
  "→ (:G <stty -g> :A <stty -a>); empty strings when stdin is not a terminal."
  (list :g (stty "-g") :a (stty "-a")))

#+windows
(progn
  (cffi:load-foreign-library "kernel32.dll")
  (cffi:defcfun ("CreateFileW" %create-file) :pointer
    (name (:string :encoding :utf-16le)) (access :uint32) (share :uint32)
    (security :pointer) (disposition :uint32) (flags :uint32) (template :pointer))
  (cffi:defcfun ("GetConsoleMode" %get-console-mode) :int32 (handle :pointer) (mode :pointer))
  (cffi:defcfun ("CloseHandle" %close-handle) :int32 (handle :pointer))

  (defun console-mode (name)
    "Mode of the console buffer NAME (\"CONIN$\" / \"CONOUT$\"), or NIL."
    (let ((h (%create-file name #xC0000000 3 (cffi:null-pointer) 3 0 (cffi:null-pointer))))
      ;; GENERIC_READ|GENERIC_WRITE, FILE_SHARE_READ|FILE_SHARE_WRITE, OPEN_EXISTING
      (if (= (cffi:pointer-address h) (ldb (byte 64 0) -1)) ; INVALID_HANDLE_VALUE
          nil
          (unwind-protect
               (cffi:with-foreign-object (mode :uint32)
                 (and (/= 0 (%get-console-mode h mode)) (cffi:mem-ref mode :uint32)))
            (%close-handle h)))))

  (defun tty-state ()
    "→ (:IN <input mode> :OUT <output mode>), NIL where there is no console."
    (list :in (console-mode "CONIN$") :out (console-mode "CONOUT$"))))

;;; ------------------------------------------------------------------
;;; Probe program

(defclass probe () ())

(defmethod tui:tui-init ((p probe))
  (report :started :state (tty-state))
  (values 0 nil))

(defmethod tui:tui-update ((p probe) model (m tui:key-message))
  (report :key :key (tui:key-message-key m) :text (tui:key-message-text m))
  (case (tui:key-message-key m)
    (:q (values model :quit))
    (:x (error "probe crash"))
    (t (values (1+ model) nil))))

(defmethod tui:tui-update ((p probe) model (m tui:resize-message))
  (report :resize :cols (tui:resize-message-cols m) :rows (tui:resize-message-rows m))
  (values model nil))

(defmethod tui:tui-update ((p probe) model m)
  (declare (ignore m))
  (values model nil))

(defmethod tui:tui-view ((p probe) model canvas)
  (let ((cols (tui:canvas-cols canvas)) (rows (tui:canvas-rows canvas)))
    (unless (equal *last-view* (list cols rows))
      (setf *last-view* (list cols rows))
      (report :view :cols cols :rows rows))
    (tui:draw-text canvas 0 0 (format nil "READY ~Dx~D keys ~D" cols rows model))))

(defun available ()
  (handler-case (tty:tty-available-p)
    (error (c) (list :error (princ-to-string c)))))

(defun run-probe ()
  (tui:run-tui (make-instance 'probe) :backend (tty:make-tty-backend))
  (report :stopped :state (tty-state)))

;;; ------------------------------------------------------------------
;;; BACKEND-WAKE (#10)

(defun now-ms ()
  "The finer clock: on Unix GET-INTERNAL-REAL-TIME moves in steps of 4 ms on SBCL,
on Windows the time of day moves in larger ones."
  #+windows (/ (get-internal-real-time) (/ internal-time-units-per-second 1000d0))
  #-windows (multiple-value-bind (seconds microseconds) (sb-ext:get-time-of-day)
              (+ (* 1000d0 (mod seconds 1000000)) (/ microseconds 1000d0))))

(defun ms-since (start)
  (- (now-ms) start))

(defun timed-read (backend timeout)
  "→ (<octets read, NIL at the end of input> <ms>)"
  (let* ((start (now-ms))
         (octets (tui:backend-read backend :timeout timeout)))
    (list (and octets (length octets)) (ms-since start))))

(defun open-descriptors ()
  "The number of open file descriptors on Linux, else NIL."
  #+linux (length (directory "/proc/self/fd/*" :resolve-symlinks nil))
  #-linux nil)

(defun wake-storm (backend)
  "Wakes from four threads while BACKEND is started, read and stopped.
→ the conditions the wakers met."
  (let* ((over nil)
         (problems '())
         (wakers (loop repeat 4
                       collect (bt2:make-thread
                                (lambda ()
                                  (handler-case
                                      (loop until over do (tui:backend-wake backend))
                                    (error (c) (push (princ-to-string c) problems))))
                                :name "waker"))))
    (unwind-protect
         (loop repeat 25
               do (tui:backend-start backend)
                  (loop repeat 20 do (tui:backend-read backend :timeout 5))
                  (tui:backend-stop backend))
      (setf over t)
      (mapc #'bt2:join-thread wakers))
    problems))

(defun run-wakes ()
  (let ((b (tty:make-tty-backend)))
    (tui:backend-wake b)
    (tui:backend-start b)
    (unwind-protect
         (progn
           (report :wake-before-start :read (timed-read b 5))
           (loop repeat 3 do (tui:backend-wake b))
           (report :wake-before-read :read (timed-read b 5))
           ;; A Windows console may have records of its own to hand over.
           (report :then-waits :ok (loop repeat 20
                                         thereis (<= 150 (second (timed-read b 0.2)))))
           (let ((thread (bt2:make-thread (lambda () (sleep 0.2) (tui:backend-wake b)))))
             (report :wake-while-reading :read (timed-read b 5))
             (bt2:join-thread thread)))
      (tui:backend-stop b))
    (tui:backend-wake b)
    (tui:backend-stop b)
    (let* ((before (open-descriptors))
           (start (now-ms))
           (problems (wake-storm b)))
      (report :storm :problems problems :ms (ms-since start)
              :descriptors (list before (open-descriptors))))
    (report :stopped :state (tty-state))))

(defclass pinger ()
  ((delays :initform '() :accessor pinger-delays)))

(defmethod tui:tui-init ((p pinger))
  (values 0 (tui:task (lambda ()
                        (dotimes (i 40 :done)
                          (sleep 0.063)
                          (tui:tui-send (list :ping (now-ms))))))))

(defmethod tui:tui-update ((p pinger) model message)
  (typecase message
    ((eql :done) (values model :quit))
    (cons (push (ms-since (second message)) (pinger-delays p))
          (values (1+ model) nil))
    (t (values model nil))))

(defmethod tui:tui-view ((p pinger) model canvas)
  (tui:draw-text canvas 0 0 (format nil "~D" model)))

(defun run-pings ()
  (let ((p (make-instance 'pinger)))
    (tui:run-tui p :backend (tty:make-tty-backend))
    (report :pings :delays (sort (copy-list (pinger-delays p)) #'<))))

;;; ------------------------------------------------------------------
;;; Native stderr (#5): what C code and child processes write there.

#-windows
(progn
  (cffi:defcfun ("write" %write) :ssize (fd :int) (buf :pointer) (n :size))
  (defun native-stderr (text)
    (cffi:with-foreign-string ((p n) text :null-terminated-p nil)
      (%write 2 p n)))
  (defun child-stderr (text)
    (uiop:run-program (list "sh" "-c" "echo \"$0\" >&2" text) :error-output :interactive)))

#+windows
(progn
  (cffi:defcfun ("GetStdHandle" %get-std-handle) :pointer (which :uint32))
  (cffi:defcfun ("WriteFile" %write-file) :int
    (handle :pointer) (buffer :pointer) (count :uint32) (written :pointer) (overlapped :pointer))
  (defun native-stderr (text)
    (cffi:with-foreign-string ((p n) text :null-terminated-p nil)
      (cffi:with-foreign-object (written :uint32)
        (%write-file (%get-std-handle #xFFFFFFF4) p n written (cffi:null-pointer)))))
  (defun child-stderr (text)
    (uiop:run-program (format nil "cmd.exe /c echo ~A 1>&2" text) :error-output :interactive))
  (defun crt-stderr (library text)
    "Write through fd 2 of a C runtime, as a C library does."
    (cffi:load-foreign-library library)
    (cffi:with-foreign-string ((p n) text :null-terminated-p nil)
      (cffi:foreign-funcall-pointer
       (cffi:foreign-funcall "GetProcAddress"
                             :pointer (cffi:foreign-funcall "GetModuleHandleA" :string library :pointer)
                             :string "_write" :pointer)
       () :int 2 :pointer p :unsigned-int n :int))))

(defclass noisy (probe) ())

(defun make-noise (when)
  (native-stderr (format nil "~A-NATIVE " when))
  #+windows (crt-stderr "ucrtbase.dll" (format nil "~A-UCRT " when))
  #+windows (crt-stderr "msvcrt.dll" (format nil "~A-MSVCRT " when))
  (format *error-output* "~A-LISP " when)
  (finish-output *error-output*)
  (child-stderr (format nil "~A-CHILD" when)))

(defmethod tui:tui-init ((p noisy))
  (make-noise "DURING")
  (call-next-method))

(defun stderr-path ()
  (concatenate 'string *report* ".stderr"))

(defun run-noisy (&rest options)
  (make-noise "BEFORE")
  (unwind-protect
       (tui:run-tui (make-instance 'noisy)
                    :backend (apply #'tty:make-tty-backend :stderr (stderr-path) options))
    (make-noise "AFTER"))
  (report :stopped :state (tty-state)))

(defun run-bad-stderr ()
  (let ((b (tty:make-tty-backend
            :stderr (concatenate 'string *report* ".missing/stderr"))))
    (handler-case (tui:backend-start b)
      (tty:tty-stderr-error (c)
        (report :refused :path (namestring (tty:tty-stderr-error-path c))
                :message (princ-to-string c)
                :active (tty:tty-backend-active-p b) :state (tty-state))))
    (handler-bind ((tty:tty-stderr-error #'continue))
      (tui:backend-start b))
    (report :continued :active (tty:tty-backend-active-p b))
    (tui:backend-stop b)
    (report :stopped :state (tty-state))))

#+windows
(progn
  ;;; #14: key records put into this console's own input buffer. The console
  ;;; treats them like typed keys.

  (cffi:defcfun ("WriteConsoleInputW" %write-console-input) :int32
    (handle :pointer) (records :pointer) (count :uint32) (written :pointer))

  (defun put-keys (records)
    "RECORDS: (<:DOWN or :UP> <virtual key> <UTF-16 unit> <control key state>)."
    (let ((h (%create-file "CONIN$" #xC0000000 3 (cffi:null-pointer) 3 0 (cffi:null-pointer)))
          (count (length records)))
      (unwind-protect
           (cffi:with-foreign-pointer (buffer (* 20 count))
             (cffi:with-foreign-object (written :uint32)
               (loop for (edge key unit state) in records
                     for record = buffer then (cffi:inc-pointer record 20)
                     do (setf (cffi:mem-ref record :uint32 0) 1 ; KEY_EVENT
                              (cffi:mem-ref record :int32 4) (if (eq edge :down) 1 0)
                              (cffi:mem-ref record :uint16 8) 1
                              (cffi:mem-ref record :uint16 10) key
                              (cffi:mem-ref record :uint16 12)
                              (cffi:foreign-funcall "MapVirtualKeyW" :uint32 key :uint32 0 :uint32)
                              (cffi:mem-ref record :uint16 14) unit
                              (cffi:mem-ref record :uint32 16) state))
               (when (or (zerop (%write-console-input h buffer count written))
                         (/= count (cffi:mem-ref written :uint32)))
                 (error "WriteConsoleInputW failed"))))
        (%close-handle h))))

  (defun read-all (backend)
    "→ the octets that BACKEND gives until a read had to wait."
    (loop for start = (now-ms)
          for octets = (tui:backend-read backend :timeout 0.3)
          append (coerce octets 'list)
          until (and (zerop (length octets)) (<= 200 (ms-since start)))))

  (defun alt-numpad (unit)
    "What the console makes of a character that no key gives."
    `((:down #x12 0 2)
      (:down #x66 0 2) (:up #x66 0 2)
      (:down #x63 0 2) (:up #x63 0 2)
      (:up #x12 ,unit 0)))

  (defun run-key-records ()
    (cffi:load-foreign-library "user32.dll")
    (let ((b (tty:make-tty-backend))
          (z '((:down #x5A #x7A 0) (:up #x5A #x7A 0))))
      (tui:backend-start b)
      (unwind-protect
           (flet ((try (key &rest steps)
                    (report key :octets (loop for records in steps
                                              do (put-keys records)
                                              collect (read-all b)))))
             (read-all b)
             (try :letter z)
             (try :alt-release '((:down #x12 0 2) (:up #x12 0 0)))
             (try :alt-letter '((:down #x12 0 2) (:down #x41 #x61 2) (:up #x41 #x61 2)
                                (:up #x12 0 0)))
             (try :alt-numpad (alt-numpad #xE9))
             (try :pair (append (alt-numpad #xD83C) (alt-numpad #xDF63) z))
             (try :pair-in-two-reads (alt-numpad #xD83C) (alt-numpad #xDF63))
             (try :lone-high (append (alt-numpad #xD83C) z (alt-numpad #xDF63) z))
             (try :lone-low (append (alt-numpad #xDF63) z)))
        (tui:backend-stop b)))))

(defun main (mode report)
  "MODE: :STATE (report the terminal state only), :SIZE (TERMINAL-SIZE without
a backend), :RUN (run the probe and report how it ended), :UNCAUGHT (run the
probe; a crash kills the process), :WAKES, :PINGS, :NOISY / :NOISY-UNCAUGHT /
:NOISY-ON-STDERR (native stderr to a file), :BAD-STDERR (a file that does not
open)."
  (setf *report* report)
  (flet ((guarded (function)
           (handler-case (funcall function)
             (tty:tty-not-a-terminal (c)
               (report :not-a-terminal :stream (tty:tty-not-a-terminal-stream c)
                       :backend-error-p (typep c 'tui:tui-backend-error)))
             (error (c)
               (report :error :type (string (type-of c)) :message (princ-to-string c)
                       :state (tty-state))))))
    (unless (eq mode :state)
      (report :before :state (tty-state) :available (available)))
    (ecase mode
      (:state (report :before :state (tty-state)))
      (:size (report :size :size (multiple-value-list (tty:terminal-size))))
      (:run (guarded #'run-probe))
      (:uncaught (run-probe))
      (:wakes (guarded #'run-wakes))
      (:pings (guarded #'run-pings))
      (:noisy (guarded #'run-noisy))
      (:noisy-uncaught (run-noisy))
      (:noisy-on-stderr (guarded (lambda () (run-noisy :output 2))))
      (:bad-stderr (guarded #'run-bad-stderr))
      #+windows (:key-records (guarded #'run-key-records))))
  (report :exit))
