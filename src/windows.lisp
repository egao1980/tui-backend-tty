(in-package #:tui-backend-tty)

;;; Windows 10 1809+: CFFI straight into kernel32. Console modes and code
;;; pages are saved and restored; input comes from ReadConsoleInputW (not
;;; ReadFile, which blocks while only non-key records are queued).

(cffi:define-foreign-library kernel32
  (:windows "kernel32.dll"))

(cffi:define-foreign-library advapi32
  (:windows "advapi32.dll"))
(cffi:use-foreign-library kernel32)

(cffi:use-foreign-library advapi32)

(defconstant +std-input-handle+ -10)
(defconstant +std-output-handle+ -11)

(defconstant +std-error-handle+ -12)
(defconstant +generic-read-write+ #xC0000000)
(defconstant +file-share-read-write+ 3)
(defconstant +open-existing+ 3)
(defconstant +wait-object-0+ 0)

(defconstant +wait-failed+ #xFFFFFFFF)
(defconstant +utf-8-code-page+ 65001)
(defconstant +input-mode-clear+ #x7 "ENABLE_PROCESSED_INPUT|LINE_INPUT|ECHO_INPUT")
(defconstant +input-mode-set+ #x208 "ENABLE_VIRTUAL_TERMINAL_INPUT|ENABLE_WINDOW_INPUT")
(defconstant +output-mode-set+ #xC "ENABLE_VIRTUAL_TERMINAL_PROCESSING|DISABLE_NEWLINE_AUTO_RETURN")
(defconstant +csbi-size+ 22 "CONSOLE_SCREEN_BUFFER_INFO")
(defconstant +input-record-size+ 20 "INPUT_RECORD")
(defconstant +input-records+ 64)
(defconstant +key-event+ 1)

(defconstant +vk-menu+ #x12 "The Alt key.")
(defconstant +window-buffer-size-event+ 4)
(defconstant +write-chunk+ 4096)

(cffi:defcfun ("GetStdHandle" %get-std-handle) :pointer (which :int32))
(cffi:defcfun ("CreateFileW" %create-file) :pointer
  (name (:string :encoding :utf-16le)) (access :uint32) (share :uint32)
  (security :pointer) (disposition :uint32) (flags :uint32) (template :pointer))
(cffi:defcfun ("CloseHandle" %close-handle) :int32 (handle :pointer))
(cffi:defcfun ("GetLastError" %get-last-error) :uint32)
(cffi:defcfun ("GetConsoleMode" %get-console-mode) :int32 (handle :pointer) (mode :pointer))
(cffi:defcfun ("SetConsoleMode" %set-console-mode) :int32 (handle :pointer) (mode :uint32))
(cffi:defcfun ("GetConsoleCP" %get-console-cp) :uint32)
(cffi:defcfun ("SetConsoleCP" %set-console-cp) :int32 (cp :uint32))
(cffi:defcfun ("GetConsoleOutputCP" %get-console-output-cp) :uint32)
(cffi:defcfun ("SetConsoleOutputCP" %set-console-output-cp) :int32 (cp :uint32))
(cffi:defcfun ("GetConsoleScreenBufferInfo" %get-console-screen-buffer-info) :int32
  (handle :pointer) (info :pointer))
(cffi:defcfun ("WaitForSingleObject" %wait-for-single-object) :uint32
  (handle :pointer) (milliseconds :uint32))
(cffi:defcfun ("ReadConsoleInputW" %read-console-input) :int32
  (handle :pointer) (buffer :pointer) (length :uint32) (read :pointer))
(cffi:defcfun ("WriteFile" %write-file) :int32
  (handle :pointer) (buffer :pointer) (count :uint32) (written :pointer) (overlapped :pointer))

(cffi:defcfun ("CreateEventW" %create-event) :pointer
  (security :pointer) (manual-reset :int) (initial-state :int) (name :pointer))
(cffi:defcfun ("SetEvent" %set-event) :int (event :pointer))
(cffi:defcfun ("ResetEvent" %reset-event) :int (event :pointer))
(cffi:defcfun ("WaitForMultipleObjects" %wait-for-multiple-objects) :uint32
  (count :uint32) (handles :pointer) (wait-all :int) (milliseconds :uint32))
(cffi:defcfun ("SetStdHandle" %set-std-handle) :int (which :int32) (handle :pointer))
(cffi:defcfun ("GetHandleInformation" %get-handle-information) :int
  (handle :pointer) (flags :pointer))
(cffi:defcfun ("SetHandleInformation" %set-handle-information) :int
  (handle :pointer) (mask :uint32) (flags :uint32))
(cffi:defcfun ("GetCurrentProcess" %get-current-process) :pointer)
(cffi:defcfun ("DuplicateHandle" %duplicate-handle) :int
  (from-process :pointer) (handle :pointer) (to-process :pointer) (result :pointer)
  (access :uint32) (inherit :int) (options :uint32))
(cffi:defcfun ("GetModuleHandleW" %get-module-handle) :pointer (name (:string :encoding :utf-16le)))
(cffi:defcfun ("GetProcAddress" %get-proc-address) :pointer (module :pointer) (name :string))
(cffi:defcfun ("LocalFree" %local-free) :pointer (memory :pointer))

(defun %sys-error (operation code)
  (error 'tty-system-error :operation operation :code code
                           :cause (format nil "~(~A~) failed, GetLastError ~A" operation code)))

(defun %empty ()
  (make-array 0 :element-type '(unsigned-byte 8)))

(defun %invalid-handle-p (h)
  (or (cffi:null-pointer-p h)
      (= (cffi:pointer-address h)
         (ldb (byte (* 8 (cffi:foreign-type-size :pointer)) 0) -1))))

;;; The %OS-* interface (the same names are defined in unix.lisp).

(defun %os-open (spec direction)
  "→ (values handle owned-p). SPEC NIL: the std handle, or CONIN$ / CONOUT$
when that is NULL or INVALID_HANDLE_VALUE (ConPTY with STARTF_USESTDHANDLES).
OWNED-P is true when the handle was opened here and must be closed."
  (if spec
      (values spec nil)
      (let ((h (%get-std-handle (ecase direction
                                  (:input +std-input-handle+)
                                  (:output +std-output-handle+)))))
        (if (%invalid-handle-p h)
            (let ((c (%create-file (ecase direction (:input "CONIN$") (:output "CONOUT$"))
                                   +generic-read-write+ +file-share-read-write+
                                   (cffi:null-pointer) +open-existing+ 0 (cffi:null-pointer))))
              (if (%invalid-handle-p c)
                  (values h nil)        ; GetConsoleMode fails → not a terminal
                  (values c t)))
            (values h nil)))))

(defun %os-close (h)
  (%close-handle h)
  nil)

(defun %console-mode (h)
  "→ the console mode of H, or NIL when H is not a console."
  (cffi:with-foreign-object (mode :uint32)
    (and (/= 0 (%get-console-mode h mode))
         (cffi:mem-ref mode :uint32))))

(defun %os-terminal-p (h)
  (and (not (%invalid-handle-p h)) (%console-mode h) t))

(defun %os-save (in out)
  "→ (in-mode out-mode input-cp output-cp)."
  (list (or (%console-mode in) (%sys-error :get-console-mode (%get-last-error)))
        (or (%console-mode out) (%sys-error :get-console-mode (%get-last-error)))
        (%get-console-cp)
        (%get-console-output-cp)))

(defun %os-enter-raw (in out saved)
  (destructuring-bind (in-mode out-mode in-cp out-cp) saved
    (declare (ignore in-cp out-cp))
    (when (zerop (%set-console-mode in (logior (logandc2 in-mode +input-mode-clear+)
                                               +input-mode-set+)))
      (%sys-error :set-console-mode (%get-last-error)))
    ;; Refused here on consoles before 1809 (no VT processing).
    (when (zerop (%set-console-mode out (logior out-mode +output-mode-set+)))
      (%sys-error :set-console-mode (%get-last-error)))
    (when (zerop (%set-console-cp +utf-8-code-page+))
      (%sys-error :set-console-cp (%get-last-error)))
    (when (zerop (%set-console-output-cp +utf-8-code-page+))
      (%sys-error :set-console-output-cp (%get-last-error)))))

(defun %os-restore (in out saved)
  "Put the saved modes and code pages back. → NIL, or (values code operation)
for the first failure. Every step is tried. Never signals."
  (destructuring-bind (in-mode out-mode in-cp out-cp) saved
    (let ((code nil) (operation nil))
      (flet ((try (op ok)
               (when (and (zerop ok) (null code))
                 (setf code (%get-last-error) operation op))))
        (try :set-console-mode (%set-console-mode in in-mode))
        (try :set-console-mode (%set-console-mode out out-mode))
        (try :set-console-cp (%set-console-cp in-cp))
        (try :set-console-output-cp (%set-console-output-cp out-cp)))
      (and code (values code operation)))))

(defun %os-size (in out)
  "→ (values cols rows) of the visible window (srWindow, not dwSize)."
  (declare (ignore in))
  (cffi:with-foreign-pointer (info +csbi-size+)
    (when (zerop (%get-console-screen-buffer-info out info))
      (%sys-error :get-console-screen-buffer-info (%get-last-error)))
    ;; srWindow: SHORT Left, Top, Right, Bottom at offset 10.
    (let ((left (cffi:mem-ref info :int16 10))
          (top (cffi:mem-ref info :int16 12))
          (right (cffi:mem-ref info :int16 14))
          (bottom (cffi:mem-ref info :int16 16)))
      (values (1+ (- right left)) (1+ (- bottom top))))))

;;; The waker is an event that stays set until a read clears it.

(defun %os-make-waker ()
  (let ((event (%create-event (cffi:null-pointer) 1 0 (cffi:null-pointer))))
    (when (cffi:null-pointer-p event) (%sys-error :create-event (%get-last-error)))
    event))

(defun %os-signal-waker (waker) (%set-event waker))

(defun %os-clear-waker (waker) (%reset-event waker))

(defun %os-close-waker (waker) (%close-handle waker))

(defun %os-wait (in waker seconds)
  "Wait up to SECONDS. → :INPUT when IN has records, else :WAKE when WAKER (may be
NIL) was signalled, else NIL."
  (cffi:with-foreign-object (handles :pointer 2)
    (setf (cffi:mem-aref handles :pointer 0) in)
    (when waker (setf (cffi:mem-aref handles :pointer 1) waker))
    ;; Both signalled: the answer is the first one, the input.
    (let ((n (%wait-for-multiple-objects (if waker 2 1) handles 0
                                         (max 0 (round (* seconds 1000))))))
      (cond ((= n +wait-object-0+) :input)
            ((= n (1+ +wait-object-0+)) :wake)
            ((= n +wait-failed+) (%sys-error :wait-for-multiple-objects (%get-last-error)))))))

(defun %utf8-push (code out)
  (flet ((put (b) (vector-push-extend b out)))
    (cond ((< code #x80) (put code))
          ((< code #x800)
           (put (logior #xC0 (ash code -6)))
           (put (logior #x80 (logand code #x3F))))
          ((< code #x10000)
           (put (logior #xE0 (ash code -12)))
           (put (logior #x80 (logand (ash code -6) #x3F)))
           (put (logior #x80 (logand code #x3F))))
          (t
           (put (logior #xF0 (ash code -18)))
           (put (logior #x80 (logand (ash code -12) #x3F)))
           (put (logior #x80 (logand (ash code -6) #x3F)))
           (put (logior #x80 (logand code #x3F)))))))

(defun %record-character (record)
  "→ the UTF-16 unit that the input record RECORD types, or 0. It is in the
key-down record, except for a character composed with Alt and the numeric
keypad: the release of Alt has that one. The console composes every character
that no key gives, an emoji for one, a surrogate at a time."
  (if (and (= (cffi:mem-ref record :uint16 0) +key-event+)
           (or (/= 0 (cffi:mem-ref record :int32 4)) ; bKeyDown
               (= (cffi:mem-ref record :uint16 10) +vk-menu+))) ; wVirtualKeyCode
      (cffi:mem-ref record :uint16 14)  ; UnicodeChar
      0))

(defun %os-read (in state)
  "ReadConsoleInputW → UTF-8 octets of the typed characters; empty when only
resize records or keys without a character arrived. A console has no EOF.
STATE is a cons whose car holds a high surrogate left from the last read."
  (let ((out (make-array 16 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (cffi:with-foreign-pointer (buf (* +input-records+ +input-record-size+))
      (cffi:with-foreign-object (n :uint32)
        (when (zerop (%read-console-input in buf +input-records+ n))
          (%sys-error :read-console-input (%get-last-error)))
        (dotimes (r (cffi:mem-ref n :uint32))
          (let* ((rec (cffi:inc-pointer buf (* r +input-record-size+)))
                 (ch (%record-character rec)))
            (unless (zerop ch)
              (dotimes (i (max 1 (cffi:mem-ref rec :uint16 8))) ; wRepeatCount
                (let ((high (car state)))
                  (cond ((<= #xD800 ch #xDBFF) (setf (car state) ch))
                        ((and high (<= #xDC00 ch #xDFFF))
                         (setf (car state) nil)
                         (%utf8-push (+ #x10000 (ash (- high #xD800) 10) (- ch #xDC00)) out))
                        ((<= #xDC00 ch #xDFFF)) ; lone low surrogate: drop
                        (t (setf (car state) nil)
                           (%utf8-push ch out))))))))))
    (coerce out '(simple-array (unsigned-byte 8) (*)))))

(defun %os-write (out octets)
  "WriteFile every octet of OCTETS to OUT. Repeated 0-octet writes signal
TTY-SYSTEM-ERROR (see %WRITE-FULLY)."
  (let ((len (length octets)) (off 0))
    (cffi:with-foreign-pointer (p +write-chunk+)
      (cffi:with-foreign-object (written :uint32)
        (loop while (< off len)
              do (let ((chunk (min +write-chunk+ (- len off))))
                   (dotimes (i chunk) (setf (cffi:mem-aref p :uint8 i) (aref octets (+ off i))))
                   (%write-fully chunk
                                 (lambda (done)
                                   (setf (cffi:mem-ref written :uint32) 0)
                                   (when (zerop (%write-file out (cffi:inc-pointer p done) (- chunk done)
                                                             written (cffi:null-pointer)))
                                     (%sys-error :write-file (%get-last-error)))
                                   (cffi:mem-ref written :uint32))
                                 :write-file)
                   (incf off chunk))))))
  nil)

;;; Standard error. Three places hold it, and each is moved to the file:
;;; - the process's standard handle: new child processes and WriteFile callers;
;;; - fd 2 of each C runtime that is loaded: stderr in C libraries (a library with
;;;   a C runtime linked into it keeps its own and is not reached);
;;; - the Lisp's own stream, which holds the old handle (SBCL).

(cffi:defcstruct %security-attributes
  (length :uint32) (descriptor :pointer) (inherit :int))

(cffi:defcfun ("ConvertStringSecurityDescriptorToSecurityDescriptorW" %convert-sddl) :int
  (text (:string :encoding :utf-16le)) (revision :uint32) (descriptor :pointer) (size :pointer))

(defconstant +handle-inherit+ 1)
(defconstant +handle-protect-from-close+ 2)

(defun %open-to-append (path)
  "Open PATH for appending, as an inheritable handle. A file made here has one
access rule: everything for its owner (OW), nothing for others or from the
directory. → the handle; signals TTY-STDERR-ERROR."
  (cffi:with-foreign-objects ((descriptor :pointer)
                              (security '(:struct %security-attributes)))
    (when (zerop (%convert-sddl "D:P(A;;FA;;;OW)" 1 descriptor (cffi:null-pointer)))
      (%stderr-error path :convert-security-descriptor (%get-last-error)))
    (flet ((set-slot (slot value)
             (setf (cffi:foreign-slot-value security '(:struct %security-attributes) slot)
                   value)))
      (set-slot 'length (cffi:foreign-type-size '(:struct %security-attributes)))
      (set-slot 'descriptor (cffi:mem-ref descriptor :pointer))
      (set-slot 'inherit 1))
    (let* ((file (%create-file path
                               #x100004  ; SYNCHRONIZE | FILE_APPEND_DATA
                               7         ; others may read, write and delete it
                               security
                               4 #x80    ; OPEN_ALWAYS, FILE_ATTRIBUTE_NORMAL
                               (cffi:null-pointer)))
           (code (and (%invalid-handle-p file) (%get-last-error))))
      (%local-free (cffi:mem-ref descriptor :pointer))
      (when code (%stderr-error path :create-file code))
      file)))

(defun %duplicate (handle)
  "→ an inheritable copy of HANDLE, or NIL."
  (cffi:with-foreign-object (copy :pointer)
    (let ((self (%get-current-process)))
      (unless (zerop (%duplicate-handle self handle self copy 0 1 2)) ; DUPLICATE_SAME_ACCESS
        (cffi:mem-ref copy :pointer)))))

(defun %crt-call (crt name &rest arguments)
  "Call the C runtime function NAME, all of whose arguments are ints."
  (let ((function (%get-proc-address crt name)))
    (ecase (length arguments)
      (1 (cffi:foreign-funcall-pointer function () :int (first arguments) :int))
      (2 (cffi:foreign-funcall-pointer function () :int (first arguments)
                                                   :int (second arguments) :int)))))

(defun %redirect-crt (crt file)
  "Point fd 2 of the C runtime CRT at FILE. → the fd of the old one, or NIL when
it has none."
  (let ((saved (%crt-call crt "_dup" 2)))
    (unless (minusp saved)
      (let* ((copy (%duplicate file))
             (fd (if copy
                     (cffi:foreign-funcall-pointer (%get-proc-address crt "_open_osfhandle") ()
                                                   :pointer copy :int 8 :int) ; _O_APPEND
                     -1)))
        (cond ((minusp fd)
               (when copy (%close-handle copy))
               (%crt-call crt "_close" saved)
               nil)
              (t (%crt-call crt "_dup2" fd 2)
                 (%crt-call crt "_close" fd)
                 saved))))))

(defun %restore-crt (crt saved)
  (%crt-call crt "_dup2" saved 2)
  (%crt-call crt "_close" saved))

(defstruct (%stderr-state (:constructor %make-stderr-state (old protected file)))
  "OLD: the standard handle before. PROTECTED: whether it was protected from
closing. CRTS: a list of (module . fd of the old one)."
  old protected file (crts '()) (stream nil))

(defun %protected-p (handle)
  (cffi:with-foreign-object (flags :uint32)
    (and (not (zerop (%get-handle-information handle flags)))
         (logtest +handle-protect-from-close+ (cffi:mem-ref flags :uint32)))))

(defun %protect (handle protected)
  (%set-handle-information handle +handle-protect-from-close+
                           (if protected +handle-protect-from-close+ 0)))

(defun %os-redirect-stderr (path)
  "Send standard error to PATH. → what %OS-RESTORE-STDERR needs."
  (let ((file (%open-to-append path))
        (old (%get-std-handle +std-error-handle+)))
    (let ((state (%make-stderr-state old (%protected-p old) file)))
      ;; _dup2 closes the handle that fd 2 had, but the Lisp and others go on
      ;; using OLD: forbid closing it meanwhile.
      (%protect old t)
      (dolist (name '("ucrtbase.dll" "msvcrt.dll"))
        (let* ((crt (%get-module-handle name))
               (saved (unless (cffi:null-pointer-p crt) (%redirect-crt crt file))))
          (when saved (push (cons crt saved) (%stderr-state-crts state)))))
      ;; After the C runtimes: _dup2 sets the standard handle too.
      (%set-std-handle +std-error-handle+ file)
      #+sbcl
      (setf (%stderr-state-stream state) sb-sys:*stderr*
            sb-sys:*stderr* (sb-sys:make-fd-stream
                             (cffi:pointer-address file)
                             :name "standard error (file)" :output t :buffering :line
                             ;; Not the old stream's: that is UTF-16 on a console.
                             :external-format '(:utf-8 :replacement #\?)))
      state)))

(defun %os-restore-stderr (state)
  "Undo %OS-REDIRECT-STDERR. Never signals."
  #+sbcl (setf sb-sys:*stderr* (%stderr-state-stream state))
  (loop for (crt . saved) in (%stderr-state-crts state)
        do (%restore-crt crt saved))
  (let ((old (%stderr-state-old state)))
    (%set-std-handle +std-error-handle+ old)
    (%protect old (%stderr-state-protected state)))
  (%close-handle (%stderr-state-file state))
  nil)

(defun %os-screen (handle state)
  "A handle stays what it was while standard error is redirected."
  (declare (ignore state))
  handle)
