(in-package #:tui-backend-tty/tests)

;;; Harness checks. These pass before the backend exists: they prove the
;;; child starts on a pty and the state oracle reads a cooked terminal.

(deftest harness-child-reads-a-cooked-pty
  (with-child (c :state)
    (let ((before (wait-report c :before :timeout *startup-timeout*)))
      (ok before "child reported")
      (ok (cooked-state-p (state-of before)) (format nil "cooked: ~S" (state-of before)))
      (ng (raw-state-p (state-of before)))
      #-windows (ok (plusp (length (state-key (state-of before)))) "stty -g read"))
    (ok (eql 0 (finish-child c)) "child exits 0")))

(deftest backend-shape
  (let ((b (tty:make-tty-backend)))
    (ok (typep b 'tui:tui-backend))
    (ok (typep b 'tty:tty-backend))
    (ng (tty:tty-backend-active-p b) "not active before start")
    (ok (null (tui:backend-stop b)) "stop on a never-started backend is a no-op")
    (ok (null (tui:backend-stop b)) "and idempotent"))
  (ok (subtypep 'tty:tty-not-a-terminal 'tui:tui-backend-error))
  (ok (subtypep 'tty:tty-system-error 'tui:tui-backend-error)))

;;; #6: no child and no terminal, so this runs on every Lisp.

#-(or windows win32)
(deftest sigwinch-moves-the-generation
  (let ((before (stack-process:get-signal :winch))
        (generation tui-backend-tty::*resize-generation*))
    (tui-backend-tty::%install-watcher)
    (unwind-protect
         (progn
           (stack-process:raise-signal :winch)
           (ok (loop repeat 200
                     thereis (/= generation tui-backend-tty::*resize-generation*)
                     do (sleep 0.02))))
      (tui-backend-tty::%remove-watcher))
    (ok (eql before (stack-process:get-signal :winch)) "the last stop puts the handler back")))

(deftest exit-hook-comes-and-goes
  (let ((b (tui-backend-tty:make-tty-backend))
        (before (stack-process:exit-hooks)))
    (tui-backend-tty::%install-exit-hook b)
    (ok (= (1+ (length before)) (length (stack-process:exit-hooks))))
    (tui-backend-tty::%remove-exit-hook b)
    (ok (equal before (stack-process:exit-hooks)))))

;;; Contract. These fail until the backend is implemented.

(deftest stdin-not-a-tty-signals-the-condition
  ;; Child with stdin from the null device and stdout a pipe.
  (let ((report (fresh-report-path)))
    (unwind-protect
         (multiple-value-bind (out err code)
             (uiop:run-program (child-argv :run report) :input nil :output :string
                                                        :error-output :string :ignore-error-status t)
           (declare (ignore out))
           (ok (eql 0 code) (format nil "child exit ~A~%~A" code err))
           (let ((forms (read-report report)))
             (ok (equal (getf (rest (assoc :before forms)) :available) nil)
                 (format nil "tty-available-p is false: ~S" (assoc :before forms)))
             (ok (equal (assoc :not-a-terminal forms)
                        '(:not-a-terminal :stream :input :backend-error-p t))
                 (format nil "report: ~S" forms))
             (ng (assoc :started forms) "the program never started")))
      (delete-report report))))

(deftest raw-mode-set-and-restored
  (with-child (c :run)
    (let ((before (wait-report c :before :timeout *startup-timeout*))
          (started (wait-report c :started :timeout *startup-timeout*)))
      (ok (cooked-state-p (state-of before)) "cooked before start")
      (ok (eq t (getf (rest before) :available)) "tty-available-p on a pty")
      (ok started "program started")
      (ok (and started (raw-state-p (state-of started)))
          (format nil "raw while running: ~S" (and started (state-of started))))
      (ok (wait-output c "READY 80x24") "the frame reached the terminal")
      (type-keys c "a")
      (ok (wait-report c :key :test (lambda (p) (eq (getf p :key) :a))) "a key arrives as a key-message")
      (type-keys c "q")
      (let ((stopped (wait-report c :stopped)))
        (ok stopped "run-tui returned on :quit")
        (ok (and stopped (equal (state-key (state-of stopped)) (state-key (state-of before))))
            (format nil "restored exactly: ~S vs ~S"
                    (and stopped (state-key (state-of stopped))) (state-key (state-of before))))))
    (ok (eql 0 (finish-child c)) "child exits 0")))

(deftest resize-arrives-as-a-message
  (with-child (c :run :cols 80 :rows 24)
    (ok (wait-report c :view :timeout *startup-timeout*
                             :test (lambda (p) (equal p '(:cols 80 :rows 24))))
        "first frame is the pty size")
    (pp:pty-resize (child-pty c) 100 30)
    (ok (wait-report c :resize :test (lambda (p) (equal p '(:cols 100 :rows 30))))
        "resize-message with the new size")
    (ok (wait-report c :view :test (lambda (p) (equal p '(:cols 100 :rows 30))))
        "redrawn at the new size")
    (type-keys c "q")
    (ok (wait-report c :stopped))
    (ok (eql 0 (finish-child c)))))

(defun last-view (child)
  "The size of the newest :VIEW report, as (:COLS C :ROWS R), or NIL."
  (rest (car (last (remove :view (read-report (child-report child))
                           :key #'first :test-not #'eq)))))

(defun settle (child seconds)
  "Drain the child's output for SECONDS."
  (let ((deadline (+ (get-internal-real-time) (* seconds internal-time-units-per-second))))
    (loop while (< (get-internal-real-time) deadline) do (drain child))))

(deftest resize-burst-ends-at-the-last-size
  ;; cl-stack-code#49: resizes in quick succession (a font size change twice
  ;; within half a second) end with the program laid out for the last size.
  (with-child (c :run :cols 80 :rows 24)
    (ok (wait-report c :view :timeout *startup-timeout*
                             :test (lambda (p) (equal p '(:cols 80 :rows 24)))))
    (testing "two resizes back to back"
      (pp:pty-resize (child-pty c) 100 30)
      (pp:pty-resize (child-pty c) 90 20)
      (ok (wait-report c :view :test (lambda (p) (equal p '(:cols 90 :rows 20)))))
      (settle c 0.5)
      (ok (equal '(:cols 90 :rows 20) (last-view c)) "nothing drawn at an older size after it"))
    (testing "a burst while frames are being drawn"
      (loop for i from 0 below 20
            do (pp:pty-resize (child-pty c) (+ 60 i) (+ 15 i))
               (drain c 0.005))
      (pp:pty-resize (child-pty c) 123 41)
      (ok (wait-report c :view :test (lambda (p) (equal p '(:cols 123 :rows 41)))))
      (settle c 0.5)
      (ok (equal '(:cols 123 :rows 41) (last-view c)) "the last size wins"))
    (type-keys c "q")
    (ok (wait-report c :stopped))
    (ok (eql 0 (finish-child c)))))

(deftest condition-in-update-restores-the-terminal
  (with-child (c :run)
    (let ((before (wait-report c :before :timeout *startup-timeout*)))
      (ok (wait-report c :started :timeout *startup-timeout*) "program started")
      (type-keys c "x")                 ; the probe signals an error
      (let ((err (wait-report c :error :test (lambda (p) (equal (getf p :message) "probe crash")))))
        (ok (and err (equal (getf (rest err) :message) "probe crash"))
            (format nil "the program's error propagates out of run-tui: ~S" err))
        (ok (and err (equal (state-key (state-of err)) (state-key (state-of before))))
            "restored before the handler runs")))
    (ok (eql 0 (finish-child c)))))

#-windows
(deftest crash-exit-restores-the-terminal
  ;; Uncaught error under --non-interactive: the process dies with status 1.
  ;; sh records `stty -g` before the child starts and after it is gone.
  (with-child (c :uncaught :wrap t)
    (let ((started (wait-report c :started :timeout *startup-timeout*)))
      (ok (and started (raw-state-p (state-of started))) "raw while running")
      (type-keys c "x")
      (ok (eql 0 (finish-child c :timeout 60)) "sh exits 0")
      (let ((code (report-file (child-report c) ".code"))
            (before (report-file (child-report c) ".before"))
            (after (report-file (child-report c) ".after")))
        (ok (equal code "1") (format nil "child died with status 1, got ~S" code))
        (ok (and before (plusp (length before))) "state saved before")
        (ok (and started (equal before after))
            (format nil "restored after the crash: ~S vs ~S" before after))))))

;;; ------------------------------------------------------------------
;;; #10: BACKEND-WAKE. The reads ask for 5 s, so one that returns within 3 was
;;; woken, whatever the machine's load.

(defun report-value (child key indicator)
  (getf (rest (wait-report child key :timeout *startup-timeout*)) indicator))

(deftest a-wake-ends-a-read
  (with-child (c :wakes)
    (let ((before (wait-report c :before :timeout *startup-timeout*)))
      (dolist (key '(:wake-before-start :wake-before-read :wake-while-reading))
        (destructuring-bind (&optional length (ms 1e9)) (report-value c key :read)
          (ok (and (eql 0 length) (< ms 3000)) (format nil "~(~A~): ~S after ~,1F ms" key length ms))))
      (ok (report-value c :then-waits :ok) "a wake counts once")
      (let ((storm (rest (wait-report c :storm :timeout 60))))
        (ok storm "wakes during start, read and stop do not hang")
        (ng (getf storm :problems) (format nil "no errors: ~S" (getf storm :problems)))
        (destructuring-bind (&optional before after) (getf storm :descriptors)
          (ok (eql before after) (format nil "open descriptors ~S, then ~S" before after))))
      (let ((stopped (wait-report c :stopped)))
        (ok (equal (state-key (state-of stopped)) (state-key (state-of before))) "restored")))
    (ok (eql 0 (finish-child c)) "child exits 0")))

(deftest a-sent-message-does-not-wait-for-the-poll
  (with-child (c :pings)
    (let* ((delays (report-value c :pings :delays))
           (median (and delays (nth (floor (length delays) 2) delays))))
      (ok (= 40 (length delays)) "every message arrived")
      (when median
        (format t "~&tui-send to tui-update, ms: min ~,2F median ~,2F max ~,2F~%"
                (first delays) median (first (last delays))))
      ;; The poll alone gives about 25 ms (0 to 50).
      (ok (and median (< median 15)) (format nil "median ~,2F ms" median)))
    (ok (eql 0 (finish-child c)))))

;;; ------------------------------------------------------------------
;;; #11: TERMINAL-SIZE

(deftest terminal-size-without-a-backend
  (with-child (c :size :cols 91 :rows 27)
    (ok (equal '(91 27) (report-value c :size :size)))
    (ok (eql 0 (finish-child c)))))

#-windows
(deftest terminal-size-is-nil-when-the-terminal-has-none
  (with-child (c :size :wrap "stty cols 0 rows 0")
    (ok (equal '(nil) (report-value c :size :size)))
    (ok (eql 0 (finish-child c)))))

(deftest terminal-size-is-nil-without-a-terminal
  (let ((report (fresh-report-path)))
    (unwind-protect
         (progn
           (uiop:run-program (child-argv :size report) :input nil :output :string
                                                       :error-output :string :ignore-error-status t)
           (ok (equal '(:size :size (nil)) (assoc :size (read-report report)))))
      (delete-report report))))

;;; ------------------------------------------------------------------
;;; #5: native stderr

(defun noise-file (child)
  (or (report-file (child-report child) ".stderr") ""))

(defun check-noise (child)
  "BEFORE and AFTER went to the terminal, DURING to the file, from every writer."
  ;; What a child wrote just before it exited may still be unread.
  (loop repeat 40 until (child-eof child) do (drain child))
  (dolist (writer '("NATIVE" #+windows "UCRT" #+windows "MSVCRT" "LISP" "CHILD"))
    (flet ((screen (when) (search (format nil "~A-~A" when writer) (child-output child)))
           (file (when) (search (format nil "~A-~A" when writer) (noise-file child))))
      (ok (and (screen "BEFORE") (screen "AFTER")) (format nil "~A on the screen outside the run" writer))
      (ng (screen "DURING") (format nil "~A off the screen during it" writer))
      (ok (and (file "DURING") (not (file "BEFORE")) (not (file "AFTER")))
          (format nil "~A in the file only during it: ~S" writer (noise-file child))))))

(defun private-file-p (path)
  "Only its owner may open PATH."
  #-windows
  (eql 0 (search "-rw-------" (uiop:run-program (list "ls" "-l" path) :output :string)))
  #+windows
  (let ((rules (uiop:run-program (list "icacls" path) :output :string)))
    ;; One rule, full access, and none that came from the directory (I).
    (and (= 1 (count #\: (subseq rules (search ":(" rules))))
         (search ":(F)" rules)
         (not (search "(I)" rules)))))

(deftest stderr-goes-to-the-file-while-the-tui-runs
  (with-child (c :noisy)
    (ok (wait-report c :started :timeout *startup-timeout*))
    (ok (wait-output c "READY 80x24") "the screen still works")
    (ok (private-file-p (concatenate 'string (child-report c) ".stderr"))
        "readable by its user only")
    (type-keys c "q")
    (ok (wait-report c :stopped))
    (ok (eql 0 (finish-child c)))
    (check-noise c)))

(deftest stderr-comes-back-after-an-error
  (with-child (c :noisy)
    (ok (wait-report c :started :timeout *startup-timeout*))
    (type-keys c "x")
    (ok (wait-report c :error :test (lambda (p) (equal (getf p :message) "probe crash"))))
    (ok (eql 0 (finish-child c)))
    (check-noise c)))

(deftest stderr-comes-back-when-the-process-dies
  (with-child (c :noisy-uncaught)
    (ok (wait-report c :started :timeout *startup-timeout*))
    (type-keys c "x")
    (ok (eql 1 (finish-child c :timeout 60)) "dies with status 1")
    (ok (search "probe crash" (noise-file c)) "its last words are in the file, not lost with the screen")
    (check-noise c)))

#-windows
(deftest a-screen-on-stderr-stays-on-the-terminal
  ;; A program whose standard output is data draws on fd 2.
  (with-child (c :noisy-on-stderr)
    (ok (wait-report c :started :timeout *startup-timeout*))
    (ok (wait-output c "READY 80x24") "the frame is on the terminal")
    (type-keys c "q")
    (ok (eql 0 (finish-child c)))
    (ng (search "READY" (noise-file c)) "and not in the file")
    (check-noise c)))

(deftest a-stderr-file-that-does-not-open
  (with-child (c :bad-stderr)
    (let ((before (wait-report c :before :timeout *startup-timeout*))
          (refused (wait-report c :refused)))
      (ok (search ".missing" (getf (rest refused) :path)) (format nil "~S" refused))
      (ng (getf (rest refused) :active) "not started")
      (ok (equal (state-key (state-of refused)) (state-key (state-of before))) "nothing changed"))
    (ok (report-value c :continued :active) "CONTINUE starts without the file")
    (ok (eql 0 (finish-child c)))))

(deftest characters-outside-the-bmp-arrive
  ;; #14. More records than one ReadConsoleInputW takes.
  (with-child (c :run)
    (wait-report c :started :timeout *startup-timeout*)
    (let ((sushi (map 'string #'code-char #(#xF0 #x9F #x8D #xA3))))
      (type-keys c (format nil "~A~A~A~A~A~A~A~Aq" sushi sushi sushi sushi sushi sushi sushi sushi)))
    (ok (eql 0 (finish-child c)))
    (ok (equal (loop repeat 8 collect '(#x1F363))
               (loop for (key . plist) in (read-report (child-report c))
                     for text = (getf plist :text)
                     when (and (eq key :key) (not (equal text "q")))
                       collect (map 'list #'char-code text)))
        "every emoji once, whole")))

#+windows
(deftest the-character-of-an-alt-release
  (with-child (c :key-records)
    (loop for (key . octets)
            in '((:letter (#x7A))
                 (:alt-release ())
                 (:alt-letter (#x1B #x61))
                 (:alt-numpad (#xC3 #xA9))
                 (:pair (#xF0 #x9F #x8D #xA3 #x7A))
                 (:pair-in-two-reads () (#xF0 #x9F #x8D #xA3))
                 (:lone-high (#x7A #x7A))
                 (:lone-low (#x7A)))
          do (let ((got (report-value c key :octets)))
               (ok (equal octets got) (format nil "~(~A~): ~S" key got))))
    (ok (eql 0 (finish-child c)))))
