(in-package #:clinedi/tests)

(defun test-assert (condition description)
  "Record one transferred terminal behavior check."
  (check-true description condition))

(defun test-input-decoder (stream &key (escape-delay 0.002))
  "Exercise a caller's literal-paste binding through the decoder callback."
  (let ((character (read-char stream nil nil)))
    (cond ((null character)
           ':stream-end)
          ((char= character (code-char 22))
           (clinedi:read-paste-burst stream :idle-seconds 0 :maximum-characters 1000000))
          (t
           (unread-char character stream)
           (clinedi:read-event :stream stream :escape-delay escape-delay)))))

(defclass test-buffered-terminal (clinedi:stream-terminal) ()
  (:default-initargs :event-decoder #'test-input-decoder
                    :event-prefix-p-function
                    (lambda (character) (find character (list #\Escape (code-char 22)))))
  (:documentation "A stream transport with a caller-supplied paste binding."))

(defclass protocol-recording-stream-terminal (stream-terminal)
  ((chunks
    :initform      nil
    :accessor      protocol-recording-stream-terminal-chunks
    :type          list
    :documentation "Protocol writes captured in reverse order.")
   (write-count
    :initform      0
    :accessor      protocol-recording-stream-terminal-write-count
    :type          (integer 0)
    :documentation "The number of attempted protocol writes.")
   (fail-write-index
    :initarg       :fail-write-index
    :initform      nil
    :reader        protocol-recording-stream-terminal-fail-write-index
    :type          (or null integer)
    :documentation "The optional one-based write attempt that signals failure.")
   (flush-count
    :initform      0
    :accessor      protocol-recording-stream-terminal-flush-count
    :type          (integer 0)
    :documentation "The number of attempted protocol flushes."))
  (:documentation "A stream terminal recording and optionally failing protocol writes."))

(defmethod terminal-write
    ((terminal protocol-recording-stream-terminal) (text string))
  "Capture TEXT or signal the configured protocol-write failure."
  (let ((index (incf (protocol-recording-stream-terminal-write-count terminal))))
    (when (eql index
               (protocol-recording-stream-terminal-fail-write-index terminal))
      (error 'terminal-error
             :message   "Injected protocol write failure."
             :operation ':write
             :cause     nil))
    (push text (protocol-recording-stream-terminal-chunks terminal)))
  nil)

(defmethod terminal-flush ((terminal protocol-recording-stream-terminal))
  "Record one protocol flush without external output."
  (incf (protocol-recording-stream-terminal-flush-count terminal))
  nil)

(defun terminal-tests--contains-control-character-p (text)
  "Return true when TEXT contains an untrusted ESC or C1 control character."
  (loop for character across text
        for code = (char-code character)
        thereis (or (= code 27)
                    (<= 128 code 159))))

(defclass fragmented-input-stream (trivial-gray-streams:fundamental-character-input-stream)
  ((chunk :initform nil :accessor fragmented-input-chunk
          :documentation "The stream for the current fragment, or NIL."))
  (:documentation "A stream that has no input between supplied fragments."))

(defmethod trivial-gray-streams:stream-read-char-no-hang ((stream fragmented-input-stream))
  "Return a character from the current fragment if one is available."
  (let ((chunk (fragmented-input-chunk stream)))
    (if chunk (read-char chunk nil nil))))

(defmethod trivial-gray-streams:stream-read-char ((stream fragmented-input-stream))
  "Read from STREAM and fail instead of blocking for a missing fragment."
  (or (trivial-gray-streams:stream-read-char-no-hang stream)
      (error "The decoder read past the supplied fragment.")))

(defun test-terminal-try-read-event ()
  "Test that a try-read defers a fragment or paste for the ordinary reader."
  (let ((escape                                                *terminal-escape-character*)
        (clinedi:*terminal-unbracketed-paste-coalesce-seconds* 0)
        (clinedi:*terminal-escape-delay-seconds*               0))
    (dolist (case (list (list (format nil "~C[" escape) "Aa" :up)
                        (list (format nil "~CO" escape) "Db" :left)
                        (list (format nil "~C[200~~pre" escape)
                              (format nil "fix~C[201~~c" escape) '(:paste "prefix"))
                        (list (format nil "~C[~A" escape (make-string 66 :initial-element #\1))
                              "~d" :ignore)))
      (destructuring-bind (prefix suffix expected) case
        (let* ((input    (make-instance 'fragmented-input-stream))
               (terminal (make-instance 'test-buffered-terminal :input-stream input :interactive-p t)))
          (check-equal "quiet input returns no event" '(nil nil)
                       (multiple-value-list (clinedi:terminal-try-read-event terminal)))
          (setf (fragmented-input-chunk input) (make-string-input-stream (string escape)))
          (check-equal "standalone Escape reads as Escape" '(:escape t)
                       (multiple-value-list (clinedi:terminal-try-read-event terminal)))
          (setf (fragmented-input-chunk input) (make-string-input-stream prefix))
          (check-equal "the first fragment defers" '(:deferred t)
                       (multiple-value-list (clinedi:terminal-try-read-event terminal)))
          (setf (fragmented-input-chunk input) (make-string-input-stream suffix))
          (check-equal "the next fragment does not resume a try-read" '(:deferred t)
                       (multiple-value-list (clinedi:terminal-try-read-event terminal)))
          (check-equal "the ordinary reader resumes the deferred event" expected (terminal-read-event terminal))
          (check-equal "the key after deferred input arrives once"
                       (list ':insert (subseq suffix (1- (length suffix))))
                       (terminal-read-event terminal))))))
  (let* ((input    (make-string-input-stream (format nil "~Craw" (code-char 22))))
         (terminal (make-instance 'test-buffered-terminal :input-stream input :interactive-p t)))
    (check-equal "Ctrl-V defers before paste collection" '(:deferred t)
                 (multiple-value-list (clinedi:terminal-try-read-event terminal)))
    (check-equal "the ordinary reader gets the literal paste" '(:paste "raw") (terminal-read-event terminal)))
  (let* ((input    (make-string-input-stream (format nil "a~%b~C" (code-char 3))))
         (terminal (make-instance 'test-buffered-terminal :input-stream input :interactive-p t)))
    (check-equal "a multiline burst cannot issue a cancel command"
                 (list (list ':paste (format nil "a~%b~C" (code-char #xfffd))) t)
                 (multiple-value-list (clinedi:terminal-try-read-event terminal))))
  t)

(defun test-terminal-input-decoding ()
  "Test production key decoding and bracketed or raw paste collection."
  (let* ((escape      *terminal-escape-character*)
         (paste-start (format nil "~C[200~~" escape))
         (paste-end   (format nil "~C[201~~" escape))
         (input
           (concatenate 'string
                        (format nil "~C[A" escape)
                        paste-start
                        "paste"
                        (format nil "~C[3J" escape)
                        paste-end
                        (string escape)
                        (string #\Return)
                        (format nil "~C[13;2u" escape)
                        (string (code-char 4))
                        (format nil "~C[100;5u" escape)))
         (terminal
           (make-instance 'test-buffered-terminal
                          :input-stream          (make-string-input-stream input)
                          :output-stream         (make-string-output-stream)
                          :input-file-descriptor 0
                          :interactive-p         t
                          :columns               40)))
    (test-assert (eq (terminal-read-event terminal) :up)
                 "the production decoder recognizes an up arrow")
    (let ((paste-event (terminal-read-event terminal)))
      (test-assert (eq (first paste-event) :paste)
                   "the production decoder recognizes bracketed paste")
      (let ((editor (line-editor-create)))
        (line-editor-handle-event editor paste-event)
        (test-assert
         (not (terminal-tests--contains-control-character-p
               (line-editor-text editor)))
         "bracketed paste terminal controls are neutralized before display")))
    (test-assert (eq (terminal-read-event terminal) :insert-newline)
                 "legacy Alt-Enter inserts a newline")
    (test-assert (eq (terminal-read-event terminal) :insert-newline)
                 "Clinedi enhanced Shift-Enter reaches the production decoder")
    (test-assert (eq (terminal-read-event terminal) :end-of-input)
                 "literal Ctrl-D requests end of input")
    (test-assert (eq (terminal-read-event terminal) :end-of-input)
                 "Clinedi enhanced Ctrl-D reaches the production decoder")
    (test-assert (eq (terminal-read-event terminal) :stream-end)
                 "physical interactive stream EOF remains distinct from Ctrl-D"))
  (let ((terminal
          (make-instance 'test-buffered-terminal
                         :input-stream          (make-string-input-stream "")
                         :output-stream         (make-string-output-stream)
                         :input-file-descriptor 0
                         :interactive-p         nil
                         :columns               40)))
    (test-assert (eq (terminal-read-event terminal) :stream-end)
                 "physical fallback stream EOF remains distinct from Ctrl-D"))
  (let* ((payload (format nil "first line~%second line"))
         (terminal
           (make-instance
            'test-buffered-terminal
            :input-stream
            (make-string-input-stream
             (concatenate 'string (string (code-char 22)) payload))
            :output-stream         (make-string-output-stream)
            :input-file-descriptor 0
            :interactive-p         t
            :columns               40))
         (event   (terminal-read-event terminal)))
    (test-assert
     (and (eq (first event) :paste)
          (string= (second event) payload))
     "literal Ctrl-V paste bursts retain embedded newlines without submission"))
  (let* ((payload (format nil "first line~%second line"))
         (terminal
           (make-instance
            'test-buffered-terminal
            :input-stream          (make-string-input-stream payload)
            :output-stream         (make-string-output-stream)
            :input-file-descriptor 0
            :interactive-p         t
            :columns               40))
         (event   (terminal-read-event terminal))
         (editor  (line-editor-create)))
    (test-assert
     (and (eq (first event) :paste)
          (string= (second event) payload))
     "an unbracketed multiline terminal burst becomes one paste event")
    (multiple-value-bind (action submitted)
        (line-editor-handle-event editor event)
      (test-assert
       (and (eq action :continue)
            (null submitted)
            (string= (line-editor-text editor) payload))
       "an unbracketed multiline terminal paste never submits input")))
  (let* ((payload
           (format nil "first~%second~Cthird~C[A~C"
                   #\Tab *terminal-escape-character* (code-char 3)))
         (sanitized (sanitize-text payload))
         (terminal
           (make-instance
            'test-buffered-terminal
            :input-stream          (make-string-input-stream payload)
            :output-stream         (make-string-output-stream)
            :input-file-descriptor 0
            :interactive-p         t
            :columns               40))
         (event     (terminal-read-event terminal))
         (editor    (line-editor-create)))
    (test-assert
     (and (eq (first event) :paste)
          (string= (second event) sanitized))
     "multiline paste precedence neutralizes later editing controls")
    (multiple-value-bind (action submitted)
        (line-editor-handle-event editor event)
      (test-assert
       (and (eq action :continue)
            (null submitted)
            (string= (line-editor-text editor) sanitized))
       "multiline controls cannot submit or invoke Clinedi editing commands"))
    (test-assert (eq (terminal-read-event terminal) :stream-end)
                 "a multiline control paste remains one event"))
  #+sbcl
  (multiple-value-bind (read-descriptor write-descriptor)
      (sb-posix:pipe)
    (let ((input  nil)
          (output nil))
      (unwind-protect
           (let ((payload (format nil "pipe first~%pipe second")))
             (setf input
                   (sb-sys:make-fd-stream
                    read-descriptor
                    :input           t
                    :element-type    'character
                    :external-format ':utf-8
                    :buffering       ':none
                    :auto-close      nil)
                   output
                   (sb-sys:make-fd-stream
                    write-descriptor
                    :output          t
                    :element-type    'character
                    :external-format ':utf-8
                    :buffering       ':none
                    :auto-close      nil))
             (write-string payload output)
             (finish-output output)
             (let* ((terminal
                      (make-instance
                       'test-buffered-terminal
                       :input-stream          input
                       :output-stream         (make-string-output-stream)
                       :input-file-descriptor read-descriptor
                       :interactive-p         t
                       :columns               40))
                    (event (terminal-read-event terminal)))
               (test-assert
                (and (eq (first event) :paste)
                     (string= (second event) payload))
                "one OS-level multiline input write never becomes submission")
               (let ((single-line "pipe single-line paste"))
                 (write-string single-line output)
                 (finish-output output)
                 (test-assert
                  (equal (terminal-read-event terminal)
                         (list ':insert single-line))
                  "one OS-level single-line input write becomes one insert event"))))
        (when input
          (close input))
        (when output
          (close output))
        (ignore-errors (sb-posix:close read-descriptor))
        (ignore-errors (sb-posix:close write-descriptor)))))
  (let* ((payload "single-line paste")
         (terminal
           (make-instance
            'test-buffered-terminal
            :input-stream          (make-string-input-stream payload)
            :output-stream         (make-string-output-stream)
            :input-file-descriptor 0
            :interactive-p         t
            :columns               40))
         (event   (terminal-read-event terminal))
         (editor  (line-editor-create)))
    (test-assert
     (equal event (list ':insert payload))
     "a buffered plain-text burst becomes one insert event")
    (multiple-value-bind (action submitted)
        (line-editor-handle-event editor event)
      (test-assert
       (and (eq action :continue)
            (null submitted)
            (string= (line-editor-text editor) payload))
       "a coalesced plain-text burst reaches Clinedi atomically"))
    (test-assert (eq (terminal-read-event terminal) :stream-end)
                 "a coalesced plain-text burst leaves no per-character events"))
  (let ((terminal
          (make-instance
           'test-buffered-terminal
           :input-stream
           (make-string-input-stream (format nil "a~C" #\Tab))
           :output-stream         (make-string-output-stream)
           :input-file-descriptor 0
           :interactive-p         t
           :columns               40)))
    (test-assert
     (equal (terminal-read-event terminal) '(:insert "a"))
     "a mixed buffered burst retains text before a control event")
    (test-assert (eq (terminal-read-event terminal) :complete)
                 "a mixed buffered burst retains its control event"))
  (dolist (case
           (list
            (list (string *terminal-escape-character*) ':escape)
            (list (string (code-char 3)) ':interrupt)
            (list (string #\Tab) ':complete)
            (list (string (code-char 127)) ':backspace)
            (list (format nil "~C[B" *terminal-escape-character*) ':down)
            (list (format nil "~C[C" *terminal-escape-character*) ':right)
            (list (format nil "~C[D" *terminal-escape-character*) ':left)))
    (destructuring-bind (input expected) case
      (let ((terminal
              (make-instance 'test-buffered-terminal
                             :input-stream          (make-string-input-stream input)
                             :output-stream         (make-string-output-stream)
                             :input-file-descriptor 0
                             :interactive-p         t
                             :columns               40)))
        (test-assert (eq (terminal-read-event terminal) expected)
                     "ordinary raw and CSI keys retain semantic input events"))))
  (let* ((output (make-string-output-stream))
         (terminal
           (make-instance 'test-buffered-terminal
                          :input-stream          (make-string-input-stream "")
                          :output-stream         output
                          :input-file-descriptor 0))
         (expected
           (concatenate
            'string
            (terminal-keyboard-enhancement-enable-sequence)
            (terminal-bracketed-paste-enable-sequence)
            (terminal-bracketed-paste-disable-sequence)
            (terminal-keyboard-enhancement-disable-sequence))))
    (clinedi::terminal--enable-input-protocols terminal)
    (clinedi::terminal--disable-input-protocols terminal)
    (test-assert (string= (get-output-stream-string output) expected)
                 "terminal input protocols enable and disable once in order"))
  (let* ((terminal
           (make-instance 'protocol-recording-stream-terminal
                          :input-stream          (make-string-input-stream "")
                          :output-stream         (make-string-output-stream)
                          :input-file-descriptor 0
                          :fail-write-index      2))
         (failure nil))
    (handler-case
        (clinedi::terminal--enable-input-protocols terminal)
      (terminal-error (condition)
        (setf failure condition)))
    (let ((controls
            (format nil "~{~A~}"
                    (reverse
                     (protocol-recording-stream-terminal-chunks terminal)))))
      (test-assert failure
                   "partial protocol activation preserves its original failure")
      (test-assert
       (and (search (terminal-bracketed-paste-disable-sequence) controls)
            (search (terminal-keyboard-enhancement-disable-sequence) controls)
            (= (protocol-recording-stream-terminal-flush-count terminal) 1))
       "partial protocol activation attempts every cleanup control")))
  (let* ((terminal
           (make-instance 'protocol-recording-stream-terminal
                          :input-stream          (make-string-input-stream "")
                          :output-stream         (make-string-output-stream)
                          :input-file-descriptor 0
                          :fail-write-index      1))
         (failure nil))
    (handler-case
        (clinedi::terminal--disable-input-protocols terminal)
      (terminal-error (condition)
        (setf failure condition)))
    (test-assert failure
                 "protocol shutdown reports its first cleanup failure")
    (test-assert
     (and (equal (protocol-recording-stream-terminal-chunks terminal)
                 (list (terminal-keyboard-enhancement-disable-sequence)))
          (= (protocol-recording-stream-terminal-flush-count terminal) 1))
     "protocol shutdown continues after one cleanup write fails"))
  nil)

#+sbcl
(defun test-terminal-descriptor-tty-detection ()
  "Test TTY detection from the file descriptor rather than stream class."
  (let ((process  nil)
        (terminal nil))
    (unwind-protect
         (progn
           (setf process
                 (sb-ext:run-program "/bin/sh"
                                     '("-c" "sleep 10")
                                     :pty  t
                                     :wait nil))
           (let ((pty (sb-ext:process-pty process)))
             (setf terminal
                   (make-instance 'clinedi:posix-terminal
                    :input-stream          (make-string-input-stream "")
                    :output-stream         pty
                    :input-file-descriptor (sb-sys:fd-stream-fd pty)))
             (test-assert
              (not (interactive-stream-p
                    (stream-terminal-input-stream terminal)))
              "a wrapped input stream can be noninteractive while its descriptor is a TTY")
             (terminal-start terminal)
             (test-assert (terminal-interactive-p terminal)
                          "a TTY descriptor selects interactive mode")
             (terminal-stop terminal)
             (terminal-start terminal)
             (test-assert (terminal-interactive-p terminal)
                          "restarting preserves descriptor-based interactive mode")
             (terminal-stop terminal)))
      (when (and terminal (terminal-started-p terminal))
        (terminal-stop terminal))
      (when process
        (ignore-errors (sb-ext:process-kill process 15))
        (ignore-errors (sb-ext:process-wait process)))))
  nil)

(defun test-terminal-size-resolution ()
  "Test per-dimension source precedence, invalid environment values and defaults."
  (let* ((symbols           '(clinedi:terminal-file-descriptor-size
                              clinedi::terminal--query-dimension uiop:getenv))
         (saved             (mapcar (lambda (symbol)
                                     (and (fboundp symbol) (symbol-function symbol)))
                                   symbols))
         (native            nil)
         (queried           nil)
         (environment       nil)
         (queries           nil)
         (environment-reads nil))
    (unwind-protect
         (progn
           (setf (symbol-function 'clinedi:terminal-file-descriptor-size)
                 (lambda (descriptor)
                   (check-equal "size lookup passes the descriptor" 7 descriptor)
                   (values (first native) (second native)))
                 (symbol-function 'clinedi::terminal--query-dimension)
                 (lambda (capability terminal-io)
                   (declare (ignore terminal-io))
                   (push capability queries)
                   (if (string= capability "lines")
                       (first queried) (second queried)))
                 (symbol-function 'uiop:getenv)
                 (lambda (name)
                   (push name environment-reads)
                   (if (string= name "LINES")
                       (first environment) (second environment))))
           (dolist (case '(((40 120) (30 90) ("20" "80") (40 120) nil nil)
                           ((40 nil) (30 90) ("20" "80") (40 90) ("cols") nil)
                           ((nil 120) (30 90) ("20" "80") (30 120) ("lines") nil)
                           ((nil nil) (nil 90) ("20" "80") (20 90) ("lines" "cols") ("LINES"))
                           ((nil nil) (nil nil) ("20" "80") (20 80) ("lines" "cols") ("LINES" "COLUMNS"))
                           ((nil nil) (nil nil) ("0" "invalid") (17 71) ("lines" "cols") ("LINES" "COLUMNS"))
                           ((nil nil) (nil nil) ("-4" "") (17 71) ("lines" "cols") ("LINES" "COLUMNS"))
                           ((nil nil) (nil nil) (nil "143") (17 143) ("lines" "cols") ("LINES" "COLUMNS"))))
             (setf native (first case)
                   queried (second case)
                   environment (third case)
                   queries nil
                   environment-reads nil)
             (check-equal "size source precedence" (fourth case)
                          (multiple-value-list
                           (clinedi:terminal-current-size
                            :file-descriptor 7 :default-rows 17 :default-columns 71)))
             (check-equal "only missing native dimensions use tput" (fifth case)
                          (reverse queries))
             (check-equal "only missing native and tput dimensions use environment"
                          (sixth case) (reverse environment-reads)))
           (setf queried nil environment nil)
           (let ((*terminal-default-rows* 19) (*terminal-default-columns* 73))
             (check-equal "library size defaults are reloadable" '(19 73)
                          (multiple-value-list
                           (clinedi:terminal-current-size :file-descriptor nil))))
           (fmakunbound 'clinedi:terminal-file-descriptor-size)
           (check-equal "size lookup works without a native adapter" '(17 71)
                        (multiple-value-list
                         (clinedi:terminal-current-size
                          :file-descriptor 7 :default-rows 17 :default-columns 71))))
      (loop for symbol in symbols for definition in saved
            do (if definition
                   (setf (symbol-function symbol) definition)
                   (fmakunbound symbol)))))
  t)

(defun test-terminal-size-noninteractive-query ()
  "Test that size lookup does not run tput for noninteractive I/O."
  (let ((saved (symbol-function 'uiop:run-program))
        (calls nil))
    (unwind-protect
         (progn
           (setf (symbol-function 'uiop:run-program)
                 (lambda (&rest arguments)
                   (push arguments calls)
                   "99"))
           (with-open-stream (terminal-io
                               (make-two-way-stream (make-string-input-stream "")
                                                    (make-string-output-stream)))
             (clinedi:terminal-current-size
              :file-descriptor nil :terminal-io terminal-io))
           (check-equal "noninteractive size lookup skips tput" nil calls))
      (setf (symbol-function 'uiop:run-program) saved)))
  t)

#+(and sbcl (not win32))
(defun test-terminal-size-tput-output ()
  "Test command output parsing and failed-command fallback with interactive I/O."
  (let ((process           (sb-ext:run-program "/bin/sh" '("-c" "sleep 10") :pty t :wait nil))
        (saved-run         (symbol-function 'uiop:run-program))
        (saved-environment (symbol-function 'uiop:getenv))
        (command-output    nil))
    (unwind-protect
         (progn
           (setf (symbol-function 'uiop:getenv) (lambda (name) (declare (ignore name)) nil)
                 (symbol-function 'uiop:run-program)
                 (lambda (command &key output error-output)
                   (declare (ignore output error-output))
                   (check-true "size query uses a tput dimension"
                               (member command '(("tput" "lines") ("tput" "cols")) :test #'equal))
                   (if (eq command-output ':fail)
                       (error "Injected tput failure.")
                       command-output)))
           (dolist (case '((" 42 " (42 42)) ("42junk" (42 42))
                           ("0" (17 71)) ("-1" (17 71)) ("" (17 71))
                           ("unknown terminal" (17 71)) (:fail (17 71))))
             (setf command-output (first case))
             (check-equal "tput output and command failures" (second case)
                          (multiple-value-list
                           (clinedi:terminal-current-size
                            :file-descriptor nil :terminal-io (sb-ext:process-pty process)
                            :default-rows 17 :default-columns 71)))))
      (setf (symbol-function 'uiop:run-program) saved-run
            (symbol-function 'uiop:getenv) saved-environment)
      (ignore-errors (sb-ext:process-kill process 15))
      (ignore-errors (sb-ext:process-wait process))))
  t)

(defclass concealed-test-terminal (clinedi:stream-terminal)
  ((events :initform nil :accessor concealed-test-terminal-events
           :documentation "The echo changes requested, oldest last.")
   (refuse-p :initarg :refuse-p :initform nil :reader concealed-test-terminal-refuse-p
             :documentation "Whether turning echo off fails."))
  (:documentation "A stream terminal recording concealment instead of changing a tty."))

(defmethod clinedi:terminal-disable-input-echo ((terminal concealed-test-terminal))
  "Record the echo change, or signal TERMINAL-ERROR when TERMINAL refuses it."
  (when (concealed-test-terminal-refuse-p terminal)
    (error 'clinedi:terminal-error :message "refused" :operation :conceal))
  (push :disable (concealed-test-terminal-events terminal))
  :saved-mode)

(defmethod clinedi:terminal-restore-input-echo ((terminal concealed-test-terminal) mode)
  "Record the restore of MODE."
  (push (list :restore mode) (concealed-test-terminal-events terminal)))

(defclass concealed-test-failing-stream (trivial-gray-streams:fundamental-character-input-stream)
  ()
  (:documentation "An input stream failing on its first read."))

(defmethod trivial-gray-streams:stream-read-char ((stream concealed-test-failing-stream))
  "Signal an error, as a failing read does."
  (error "synthetic input failure"))

(defun concealed-test--terminal (input &rest arguments)
  "Return a recording concealment terminal reading INPUT."
  (apply #'make-instance 'concealed-test-terminal
         :input-stream input :output-stream (make-broadcast-stream)
         :input-file-descriptor   -1
         :event-prefix-p-function (lambda (character) (declare (ignore character)) nil)
         :event-decoder           (lambda (&rest arguments) (declare (ignore arguments)) nil)
         :styling-p-function      (constantly nil)
         arguments))

(defun test-terminal-concealed-line ()
  "Test concealed reads strip pasted wrappers, restore once, and fail closed."
  (let ((plain (clinedi:stream-terminal-create
                :input-stream          (make-string-input-stream
                                        (format nil "~C[200~~secret~C[201~~~%" #\Escape #\Escape))
                :output-stream         (make-broadcast-stream)
                :input-file-descriptor -1)))
    (check-equal "a pasted line loses its bracketed-paste wrapper" "secret"
                 (clinedi:terminal-read-concealed-line plain))
    (check-equal "end of input reads as NIL" nil (clinedi:terminal-read-concealed-line plain)))
  (let ((terminal (concealed-test--terminal (make-string-input-stream (format nil "key~%")))))
    (check-equal "a concealed line is returned" "key" (clinedi:terminal-read-concealed-line terminal))
    (check-equal "echo is disabled before reading and restored once after"
                 '(:disable (:restore :saved-mode))
                 (reverse (concealed-test-terminal-events terminal))))
  (let ((terminal (concealed-test--terminal (make-instance 'concealed-test-failing-stream))))
    (check-true "a read failure propagates"
                (handler-case (progn (clinedi:terminal-read-concealed-line terminal) nil)
                  (simple-error () t)))
    (check-equal "a failed read still restores echo exactly once"
                 '(:disable (:restore :saved-mode))
                 (reverse (concealed-test-terminal-events terminal))))
  (let* ((input    (make-string-input-stream (format nil "unread~%")))
         (terminal (concealed-test--terminal input :refuse-p t)))
    (check-true "failed concealment signals a terminal error"
                (handler-case (progn (clinedi:terminal-read-concealed-line terminal) nil)
                  (clinedi:terminal-error () t)))
    (check-equal "failed concealment reads nothing" "unread" (read-line input))))

(defun test-terminal-write-text ()
  "Check trusted writes with leading and trailing line breaks."
  (dolist (interactive-p '(nil t))
    (let* ((terminal (make-instance 'protocol-recording-stream-terminal
                                    :interactive-p         interactive-p
                                    :input-file-descriptor -1))
           (text     (format nil "~%~C[0m~%" #\Escape))
           (line-end (if interactive-p (format nil "~C~C" #\Return #\Newline)
                         (string #\Newline))))
      (clinedi:terminal-write-text terminal text)
      (check-equal "line endings and raw controls" (list "" line-end (subseq text 1 5) line-end "")
                   (reverse (protocol-recording-stream-terminal-chunks terminal)))
      (check-equal "trusted text write does not flush" 0
                   (protocol-recording-stream-terminal-flush-count terminal))))
  t)

(defun test-terminal-alternate-screen ()
  "Record the ordered controls and flushes for the alternate screen lifecycle."
  (let ((terminal (make-instance 'protocol-recording-stream-terminal
                                 :input-file-descriptor -1)))
    (clinedi:terminal-enter-alternate-screen terminal)
    (clinedi:terminal-leave-alternate-screen terminal)
    (destructuring-bind (enter leave)
        (reverse (protocol-recording-stream-terminal-chunks terminal))
      (check-true "enter screen before clearing and enabling the mouse"
                  (< (search (clinedi:alternate-screen-enter-sequence) enter)
                     (search (format nil "~C[2J" #\Escape) enter)
                     (search (clinedi:mouse-reporting-enable-sequence) enter)))
      (check-true "disable mouse before leaving screen"
                  (< (search (clinedi:mouse-reporting-disable-sequence) leave)
                     (search (clinedi:alternate-screen-leave-sequence) leave))))
    (check-equal "flush each mode change" 2
                 (protocol-recording-stream-terminal-flush-count terminal)))
  t)

(defun run-transport-tests ()
  "Run buffered input and optional native transport checks."
  (test-terminal-concealed-line)
  (test-terminal-write-text)
  (test-terminal-alternate-screen)
  (test-terminal-input-decoding)
  (test-terminal-try-read-event)
  (test-terminal-size-resolution)
  (test-terminal-size-noninteractive-query)
  #+(and sbcl (not win32)) (test-terminal-size-tput-output)
  #+sbcl (test-terminal-descriptor-tty-detection)
  (run-transport-lifecycle-tests)
  t)

(defclass lifecycle-terminal (clinedi:stream-terminal)
  ((events :initform nil :accessor lifecycle-events :documentation "Lifecycle operations in reverse order.")
   (failure :initarg :failure :initform nil :accessor lifecycle-failure :documentation "Injected failing operation.")
   (writes :initform 0 :accessor lifecycle-writes :documentation "Attempted protocol writes."))
  (:default-initargs               :input-stream (make-string-input-stream "")
                    :output-stream (make-string-output-stream)
                    :input-file-descriptor -1 :styling-p-function (lambda () t))
  (:documentation "A portable native-mode and output fault injector."))

(defun lifecycle-note (terminal event)
  "Record EVENT and signal its injected failure."
  (push event (lifecycle-events terminal))
  (when (equal event (lifecycle-failure terminal))
    (error "Injected lifecycle failure at ~S" event)))

(defmethod clinedi:terminal-capture-input-mode ((terminal lifecycle-terminal))
  "Record the capture and return a fixed mode."
  (lifecycle-note terminal ':capture)
  ':saved)

(defmethod clinedi:terminal-activate-input-mode ((terminal lifecycle-terminal))
  "Record the activation."
  (lifecycle-note terminal ':activate))

(defmethod clinedi:terminal-restore-input-mode ((terminal lifecycle-terminal) mode)
  "Check that MODE is the captured mode and record the restore."
  (check-equal "restore exact mode snapshot" ':saved mode)
  (lifecycle-note terminal ':restore))

(defmethod clinedi:terminal-write ((terminal lifecycle-terminal) text)
  "Record the write by its number."
  (declare (ignore text))
  (lifecycle-note terminal (incf (lifecycle-writes terminal))))

(defmethod clinedi:terminal-flush ((terminal lifecycle-terminal))
  "Record the flush."
  (lifecycle-note terminal ':flush))

(defun run-transport-lifecycle-tests ()
  "Test successful, repeated and failing mode/protocol lifecycles."
  (dolist (failure '(nil :activate 1 2 :flush))
    (let ((terminal (make-instance 'lifecycle-terminal :failure failure))
          (caught   nil))
      (handler-case (terminal-start terminal)
        (clinedi:terminal-error () (setf caught t)))
      (check-equal "activation failure propagates" (not (null failure)) caught)
      (if failure
          (progn
            (check-true "native rollback attempted" (member ':restore (lifecycle-events terminal)))
            (check-equal "failed activation clears lifecycle state" nil
                         (terminal-started-p terminal))
            (check-equal "failed activation clears styling state" nil
                         (terminal-styled-p terminal)))
          (progn
            (terminal-start terminal)
            (check-equal "repeated start is idempotent" 2 (lifecycle-writes terminal))
            (terminal-stop terminal)
            (check-equal "both protocols disabled" 4 (lifecycle-writes terminal))
            (let ((events (copy-list (lifecycle-events terminal))))
              (terminal-stop terminal)
              (check-equal "repeated stop is idempotent" events (lifecycle-events terminal)))))))
  (dolist (failure '(3 4 :flush :restore))
    (let ((terminal (make-instance 'lifecycle-terminal)) (caught nil))
      (terminal-start terminal)
      (setf (lifecycle-failure terminal) failure)
      (handler-case (terminal-stop terminal)
        (clinedi:terminal-error () (setf caught t)))
      (check-true "cleanup failure propagates" caught)
      (check-true "cleanup attempts native restore after output errors"
                  (member ':restore (lifecycle-events terminal)))
      (check-equal "cleanup always attempts every protocol" 4 (lifecycle-writes terminal))
      (check-equal "cleanup clears started state" nil (terminal-started-p terminal))
      (check-equal "cleanup clears saved native mode" nil
                   (stream-terminal-saved-terminal-mode terminal))))
  t)
