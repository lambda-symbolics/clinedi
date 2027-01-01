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
           :documentation "The stream for the current fragment, or NIL.")
   (blocking-chunk :initform nil :accessor fragmented-input-blocking-chunk
                   :documentation "The fragment released on the next blocking read.")
   (eof-p :initform nil :accessor fragmented-input-eof-p
          :documentation "Whether the input ends after the current fragment."))
  (:documentation "A stream that has no input between supplied fragments."))

(defmethod trivial-gray-streams:stream-read-char-no-hang ((stream fragmented-input-stream))
  "Return a character from the current fragment if one is available."
  (let ((chunk (fragmented-input-chunk stream)))
    (or (when chunk (read-char chunk nil nil))
        (when (fragmented-input-eof-p stream) ':eof))))

(defmethod trivial-gray-streams:stream-read-char ((stream fragmented-input-stream))
  "Read from STREAM, releasing the next supplied fragment only on a blocking read."
  (or (trivial-gray-streams:stream-read-char-no-hang stream)
      (let ((chunk (shiftf (fragmented-input-blocking-chunk stream) nil)))
        (unless chunk
          (error "The decoder read past the supplied fragment."))
        (setf (fragmented-input-chunk stream) chunk)
        (trivial-gray-streams:stream-read-char-no-hang stream))))

(defmethod trivial-gray-streams:stream-listen ((stream fragmented-input-stream))
  "Return true if a character is available in the current fragment."
  (let ((chunk (fragmented-input-chunk stream)))
    (and chunk (listen chunk))))

(defmethod trivial-gray-streams:stream-unread-char ((stream fragmented-input-stream) character)
  "Put CHARACTER back in the current fragment."
  (unread-char character (fragmented-input-chunk stream)))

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
  "Test that a plain stream cannot acquire or paint a real alternate screen."
  (let ((terminal (make-instance 'protocol-recording-stream-terminal :input-file-descriptor -1)))
    (check-equal "plain stream cannot acquire the alternate screen" ':unsupported
                 (clinedi:terminal-enter-alternate-screen terminal))
    (check-true "reject a frame before screen ownership"
                (handler-case
                    (progn (frame-painter-paint (make-frame-painter) '("frame")
                                                (lambda (text) (terminal-write terminal text))
                                                :height 1 :width 10 :terminal terminal)
                           nil)
                  (terminal-error () t)))
    (clinedi:terminal-leave-alternate-screen terminal)
    (check-equal "no writes on an unsupported terminal" nil
                 (protocol-recording-stream-terminal-chunks terminal))))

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

(defclass lifecycle-terminal (stream-terminal)
  ((events :initform nil :accessor lifecycle-events :documentation "Operations in reverse order.")
   (failure :initarg :failure :initform nil :accessor lifecycle-failure :documentation "Operation to fail.")
   (modes :initform (list (cons 7 2) (cons 25 1) (cons 2026 2) (cons 2004 2)
                          (cons 1000 1) (cons 1005 1))
          :reader lifecycle-modes :documentation "The modeled DEC private modes and their values.")
   (primary-keyboard :initarg :primary-keyboard :initform 2 :accessor lifecycle-primary-keyboard
                     :documentation "The primary buffer CSI-u flags.")
   (alternate-keyboard :initform 8 :accessor lifecycle-alternate-keyboard
                       :documentation "The alternate buffer CSI-u flags.")
   (modify-other-keys :initarg :modify-other-keys :initform 2 :accessor lifecycle-modify-other-keys
                      :documentation "The terminal-wide modifyOtherKeys level.")
   (entered-p :initform nil :accessor lifecycle-entered-p :documentation "Whether the alternate buffer is selected.")
   (inhibit-screen-p :initarg :inhibit-screen-p :initform nil :reader lifecycle-inhibit-screen-p
                     :documentation "Whether 1049h is ignored.")
   (missing-mode :initarg :missing-mode :initform nil :reader lifecycle-missing-mode
                 :documentation "Mode for which no DECRPM reply is sent.")
   (fixed-modes :initarg :fixed-modes :initform nil :reader lifecycle-fixed-modes
                :documentation "Explicit mode reports for unsupported and permanent modes.")
   (da-p :initarg :da-p :initform t :reader lifecycle-da-p :documentation "Whether to reply to DA.")
   (pending :initform nil :accessor lifecycle-pending :documentation "Emulator replies waiting to be delivered.")
   (native-mode :initform ':original :accessor lifecycle-native-mode :documentation "The current native input mode.")
   (background :initform ':default :accessor lifecycle-background :documentation "The current SGR background.")
   (erased-backgrounds :initform nil :accessor lifecycle-erased-backgrounds
                       :documentation "The background used to erase each row."))
  (:default-initargs :input-stream (make-instance 'fragmented-input-stream)
    :output-stream   (make-string-output-stream)
    :input-file-descriptor -1 :styling-p-function (lambda () t))
  (:documentation "A terminal model with explicit delivery of reply bytes and output failure injection."))

(defun lifecycle-note (terminal event)
  "Record EVENT and signal its injected failure."
  (push event (lifecycle-events terminal))
  (when (equal event (lifecycle-failure terminal))
    (error "Injected lifecycle failure at ~S" event)))

(defmethod terminal-capture-input-mode ((terminal lifecycle-terminal))
  "Record capture and return the simulated native state."
  (lifecycle-note terminal ':capture)
  (lifecycle-native-mode terminal))

(defmethod terminal-activate-input-mode ((terminal lifecycle-terminal))
  "Enter raw mode before any injected activation failure."
  (setf (lifecycle-native-mode terminal) ':raw)
  (lifecycle-note terminal ':activate))

(defmethod terminal-restore-input-mode ((terminal lifecycle-terminal) mode)
  "Restore the captured mode unless the native restore fails."
  (lifecycle-note terminal ':restore)
  (setf (lifecycle-native-mode terminal) mode))

(defmethod clinedi:terminal-disable-input-echo ((terminal lifecycle-terminal))
  "Record when a caller changes input ownership to read a line."
  (lifecycle-note terminal ':disable-echo)
  nil)

(defun lifecycle-reply (terminal control &rest arguments)
  "Schedule one reply using the CSI body format CONTROL and ARGUMENTS."
  (push (format nil "~C[~?" #\Escape control arguments) (lifecycle-pending terminal)))

(defun lifecycle-mode (terminal mode)
  "Return the modeled DECRPM value of MODE."
  (cond
    ((assoc mode (lifecycle-fixed-modes terminal))
     (rest (assoc mode (lifecycle-fixed-modes terminal))))
    ((= mode 1049)
     (if (lifecycle-entered-p terminal) 1 2))
    (t
     (or (rest (assoc mode (lifecycle-modes terminal))) 2))))

(defun (setf lifecycle-mode) (value terminal mode)
  "Change a modeled mode. Setting a tracking mode clears its peers."
  (let ((tracking '(9 1000 1001 1002 1003)))
    (when (and (member mode tracking) (= value 1))
      (setf (slot-value terminal 'modes) (remove-if (lambda (entry) (member (first entry) tracking))
                                                    (lifecycle-modes terminal)))))
  (let ((entry (assoc mode (lifecycle-modes terminal))))
    (if entry
        (setf (rest entry) value)
        (push (cons mode value) (slot-value terminal 'modes))))
  value)

(defun lifecycle-csi (terminal body)
  "Model the terminal state transition or reply associated with CSI BODY."
  (lifecycle-note terminal body)
  (let ((final (char body (1- (length body)))))
    (cond
      ((equal body "c")
       (when (lifecycle-da-p terminal) (lifecycle-reply terminal "?62;4c")))
      ((equal body "?u")
       (let ((flags (if (lifecycle-entered-p terminal)
                        (lifecycle-alternate-keyboard terminal)
                        (lifecycle-primary-keyboard terminal))))
         (when flags (lifecycle-reply terminal "?~Du" flags))))
      ((equal body "?4m")
       (lifecycle-reply terminal ">4;~Dm" (lifecycle-modify-other-keys terminal)))
      ((and (char= (char body 0) #\?) (char= final #\p))
       (let ((mode (parse-integer body :start 1 :junk-allowed t)))
         (unless (eql mode (lifecycle-missing-mode terminal))
           (lifecycle-reply terminal "?~D;~D$y" mode (lifecycle-mode terminal mode)))))
      ((and (char= (char body 0) #\?) (find final "hl"))
       (let ((mode  (parse-integer body :start 1 :junk-allowed t))
             (set-p (char= final #\h)))
         (if (= mode 1049)
             (unless (lifecycle-inhibit-screen-p terminal)
               (setf (lifecycle-entered-p terminal) set-p))
             (setf (lifecycle-mode terminal mode) (if set-p 1 2)))))
      ((and (char= (char body 0) #\=) (char= final #\u))
       (let ((flags (parse-integer body :start 1 :junk-allowed t)))
         (if (lifecycle-entered-p terminal)
             (setf (lifecycle-alternate-keyboard terminal) flags)
             (setf (lifecycle-primary-keyboard terminal) flags))))
      ((and (char= (char body 0) #\>) (char= final #\m))
       (setf (lifecycle-modify-other-keys terminal) (parse-integer body :start 3 :junk-allowed t)))
      ((equal body "0m")
       (setf (lifecycle-background terminal) ':default))
      ((equal body "44m")
       (setf (lifecycle-background terminal) ':blue))
      ((equal body "2K")
       (push (lifecycle-background terminal) (lifecycle-erased-backgrounds terminal))))))

(defmethod terminal-write ((terminal lifecycle-terminal) (text string))
  "Apply CSI controls in TEXT, and record each attempt."
  (lifecycle-note terminal ':write)
  (loop for index from 0 below (1- (length text))
        when (and (char= (char text index) #\Escape) (char= (char text (1+ index)) #\[))
          do (let ((end (position-if (lambda (character) (<= #x40 (char-code character) #x7e))
                                     text :start (+ index 2))))
               (when end
                 (lifecycle-csi terminal (subseq text (+ index 2) (1+ end)))
                 (setf index end)))))

(defmethod terminal-flush ((terminal lifecycle-terminal))
  "Record one flush and apply any injected failure."
  (lifecycle-note terminal ':flush))

(defun lifecycle-read (terminal &key (suffix "") (prefix ""))
  "Read one queued wire batch, returning semantic events in order."
  (let* ((input (stream-terminal-input-stream terminal))
         (text  (apply #'concatenate 'string prefix
                       (append (nreverse (shiftf (lifecycle-pending terminal) nil)) (list suffix)))))
    (setf (fragmented-input-chunk input) (make-string-input-stream text))
    (loop with events = nil
          do (multiple-value-bind (event event-p) (clinedi:terminal-try-read-event terminal)
               (unless event-p (return (nreverse events)))
               (when (eq event ':deferred) (error "Unexpected incomplete batch."))
               (unless (eq event ':ignore) (push event events))))))

(defun lifecycle-acquire (terminal)
  "Acquire the screen by passing the pending wire batches through the event reader."
  (loop for status = (clinedi:terminal-enter-alternate-screen terminal)
        repeat 4
        when (not (eq status ':pending)) return status
        do (lifecycle-read terminal)
        finally (return (clinedi:terminal-enter-alternate-screen terminal))))

(defun lifecycle-paint (terminal &optional (painter (make-frame-painter)) (rows '("content")))
  "Paint two rows, including a missing row, using an explicit base background."
  (frame-painter-paint painter rows
                       (lambda (text) (terminal-write terminal text) (terminal-flush terminal))
                       :height 2 :width 10 :terminal terminal :cursor-visible-p nil
                       :base-rendition (format nil "~C[44m" #\Escape)))

(defun test-owned-terminal-state ()
  "Test separate screen, primary protocol and native restoration on one terminal."
  (let ((terminal (make-instance 'lifecycle-terminal)))
    (terminal-start terminal)
    (terminal-start terminal)
    (check-equal "capture native mode once" 1 (count ':capture (lifecycle-events terminal)))
    (check-equal "wait for report before entering" ':pending (clinedi:terminal-enter-alternate-screen terminal))
    (check-equal "do not enter while primary probe is pending" nil (lifecycle-entered-p terminal))
    (check-equal "acquire after buffer verification" ':active (lifecycle-acquire terminal))
    (check-equal "switch both keyboards" '(5 5)
                 (list (lifecycle-primary-keyboard terminal) (lifecycle-alternate-keyboard terminal)))
    (check-equal "select restorable mouse tracking and encoding" '(1 1)
                 (mapcar (lambda (mode) (lifecycle-mode terminal mode)) '(1002 1006)))
    (lifecycle-paint terminal)
    (check-equal "base background applies to both erased rows" '(:blue :blue)
                 (lifecycle-erased-backgrounds terminal))
    (check-equal "paint with wrap disabled and cursor hidden" '(2 2 2)
                 (mapcar (lambda (mode) (lifecycle-mode terminal mode)) '(7 25 2026)))
    (clinedi:terminal-leave-alternate-screen terminal)
    (check-equal "restore screen modes before returning to primary" '(2 1 1 1)
                 (mapcar (lambda (mode) (lifecycle-mode terminal mode)) '(7 25 1000 1005)))
    (check-equal "leave keeps primary state active" '(nil 8 5 1 :raw)
                 (list (lifecycle-entered-p terminal) (lifecycle-alternate-keyboard terminal)
                       (lifecycle-primary-keyboard terminal) (lifecycle-mode terminal 2004)
                       (lifecycle-native-mode terminal)))
    (setf (lifecycle-mode terminal 25) 2)
    (setf (lifecycle-mode terminal 7) 1)
    (check-equal "reopen queries a fresh screen snapshot" ':active (lifecycle-acquire terminal))
    (lifecycle-paint terminal)
    (terminal-stop terminal)
    (check-equal "stop restores the reopened screen and primary state" '(nil 8 2 2 2 1 :original)
                 (list (lifecycle-entered-p terminal) (lifecycle-alternate-keyboard terminal)
                       (lifecycle-primary-keyboard terminal) (lifecycle-mode terminal 2004)
                       (lifecycle-mode terminal 25) (lifecycle-mode terminal 7)
                       (lifecycle-native-mode terminal)))
    (let ((events (lifecycle-events terminal)))
      (terminal-stop terminal)
      (check-equal "double stop does no cleanup" events (lifecycle-events terminal)))))

(defun test-terminal-mouse-reports ()
  "Test mouse acquisition when some selectors cannot be changed or do not reply."
  (dolist (configuration '((nil nil nil t)
                           (((1016 . 4)) nil t t)
                           (((1001 . 3)) nil nil nil)
                           (((1016 . 3)) nil nil nil)
                           (((1002 . 0)) nil nil nil)
                           (((1006 . 4)) nil nil nil)
                           (nil 1001 nil nil)
                           (nil 1016 nil nil)))
    (destructuring-bind (fixed missing prior-p acquired-p) configuration
      ;; tmux 3.8a reports 0 for 9, 1001, 1015 and 1016, and recognizes both targets.
      (let* ((modes    '(9 1000 1001 1002 1003 1005 1006 1015 1016))
             (terminal (make-instance 'lifecycle-terminal :missing-mode missing
                        :fixed-modes                                    (append fixed '((9 . 0) (1001 . 0) (1015 . 0) (1016 . 0))))))
        (unless prior-p
          (setf (lifecycle-mode terminal 1000) 2
                (lifecycle-mode terminal 1005) 2))
        (flet ((snapshot () (mapcar (lambda (mode) (lifecycle-mode terminal mode)) modes)))
          (let ((before (snapshot)))
            (terminal-start terminal)
            (check-equal "acquire the screen independently of mouse support" ':active (lifecycle-acquire terminal))
            (cond
              (acquired-p
               (check-equal "select 1002 and 1006 with inactive unsupported competitors" '(2 1 2 2 1)
                            (mapcar (lambda (mode) (lifecycle-mode terminal mode)) '(1000 1002 1003 1005 1006))))
              (t
               (check-equal "preserve mouse settings when either selector group is unsafe" before (snapshot))
               (check-equal "write neither selector when the pair is unsafe" nil
                            (intersection '("?1002h" "?1006h") (lifecycle-events terminal) :test #'equal))))
            (terminal-stop terminal)
            (check-equal "restore all reported mouse settings after release" before (snapshot)))))))
  (dolist (failure '(nil "?1006h"))
    (let ((terminal (make-instance 'lifecycle-terminal :failure failure)))
      (setf (lifecycle-mode terminal 1015) 1)
      (flet ((encodings () (mapcar (lambda (mode) (lifecycle-mode terminal mode)) '(1005 1006 1015))))
        (terminal-start terminal)
        (if failure
            (progn
              (check-true "signal failure after clearing the active peers"
                          (handler-case (progn (lifecycle-acquire terminal) nil) (terminal-error () t)))
              (check-equal "undo the partly applied selection during probe failure" '(1 2 1) (encodings))
              (check-equal "clear both peers before trying to select SGR" '("?1006h" "?1015l" "?1005l")
                           (remove-if-not (lambda (event) (member event '("?1006h" "?1015l" "?1005l") :test #'equal))
                                          (lifecycle-events terminal))))
            (progn
              (check-equal "acquire with multiple reversible encodings" ':active (lifecycle-acquire terminal))
              (check-equal "select only SGR encoding" '(2 1 2) (encodings))))
        (terminal-stop terminal)
        (check-equal "restore every active encoding after success or failure" '(1 2 1) (encodings))))))

(defun test-terminal-probe-boundaries ()
  "Test delayed, unsupported and canceled probes without consuming user input."
  (let ((terminal (make-instance 'lifecycle-terminal :primary-keyboard nil :missing-mode 1001)))
    (terminal-start terminal)
    (check-equal "retain multiline text around reports" (list (list ':paste (format nil "one~%two")) ':terminal-state-changed)
                 (lifecycle-read terminal :prefix (format nil "one~%") :suffix "two"))
    (check-equal "configure modifyOtherKeys from its reported value" 1 (lifecycle-modify-other-keys terminal))
    (check-equal "open with an unknown mouse mode" ':active (lifecycle-acquire terminal))
    (check-equal "do not replace tracking without the competing mode report" 1 (lifecycle-mode terminal 1000))
    (terminal-stop terminal)
    (check-equal "restore the prior modifyOtherKeys level" 2 (lifecycle-modify-other-keys terminal)))
  (dolist (configuration '(((:da-p nil) :pending)
                           ((:fixed-modes ((1049 . 1))) :unsupported)
                           ((:fixed-modes ((1049 . 3))) :unsupported)
                           ((:fixed-modes ((1049 . 4))) :unsupported)
                           ((:inhibit-screen-p t) :unsupported)))
    (destructuring-bind (options expected) configuration
      (let ((terminal (apply #'make-instance 'lifecycle-terminal options)))
        (terminal-start terminal)
        (check-equal "no confirmed alternate buffer" expected (lifecycle-acquire terminal))
        (check-equal "no screen state acquired" nil (lifecycle-entered-p terminal))
        (clinedi:terminal-leave-alternate-screen terminal)
        (terminal-stop terminal))))
  (dolist (multiplexer '(nil "TMUX" "STY"))
    (let ((clinedi::*terminal-environment* (lambda (key)
                                              (cond ((equal key "TERM_PROGRAM") "tern")
                                                    ((equal key multiplexer) "session"))))
          (terminal (make-instance 'lifecycle-terminal :missing-mode 1049)))
      (flet ((mouse () (mapcar (lambda (mode) (lifecycle-mode terminal mode)) '(1006 1002))))
        (setf (lifecycle-mode terminal 1000) 2
              (lifecycle-mode terminal 1005) 2)
        (terminal-start terminal)
        (check-equal "enter the basic screen in Tern" ':active (lifecycle-acquire terminal))
        (check-equal "request wheel reports only in direct Tern sessions"
                     (if multiplexer '(2 2) '(1 1)) (mouse))
        (clinedi:terminal-leave-alternate-screen terminal)
        (check-equal "release both mouse modes on screen exit" '(2 2) (mouse))
        (terminal-stop terminal))))
  (dolist (options '((:missing-mode 1049) (:fixed-modes ((1049 . 0)))))
    (let ((clinedi::*terminal-environment* (constantly nil))
          (terminal (apply #'make-instance 'lifecycle-terminal options)))
      (terminal-start terminal)
      (check-equal "acquire without mode reporting" ':active (lifecycle-acquire terminal))
      (lifecycle-paint terminal)
      (check-equal "paint on the alternate screen without changing optional modes" '(t 8 1 1)
                   (list (lifecycle-entered-p terminal) (lifecycle-alternate-keyboard terminal)
                         (lifecycle-mode terminal 25) (lifecycle-mode terminal 1000)))
      (clinedi:terminal-leave-alternate-screen terminal)
      (terminal-stop terminal)
      (check-equal "restore the primary screen and native mode once" '(nil 1 :original)
                   (list (lifecycle-entered-p terminal) (count "?1049l" (lifecycle-events terminal) :test #'equal)
                         (lifecycle-native-mode terminal)))))
  (let ((terminal                                (make-instance 'lifecycle-terminal :da-p nil))
        (clinedi::*terminal-screen-wait-seconds* 0))
    (terminal-start terminal)
    (clinedi:terminal-enter-alternate-screen terminal)
    (check-true "the reader can wake without DA" (clinedi:terminal-input-ready-p terminal))
    (check-equal "deliver screen readiness on timeout" ':terminal-state-changed (terminal-read-event terminal))
    (check-equal "acquire without DA" ':active (clinedi:terminal-enter-alternate-screen terminal))
    (lifecycle-paint terminal)
    (lifecycle-reply terminal "?62;4c")
    (check-equal "drain late reports and keep the following key" '(:terminal-state-changed (:insert "x"))
                 (lifecycle-read terminal :suffix "x"))
    (check-equal "ignore late keyboard state" '(2 8)
                 (list (lifecycle-primary-keyboard terminal) (lifecycle-alternate-keyboard terminal)))
    (terminal-stop terminal)
    (check-equal "leave the unconfirmed screen" nil (lifecycle-entered-p terminal)))
  (dolist (stop-p '(nil t))
    (let ((terminal (make-instance 'lifecycle-terminal)))
      (terminal-start terminal)
      (lifecycle-read terminal)
      (clinedi:terminal-enter-alternate-screen terminal)
      (lifecycle-read terminal)
      (check-true "1049h was issued before the delayed confirmation" (lifecycle-entered-p terminal))
      (if stop-p
          (progn (terminal-stop terminal) (terminal-start terminal))
          (clinedi:terminal-leave-alternate-screen terminal))
      (check-equal "canceled confirmation undoes the switch" nil (lifecycle-entered-p terminal))
      (let ((events (lifecycle-events terminal)))
        (check-equal "reentry waits for the canceled batch" ':pending (clinedi:terminal-enter-alternate-screen terminal))
        (check-equal "no query written before the stale reply is drained" events (lifecycle-events terminal)))
      (lifecycle-read terminal)
      (check-equal "delayed positive confirmation does not switch buffers" nil (lifecycle-entered-p terminal))
      (setf (lifecycle-alternate-keyboard terminal) 16)
      (check-equal "reentry requires fresh reports" ':active (lifecycle-acquire terminal))
      (terminal-stop terminal)
      (check-equal "restore the new alternate keyboard value" 16 (lifecycle-alternate-keyboard terminal)))))

(defun test-terminal-report-replay ()
  "Test split reports, literal bracketed payloads, and cancellation before DA."
  (dolist (split '(1 2 4))
    (let* ((terminal (make-instance 'lifecycle-terminal))
           (input    (stream-terminal-input-stream terminal))
           (reply    (format nil "~C[?62;4c" #\Escape)))
      (terminal-start terminal)
      (setf (fragmented-input-chunk input) (make-string-input-stream reply 0 split))
      (check-equal "try-read defers a fragment of DA" ':deferred (clinedi:terminal-try-read-event terminal))
      (setf (fragmented-input-chunk input) (make-string-input-stream reply split))
      (check-equal "ordinary read replays the fragment before the rest of DA"
                   ':terminal-state-changed (terminal-read-event terminal))
      (terminal-stop terminal)))
  (let* ((terminal (make-instance 'lifecycle-terminal))
         (input    (stream-terminal-input-stream terminal))
         (payload  (format nil "before~C[?62;4c~%after" #\Escape)))
    (terminal-start terminal)
    (let ((text (format nil "text~%~C[200~~~A~C[201~~" #\Escape payload #\Escape)))
      (setf (fragmented-input-chunk input) (make-string-input-stream text))
      (check-equal "return preceding multiline input separately"
                   (list ':paste (format nil "text~%")) (clinedi:terminal-try-read-event terminal))
      (check-equal "keep reply syntax literal inside bracketed paste"
                   (list ':paste (sanitize-text payload)) (terminal-read-event terminal)))
    (check-equal "a literal DA did not close the probe" 2 (lifecycle-primary-keyboard terminal))
    (lifecycle-read terminal)
    (clinedi:terminal-enter-alternate-screen terminal)
    (let ((text (format nil "cancel~%~{~A~}" (nreverse (shiftf (lifecycle-pending terminal) nil)))))
      (setf (fragmented-input-chunk input) (make-string-input-stream text))
      (check-equal "return interleaved user text before applying DA"
                   (list ':paste (format nil "cancel~%")) (clinedi:terminal-try-read-event terminal))
      (clinedi:terminal-leave-alternate-screen terminal)
      (check-equal "the ordinary reader drains the deferred barrier"
                   ':terminal-state-changed (terminal-read-event terminal))
      (check-equal "the canceled preflight never switched buffers"
                   nil (member "?1049h" (lifecycle-events terminal) :test #'equal)))
    (check-equal "a new acquisition can proceed after draining" ':active (lifecycle-acquire terminal))
    (terminal-stop terminal)))

(defun test-terminal-resumable-handoff (case)
  "Test CASE at the boundary between a resumable try-read and the next reader."
  (let* ((terminal (make-instance 'lifecycle-terminal))
         (input    (stream-terminal-input-stream terminal))
         (escape   #\Escape)
         (reply    (format nil "~C[?62;4c" escape)))
    (terminal-start terminal)
    (unwind-protect
         (flet ((retain (prefix)
                  (setf (fragmented-input-chunk input) (make-string-input-stream prefix))
                  (check-equal "retain an incomplete sequence before handoff" '(nil nil)
                               (multiple-value-list (clinedi:terminal-try-read-event terminal :resumable-p t)))))
           (ecase case
             (:escape-control
              (loop for (code expected) in '((3 :interrupt) (26 (:control #\z)))
                    do (retain (string escape))
                       (setf (fragmented-input-chunk input) (make-string-input-stream (string (code-char code))))
                       (check-equal "return the earlier Escape after handoff" ':escape (terminal-read-event terminal))
                       (check-equal "return the following control after handoff" expected (terminal-read-event terminal))))
             (:escape-paste
              (retain (string escape))
              (setf (fragmented-input-chunk input)
                    (make-string-input-stream (format nil "~C[200~~text~C[201~~~A" escape escape reply)))
              (check-equal "return the earlier Escape before paste" ':escape (terminal-read-event terminal))
              (check-equal "keep the following paste introducer" '(:paste "text") (terminal-read-event terminal))
              (check-equal "accept DA after the paste" ':terminal-state-changed (terminal-read-event terminal)))
             (:escape-first-da
              (retain (string escape))
              (setf (fragmented-input-blocking-chunk input) (make-string-input-stream reply 1))
              (check-equal "block for the rest of possible DA instead of expiring Escape" ':terminal-state-changed
                           (terminal-read-editing-event terminal :escape-delay 0)))
             (:ordinary-first-da
              (setf (fragmented-input-chunk input) (make-string-input-stream reply 0 1)
                    (fragmented-input-blocking-chunk input) (make-string-input-stream reply 1))
              (check-equal "ordinary reads preserve the first byte of DA during a fence" ':terminal-state-changed
                           (terminal-read-editing-event terminal :escape-delay 0))
              (setf (fragmented-input-chunk input) (make-string-input-stream (string escape)))
              (check-equal "ordinary reads return standalone Escape after the fence" ':escape
                           (terminal-read-editing-event terminal :escape-delay 0)))
             (:cancel-csi
              (loop for (code expected) in '((3 :interrupt) (26 (:control #\z)))
                    do (retain (format nil "~C[?62" escape))
                       (setf (fragmented-input-chunk input) (make-string-input-stream (string (code-char code))))
                       (check-equal "discard the interrupted CSI" ':ignore
                                    (clinedi:terminal-try-read-event terminal :resumable-p t))
                       (check-equal "return the control that interrupted CSI" expected
                                    (clinedi:terminal-try-read-event terminal :resumable-p t)))
              (retain (format nil "~C[?62" escape))
              (setf (fragmented-input-chunk input) (make-string-input-stream reply))
              (check-equal "discard stale CSI before a new introducer" ':ignore (terminal-read-event terminal))
              (check-equal "accept DA after interrupted CSI" ':terminal-state-changed (terminal-read-event terminal)))))
      (terminal-stop terminal))))

(defun test-terminal-resumable-read ()
  "Test that a single try-reader can finish reports and preserve fragmented input."
  (dolist (split '(1 2 5))
    (let* ((terminal (make-instance 'lifecycle-terminal))
           (input    (stream-terminal-input-stream terminal))
           (reply    (format nil "~C[?62;4c" #\Escape)))
      (terminal-start terminal)
      (setf (fragmented-input-chunk input) (make-string-input-stream reply 0 split))
      (check-equal "retain the partial response without an event" '(nil nil)
                   (multiple-value-list (clinedi:terminal-try-read-event terminal :resumable-p t)))
      (check-equal "wait without consuming the retained prefix" '(nil nil)
                   (multiple-value-list (clinedi:terminal-try-read-event terminal :resumable-p t)))
      (setf (fragmented-input-chunk input)
            (make-string-input-stream (format nil "~A~C~C" (subseq reply split) (code-char 3) (code-char 26))))
      (loop for expected in '(:terminal-state-changed :interrupt (:control #\z))
            do (check-equal "deliver the barrier and subsequent keys in order" expected
                            (clinedi:terminal-try-read-event terminal :resumable-p t)))
      (terminal-stop terminal)))
  (dolist (control (list (code-char 3) (code-char 26)))
    (let* ((terminal (make-instance 'lifecycle-terminal))
           (input    (stream-terminal-input-stream terminal)))
      (terminal-start terminal)
      (setf (fragmented-input-chunk input) (make-string-input-stream (string #\Escape)))
      (check-equal "wait for an ambiguous Escape during a probe" '(nil nil)
                   (multiple-value-list (clinedi:terminal-try-read-event terminal :resumable-p t)))
      (setf (fragmented-input-chunk input) (make-string-input-stream (string control)))
      (check-equal "return Escape before the later control key" ':escape
                   (clinedi:terminal-try-read-event terminal :resumable-p t))
      (check-equal "return the unread control key without waiting for another byte"
                   (if (= (char-code control) 3) ':interrupt '(:control #\z))
                   (if (= (char-code control) 3)
                       (clinedi:terminal-try-read-event terminal :resumable-p t)
                       (terminal-read-event terminal)))
      (terminal-stop terminal)))
  (dolist (fragment (list (string #\Escape) (format nil "~C[?62" #\Escape)))
    (let* ((terminal (make-instance 'lifecycle-terminal))
           (input    (stream-terminal-input-stream terminal)))
      (terminal-start terminal)
      (setf (fragmented-input-chunk input) (make-string-input-stream fragment))
      (check-equal "wait for a partial escape before EOF" '(nil nil)
                   (multiple-value-list (clinedi:terminal-try-read-event terminal :resumable-p t)))
      (setf (fragmented-input-eof-p input) t)
      (check-equal "finish the partial escape at EOF" (if (= (length fragment) 1) ':escape ':ignore)
                   (clinedi:terminal-try-read-event terminal :resumable-p t))
      (check-equal "return stream end after the fragment" '(:stream-end t)
                   (multiple-value-list (clinedi:terminal-try-read-event terminal :resumable-p t)))
      (terminal-stop terminal)))
  (dolist (handoff-p '(nil t))
    (let* ((terminal (make-instance 'lifecycle-terminal))
           (input    (stream-terminal-input-stream terminal))
           (payload  (make-string 128 :initial-element #\x)))
      (terminal-start terminal)
      (setf (fragmented-input-chunk input)
            (make-string-input-stream (format nil "~C[200~~~A~C[20" #\Escape payload #\Escape)))
      (check-equal "retain bracketed paste through a fragmented end marker" '(nil nil)
                   (multiple-value-list (clinedi:terminal-try-read-event terminal :resumable-p t)))
      (setf (fragmented-input-chunk input) (make-string-input-stream (format nil "1~~q~C" (code-char 3))))
      (flet ((read-next ()
               (if handoff-p
                   (terminal-read-event terminal)
                   (clinedi:terminal-try-read-event terminal :resumable-p t))))
        (check-equal "return the entire paste after joining the first reader" (list ':paste payload) (read-next))
        (check-equal "return input after paste in order" '(:insert "q") (read-next))
        (check-equal "return the control key after paste" ':interrupt (read-next)))
      (terminal-stop terminal))))

(defun test-terminal-restart-after-probe-failure ()
  "Test restart after an incomplete write or a consumed DA whose side effect failed."
  (dolist (failure '("c" :flush))
    (let ((terminal (make-instance 'lifecycle-terminal :failure failure)))
      (check-true "failed probe start signals a terminal error"
                  (handler-case (progn (terminal-start terminal) nil) (terminal-error () t)))
      (setf (lifecycle-failure terminal) nil)
      (let ((events (lifecycle-events terminal)))
        (check-true "restart refuses an indeterminate fence"
                    (handler-case (progn (terminal-start terminal) nil) (terminal-error () t)))
        (check-equal "restart makes no native changes" events (lifecycle-events terminal)))))
  (let ((terminal (make-instance 'lifecycle-terminal)))
    (terminal-start terminal)
    (setf (lifecycle-failure terminal) "=5u")
    (check-true "the try-read reports the effect of consuming DA"
                (handler-case (progn (lifecycle-read terminal) nil) (terminal-error () t)))
    (setf (lifecycle-failure terminal) nil
          (fragmented-input-chunk (stream-terminal-input-stream terminal)) (make-string-input-stream "x"))
    (terminal-start terminal)
    (clinedi:terminal-enter-alternate-screen terminal)
    (check-equal "read user input before the fresh DA arrives" '(:insert "x") (terminal-read-event terminal))
    (check-equal "fresh reports finish the new acquisition" ':active (lifecycle-acquire terminal))
    (terminal-stop terminal)))

(defun test-terminal-line-read-after-stop ()
  "Test that line reads do not consume the previous session's outstanding reply."
  (let ((terminal (make-instance 'lifecycle-terminal)))
    (terminal-start terminal)
    (check-true "concealed input refuses an active probe"
                (handler-case (progn (clinedi:terminal-read-concealed-line terminal) nil) (terminal-error () t)))
    (terminal-stop terminal)
    (setf (fragmented-input-chunk (stream-terminal-input-stream terminal))
          (make-string-input-stream (format nil "~{~A~}~%" (nreverse (shiftf (lifecycle-pending terminal) nil)))))
    (let ((events (lifecycle-events terminal)))
      (dolist (reader (list #'terminal-read-event #'clinedi:terminal-read-concealed-line))
        (check-true "only the serialized event reader may consume a state reply"
                    (handler-case (progn (funcall reader terminal) nil) (terminal-error () t))))
      (check-equal "refuse before changing echo" events (lifecycle-events terminal)))
    (terminal-start terminal)
    (loop for event = (terminal-read-event terminal)
          while (eq event ':ignore)
          finally (check-equal "the old reply is still on the stream" ':terminal-state-changed event))
    (check-equal "drain the old reply on restart and finish with fresh reports"
                 ':active (lifecycle-acquire terminal))
    (terminal-stop terminal)
    (setf (fragmented-input-chunk (stream-terminal-input-stream terminal))
          (make-string-input-stream (format nil "user~%secret~%")))
    (check-equal "a plain line is available after draining" '(:line "user") (terminal-read-event terminal))
    (check-equal "a concealed line is available after draining" "secret"
                 (clinedi:terminal-read-concealed-line terminal))))

(defun test-terminal-long-report ()
  "Test that multiline input retains its text when a longer DA reply is interleaved."
  (let* ((terminal (make-instance 'lifecycle-terminal :da-p nil))
         (reply    (format nil "~C[?~{~A;~}4c" #\Escape (make-list 24 :initial-element "62"))))
    (terminal-start terminal)
    (check-equal "consume the complete report without exposing it as pasted text"
                 (list (list ':paste (format nil "one~%two")) ':terminal-state-changed)
                 (lifecycle-read terminal :prefix (format nil "one~%") :suffix (concatenate 'string reply "two")))
    (check-equal "apply the primary reports" 5 (lifecycle-primary-keyboard terminal))
    (terminal-stop terminal)))

(defun test-terminal-screen-write-failures ()
  "Test restoration after entering the alternate buffer or partially painting it."
  (let ((terminal (make-instance 'lifecycle-terminal)))
    (terminal-start terminal)
    (lifecycle-read terminal)
    (clinedi:terminal-enter-alternate-screen terminal)
    (setf (lifecycle-failure terminal) "?7$p")
    (check-true "a confirmation write failure signals a terminal error"
                (handler-case (progn (lifecycle-read terminal) nil) (terminal-error () t)))
    (check-equal "restore screen, primary protocol and native state" '(nil 2 2 :original)
                 (list (lifecycle-entered-p terminal) (lifecycle-primary-keyboard terminal)
                       (lifecycle-mode terminal 2004) (lifecycle-native-mode terminal))))
  (let ((terminal (make-instance 'lifecycle-terminal))
        (painter  (make-frame-painter)))
    (setf (lifecycle-mode terminal 7) 1)
    (terminal-start terminal)
    (check-equal "the first screen is acquired" ':active (lifecycle-acquire terminal))
    (lifecycle-paint terminal painter)
    (setf (lifecycle-failure terminal) "2;1H")
    (check-true "a partial paint signals the write failure"
                (handler-case (progn (lifecycle-paint terminal painter '("content" "changed")) nil)
                  (error () t)))
    (check-equal "painting changed wrap, cursor and synchronization" '(2 2 1)
                 (mapcar (lambda (mode) (lifecycle-mode terminal mode)) '(7 25 2026)))
    (setf (lifecycle-failure terminal) nil)
    (clinedi:terminal-leave-alternate-screen terminal)
    (check-equal "leaving restores all three modes" '(1 1 2)
                 (mapcar (lambda (mode) (lifecycle-mode terminal mode)) '(7 25 2026)))
    (check-equal "reacquire the screen" ':active (lifecycle-acquire terminal))
    (setf (lifecycle-erased-backgrounds terminal) nil)
    (lifecycle-paint terminal painter)
    (check-equal "reuse the failed painter and repaint both rows" '(:blue :blue)
                 (lifecycle-erased-backgrounds terminal))
    (terminal-stop terminal)))

(defun test-terminal-cleanup-failures ()
  "Test partial startup and independent failures in every cleanup phase."
  (dolist (failure '(:activate :write :flush))
    (let ((terminal (make-instance 'lifecycle-terminal :failure failure)))
      (check-true "failed start signals a terminal error"
                  (handler-case (progn (terminal-start terminal) nil) (terminal-error () t)))
      (check-equal "failed start restores native mode" ':original (lifecycle-native-mode terminal))
      (check-equal "failed start clears logical ownership" nil (terminal-started-p terminal))))
  (dolist (failure '("?1002l" "?1000h" "?1006l" "?1005h" "=8u" "?1049l" "?2004l" "=2u" :flush :restore))
    (let ((terminal (make-instance 'lifecycle-terminal)))
      (terminal-start terminal)
      (lifecycle-acquire terminal)
      (setf (lifecycle-events terminal) nil
            (lifecycle-failure terminal) failure)
      (check-true "failed cleanup signals a terminal error"
                  (handler-case (progn (terminal-stop terminal) nil) (terminal-error () t)))
      (let ((events (reverse (lifecycle-events terminal))))
        (check-equal "attempt each screen, primary and native cleanup in order"
                     '("?1002l" "?1000h" "?1006l" "?1005h" "=8u" "?1049l" :flush "?2004l" "=2u" :flush :restore)
                     (remove ':write events))
        (terminal-stop terminal)
        (check-equal "never retry cleanup after reporting an error" events (reverse (lifecycle-events terminal)))))))

(defun test-terminal-modify-other-keys-restore-failure ()
  "Test that native restoration runs even if restoring modifyOtherKeys fails."
  (let ((terminal (make-instance 'lifecycle-terminal :primary-keyboard nil)))
    (terminal-start terminal)
    (lifecycle-read terminal)
    (setf (lifecycle-failure terminal) ">4;2m")
    (check-true "a failed modifyOtherKeys restore signals a terminal error"
                (handler-case (progn (terminal-stop terminal) nil) (terminal-error () t)))
    (check-equal "native restoration still runs" ':original (lifecycle-native-mode terminal))))

(defun run-transport-lifecycle-tests ()
  "Run ownership, reply demultiplexing and cleanup tests."
  (let ((clinedi:*terminal-unbracketed-paste-coalesce-seconds* 0)
        (clinedi:*terminal-escape-delay-seconds*               0))
    (test-owned-terminal-state)
    (test-terminal-mouse-reports)
    (test-terminal-probe-boundaries)
    (test-terminal-report-replay)
    (test-terminal-resumable-read)
    (dolist (case '(:escape-control :escape-paste :escape-first-da :ordinary-first-da :cancel-csi))
      (test-terminal-resumable-handoff case))
    (test-terminal-restart-after-probe-failure)
    (test-terminal-line-read-after-stop)
    (test-terminal-long-report)
    (test-terminal-screen-write-failures)
    (test-terminal-cleanup-failures)
    (test-terminal-modify-other-keys-restore-failure)))
