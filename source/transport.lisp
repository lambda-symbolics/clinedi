(in-package #:clinedi)

;;;; -- Stream transport and input protocol --

(defun terminal--default-event-decoder (stream &key (escape-delay 0.002))
  "Decode an event from STREAM with Clinedi's default key policy."
  (read-event :stream stream :escape-delay escape-delay))

(defun terminal--default-styling-p ()
  "Return whether the current environment permits styling."
  (not (eq (cl-colorist:effective-color-level) ':none)))


;;;; -- Terminal Defaults --

(defparameter *terminal-default-columns* 80
  "The fallback terminal width when no positive width is supplied.")

(defparameter *terminal-default-rows* 24
  "The fallback terminal height when no positive height is supplied.")

(defparameter *terminal-escape-character* (code-char 27)
  "The ASCII escape character used by trusted terminal controls.")

(defun terminal-bracketed-paste-enable-sequence ()
  "Return Clinedi's trusted bracketed-paste enable control."
  (with-output-to-string (stream)
    (enable-bracketed-paste :stream stream)))

(defun terminal-bracketed-paste-disable-sequence ()
  "Return Clinedi's trusted bracketed-paste disable control."
  (with-output-to-string (stream)
    (disable-bracketed-paste :stream stream)))

(defun terminal-keyboard-enhancement-enable-sequence ()
  "Return Clinedi's trusted keyboard-enhancement enable controls."
  (with-output-to-string (stream)
    (enable-keyboard-enhancement :stream stream)))

(defun terminal-keyboard-enhancement-disable-sequence ()
  "Return Clinedi's trusted keyboard-enhancement disable controls."
  (with-output-to-string (stream)
    (disable-keyboard-enhancement :stream stream)))

(defclass terminal ()
  ((rows
    :initarg       :rows
    :initform      *terminal-default-rows*
    :accessor      terminal-rows
    :type          (integer 1)
    :documentation "The current terminal height in character cells.")
   (columns
    :initarg       :columns
    :initform      *terminal-default-columns*
    :accessor      terminal-columns
    :type          (integer 1)
    :documentation "The current terminal width in character cells.")
   (interactive-p
    :initarg       :interactive-p
    :initform      nil
    :accessor      terminal-interactive-p
    :type          boolean
    :documentation "Whether this terminal currently accepts noncanonical input.")
   (styled-p
    :initarg       :styled-p
    :initform      nil
    :accessor      terminal-styled-p
    :type          boolean
    :documentation "Whether trusted output may include color and emphasis controls.")
   (started-p
    :initform      nil
    :accessor      terminal-started-p
    :type          boolean
    :documentation "Whether this terminal has entered its active lifecycle."))
  (:documentation "A replaceable primary-screen terminal transport."))

(defclass stream-terminal (terminal)
  ((event-prefix-p-function
    :initarg       :event-prefix-p-function
    :initform      (lambda (character) (char= character #\Escape))
    :reader        stream-terminal-event-prefix-p-function
    :documentation "Predicate recognizing a caller's event prefix before multiline paste classification.")
   (event-decoder
    :initarg       :event-decoder
    :initform      #'terminal--default-event-decoder
    :reader        stream-terminal-event-decoder
    :documentation "A decoder taking STREAM and :ESCAPE-DELAY. Decoding must be safe to repeat from a saved prefix.")
   (styling-p-function
    :initarg       :styling-p-function
    :initform      #'terminal--default-styling-p
    :reader        stream-terminal-styling-p-function
    :documentation "Policy callback deciding whether interactive output may be styled.")
   (input-stream
    :initarg       :input-stream
    :reader        stream-terminal-input-stream
    :type          stream
    :documentation "The character stream carrying terminal input.")
   (pending-input-stream
    :initform      nil
    :accessor      stream-terminal-pending-input-stream
    :type          (or null stream)
    :documentation "Buffered terminal bytes awaiting semantic event decoding.")
   (deferred-prefix
    :initform      nil
    :accessor      stream-terminal-deferred-prefix
    :type          (or null string)
    :documentation "The bounded prefix of an event that needs an ordinary read.")
   (output-stream
    :initarg       :output-stream
    :reader        stream-terminal-output-stream
    :type          stream
    :documentation "The character stream receiving terminal output.")
   (input-file-descriptor
    :initarg       :input-file-descriptor
    :reader        stream-terminal-input-file-descriptor
    :type          integer
    :documentation "The POSIX descriptor whose termios state is controlled.")
   (saved-terminal-mode
    :initform      nil
    :accessor      stream-terminal-saved-terminal-mode
    :type          t
    :documentation "The exact termios value restored when the terminal stops."))
  (:documentation "A buffered character-stream terminal with optional native mode operations."))

(defun terminal-set-dimensions (terminal columns &key rows)
  "Set TERMINAL's positive cell dimensions through the canonical writer."
  (setf (terminal-columns terminal) (max 1 columns))
  (when rows
    (setf (terminal-rows terminal) (max 1 rows)))
  terminal)

(defgeneric terminal-start (terminal)
  (:documentation "Start TERMINAL without entering an alternate screen."))

(defgeneric terminal-stop (terminal)
  (:documentation "Restore TERMINAL input state and finish its lifecycle."))

(defgeneric terminal-read-event (terminal)
  (:documentation "Read and return one semantic input event from TERMINAL."))

(defgeneric terminal-try-read-event (terminal)
  (:documentation "Return an event and true, or NIL and false if there is no input yet.

Return :DEFERRED and true if the next event needs an ordinary read. Further
try-reads return :DEFERRED without consuming input. Only one reader may own
TERMINAL at a time. Stream terminals use the usual delays for burst
coalescence and standalone Escape. They do not wait for a fragmented CSI
or SS3 sequence or a paste to complete."))

(defgeneric terminal-input-ready-p (terminal)
  (:documentation "Return true if TERMINAL has input available to start or resume an ordinary read."))

(defmethod terminal-input-ready-p ((terminal terminal))
  "Assume application-provided TERMINAL transports have an event ready."
  (declare (ignore terminal))
  t)

(defgeneric terminal-flush (terminal)
  (:documentation "Make all pending TERMINAL output visible."))

(defgeneric terminal-write (terminal text)
  (:documentation "Write trusted presentation through TERMINAL."))

(defmethod terminal-write ((terminal stream-terminal) (text string))
  "Write trusted TEXT to TERMINAL's output stream."
  (write-string text (stream-terminal-output-stream terminal))
  nil)

(defun terminal-write-text (terminal text)
  "Write trusted TEXT, using CRLF for its newlines on an interactive TERMINAL.

Do not sanitize control sequences or flush output."
  (let ((start    0)
        (line-end (if (terminal-interactive-p terminal)
                      (format nil "~C~C" #\Return #\Newline)
                      (string #\Newline))))
    (loop for newline = (position #\Newline text :start start)
          while newline
          do (terminal-write terminal (subseq text start newline))
             (terminal-write terminal line-end)
             (setf start (1+ newline))
          finally (terminal-write terminal (subseq text start))))
  nil)

(defmethod terminal-flush ((terminal stream-terminal))
  "Flush TERMINAL's output stream."
  (finish-output (stream-terminal-output-stream terminal))
  nil)

(defun terminal-enter-alternate-screen (terminal)
  "Enter and clear the alternate screen with keyboard and mouse reports enabled."
  (terminal-write
   terminal
   (concatenate 'string
                (alternate-screen-enter-sequence)
                (terminal-keyboard-enhancement-enable-sequence)
                (format nil "~C[2J~C[H" #\Escape #\Escape)
                (mouse-reporting-enable-sequence)))
  (terminal-flush terminal)
  nil)

(defun terminal-leave-alternate-screen (terminal)
  "Restore display modes, disable input reports and return to the normal screen."
  (terminal-write
   terminal
   (concatenate 'string
                (format nil "~C[0m~C[?7h~C[?25h" #\Escape #\Escape #\Escape)
                (mouse-reporting-disable-sequence)
                (terminal-keyboard-enhancement-disable-sequence)
                (alternate-screen-leave-sequence)))
  (terminal-flush terminal)
  nil)

(defun terminal--disable-input-protocols (terminal)
  "Best-effort restore ordinary keyboard reporting and paste handling."
  (let ((failure nil))
    (labels ((attempt (function)
               "Run FUNCTION, retaining only the first signaled failure."
               (handler-case
                   (funcall function)
                 (error (condition)
                   (unless failure
                     (setf failure condition))))))
      (attempt
       (lambda ()
         (terminal-write terminal
                          (terminal-bracketed-paste-disable-sequence))))
      (attempt
       (lambda ()
         (terminal-write terminal
                          (terminal-keyboard-enhancement-disable-sequence))))
      (attempt (lambda () (terminal-flush terminal))))
    (when failure
      (error failure)))
  nil)

(defun terminal--enable-input-protocols (terminal)
  "Enable modified keys and bracketed paste, rolling back partial output."
  (handler-case
      (progn
        (terminal-write terminal
                         (terminal-keyboard-enhancement-enable-sequence))
        (terminal-write terminal (terminal-bracketed-paste-enable-sequence))
        (terminal-flush terminal))
    (error (condition)
      ; mallet:suppress no-ignore-errors -- the rollback must not mask the original failure
      (ignore-errors (terminal--disable-input-protocols terminal))
      (error condition)))
  nil)

(defmethod terminal-input-ready-p ((terminal stream-terminal))
  "Return true when TERMINAL input can be consumed without blocking."
  (let ((pending (stream-terminal-pending-input-stream terminal)))
    (when (and pending (not (listen pending)))
      (setf (stream-terminal-pending-input-stream terminal) nil
            pending nil))
    (not
     (null
      (or (not (terminal-interactive-p terminal))
          (stream-terminal-deferred-prefix terminal)
          pending
          (listen (stream-terminal-input-stream terminal)))))))

(defmethod terminal-read-event ((terminal stream-terminal))
  "Read one key, escape sequence, paste, fallback line, or physical stream end."
  (if (terminal-interactive-p terminal)
      (terminal-read-editing-event terminal)
      (let ((line (read-line (stream-terminal-input-stream terminal) nil nil)))
        (if line
            (list :line line)
            :stream-end))))

(defun stream-terminal-create
    (&key
       (input-stream *standard-input*)
       (output-stream *standard-output*)
       (input-file-descriptor 0)
       (event-prefix-p-function (lambda (character) (char= character #\Escape)))
       (event-decoder #'terminal--default-event-decoder)
     (styling-p-function #'terminal--default-styling-p)
     (rows *terminal-default-rows*)
     (columns *terminal-default-columns*))
  "Create a stream terminal using INPUT-STREAM, OUTPUT-STREAM, and a POSIX descriptor."
  (make-instance 'stream-terminal
                 :event-prefix-p-function event-prefix-p-function
                 :event-decoder           event-decoder
                 :styling-p-function      styling-p-function
                 :input-stream            input-stream
                 :output-stream           output-stream
                 :input-file-descriptor   input-file-descriptor
                 :rows                    (if (plusp rows)
                                              rows
                                              *terminal-default-rows*)
                 :columns                 (if (plusp columns)
                                              columns
                                              *terminal-default-columns*)))


;;;; -- Enhanced Terminal Input --

(defparameter *terminal-escape-delay-seconds* 0.002
  "The seconds allowed for bytes following one terminal Escape character.")

(defparameter *terminal-unbracketed-paste-coalesce-seconds* 0.002
  "The short delay used to collect one unbracketed terminal input burst.")

(defparameter *terminal-unbracketed-paste-maximum-characters* 1000000
  "The maximum characters retained from one unbracketed paste burst.")

(defparameter *terminal-try-read-prefix-limit* 64
  "The maximum characters replayed when a try-read defers decoding.")

(defun terminal--read-input-burst (stream &key try-p)
  "Return a bounded burst, :EOF at stream end, or NIL if TRY-P and no input is ready."
  (let ((first (if try-p (read-char-no-hang stream nil ':eof) (read-char stream nil ':eof)))
        (limit (if try-p
                   (min *terminal-unbracketed-paste-maximum-characters* 1000000)
                   *terminal-unbracketed-paste-maximum-characters*)))
    (unless (characterp first)
      (return-from terminal--read-input-burst first))
    (when (plusp *terminal-unbracketed-paste-coalesce-seconds*)
      (sleep *terminal-unbracketed-paste-coalesce-seconds*))
    (let ((characters (list first)))
      (loop repeat (1- limit)
            do (let ((character (read-char-no-hang stream nil nil)))
                 (unless character (return))
                 (push character characters)))
      (coerce (nreverse characters) 'string))))

(defun terminal--multiline-paste-burst-p (text event-prefix-p-function)
  "Return true when TEXT is one unbracketed burst containing a line break.

This classification takes precedence over controls later in the burst so pasted
text cannot invoke editing commands."
  (and (> (length text) 1)
       (not (funcall event-prefix-p-function (char text 0)))
       (or (find #\Newline text)
           (find #\Return text))
       t))

(defun terminal--plain-text-burst-p (text)
  "Return true when TEXT is one multi-character burst without terminal controls."
  (and (> (length text) 1)
       (every (lambda (character)
                (let ((code (char-code character)))
                  (not (or (< code 32)
                           (<= 127 code 159)))))
              text)
       t))

(defclass terminal-try-input-stream (trivial-gray-streams:fundamental-character-input-stream)
  ((prefix :initarg :prefix :reader terminal-try-input-prefix
           :documentation "The unread portion of the bounded input burst, or NIL.")
   (input :initarg :input :reader terminal-try-input-source
          :documentation "The raw input stream used beyond the prefix.")
   (replay :initform      (make-array *terminal-try-read-prefix-limit* :element-type 'character :fill-pointer 0)
           :reader        terminal-try-input-replay
           :documentation "The prefix consumed by the decoder during this attempt.")
   (unread-p :initform nil :accessor terminal-try-input-unread-p
             :documentation "Whether to return the last consumed character again."))
  (:documentation "A nonblocking decoder stream that records one bounded prefix for replay."))

(defmethod trivial-gray-streams:stream-read-char-no-hang ((stream terminal-try-input-stream))
  "Read from STREAM without waiting or consuming beyond the replay bound."
  (let ((replay (terminal-try-input-replay stream)))
    (cond
      ((shiftf (terminal-try-input-unread-p stream) nil)
       (char replay (1- (length replay))))
      ((= (length replay) (array-total-size replay))
       (throw *input-defer-event-tag* ':deferred))
      (t
       (let* ((prefix    (terminal-try-input-prefix stream))
              (character (if prefix (read-char prefix nil nil))))
         (unless character
           (setf character (read-char-no-hang (terminal-try-input-source stream) nil ':eof)))
         (when (characterp character)
           (vector-push character replay))
         character)))))

(defmethod trivial-gray-streams:stream-read-char ((stream terminal-try-input-stream))
  "Read from STREAM or defer if the decoder needs input that has not arrived."
  (or (trivial-gray-streams:stream-read-char-no-hang stream)
      (throw *input-defer-event-tag* ':deferred)))

(defmethod trivial-gray-streams:stream-unread-char ((stream terminal-try-input-stream) character)
  "Make STREAM return the last read CHARACTER again."
  (declare (ignore character))
  (setf (terminal-try-input-unread-p stream) t)
  nil)

(defun terminal--try-decode-editing-event (terminal prefix)
  "Try decoding one event and retain any prefix needed for an ordinary read."
  (let* ((stream                  (make-instance 'terminal-try-input-stream
                                    :prefix prefix :input (stream-terminal-input-stream terminal)))
         (*input-defer-event-tag* (list nil))
         (event                   ':deferred))
    (unwind-protect
         (setf event (catch *input-defer-event-tag*
                       (let ((decoded (funcall (stream-terminal-event-decoder terminal) stream
                                               :escape-delay *terminal-escape-delay-seconds*)))
                         (if (terminal-try-input-unread-p stream) ':deferred decoded))))
      (setf (stream-terminal-pending-input-stream terminal) (if (and prefix (listen prefix)) prefix)
            (stream-terminal-deferred-prefix terminal) (if (eq event ':deferred)
                                                         (terminal-try-input-replay stream))))
    (values event t)))

(defun terminal--decode-buffered-editing-event
    (terminal prefix-stream &key (escape-delay *terminal-escape-delay-seconds*) replay)
  "Decode one event from REPLAY and PREFIX-STREAM, if given, then TERMINAL's raw input."
  (let* ((input (stream-terminal-input-stream terminal))
         (event (funcall (stream-terminal-event-decoder terminal)
                  (apply #'make-concatenated-stream
                         (append (if replay (list (make-string-input-stream replay)))
                                 (if prefix-stream (list prefix-stream))
                                 (list input)))
                  :escape-delay escape-delay)))
    (setf (stream-terminal-pending-input-stream terminal)
          (if (and prefix-stream (listen prefix-stream)) prefix-stream))
    event))

(defun terminal--read-editing-input (terminal &key escape-delay try-p)
  "Read an editing event or try to read without waiting for more input."
  (when (and try-p (stream-terminal-deferred-prefix terminal))
    (return-from terminal--read-editing-input (values ':deferred t)))
  (let ((pending (stream-terminal-pending-input-stream terminal))
        (replay  (shiftf (stream-terminal-deferred-prefix terminal) nil)))
    (when (and pending (not (listen pending)))
      (setf (stream-terminal-pending-input-stream terminal) nil
            pending nil))
    (let ((burst (unless (or pending replay)
                   (terminal--read-input-burst (stream-terminal-input-stream terminal) :try-p try-p))))
      (cond
        (replay
         (values (terminal--decode-buffered-editing-event
                  terminal pending :replay replay :escape-delay escape-delay) t))
        ((and (null pending) (null burst))
         (values nil nil))
        ((eq burst ':eof)
         (values ':stream-end t))
        ((and burst (terminal--multiline-paste-burst-p burst (stream-terminal-event-prefix-p-function terminal)))
         (values (list ':paste (sanitize-text burst)) t))
        ((and burst (terminal--plain-text-burst-p burst))
         (values (list ':insert burst) t))
        (t
         (let ((prefix (or pending (make-string-input-stream burst))))
           (if try-p
               (terminal--try-decode-editing-event terminal prefix)
               (values (terminal--decode-buffered-editing-event terminal prefix :escape-delay escape-delay) t))))))))

(defun terminal-read-editing-event (terminal &key (escape-delay *terminal-escape-delay-seconds*))
  "Read one event, batching plain input and preserving multiline paste bursts."
  (values (terminal--read-editing-input terminal :escape-delay escape-delay)))

(defmethod terminal-try-read-event ((terminal terminal))
  "Defer input on a transport that supplies no try-read method."
  (values ':deferred t))

(defmethod terminal-try-read-event ((terminal stream-terminal))
  "Try to decode an editing event from TERMINAL without waiting for more input."
  (if (terminal-interactive-p terminal)
      (terminal--read-editing-input terminal :try-p t)
      (values ':deferred t)))

(define-condition terminal-error (error)
  ((message :initarg :message :reader terminal-error-message
            :documentation "Description of the failed terminal operation.")
   (operation :initarg :operation :reader terminal-error-operation
              :documentation "Operation that failed.")
   (cause :initarg :cause :initform nil :reader terminal-error-cause
          :documentation "Underlying condition, when available."))
  (:report (lambda (condition stream) (write-string (terminal-error-message condition) stream)))
  (:documentation "A terminal mode, input or output failure."))

(defgeneric terminal-capture-input-mode (terminal)
  (:documentation "Capture the current native input mode, or NIL for a non-TTY."))

(defgeneric terminal-activate-input-mode (terminal)
  (:documentation "Enter noncanonical no-echo input mode."))

(defgeneric terminal-restore-input-mode (terminal mode)
  (:documentation "Restore an exact previously captured native input MODE."))

(defmethod terminal-capture-input-mode ((terminal stream-terminal))
  "Return NIL, since a plain stream terminal has no native input mode."
  (declare (ignore terminal))
  nil)

(defmethod terminal-activate-input-mode ((terminal stream-terminal))
  "Do nothing, since a plain stream terminal has no native input mode."
  (declare (ignore terminal))
  nil)

(defmethod terminal-restore-input-mode ((terminal stream-terminal) mode)
  "Do nothing, since a plain stream terminal has no native input mode."
  (declare (ignore terminal mode))
  nil)

;;; Concealed line input

(defgeneric terminal-disable-input-echo (terminal)
  (:documentation "Stop TERMINAL echoing typed input while keeping line input, returning the mode to restore.

Return NIL when the input descriptor is not interactive, since nothing echoes
there. Signal TERMINAL-ERROR when an interactive descriptor cannot be
concealed, so callers fail closed instead of reading a visible secret."))

(defgeneric terminal-restore-input-echo (terminal mode)
  (:documentation "Restore the exact input MODE returned by TERMINAL-DISABLE-INPUT-ECHO."))

(defmethod terminal-disable-input-echo ((terminal stream-terminal))
  "A plain stream terminal has no native mode, so nothing is changed."
  (declare (ignore terminal))
  nil)

(defmethod terminal-restore-input-echo ((terminal stream-terminal) mode)
  "Do nothing, since a plain stream terminal never turned echo off."
  (declare (ignore terminal mode))
  nil)

(defun terminal--strip-bracketed-paste (text)
  "Remove one terminal bracketed-paste wrapper around the whole of TEXT."
  (let* ((start        (format nil "~C[200~~" #\Escape))
         (end          (format nil "~C[201~~" #\Escape))
         (start-length (length start))
         (end-length   (length end)))
    (if (and (>= (length text) (+ start-length end-length))
             (string= start text :end2 start-length)
             (string= end text :start2 (- (length text) end-length)))
        (subseq text start-length (- (length text) end-length))
        text)))

(defun terminal-read-concealed-line (terminal)
  "Read one line from TERMINAL's input without echoing it, or NIL at end of input.

Echo is turned off before reading and restored exactly once afterwards, also
when reading fails; when echo cannot be turned off on an interactive
descriptor, TERMINAL-ERROR is signaled before anything is read. A
bracketed-paste wrapper around the whole line is removed, since a pasted secret
arrives inside one."
  (let ((mode (terminal-disable-input-echo terminal)))
    (unwind-protect
         (let ((line (read-line (stream-terminal-input-stream terminal) nil nil)))
           (and line (terminal--strip-bracketed-paste line)))
      (when mode
        (terminal-restore-input-echo terminal mode)))))

(defmethod terminal-start ((terminal stream-terminal))
  "Enter interactive mode, rolling back both protocols and native mode on failure."
  (unless (terminal-started-p terminal)
    (let ((saved-mode (terminal-capture-input-mode terminal)))
      (if (null saved-mode)
          (setf (terminal-interactive-p terminal) nil
                (terminal-styled-p terminal) nil
                (terminal-started-p terminal) t)
          (handler-case
              (progn
                (terminal-activate-input-mode terminal)
                (setf (stream-terminal-saved-terminal-mode terminal) saved-mode
                      (terminal-interactive-p terminal) t
                      (terminal-styled-p terminal)
                      (funcall (stream-terminal-styling-p-function terminal))
                      (terminal-started-p terminal) t)
                (terminal--enable-input-protocols terminal))
            (error (condition)
              ; mallet:suppress no-ignore-errors -- the rollback must not mask the original failure
              (ignore-errors (terminal-restore-input-mode terminal saved-mode))
              (setf (stream-terminal-saved-terminal-mode terminal) nil
                    (terminal-interactive-p terminal) nil
                    (terminal-styled-p terminal) nil
                    (terminal-started-p terminal) nil)
              (error 'terminal-error :message "Could not enter terminal input mode."
                     :operation ':start :cause condition))))))
  terminal)

(defmethod terminal-stop ((terminal stream-terminal))
  "Stop all input protocols and restore native mode, attempting every cleanup."
  (when (terminal-started-p terminal)
    (let ((failure    nil)
          (saved-mode (stream-terminal-saved-terminal-mode terminal)))
      (flet ((attempt (function)
               (handler-case (funcall function)
                 (error (condition) (unless failure (setf failure condition))))))
        (when (terminal-interactive-p terminal)
          (attempt (lambda () (terminal--disable-input-protocols terminal))))
        (when saved-mode
          (attempt (lambda () (terminal-restore-input-mode terminal saved-mode)))))
      (setf (stream-terminal-saved-terminal-mode terminal) nil
            (terminal-interactive-p terminal) nil
            (terminal-styled-p terminal) nil
            (terminal-started-p terminal) nil)
      (when failure
        (error 'terminal-error :message "Could not completely restore terminal state."
               :operation ':stop :cause failure))))
  terminal)

(defun read-paste-burst (stream &key (idle-seconds 0.05) (maximum-characters 1000000))
  "Read a bounded literal paste until an idle gap, returning :PASTE or :IGNORE."
  (when *input-defer-event-tag*
    (throw *input-defer-event-tag* ':deferred))
  (let ((characters (loop repeat maximum-characters
                          collect (or (read-char-no-hang stream nil nil)
                                      (progn (sleep idle-seconds)
                                             (read-char-no-hang stream nil nil))
                                      (loop-finish)))))
    (if characters
        (list ':paste (coerce characters 'string))
        ':ignore)))
