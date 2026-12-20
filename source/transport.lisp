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
    :documentation "The consumed prefix awaiting completion by a terminal reader.")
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
   (state
    :initform      nil
    :accessor      stream-terminal-state
    :documentation "The active terminal state owner, or NIL outside a native session.")
   (state-fence
    :initform      nil
    :accessor      stream-terminal-state-fence
    :type          (member nil :outstanding :expired :indeterminate)
    :documentation "Whether a reply is pending, late, or the query failed during output.")
   (screen-deadline
    :initform      nil
    :accessor      stream-terminal-screen-deadline
    :documentation "The internal time when a pending screen can proceed without a reply.")
   (pending-state-barrier
    :initform      nil
    :accessor      stream-terminal-pending-state-barrier
    :documentation "The DA reply to handle after returning the current paste.")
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
  (:documentation "Read one semantic input event or :TERMINAL-STATE-CHANGED."))

(defgeneric terminal-try-read-event (terminal &key resumable-p)
  (:documentation "Return an event and true, or NIL and false if there is no event yet.

By default, return :DEFERRED and true if the next event needs an ordinary read.
Further default try-reads then return :DEFERRED without consuming input. With
RESUMABLE-P, a stream terminal keeps the partial event and retries when more
input arrives. An ordinary read can take over either kind of partial event.
A transport without try-read support returns :DEFERRED in both cases. Only one
reader may own TERMINAL at a time."))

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

(defun terminal--screen-wait-expired-p (terminal)
  "Return true when a screen request has waited long enough for replies."
  (let ((deadline (stream-terminal-screen-deadline terminal)))
    (and deadline (>= (get-internal-real-time) deadline))))

(defmethod terminal-input-ready-p ((terminal stream-terminal))
  "Return true when TERMINAL input can be consumed without blocking."
  (let ((pending (stream-terminal-pending-input-stream terminal)))
    (when (and pending (not (listen pending)))
      (setf (stream-terminal-pending-input-stream terminal) nil
            pending nil))
    (not
     (null
      (or (not (terminal-interactive-p terminal))
          (terminal--screen-wait-expired-p terminal)
          (stream-terminal-deferred-prefix terminal)
          (stream-terminal-pending-state-barrier terminal)
          pending
          (listen (stream-terminal-input-stream terminal)))))))

(defun terminal--require-line-input (terminal)
  "Reject raw line input while a state report might still be on the wire."
  (when (stream-terminal-state-fence terminal)
    (error 'terminal-error :message "Cannot read a line while a terminal state reply may be outstanding."
           :operation               ':read-line)))

(defmethod terminal-read-event ((terminal stream-terminal))
  "Read one key, escape sequence, paste, fallback line, or physical stream end."
  (if (terminal-interactive-p terminal)
      (terminal-read-editing-event terminal)
      (progn
        (terminal--require-line-input terminal)
        (let ((line (read-line (stream-terminal-input-stream terminal) nil nil)))
          (if line
              (list :line line)
              :stream-end)))))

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
   (replay :initarg :replay :reader terminal-try-input-replay
           :documentation "The prefix consumed by the decoder during this attempt.")
   (unread-p :initform nil :accessor terminal-try-input-unread-p
             :documentation "Whether to return the last consumed character again.")
   (eof-p :initform nil :accessor terminal-try-input-eof-p
          :documentation "Whether the raw stream has reported end of input."))
  (:documentation "A nonblocking decoder stream that records one prefix for replay."))

(defmethod trivial-gray-streams:stream-read-char-no-hang ((stream terminal-try-input-stream))
  "Read from STREAM without waiting, recording the characters for replay."
  (let ((replay (terminal-try-input-replay stream)))
    (cond
      ((shiftf (terminal-try-input-unread-p stream) nil)
       (char replay (1- (length replay))))
      ((and (not *input-resumable-p*) (= (length replay) (array-total-size replay)))
       (throw *input-defer-event-tag* ':deferred))
      (t
       (let* ((prefix    (terminal-try-input-prefix stream))
              (character (if prefix (read-char prefix nil nil))))
         (unless character
           (setf character (read-char-no-hang (terminal-try-input-source stream) nil ':eof)))
         (cond
           ((eq character ':eof)
            (setf (terminal-try-input-eof-p stream) t))
           ((characterp character)
            (if *input-resumable-p*
                (vector-push-extend character replay)
                (vector-push character replay))))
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

(defgeneric terminal--handle-state-report (terminal body &key defer-barrier-p)
  (:documentation "Consume a solicited CSI report BODY, or return NIL.
Return :BARRIER without consuming the DA reply if DEFER-BARRIER-P is true."))

(defun terminal--decode-event (terminal stream escape-delay)
  "Decode an event and route any terminal reports around the editing policy."
  (let* ((tag                   (list nil))
         (*input-state-fence-p* (eq (stream-terminal-state-fence terminal) ':outstanding))
         (*input-state-report-handler*
           (when (stream-terminal-state terminal)
             (lambda (body)
               (let ((event (terminal--handle-state-report terminal body)))
                 (when event
                   (throw tag event)))))))
    (catch tag
      (funcall (stream-terminal-event-decoder terminal) stream :escape-delay escape-delay))))

(defun terminal--try-decode-editing-event (terminal prefix &key replay resumable-p)
  "Try decoding one event without losing bytes on deferral or reader handoff."
  (let* ((input                   (if replay
                                      (apply #'make-concatenated-stream
                                             (make-string-input-stream replay)
                                             (when prefix (list prefix)))
                                      prefix))
         (stream                  (make-instance 'terminal-try-input-stream
                                    :prefix input :input (stream-terminal-input-stream terminal)
                                    :replay (make-array *terminal-try-read-prefix-limit* :element-type 'character
                                                        :fill-pointer 0 :adjustable resumable-p)))
         (*input-defer-event-tag* (list nil))
         (*input-resumable-p*     resumable-p)
         (probe-p                 (eq (stream-terminal-state-fence terminal) ':outstanding))
         (event                   nil))
    (unwind-protect
         (setf event
               (catch *input-defer-event-tag*
                 (let ((decoded (terminal--decode-event terminal stream
                                                        (if probe-p 0 *terminal-escape-delay-seconds*))))
                   (if (or (and (not resumable-p) (terminal-try-input-unread-p stream))
                           (and probe-p (not (terminal-try-input-eof-p stream)) (eq decoded ':escape)
                                (= (length (terminal-try-input-replay stream)) 1)))
                       ':deferred
                       decoded))))
      (let ((remaining (if (and input (listen input)) input)))
        (setf (stream-terminal-deferred-prefix terminal)
              (when (eq event ':deferred) (terminal-try-input-replay stream))
              (stream-terminal-pending-input-stream terminal)
              (if (and (not (eq event ':deferred)) (terminal-try-input-unread-p stream))
                  (let* ((consumed (terminal-try-input-replay stream))
                         (unread   (make-string-input-stream consumed (1- (length consumed)))))
                    (if remaining (make-concatenated-stream unread remaining) unread))
                  remaining))))
    (if (and resumable-p (eq event ':deferred))
        (values nil nil)
        (values event t))))

(defun terminal--decode-buffered-editing-event
    (terminal prefix-stream &key (escape-delay *terminal-escape-delay-seconds*) replay)
  "Decode one event from REPLAY and PREFIX-STREAM, if given, then TERMINAL's raw input."
  (let* ((input    (stream-terminal-input-stream terminal))
         (prefixes (append (when replay (list (make-string-input-stream replay)))
                           (when prefix-stream (list prefix-stream))))
         (event    (terminal--decode-event terminal
                                           (apply #'make-concatenated-stream (append prefixes (list input)))
                                           escape-delay)))
    ;; The decoder may unread into either prefix. Do not retain the raw stream as pending input.
    (setf (stream-terminal-pending-input-stream terminal)
          (let ((remaining (remove-if-not #'listen prefixes)))
            (when remaining (apply #'make-concatenated-stream remaining))))
    event))

(defun terminal--burst-report-end (burst start)
  "Return the end of a possible CSI report at START, or :PARTIAL for its prefix."
  (loop for index from (1+ start) below (length burst)
        for character = (char burst index)
        for code = (char-code character)
        do (cond
             ((= index (1+ start))
              (unless (char= character #\[) (return nil)))
             ((= index (+ start 2))
              (unless (find character "?>") (return nil)))
             ((<= #x40 code #x7e)
              (return (1+ index)))
             ((not (<= #x20 code #x3f))
              (return nil)))
        finally (return ':partial)))

(defun terminal--read-multiline-burst (terminal burst)
  "Return the paste without solicited replies and retain a fragmented reply."
  (let* ((barrier     nil)
         (paste-start (format nil "~C[200~~" #\Escape))
         (text
           (with-output-to-string (output)
             (loop with length = (length burst)
                   for start = 0 then index
                   for escape = (position #\Escape burst :start start)
                   for index = (or escape length)
                   do (write-string burst output :start start :end index)
                      (unless escape (return))
                      (when (let ((size (min (length paste-start) (- length escape))))
                              (and (>= size 3)
                                   (string= paste-start burst :end1 size
                                            :start2 escape :end2 (+ escape size))))
                       (setf (stream-terminal-pending-input-stream terminal)
                             (make-string-input-stream burst escape))
                       (return))
                      (let* ((end   (unless barrier (terminal--burst-report-end burst escape)))
                             (body  (when (integerp end) (subseq burst (+ escape 2) end)))
                             (event (when body
                                      (terminal--handle-state-report terminal body :defer-barrier-p t))))
                        (cond
                          (event
                           ;; Expose the paste before allowing DA to change the terminal.
                           (when (eq event ':barrier) (setf barrier body))
                           (setf index end))
                         ((eq end ':partial)
                          (setf (stream-terminal-pending-input-stream terminal)
                                (make-string-input-stream (subseq burst escape)))
                          (return))
                         (t
                          (write-char #\Escape output)
                          (incf index))))))))
    (setf (stream-terminal-pending-state-barrier terminal) barrier)
    (list ':paste (sanitize-text text))))

(defun terminal--read-editing-input (terminal &key escape-delay try-p resumable-p)
  "Read an editing event or try to read without waiting for more input."
  (let ((barrier (shiftf (stream-terminal-pending-state-barrier terminal) nil)))
    (when (and barrier (stream-terminal-state terminal))
      (let ((event (terminal--handle-state-report terminal barrier)))
        (when event
          (return-from terminal--read-editing-input (values event t))))))
  (let ((pending (stream-terminal-pending-input-stream terminal))
        (replay  (stream-terminal-deferred-prefix terminal)))
    (when (and try-p replay)
      (unless resumable-p
        (return-from terminal--read-editing-input (values ':deferred t)))
      (unless (or (and pending (listen pending))
                  (let* ((input (stream-terminal-input-stream terminal))
                         (next  (read-char-no-hang input nil ':eof)))
                    (when (characterp next)
                      (unread-char next input))
                    next))
        (return-from terminal--read-editing-input (values nil nil))))
    (setf (stream-terminal-deferred-prefix terminal) nil)
    (when (and pending (not (listen pending)))
      (setf (stream-terminal-pending-input-stream terminal) nil
            pending nil))
    (let ((burst (unless (or pending replay)
                   (terminal--read-input-burst (stream-terminal-input-stream terminal) :try-p try-p))))
      (cond
        (replay
         (if try-p
             (terminal--try-decode-editing-event terminal pending :replay replay :resumable-p resumable-p)
             (values (terminal--decode-buffered-editing-event
                      terminal pending :replay replay :escape-delay escape-delay) t)))
        ((and (null pending) (null burst))
         (values nil nil))
        ((eq burst ':eof)
         (values ':stream-end t))
        ((and burst (terminal--multiline-paste-burst-p burst (stream-terminal-event-prefix-p-function terminal)))
         (values (if (stream-terminal-state terminal)
                     (terminal--read-multiline-burst terminal burst)
                     (list ':paste (sanitize-text burst))) t))
        ((and burst (terminal--plain-text-burst-p burst))
         (values (list ':insert burst) t))
        (t
         (let ((prefix (or pending (make-string-input-stream burst))))
           (if try-p
               (terminal--try-decode-editing-event terminal prefix :resumable-p resumable-p)
               (values (terminal--decode-buffered-editing-event terminal prefix :escape-delay escape-delay) t))))))))

(defun terminal-read-editing-event (terminal &key (escape-delay *terminal-escape-delay-seconds*))
  "Read one event, batching plain input and preserving multiline paste bursts."
  ;; A blocking read cannot wake up for a missing reply. Poll only during acquisition.
  (loop while (stream-terminal-screen-deadline terminal)
        do (multiple-value-bind (event ready-p) (terminal-try-read-event terminal :resumable-p t)
             (when ready-p (return-from terminal-read-editing-event event))
             (sleep 0.005)))
  (values (terminal--read-editing-input terminal :escape-delay escape-delay)))

(defmethod terminal-try-read-event ((terminal terminal) &key resumable-p)
  "Defer input on a transport that supplies no try-read method."
  (declare (ignore resumable-p))
  (values ':deferred t))

(defmethod terminal-try-read-event ((terminal stream-terminal) &key resumable-p)
  "Try to decode one editing event without waiting for a partial event to finish."
  (if (terminal-interactive-p terminal)
      (multiple-value-bind (event ready-p)
          (terminal--read-editing-input terminal :try-p t :resumable-p resumable-p)
        (if (and (not ready-p) (terminal--screen-wait-expired-p terminal))
            (values (terminal--finish-batch terminal :expired-p t) t)
            (values event ready-p)))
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
  (terminal--require-line-input terminal)
  (let ((mode (terminal-disable-input-echo terminal)))
    (unwind-protect
         (let ((line (read-line (stream-terminal-input-stream terminal) nil nil)))
           (and line (terminal--strip-bracketed-paste line)))
      (when mode
        (terminal-restore-input-echo terminal mode)))))

(defun read-paste-burst (stream &key (idle-seconds 0.05) (maximum-characters 1000000))
  "Read a bounded literal paste until an idle gap, returning :PASTE or :IGNORE."
  (when (and *input-defer-event-tag* (not *input-resumable-p*))
    (throw *input-defer-event-tag* ':deferred))
  (let ((characters (loop repeat maximum-characters
                          collect (or (read-char-no-hang stream nil nil)
                                      (progn (sleep idle-seconds)
                                             (read-char-no-hang stream nil nil))
                                      (loop-finish)))))
    (if characters
        (list ':paste (coerce characters 'string))
        ':ignore)))
