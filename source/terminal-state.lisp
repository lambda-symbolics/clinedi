(in-package #:clinedi)

;;;; -- Terminal State --

(defstruct terminal-state
  "The probe and inverses owned by one native terminal session."
  (probe nil)
  (reports nil)
  (primary nil)
  (screen nil)
  (screen-reports nil)
  (screen-status ':idle)
  (screen-requested-p nil))

(defparameter *terminal-screen-wait-seconds* 1
  "The maximum idle wait for a batch of replies during screen acquisition.")

(defparameter *terminal-state-mouse-tracking-modes* '(9 1000 1001 1002 1003)
  "The DEC private modes that select a mouse tracking protocol.")

(defparameter *terminal-state-mouse-encoding-modes* '(1005 1006 1015 1016)
  "The DEC private modes that select the format of mouse coordinates.")

(defun terminal--csi (control &rest arguments)
  "Format a CSI sequence from the trusted CONTROL and ARGUMENTS."
  (concatenate 'string (string *terminal-escape-character*) "["
               (apply #'format nil control arguments)))

(defun terminal--dec-mode (mode enabled-p)
  "Return the control that sets or resets DEC private MODE."
  (terminal--csi "?~D~:[l~;h~]" mode enabled-p))

(defun terminal--start-screen-wait (terminal)
  "Set the deadline for the current batch of screen reports."
  (setf (stream-terminal-screen-deadline terminal)
        (+ (get-internal-real-time) (round (* *terminal-screen-wait-seconds* internal-time-units-per-second)))))

(defun terminal--state-query (terminal stage sequence)
  "Send SEQUENCE and a primary DA query as one ordered probe batch.

Only one batch may be outstanding. DA closes it because replies to these
queries precede the DA response on the same terminal input stream. Use one
serialized reader and writer for the terminal. Do not mix independent DA
queries or changes to the owned modes into the same session."
  (let ((state (stream-terminal-state terminal)))
    (assert (null (terminal-state-probe state)))
    (setf (terminal-state-probe state) stage
          (terminal-state-reports state) nil
          (stream-terminal-state-fence terminal) ':indeterminate)
    (terminal-write terminal (concatenate 'string sequence (terminal--csi "c")))
    (terminal-flush terminal)
    (setf (stream-terminal-state-fence terminal) ':outstanding)
    (when (terminal-state-screen-requested-p state)
      (terminal--start-screen-wait terminal)))
  nil)

(defun terminal--query-primary-state (terminal)
  "Request the prior keyboard and bracketed paste modes."
  (terminal--state-query terminal ':primary
                         (concatenate 'string (terminal--csi "?u") (terminal--csi "?4m")
                                      (terminal--csi "?2004$p"))))

(defun terminal--query-screen-state (terminal)
  "Request the buffer and the modes that Clinedi may change while painting."
  (terminal--state-query
   terminal ':screen-confirmation
   (with-output-to-string (output)
     (write-string (alternate-screen-enter-sequence) output)
     (write-string (terminal--csi "?u") output)
     (dolist (mode (append '(1049 7 25 2026) *terminal-state-mouse-tracking-modes*
                           *terminal-state-mouse-encoding-modes*))
       (write-string (terminal--csi "?~D$p" mode) output)))))

(defun terminal--restore-actions (terminal actions)
  "Attempt every inverse in ACTIONS and return the first error, if any."
  (let ((failure nil))
    (flet ((attempt (function)
             (handler-case (funcall function)
               (error (condition) (unless failure (setf failure condition))))))
      (dolist (action actions)
        (dolist (control (rest action))
          (attempt (lambda () (terminal-write terminal control)))))
      (when actions
        (attempt (lambda () (terminal-flush terminal)))))
    failure))

(defun terminal--save-inverse (terminal name inverse &key screen-p)
  "Record one or more inverse controls once under NAME and return true if added."
  (let* ((state    (stream-terminal-state terminal))
         (actions  (if screen-p (terminal-state-screen state) (terminal-state-primary state)))
         (controls (if (stringp inverse) (list inverse) inverse)))
    (unless (assoc name actions)
      (if screen-p
          (push (cons name controls) (terminal-state-screen state))
          (push (cons name controls) (terminal-state-primary state)))
      t)))

(defun terminal--change-state (terminal name sequence &key inverse screen-p)
  "Write SEQUENCE after recording INVERSE under NAME."
  (terminal--save-inverse terminal name inverse :screen-p screen-p)
  (terminal-write terminal sequence)
  (terminal-flush terminal)
  t)

(defmethod terminal-start ((terminal stream-terminal))
  "Capture native mode, enter interactive input, and request terminal state."
  (unless (terminal-started-p terminal)
    (when (eq (stream-terminal-state-fence terminal) ':indeterminate)
      (error 'terminal-error :message "Cannot restart this terminal after an incomplete state query."
             :operation               ':start))
    (let ((mode (terminal-capture-input-mode terminal)))
      (setf (stream-terminal-saved-terminal-mode terminal) mode)
      (handler-case
          (progn
            (when mode
              (terminal-activate-input-mode terminal)
              (setf (terminal-interactive-p terminal) t
                    (terminal-styled-p terminal)
                    (not (null (funcall (stream-terminal-styling-p-function terminal))))
                    (stream-terminal-state terminal) (make-terminal-state))
              (case (stream-terminal-state-fence terminal)
                (:outstanding
                 (setf (terminal-state-probe (stream-terminal-state terminal)) ':discard))
                (:expired
                 (setf (terminal-state-probe (stream-terminal-state terminal)) ':expired))
                (otherwise
                 (terminal--query-primary-state terminal))))
            (setf (terminal-started-p terminal) t))
        (error (condition)
          (handler-case (terminal-stop terminal)
            (error () nil))
          (error 'terminal-error :message "Could not enter terminal input mode."
                 :operation ':start :cause condition)))))
  terminal)

(defmethod terminal-stop ((terminal stream-terminal))
  "Restore the screen, primary state, and native mode, in that order."
  (let ((state   (shiftf (stream-terminal-state terminal) nil))
        (mode    (shiftf (stream-terminal-saved-terminal-mode terminal) nil))
        (failure nil))
    (setf (stream-terminal-screen-deadline terminal) nil)
    (when state
      (let* ((screen-failure  (terminal--restore-actions terminal (terminal-state-screen state)))
             (primary-failure (terminal--restore-actions terminal (terminal-state-primary state))))
        (setf failure (or screen-failure primary-failure))))
    (when mode
      (handler-case (terminal-restore-input-mode terminal mode)
        (error (condition) (unless failure (setf failure condition)))))
    (setf (terminal-started-p terminal) nil
          (terminal-interactive-p terminal) nil
          (terminal-styled-p terminal) nil)
    (when failure
      (error 'terminal-error :message "Could not completely restore terminal state."
             :operation ':stop :cause failure)))
  terminal)

(defvar *terminal-environment* #'uiop:getenv
  "Read terminal identification from the environment at screen acquisition.")

(defun terminal--enter-basic-screen (terminal state)
  "Enter the alternate buffer without a usable mode report."
  (terminal--change-state terminal ':alternate-screen
                          (alternate-screen-enter-sequence) :inverse (alternate-screen-leave-sequence) :screen-p t)
  ;; Tern accepts these modes even when it does not answer DECRQM.
  ;; Assume both are initially off and undo each change on screen exit.
  (when (and (equal (funcall *terminal-environment* "TERM_PROGRAM") "tern")
             (not (funcall *terminal-environment* "TMUX"))
             (not (funcall *terminal-environment* "STY")))
    (dolist (mode '(1006 1002))
      (terminal--change-state terminal mode (terminal--dec-mode mode t)
                              :inverse (terminal--dec-mode mode nil) :screen-p t)))
  (setf (terminal-state-screen-status state) ':active))

(defun terminal--begin-screen (terminal state)
  "Start acquisition or wait for the batch already in flight."
  (when (and (terminal-state-screen-requested-p state)
             (eq (terminal-state-screen-status state) ':idle))
    (case (terminal-state-probe state)
      ((nil)
       (terminal--state-query terminal ':screen-preflight (terminal--csi "?1049$p")))
      (:expired
       (terminal--enter-basic-screen terminal state))
      (otherwise
       (unless (stream-terminal-screen-deadline terminal)
         (terminal--start-screen-wait terminal))))))

(defgeneric terminal-enter-alternate-screen (terminal)
  (:documentation "Request a nested screen and return :ACTIVE, :PENDING or :UNSUPPORTED.

Read terminal events to advance a pending acquisition. Call again to check
its status after :TERMINAL-STATE-CHANGED. Paint only after :ACTIVE. Release
either a pending or active request with TERMINAL-LEAVE-ALTERNATE-SCREEN."))

(defmethod terminal-enter-alternate-screen ((terminal terminal))
  "Return :UNSUPPORTED for terminals without a screen implementation."
  (declare (ignore terminal))
  ':unsupported)

(defmethod terminal-enter-alternate-screen ((terminal stream-terminal))
  "Request the alternate screen and return the current acquisition status."
  (let ((state (stream-terminal-state terminal)))
    (if state
        (progn
          (setf (terminal-state-screen-requested-p state) t)
          (handler-case (terminal--begin-screen terminal state)
            (error (condition)
              (handler-case (terminal-stop terminal)
                (error () nil))
              (error 'terminal-error :message "Could not query the alternate screen state."
                     :operation ':enter-screen :cause condition)))
          (case (terminal-state-screen-status state)
            (:active
             ':active)
            (:unsupported
             ':unsupported)
            (otherwise
             ':pending)))
        ':unsupported)))

(defgeneric terminal-leave-alternate-screen (terminal)
  (:documentation "Release the screen request and restore its state once. Return NIL."))

(defmethod terminal-leave-alternate-screen ((terminal terminal))
  "Return NIL for terminals without a screen implementation."
  (declare (ignore terminal))
  nil)

(defmethod terminal-leave-alternate-screen ((terminal stream-terminal))
  "Cancel pending acquisition and restore any changes to the screen."
  (let ((state (stream-terminal-state terminal)))
    (when state
      (setf (stream-terminal-screen-deadline terminal) nil
            (terminal-state-screen-requested-p state) nil
            (terminal-state-screen-reports state) nil)
      (unless (eq (terminal-state-screen-status state) ':unsupported)
        (setf (terminal-state-screen-status state) ':idle))
      (when (member (terminal-state-probe state) '(:screen-preflight :screen-confirmation))
        (setf (terminal-state-probe state) ':canceled))
      (let ((failure (terminal--restore-actions terminal (shiftf (terminal-state-screen state) nil))))
        (when failure
          (setf (terminal-state-screen-status state) ':unsupported)
          (error 'terminal-error :message "Could not restore the alternate screen state."
                 :operation ':leave-screen :cause failure)))))
  nil)

(defun terminal--report-field-ranges (body prefix suffix &key count)
  "Return the decimal field ranges between PREFIX and SUFFIX in BODY.

If COUNT is given, require exactly that many fields. Otherwise validate the
field list without retaining ranges and return true."
  (let ((start  (length prefix))
        (end    (- (length body) (length suffix)))
        (ranges nil))
    (when (and (> end start)
               (string= prefix body :end2 start)
               (string= suffix body :start2 end))
      (loop for index from start to end
            for character = (if (< index end) (char body index) #\;)
            do (cond
                 ((char<= #\0 character #\9)
                  nil)
                 ((and (char= character #\;) (< start index))
                  (when count
                    (when (minusp (decf count)) (return nil))
                    (let ((first-digit (or (position-if-not (lambda (digit) (char= digit #\0))
                                                           body :start start :end index)
                                           (1- index))))
                      (push (cons first-digit index) ranges)))
                  (setf start (1+ index)))
                 (t
                  (return nil)))
            finally (return (if count (when (zerop count) (nreverse ranges)) t))))))

(defun terminal--report-integer (body range maximum)
  "Read the field at RANGE from BODY only if it is at most MAXIMUM."
  (when range
    (loop with value = 0
          for index from (first range) below (rest range)
          do (setf value (+ (* 10 value) (digit-char-p (char body index))))
             (when (> value maximum) (return nil))
          finally (return value))))

(defun terminal--primary-modes (terminal reports)
  "Enable input modes only where REPORTS give their previous values."
  (let ((flags (rest (assoc ':kitty reports)))
        (level (rest (assoc ':modify-other-keys reports))))
    (cond
      ((and flags (not (string= flags "5")))
       (terminal--change-state terminal ':kitty (terminal--csi "=5u")
                               :inverse (terminal--csi "=~Au" flags)))
      ((and (not flags) level (/= level 1))
       (terminal--change-state terminal ':modify-other-keys (terminal--csi ">4;1m")
                               :inverse (terminal--csi ">4;~Dm" level))))
    (when (eql (rest (assoc 2004 reports)) 2)
      (terminal--change-state terminal 2004 (terminal--dec-mode 2004 t)
                              :inverse (terminal--dec-mode 2004 nil)))))

(defun terminal--mouse-selection (reports mode group &key exclusive-p)
  "Return active GROUP members and true if MODE may be selected using REPORTS."
  (flet ((reported (item) (rest (assoc item reports))))
    (let ((active (remove-if-not (lambda (item) (eql (reported item) 1)) group)))
      (when (and (member (reported mode) '(1 2))
                 (every (lambda (item) (member (reported item) '(0 1 2 4))) group)
                 (or (not exclusive-p) (not (rest active))))
        (values active t)))))

(defun terminal--select-mouse-mode (terminal mode active)
  "Select MODE after clearing its active peers. Journal every change before writing it."
  (dolist (peer active)
    (unless (= peer mode)
      (terminal--change-state terminal peer (terminal--dec-mode peer nil)
                              :inverse (terminal--dec-mode peer t) :screen-p t)))
  (unless (member mode active)
    (terminal--change-state terminal mode (terminal--dec-mode mode t)
                            :inverse (terminal--dec-mode mode nil) :screen-p t)))

(defun terminal--screen-modes (terminal reports)
  "Set the supported alternate-buffer input modes with known prior values."
  (let ((flags (rest (assoc ':kitty reports))))
    (when (and flags (not (string= flags "5")))
      (terminal--change-state terminal ':kitty (terminal--csi "=5u")
                              :inverse (terminal--csi "=~Au" flags) :screen-p t)))
  ;; Do not start reports in a coordinate format the input reader does not decode.
  (multiple-value-bind (tracking tracking-known-p)
      (terminal--mouse-selection reports 1002 *terminal-state-mouse-tracking-modes* :exclusive-p t)
    (multiple-value-bind (encoding encoding-known-p)
        (terminal--mouse-selection reports 1006 *terminal-state-mouse-encoding-modes*)
      (when (and tracking-known-p encoding-known-p)
        (terminal--select-mouse-mode terminal 1006 encoding)
        (terminal--select-mouse-mode terminal 1002 tracking)))))

(defun terminal--confirm-screen (terminal state reports)
  "Complete screen acquisition using the reports collected after 1049h."
  (case (rest (assoc 1049 reports))
    (1
     (terminal--screen-modes terminal reports)
     (setf (terminal-state-screen-reports state) reports
           (terminal-state-screen-status state) ':active))
    ((nil 0)
     ;; We already sent 1049h and saved its inverse.
     (setf (terminal-state-screen-status state) ':active))
    (otherwise
     (when (eql (rest (assoc 1049 reports)) 2)
       ;; A reset report proves that we did not enter the alternate buffer.
       (setf (terminal-state-screen state) nil))
     (terminal-leave-alternate-screen terminal)
     (setf (terminal-state-screen-status state) ':unsupported))))

(defun terminal--finish-batch (terminal &key expired-p)
  "Finish a probe after DA or retire the batch without issuing further queries on timeout."
  (let* ((state   (stream-terminal-state terminal))
         (stage   (shiftf (terminal-state-probe state) (when expired-p ':expired)))
         (reports (shiftf (terminal-state-reports state) nil)))
    (setf (stream-terminal-screen-deadline terminal) nil
          (stream-terminal-state-fence terminal) (when expired-p ':expired))
    (handler-case
        (case stage
          (:discard
           (if expired-p
               (terminal--begin-screen terminal state)
               (terminal--query-primary-state terminal)))
          ((:primary :canceled)
           (when (and (eq stage ':primary) (not expired-p))
             (terminal--primary-modes terminal reports))
           (terminal--begin-screen terminal state))
          (:screen-preflight
           (let ((mode (rest (assoc 1049 reports))))
             (cond
               ((member mode '(1 3 4))
                (setf (terminal-state-screen-status state) ':unsupported))
               ((or expired-p (not (eql mode 2)))
                (terminal--enter-basic-screen terminal state))
               (t
                (terminal--save-inverse terminal ':alternate-screen
                                        (alternate-screen-leave-sequence) :screen-p t)
                (terminal--query-screen-state terminal)))))
          (:screen-confirmation
           (terminal--confirm-screen terminal state reports)))
      (error (condition)
        (handler-case (terminal-stop terminal)
          (error () nil))
        (error 'terminal-error :message "Could not complete the terminal state probe."
               :operation stage :cause condition)))
    ':terminal-state-changed))

(defun terminal--state-report-key (body)
  "Return the probe key and value in CSI BODY, or NIL if it is not a report."
  (let* ((mode-fields (terminal--report-field-ranges body "?" "$y" :count 2))
         (mode        (terminal--report-integer body (first mode-fields) 2026))
         (status      (terminal--report-integer body (second mode-fields) 4))
         (kitty       (first (terminal--report-field-ranges body "?" "u" :count 1)))
         (modify      (terminal--report-integer
                       body (first (terminal--report-field-ranges body ">4;" "m" :count 1)) 2)))
    (cond
      ((and mode status)
       (values mode status))
      (kitty
       (values ':kitty (subseq body (first kitty) (rest kitty))))
      (modify
       (values ':modify-other-keys modify))
      ((terminal--report-field-ranges body "?" "c")
       ':barrier))))

(defun terminal--state-report-p (terminal body)
  "Return true if CSI BODY belongs to the in-flight probe of TERMINAL."
  (let* ((state (stream-terminal-state terminal))
         (stage (and state (terminal-state-probe state)))
         (key   (and stage (terminal--state-report-key body))))
    (not (null
          (and key
               (or (eq key ':barrier)
                   (case stage
                     (:primary
                      (member key '(2004 :kitty :modify-other-keys)))
                     (:screen-preflight
                      (eql key 1049))
                     (:screen-confirmation
                      (or (member key '(1049 7 25 2026 :kitty))
                          (member key *terminal-state-mouse-tracking-modes*)
                          (member key *terminal-state-mouse-encoding-modes*)))
                     ((:canceled :discard :expired)
                      t))))))))

(defmethod terminal--handle-state-report ((terminal stream-terminal) body &key defer-barrier-p)
  "Apply one solicited report, unless DEFER-BARRIER-P defers its DA reply."
  (when (terminal--state-report-p terminal body)
    (let ((state (stream-terminal-state terminal)))
      (multiple-value-bind (key value) (terminal--state-report-key body)
        (if (eq key ':barrier)
            (if defer-barrier-p ':barrier (terminal--finish-batch terminal))
            (progn
              (unless (assoc key (terminal-state-reports state))
                (push (cons key value) (terminal-state-reports state)))
              ':ignore))))))

(defun terminal--active-screen-state (terminal)
  "Return the active screen state of TERMINAL, or NIL if it cannot be painted."
  (let ((state (and (typep terminal 'stream-terminal) (stream-terminal-state terminal))))
    (when (and state (eq (terminal-state-screen-status state) ':active))
      state)))

(defun terminal--frame-mode-value (terminal mode)
  "Register the inverse for painter MODE and return its reported value if usable."
  (let* ((state (terminal--active-screen-state terminal))
         (value (when state (rest (assoc mode (terminal-state-screen-reports state))))))
    (when (and (member value '(1 2)) (not (and (= mode 2026) (= value 1))))
      (terminal--save-inverse terminal mode (terminal--dec-mode mode (= value 1)) :screen-p t)
      value)))
