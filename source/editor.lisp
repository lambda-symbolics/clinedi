(in-package #:clinedi)

;;;; -- Incremental Line Editor --

(defparameter *default-history-limit* 10000
  "Default number of entries retained by a line editor.")

(defparameter *default-word-delimiters*
  '(#\- #\_ #\/ #\. #\:)
  "Characters that separate words in word-delimiter mode by default.")

(defun line-editor--word-delimiters-p (value)
  "Return true when VALUE is a proper list of characters."
  (and (listp value)
       (every #'characterp value)))

(defclass line-editor ()
  ((text
    :initarg       :text
    :reader        line-editor-text
    :type          string
    :documentation "Editable text owned by this editor.")
   (cursor
    :initarg       :cursor
    :reader        line-editor-cursor
    :type          integer
    :documentation "Grapheme boundary in TEXT at which editing occurs.")
   (keymap
    :initarg       :keymap
    :initform      (default-line-editor-keymap)
    :reader        line-editor-keymap
    :type          keymap
    :documentation "Programmable event-to-command mappings for this editor.")
   (auto-pair-p
    :initarg       :auto-pair-p
    :initform      nil
    :reader        line-editor-auto-pair-p
    :type          boolean
    :documentation "Whether typed braces insert their matching closing braces.")
   (word-delimiter-mode-p
    :initarg  :word-delimiter-mode-p
    :initform nil
    :reader   line-editor-word-delimiter-mode-p
    :type     boolean
    :documentation
    "Whether configured delimiters separate words for movement and deletion.")
   (word-delimiters
    :initarg  :word-delimiters
    :initform (copy-list *default-word-delimiters*)
    :reader   line-editor-word-delimiters
    :type     (satisfies line-editor--word-delimiters-p)
    :documentation
    "Characters treated as word separators in word-delimiter mode.")
   (history
    :initarg :history
    :type    vector
    :documentation
    "Adjustable vector of entries ordered from oldest to newest.")
   (history-limit
    :initarg       :history-limit
    :reader        line-editor-history-limit
    :type          integer
    :documentation "Maximum number of retained history entries.")
   (history-character-limit
    :initarg       :history-character-limit
    :initform      nil
    :reader        line-editor-history-character-limit
    :type          (or null (integer 1))
    :documentation "Maximum characters retained history entries hold together, or NIL.")
   (history-older-function
    :initarg  :history-older-function
    :initform nil
    :accessor line-editor-history-older-function
    :type     (or null function)
    :documentation
    "Optional function of the absolute resident start returning the entries just older
than it, oldest first, or NIL when none remain.")
   (history-newer-function
    :initarg  :history-newer-function
    :initform nil
    :accessor line-editor-history-newer-function
    :type     (or null function)
    :documentation
    "Optional function of the absolute resident end returning the entries just newer
than it, oldest first, or NIL when none remain.")
   (history-offset
    :initarg       :history-offset
    :initform      0
    :reader        line-editor-history-offset
    :type          (integer 0 *)
    :documentation "Absolute index of the oldest resident history entry.")
   (history-extended-p
    :initform      nil
    :documentation
    "Whether traversal moved the resident window away from the newest entries.")
   (history-match-function
    :initarg  :history-match-function
    :initform nil
    :reader   line-editor-history-match-function
    :type     (or null function)
    :documentation
    "Optional function of draft and entry used to filter history traversal.")
   (history-index
    :initform nil
    :documentation
    "Current HISTORY index, or NIL when the editor is not navigating history.")
   (history-stash
    :initform nil
    :documentation
    "Draft saved as the fixed query when history navigation begins.")
   (history-stash-cursor
    :initform nil
    :documentation
    "Cursor saved with HISTORY-STASH, or NIL outside history traversal.")
   (vertical-column
    :initform nil
    :documentation
    "Preferred terminal cell column during repeated vertical movement."))
  (:documentation
   "Portable editable-line state driven by semantic input events."))


;;;; -- State Helpers --

(defun line-editor--normalize-cursor (text cursor)
  "Clamp CURSOR to TEXT and return a complete grapheme boundary."
  (check-type text string)
  (check-type cursor integer)
  (grapheme-boundary-at-or-after
   text
   (min (length text) (max 0 cursor))))

(defun line-editor--history-start (history history-limit character-limit)
  "Return the index of the oldest HISTORY entry kept within the count and character limits.

The newest entry is always kept."
  (let ((length (length history)))
    (loop with characters = 0
          for index from (1- length) downto 0
          for count from 1
          do (incf characters (length (elt history index)))
             (when (and (> count 1)
                        (or (> count history-limit)
                            (and character-limit (> characters character-limit))))
               (return (1+ index)))
          finally (return 0))))

(defun line-editor--make-history (history history-limit &optional character-limit)
  "Copy the newest HISTORY entries within the limits into an adjustable vector."
  (check-type history sequence)
  (let* ((length (length history))
         (start  (line-editor--history-start history history-limit character-limit))
         (copy   (make-array (max 1 (- length start))
                             :adjustable   t
                             :fill-pointer 0)))
    (loop for index from start below length
          for entry = (elt history index)
          do (check-type entry string)
             (vector-push-extend (copy-seq entry) copy))
    copy))

(defun line-editor--history-prefix-length (history history-limit character-limit)
  "Return how many oldest entries fit in a bounded navigation window."
  (loop with characters = 0
        for index from 0 below (length history)
        for count from 1
        do (incf characters (length (aref history index)))
           (when (and (> count 1)
                      (or (> count history-limit)
                          (and character-limit (> characters character-limit))))
             (return (1- count)))
        finally (return (length history))))

(defun line-editor--trim-history (editor)
  "Drop EDITOR's oldest history entries beyond its count and character limits."
  (let* ((history (slot-value editor 'history))
         (start   (line-editor--history-start history
                                              (line-editor-history-limit editor)
                                              (line-editor-history-character-limit editor))))
    (when (plusp start)
      (replace history history :start2 start)
      (fill history nil :start (- (length history) start))
      (setf (fill-pointer history) (- (length history) start))
      (incf (slot-value editor 'history-offset) start)))
  (setf (slot-value editor 'history-extended-p) nil)
  nil)

(defun line-editor--history-load-older (editor)
  "Replace EDITOR's window with the nearest bounded entries before its start."
  (let ((function (line-editor-history-older-function editor)))
    (if (null function)
        0
        (let* ((offset (line-editor-history-offset editor))
               (page   (funcall function offset)))
          (check-type page list)
          (if (null page)
              0
              (let* ((bounded (line-editor--make-history
                               page
                               (line-editor-history-limit editor)
                               (line-editor-history-character-limit editor)))
                     (start   (- offset (length bounded))))
                (setf (slot-value editor 'history) bounded
                      (slot-value editor 'history-offset) start
                      (slot-value editor 'history-index) nil
                      (slot-value editor 'history-extended-p) t)
                (length bounded)))))))

(defun line-editor--history-load-newer (editor &key navigation-p)
  "Advance EDITOR's bounded window without skipping entries during navigation."
  (let ((function (line-editor-history-newer-function editor)))
    (if (null function)
        0
        (let* ((history (slot-value editor 'history))
               (end     (+ (line-editor-history-offset editor) (length history)))
               (page    (funcall function end)))
          (check-type page list)
          (if (null page)
              0
              (let* ((entries (coerce page 'vector))
                     (count   (if navigation-p
                                  (line-editor--history-prefix-length
                                   entries
                                   (line-editor-history-limit editor)
                                   (line-editor-history-character-limit editor))
                                  (length entries)))
                     (bounded (line-editor--make-history
                               (concatenate 'vector history (subseq entries 0 count))
                               (line-editor-history-limit editor)
                               (line-editor-history-character-limit editor))))
                (setf (slot-value editor 'history) bounded
                      (slot-value editor 'history-offset) (- (+ end count) (length bounded))
                      (slot-value editor 'history-index)
                      (and navigation-p (- (length bounded) count 1))
                      (slot-value editor 'history-extended-p) t)
                count))))))

(defun line-editor--leave-history (editor)
  "Restore EDITOR's newest window, then leave traversal and discard its saved draft."
  (let ((history     (slot-value editor 'history))
        (offset      (line-editor-history-offset editor))
        (index       (slot-value editor 'history-index))
        (extended-p  (slot-value editor 'history-extended-p))
        (completed-p nil))
    (unwind-protect
         (progn
           (when extended-p
             (loop while (plusp (line-editor--history-load-newer editor)))
             (line-editor--trim-history editor))
           (setf (slot-value editor 'history-index) nil
                 (slot-value editor 'history-stash) nil
                 (slot-value editor 'history-stash-cursor) nil
                 completed-p t))
      (unless completed-p
        (setf (slot-value editor 'history) history
              (slot-value editor 'history-offset) offset
              (slot-value editor 'history-index) index
              (slot-value editor 'history-extended-p) extended-p))))
  nil)

(defun line-editor--set-state (editor text cursor &key leave-history-p)
  "Replace EDITOR's TEXT and CURSOR, optionally leaving history traversal."
  (check-type editor line-editor)
  (check-type text string)
  (when leave-history-p
    (line-editor--leave-history editor))
  (let ((owned-text (copy-seq text)))
    (setf (slot-value editor 'text) owned-text
          (slot-value editor 'cursor)
          (line-editor--normalize-cursor owned-text cursor)
          (slot-value editor 'vertical-column) nil))
  editor)

(defun line-editor--set-cursor (editor cursor)
  "Move EDITOR to CURSOR and end any repeated vertical movement."
  (setf (slot-value editor 'cursor)
        (line-editor--normalize-cursor (line-editor-text editor) cursor)
        (slot-value editor 'vertical-column) nil)
  editor)

(defun line-editor--insert (editor inserted-text)
  "Insert INSERTED-TEXT at EDITOR's cursor."
  (check-type inserted-text string)
  (let* ((text       (line-editor-text editor))
         (cursor     (line-editor-cursor editor))
         (new-text   (concatenate 'string
                                  (subseq text 0 cursor)
                                  inserted-text
                                  (subseq text cursor)))
         (new-cursor (+ cursor (length inserted-text))))
    (line-editor--set-state editor new-text new-cursor
                            :leave-history-p t))
  nil)

(defun line-editor--closing-brace (character)
  "Return the closing brace matching CHARACTER, or NIL."
  (case character
    (#\(
     #\))
    (#\[
     #\])
    (#\{
     #\})))

(defun line-editor--escaped-p (text index)
  "Return true when an odd run of backslashes precedes INDEX in TEXT."
  (oddp (loop for position downfrom (1- index) to 0
              while (char= (char text position) #\\)
              count t)))

(defun line-editor--insert-paired-burst (editor inserted-text)
  "Build the prefix and pending closers in typing order, then commit once."
  (let* ((text    (line-editor-text editor))
         (suffix  (line-editor-cursor editor))
         (prefix  (make-array (+ (length text) (* 2 (length inserted-text)))
                              :element-type 'character :fill-pointer suffix))
         (pending nil)
         (cluster (grapheme-previous-boundary text suffix)))
    (replace prefix text :end2 suffix)
    (labels ((peek-right ()
               (or (first pending)
                   (and (< suffix (length text)) (char text suffix))))

             (skip-right ()
               (if pending (pop pending) (incf suffix)))

             (extends-p (index)
               (and (plusp index)
                    (unicode--grapheme-no-break-p prefix
                                                  :cluster-start  cluster
                                                  :previous-index (1- index)
                                                  :current-index  index)))

             (finish-cluster ()
               ;; A typed span may join the suffix, e.g. a closer followed
               ;; by a combining mark. Advance before processing the next key.
               (loop for right = (peek-right)
                     while right
                     do (if (extends-p (vector-push right prefix))
                            (skip-right)
                            (progn (vector-pop prefix) (return))))))
      (unicode--call-with-cell-locale
       (lambda ()
         (loop for character across inserted-text
               for brace-p = (find character "()[]{}")
               do (when brace-p
                    (finish-cluster)
                    (unless (line-editor--escaped-p prefix (length prefix))
                      (let ((closing (line-editor--closing-brace character)))
                        (cond (closing
                               (push closing pending))
                              ((eql character (peek-right))
                               (skip-right))))))
                  (let ((index (vector-push character prefix)))
                    (unless (extends-p index)
                      (setf cluster index)))
                  (when brace-p
                    (finish-cluster))))))
    (line-editor--set-state editor
                            (concatenate 'string prefix pending (subseq text suffix))
                            (length prefix) :leave-history-p t)))

(defun line-editor--insert-typed-text (editor inserted-text)
  "Insert typed text, including coalesced key bursts, with optional brace pairing."
  (if (and (line-editor-auto-pair-p editor)
           (some (lambda (character) (find character "()[]{}")) inserted-text))
      (line-editor--insert-paired-burst editor inserted-text)
      (line-editor--insert editor inserted-text))
  nil)

(defun line-editor--delete-backward-pair (editor)
  "Delete an empty brace pair around the cursor, or the preceding grapheme."
  (let* ((text    (line-editor-text editor))
         (cursor  (line-editor-cursor editor))
         (closing (and (plusp cursor)
                       (line-editor--closing-brace (char text (1- cursor))))))
    (when (and (line-editor-auto-pair-p editor)
               closing
               (< cursor (length text))
               (char= closing (char text cursor))
               (not (line-editor--escaped-p text (1- cursor))))
      (line-editor--delete-forward editor))
    (line-editor--delete-backward editor))
  nil)

(defun line-editor--delete-backward (editor)
  "Delete the complete grapheme before EDITOR's cursor."
  (let ((text   (line-editor-text editor))
        (cursor (line-editor-cursor editor)))
    (if (zerop cursor)
        (line-editor--leave-history editor)
        (let ((start (grapheme-previous-boundary text cursor)))
          (line-editor--set-state
           editor
           (concatenate 'string
                        (subseq text 0 start)
                        (subseq text cursor))
           start
           :leave-history-p t))))
  nil)

(defun line-editor--delete-forward (editor)
  "Delete the complete grapheme at EDITOR's cursor."
  (let ((text   (line-editor-text editor))
        (cursor (line-editor-cursor editor)))
    (if (>= cursor (length text))
        (line-editor--leave-history editor)
        (let ((end (grapheme-next-boundary text cursor)))
          (line-editor--set-state
           editor
           (concatenate 'string
                        (subseq text 0 cursor)
                        (subseq text end))
           cursor
           :leave-history-p t))))
  nil)

(defun line-editor--whitespace-character-p (character)
  "Return true when CHARACTER is standard line-editor whitespace."
  (case character
    ((#\Space #\Tab #\Newline #\Return #\Page)
     t)
    (otherwise
     nil)))

(defun line-editor--word-delimiter-character-p (editor character)
  "Return true when CHARACTER is one of EDITOR's word delimiters."
  (member character (line-editor-word-delimiters editor) :test #'char=))

(defun line-editor--word-separator-p (editor character)
  "Return whether CHARACTER separates words in EDITOR's active editing mode."
  (or (line-editor--whitespace-character-p character)
      (and (line-editor-word-delimiter-mode-p editor)
           (line-editor--word-delimiter-character-p editor character))))

(defun line-editor--word-start (editor)
  "Return the grapheme boundary at the start of the word before EDITOR's cursor."
  (let ((text   (line-editor-text editor))
        (cursor (line-editor-cursor editor)))
    ;; Retain the last word start across trailing separators.
    (loop with start = 0
          with between-words-p = t
          for index = 0 then (grapheme-next-boundary text index)
          while (< index cursor)
          do (cond
               ((line-editor--word-separator-p editor (char text index))
                (setf between-words-p t))
               (between-words-p
                (setf start index
                      between-words-p nil)))
          finally (return start))))

(defun line-editor--word-end (editor)
  "Return the grapheme boundary at the end of the word after EDITOR's cursor."
  (let ((text   (line-editor-text editor))
        (cursor (line-editor-cursor editor)))
    (labels ((next-boundary ()
               (grapheme-next-boundary text cursor)))
      (loop while (< cursor (length text))
            while (line-editor--word-separator-p editor (char text cursor))
            do (setf cursor (next-boundary)))
      (loop while (< cursor (length text))
            while (not (line-editor--word-separator-p editor (char text cursor)))
            do (setf cursor (next-boundary)))
      cursor)))

(defun line-editor--kill-to-start (editor)
  "Delete EDITOR's text before its cursor and move to the start."
  (line-editor--set-state editor
                          (subseq (line-editor-text editor)
                                  (line-editor-cursor editor))
                          0
                          :leave-history-p t)
  nil)

(defun line-editor--kill-to-end (editor)
  "Delete EDITOR's text after its cursor."
  (line-editor--set-state editor
                          (subseq (line-editor-text editor)
                                  0
                                  (line-editor-cursor editor))
                          (line-editor-cursor editor)
                          :leave-history-p t)
  nil)

(defun line-editor--kill-word (editor)
  "Delete separators and the word immediately before EDITOR's cursor."
  (let* ((text   (line-editor-text editor))
         (cursor (line-editor-cursor editor))
         (start  (line-editor--word-start editor)))
    (line-editor--set-state
     editor
     (concatenate 'string
                  (subseq text 0 start)
                  (subseq text cursor))
     start
     :leave-history-p t))
  nil)

(defun line-editor--kill-word-right (editor)
  "Delete separators and the word immediately after EDITOR's cursor."
  (let* ((text   (line-editor-text editor))
         (cursor (line-editor-cursor editor))
         (end    (line-editor--word-end editor)))
    (line-editor--set-state
     editor
     (concatenate 'string
                  (subseq text 0 cursor)
                  (subseq text end))
     cursor
     :leave-history-p t))
  nil)

(defun line-editor--history-entry-matches-p (editor query entry)
  "True when ENTRY is eligible for EDITOR's fixed history QUERY."
  (let ((function (line-editor-history-match-function editor)))
    (or (zerop (length query))
        (null function)
        (not (null (funcall function query entry))))))

(defun line-editor--history-matching-index (editor query &key start direction)
  "Find a history entry matching QUERY from START in DIRECTION."
  (let ((history (slot-value editor 'history)))
    (loop for index = start then (+ index direction)
          while (and (<= 0 index) (< index (length history)))
          when (line-editor--history-entry-matches-p
                editor query (aref history index))
            return index)))

(defun line-editor--history-previous (editor)
  "Recall the next older match without changing the selection on a failed search."
  (let* ((history    (slot-value editor 'history))
         (offset     (line-editor-history-offset editor))
         (index      (slot-value editor 'history-index))
         (extended-p (slot-value editor 'history-extended-p))
         (query      (if index
                         (slot-value editor 'history-stash)
                         (line-editor-text editor)))
         (matched-p  nil))
    (unwind-protect
         (let ((match (line-editor--history-matching-index
                       editor query
                       :start     (if index (1- index) (1- (length history)))
                       :direction -1)))
           (loop until match
                 do (let ((loaded (line-editor--history-load-older editor)))
                      (when (zerop loaded)
                        (return))
                      (setf match (line-editor--history-matching-index
                                   editor query :start (1- loaded) :direction -1))))
           (when match
             (unless index
               (setf (slot-value editor 'history-stash) (copy-seq query)
                     (slot-value editor 'history-stash-cursor)
                     (line-editor-cursor editor)))
             (let ((entry (aref (slot-value editor 'history) match)))
               (setf (slot-value editor 'history-index) match)
               (line-editor--set-state editor entry (length entry)))
             (setf matched-p t)))
      (unless matched-p
        (setf (slot-value editor 'history) history
              (slot-value editor 'history-offset) offset
              (slot-value editor 'history-index) index
              (slot-value editor 'history-extended-p) extended-p))))
  nil)

(defun line-editor--history-next (editor)
  "Recall the next newer match or restore EDITOR's saved draft and cursor."
  (let ((index (slot-value editor 'history-index)))
    (when index
      (let ((history     (slot-value editor 'history))
            (offset      (line-editor-history-offset editor))
            (extended-p  (slot-value editor 'history-extended-p))
            (draft       (slot-value editor 'history-stash))
            (completed-p nil))
        (unwind-protect
             (let ((next-index
                     (line-editor--history-matching-index
                      editor draft :start (1+ index) :direction 1)))
               (loop until next-index
                     do (let ((loaded (line-editor--history-load-newer
                                       editor :navigation-p t)))
                          (when (zerop loaded)
                            (return))
                          (setf next-index
                                (line-editor--history-matching-index
                                 editor draft
                                 :start     (1+ (slot-value editor 'history-index))
                                 :direction 1))))
               (if next-index
                   (let ((entry (aref (slot-value editor 'history) next-index)))
                     (setf (slot-value editor 'history-index) next-index)
                     (line-editor--set-state editor entry (length entry)))
                   (let ((cursor (slot-value editor 'history-stash-cursor)))
                     (line-editor--leave-history editor)
                     (line-editor--set-state editor draft cursor)))
               (setf completed-p t))
          (unless completed-p
            (setf (slot-value editor 'history) history
                  (slot-value editor 'history-offset) offset
                  (slot-value editor 'history-index) index
                  (slot-value editor 'history-extended-p) extended-p))))))
  nil)


;;;; -- Public Editor Operations --

(defun make-line-editor (&key
                           (text "")
                           (cursor (length text))
                           (history #())
                           (history-limit *default-history-limit*)
                           history-character-limit
                           history-older-function
                           history-newer-function
                           history-offset
                           history-match-function
                           (keymap (default-line-editor-keymap))
                           (auto-pair-p nil)
                           (word-delimiter-mode-p nil)
                           (word-delimiters *default-word-delimiters*))
  "Create an editor initialized with TEXT, CURSOR, and copied HISTORY.

HISTORY is ordered from oldest to newest. HISTORY-OFFSET is its absolute start
before trimming. HISTORY-MATCH-FUNCTION receives the fixed draft and each
candidate entry; an empty draft traverses every entry. HISTORY-LIMIT and
HISTORY-CHARACTER-LIMIT bound each resident window. An individually oversized
entry is retained alone. HISTORY-OLDER-FUNCTION receives the absolute resident
start and returns the immediately older entries, oldest first.
HISTORY-NEWER-FUNCTION receives the absolute resident end and returns the
immediately newer entries, oldest first. Each callback returns NIL at its end;
provide both to traverse evicted entries in either direction. CURSOR is clamped
to TEXT and advanced when necessary so that it never divides a grapheme.
KEYMAP controls semantic event
dispatch and is retained so callers can update it deliberately.

AUTO-PAIR-P enables pairing for typed parentheses, square brackets, and braces.
Type a closing brace to move over one at the cursor. Backspace between an empty
pair deletes both braces. Paste events insert literal text.

When WORD-DELIMITER-MODE-P is true, WORD-DELIMITERS separate words for Ctrl-Left,
Ctrl-Right and Ctrl-Backspace behavior. WORD-DELIMITERS defaults to hyphen,
underscore, slash, dot, and colon, and is copied into the editor."
  (check-type text string)
  (check-type history-limit (integer 1 *))
  (check-type history-character-limit (or null (integer 1 *)))
  (check-type history-older-function (or null function))
  (check-type history-newer-function (or null function))
  (check-type history-offset (or null (integer 0 *)))
  (check-type history-match-function (or null function))
  (check-type keymap keymap)
  (check-type auto-pair-p boolean)
  (check-type word-delimiter-mode-p boolean)
  (check-type word-delimiters (satisfies line-editor--word-delimiters-p))
  (let* ((owned-text  (copy-seq text))
         (safe-cursor (line-editor--normalize-cursor owned-text cursor)))
    (make-instance 'line-editor
                   :text                    owned-text
                   :cursor                  safe-cursor
                   :keymap                  keymap
                   :auto-pair-p             auto-pair-p
                   :word-delimiter-mode-p   word-delimiter-mode-p
                   :word-delimiters         (copy-list word-delimiters)
                   :history                 (line-editor--make-history
                                             history history-limit history-character-limit)
                   :history-limit           history-limit
                   :history-character-limit history-character-limit
                   :history-older-function  history-older-function
                   :history-newer-function  history-newer-function
                   :history-offset          (+ (or history-offset 0)
                                               (line-editor--history-start
                                                history history-limit history-character-limit))
                   :history-match-function  history-match-function)))

(defun line-editor-create (&key
                             (text "")
                             (cursor (length text))
                             (history #())
                             (history-limit *default-history-limit*)
                             history-character-limit
                             history-older-function
                             history-newer-function
                             history-offset
                             history-match-function
                             (keymap (default-line-editor-keymap))
                             (auto-pair-p nil)
                             (word-delimiter-mode-p nil)
                             (word-delimiters *default-word-delimiters*))
  "Create a line editor through the application-oriented named constructor."
  (make-line-editor :text                    text
                    :cursor                  cursor
                    :history                 history
                    :history-limit           history-limit
                    :history-character-limit history-character-limit
                    :history-older-function  history-older-function
                    :history-newer-function  history-newer-function
                    :history-offset          history-offset
                    :history-match-function  history-match-function
                    :keymap                  keymap
                    :auto-pair-p             auto-pair-p
                    :word-delimiter-mode-p   word-delimiter-mode-p
                    :word-delimiters         word-delimiters))

(defun line-editor-history (editor)
  "Return a detached oldest-to-newest snapshot of EDITOR's history."
  (check-type editor line-editor)
  (line-editor--make-history (slot-value editor 'history)
                             (line-editor-history-limit editor)
                             (line-editor-history-character-limit editor)))

(defun line-editor-set-text (editor text &key (cursor (length text)))
  "Replace EDITOR's text, place its cursor, and leave history traversal."
  (line-editor--set-state editor text cursor :leave-history-p t))

(defun line-editor-clear (editor)
  "Clear EDITOR's text and leave history traversal."
  (line-editor--set-state editor "" 0 :leave-history-p t))

(defun line-editor-add-history (editor text)
  "Append non-empty TEXT to EDITOR's history unless it repeats the newest entry."
  (check-type editor line-editor)
  (check-type text string)
  (line-editor--leave-history editor)
  (line-editor--trim-history editor)
  (let ((history (slot-value editor 'history)))
    (when (and (plusp (length text))
               (or (zerop (length history))
                   (not (string= text
                                 (aref history (1- (length history)))))))
      (vector-push-extend (copy-seq text) history)))
  (line-editor--trim-history editor)
  editor)

(defun line-editor-toggle-word-delimiter-mode (editor)
  "Toggle word-delimiter mode in EDITOR and return its new state."
  (check-type editor line-editor)
  (setf (slot-value editor 'word-delimiter-mode-p)
        (not (line-editor-word-delimiter-mode-p editor)))
  (line-editor-word-delimiter-mode-p editor))

(defun line-editor--text-event-p (event kind)
  "Return true when EVENT carries one string for compound event KIND."
  (and (consp event)
       (eq (first event) kind)
       (consp (rest event))
       (null (rest (rest event)))
       (stringp (second event))))

(defun line-editor--require-event-text (event kind)
  "Return the text carried by EVENT, requiring compound event KIND."
  (unless (line-editor--text-event-p event kind)
    (error 'line-editor-event-error :event event :kind kind))
  (second event))

(defun line-editor--continue-action ()
  "Return the standard action for an editing command that remains active."
  (values :continue nil))

(defun line-editor-command-for-event (editor event)
  "Return EDITOR's command for EVENT and whether a binding was found.

Exact compound-event bindings take precedence over bindings for their event
head. The editor's keymap parent chain supplies fallback bindings."
  (check-type editor line-editor)
  (keymap-lookup (line-editor-keymap editor) event))

(defun line-editor-execute-command (editor command event)
  "Execute COMMAND for original EVENT in EDITOR and return action and payload.

Standard keyword commands implement Clinedi editing behavior. A function or a
non-keyword fbound symbol is called with EDITOR and EVENT and controls both
return values. NIL and :IGNORED are no-op commands returning :IGNORED."
  (check-type editor line-editor)
  (check-type command (or function symbol))
  (cond
    ((null command)
     (values :ignored nil))
    ((functionp command)
     (funcall command editor event))
    ((and (symbolp command)
          (not (keywordp command)))
     (funcall command editor event))
    ((keywordp command)
     (ecase command
       (:insert
        (line-editor--insert-typed-text
         editor (line-editor--require-event-text event :insert))
        (line-editor--continue-action))
       (:paste
        (line-editor--insert
         editor (line-editor--require-event-text event :paste))
        (line-editor--continue-action))
       (:insert-newline
        (line-editor--insert editor (string #\newline))
        (line-editor--continue-action))
       (:line
        (line-editor-set-text
         editor (line-editor--require-event-text event :line))
        (line-editor-execute-command editor :submit event))
       (:left
        (when (plusp (line-editor-cursor editor))
          (line-editor--set-cursor
           editor
           (grapheme-previous-boundary
            (line-editor-text editor)
            (line-editor-cursor editor))))
        (line-editor--continue-action))
       (:right
        (when (< (line-editor-cursor editor)
                 (length (line-editor-text editor)))
          (line-editor--set-cursor
           editor
           (grapheme-next-boundary
            (line-editor-text editor)
            (line-editor-cursor editor))))
        (line-editor--continue-action))
       (:word-left
        (line-editor--set-cursor editor (line-editor--word-start editor))
        (line-editor--continue-action))
       (:word-right
        (line-editor--set-cursor editor (line-editor--word-end editor))
        (line-editor--continue-action))
       (:toggle-word-delimiter-mode
        (line-editor-toggle-word-delimiter-mode editor)
        (line-editor--continue-action))
       (:home
        (line-editor--set-cursor editor 0)
        (line-editor--continue-action))
       (:end
        (line-editor--set-cursor editor (length (line-editor-text editor)))
        (line-editor--continue-action))
       (:backspace
        (line-editor--delete-backward-pair editor)
        (line-editor--continue-action))
       (:delete
        (line-editor--delete-forward editor)
        (line-editor--continue-action))
       (:history-previous
        (line-editor--history-previous editor)
        (line-editor--continue-action))
       (:history-next
        (line-editor--history-next editor)
        (line-editor--continue-action))
       (:kill-to-end
        (line-editor--kill-to-end editor)
        (line-editor--continue-action))
       (:kill-line
        (line-editor--kill-to-start editor)
        (line-editor--continue-action))
       (:kill-word
        (line-editor--kill-word editor)
        (line-editor--continue-action))
       (:kill-word-right
        (line-editor--kill-word-right editor)
        (line-editor--continue-action))
       (:complete
        (values :complete nil))
       (:complete-previous
        (values :complete-previous nil))
       (:up
        (values :up nil))
       (:down
        (values :down nil))
       (:submit
        (let ((submitted (copy-seq (line-editor-text editor))))
          (line-editor-add-history editor submitted)
          (line-editor-clear editor)
          (values :submit submitted)))
       (:interrupt
        (values :interrupt nil))
       (:end-of-input
        (cond
          ((zerop (length (line-editor-text editor)))
           (values :end-of-input nil))
          ((< (line-editor-cursor editor)
              (length (line-editor-text editor)))
           (line-editor--delete-forward editor)
           (line-editor--continue-action))
          (t
           (line-editor--continue-action))))
       (:stream-end
        (values :end-of-input nil))
       (:escape
        (values :escape nil))
       (:clear-screen
        (values :clear-screen nil))
       ((:ignore :ignored)
        (values :ignored nil))))))

(defun line-editor-handle-event (editor event)
  "Resolve and apply semantic EVENT, returning an action and optional payload.

Editing commands return (VALUES :CONTINUE NIL). Submission returns the full
line as its payload and clears the buffer. UI commands such as completion are
returned to the caller without modifying the buffer. :UP and :DOWN support
layout-aware vertical movement. :END-OF-INPUT applies Ctrl-D semantics, while
:STREAM-END returns the :END-OF-INPUT action without clearing buffered text."
  (check-type editor line-editor)
  (line-editor-execute-command
   editor (line-editor-command-for-event editor event) event))

(defun line-editor-render (editor &key suggestion)
  "Return EDITOR's display text and its cursor's terminal cell offset.

When SUGGESTION is a string and the cursor is at the end, append it as an
unaccepted display suffix.  The suggestion does not affect editor state or
the returned cursor offset."
  (check-type editor line-editor)
  (when suggestion
    (check-type suggestion string))
  (let* ((text    (line-editor-text editor))
         (cursor  (line-editor-cursor editor))
         (display (if (and suggestion (= cursor (length text)))
                      (concatenate 'string text suggestion)
                      (copy-seq text))))
    (values display (text-cell-width text :end cursor))))


;;;; -- Conditions --

(define-condition line-editor-event-error (error)
  ((event
    :initarg       :event
    :reader        line-editor-event-error-event
    :documentation "The malformed event.")
   (kind
    :initarg       :kind
    :reader        line-editor-event-error-kind
    :documentation "The compound event kind the command required, such as :INSERT."))
  (:report
   (lambda (condition stream)
     (format stream "Line editor event ~S is not a ~S event carrying one string."
             (line-editor-event-error-event condition)
             (line-editor-event-error-kind condition))))
  (:documentation "A command that needs a compound text event received another event."))
