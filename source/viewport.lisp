;;;; -- Transcript viewport --

(in-package #:clinedi)

(defstruct (viewport-chunk
            (:constructor %make-viewport-chunk
                (text display regions tag &optional layout-function (source-characters 0)))
            (:copier nil))
  "One appended transcript chunk with optional source-backed layout."
  (text "" :type string :read-only t)
  (display "" :type string :read-only t)
  (regions nil :type sequence :read-only t)
  (tag nil)
  (layout-function nil :type (or null function) :read-only t)
  (source-characters 0 :type (integer 0) :read-only t)
  (weight 0 :type (integer 0))
  (owned-p nil :type boolean))

(defstruct (viewport-row
            (:constructor %make-viewport-row (display chunk offset length))
            (:copier nil))
  "One wrapped display row anchored to the plain characters of its chunk.

CHUNK is the chunk's number in transcript order. OFFSET and
LENGTH locate the row's plain characters inside it."
  (display "" :type string :read-only t)
  (chunk 0 :type integer :read-only t)
  (offset 0 :type (integer 0) :read-only t)
  (length 0 :type (integer 0) :read-only t))

(defclass transcript-viewport ()
  ((chunks
    :initform      (make-array 0 :adjustable t :fill-pointer 0)
    :accessor      transcript-viewport--chunks
    :documentation "Resident unwrapped chunks in append order.")
   (rows
    :initform      (make-array 0 :adjustable t :fill-pointer 0)
    :accessor      transcript-viewport--rows
    :documentation "Wrapped rows of the resident chunks at the current width.")
   (chunk-base
    :initform      0
    :accessor      transcript-viewport--chunk-base
    :documentation "The number of the oldest resident chunk.")
   (evicted-count
    :initform      0
    :reader        transcript-viewport-evicted-count
    :documentation "The number of chunks evicted from either edge.")
   (row-base
    :initform      0
    :accessor      transcript-viewport--row-base
    :documentation "How many rows eviction has removed from the front.")
   (weight
    :initform      0
    :accessor      transcript-viewport--weight
    :documentation "Characters of text, display and wrapped rows the resident chunks hold.")
   (character-limit
    :initarg       :character-limit
    :initform      nil
    :reader        transcript-viewport-character-limit
    :documentation "The most resident characters before the oldest chunks are evicted, or NIL.")
   (evict-function
    :initarg       :evict-function
    :initform      nil
    :reader        transcript-viewport-evict-function
    :documentation "A function called with each tag evicted from the older edge, or NIL.")
   (width
    :initarg       :width
    :reader        transcript-viewport-width
    :documentation "The column count the rows are wrapped to.")
   (top
    :initform      nil
    :accessor      transcript-viewport-top
    :documentation "The first visible row, or NIL to follow the newest output.")
   (height
    :initform      1
    :reader        transcript-viewport-height
    :documentation "The row count of the last layout.")
   (maximum-top
    :initform      0
    :reader        transcript-viewport-maximum-top
    :documentation "The largest first row the last layout allowed.")
   (selection-anchor
    :initform      nil
    :accessor      transcript-viewport--selection-anchor
    :documentation "Where the selection began, as (CHUNK . INDEX), or NIL without one.")
   (selection-head
    :initform      nil
    :accessor      transcript-viewport--selection-head
    :documentation "Where the selection reaches now, as (CHUNK . INDEX), or NIL without one."))
  (:documentation
   "A scrollable transcript of appended plain and styled text.

Chunks are kept unwrapped and every wrapped row remembers the characters it
shows, so a width change reflows the transcript while keeping the same first
visible line, and a screen position maps back to a character and its click
region. With a character limit, the oldest chunks are evicted once the
resident text, displays and rows exceed it; the application keeps the full
history and is told each evicted chunk's tag."))

(defun make-transcript-viewport (&key (width 80) character-limit evict-function)
  "Return an empty transcript viewport wrapping to WIDTH columns.

CHARACTER-LIMIT bounds the characters resident chunks may hold; the newest
chunk always stays. EVICT-FUNCTION receives the tag of each evicted chunk."
  (check-type width (integer 1))
  (check-type character-limit (or null (integer 1)))
  (check-type evict-function (or null function))
  (make-instance 'transcript-viewport :width           width
                                      :character-limit character-limit
                                      :evict-function  evict-function))

(defun transcript-viewport-row-count (viewport)
  "Return the number of resident wrapped rows in VIEWPORT."
  (length (transcript-viewport--rows viewport)))

(defun transcript-viewport-row-display (viewport index)
  "Return the trusted styled display of VIEWPORT's wrapped row INDEX.

A row the selection covers shows its plain characters, the selected ones in
reverse video."
  (let ((row (aref (transcript-viewport--rows viewport) index)))
    (multiple-value-bind (from to) (viewport--row-selection viewport row)
      (if from
          (let ((text (transcript-viewport-row-text viewport index))
                (base (viewport-row-offset row)))
            (format nil "~A~c[7m~A~c[27m~A"
                    (subseq text 0 (- from base))
                    *escape-character*
                    (subseq text (- from base) (- to base))
                    *escape-character*
                    (subseq text (- to base))))
          (viewport-row-display row)))))

(defun transcript-viewport-row-text (viewport index)
  "Return the plain characters VIEWPORT's wrapped row INDEX shows."
  (let* ((row   (aref (transcript-viewport--rows viewport) index))
         (start (viewport-row-offset row)))
    (subseq (viewport-chunk-text (viewport--row-chunk viewport row))
            start
            (+ start (viewport-row-length row)))))

(defun transcript-viewport-chunk-count (viewport)
  "Return the number of resident chunks in VIEWPORT."
  (length (transcript-viewport--chunks viewport)))

(defun transcript-viewport-chunk-text (viewport index)
  "Return the plain text of VIEWPORT's resident chunk INDEX, oldest first."
  (let ((chunk (aref (transcript-viewport--chunks viewport) index)))
    (viewport--expose-text chunk)))

(defun transcript-viewport-chunk-tag (viewport index)
  "Return the tag of resident chunk INDEX in VIEWPORT, oldest first."
  (viewport-chunk-tag (aref (transcript-viewport--chunks viewport) index)))

(defun transcript-viewport-resident-characters (viewport)
  "Return the characters VIEWPORT's resident chunks hold, rows included."
  (transcript-viewport--weight viewport))

(defun transcript-viewport-last-tag (viewport)
  "Return the tag of VIEWPORT's newest chunk, or NIL when it has none."
  (let ((chunks (transcript-viewport--chunks viewport)))
    (and (plusp (length chunks))
         (viewport-chunk-tag (aref chunks (1- (length chunks)))))))

(defun (setf transcript-viewport-last-tag) (tag viewport)
  "Replace the tag of VIEWPORT's newest chunk with TAG and return TAG.

An empty VIEWPORT has no chunk to tag and is left unchanged."
  (let ((chunks (transcript-viewport--chunks viewport)))
    (when (plusp (length chunks))
      (setf (viewport-chunk-tag (aref chunks (1- (length chunks)))) tag))
    tag))

(defun transcript-viewport-following-p (viewport)
  "Return true when VIEWPORT follows its newest output."
  (null (transcript-viewport-top viewport)))

(defun transcript-viewport-append (viewport text display
                                   &key regions tag layout-function (source-characters 0))
  "Append TEXT, styled DISPLAY, and click REGIONS to VIEWPORT.

DISPLAY presents exactly TEXT's visible characters; REGIONS contains
(START END ACTION) ranges. TAG identifies the chunk for replacement/eviction.
LAYOUT-FUNCTION, when supplied, returns fresh TEXT, DISPLAY and REGIONS for a
new width. Initial TEXT and DISPLAY already use the viewport width. Count
characters retained by its source in SOURCE-CHARACTERS for bounded eviction.
A final newline ends the chunk rather than adding an empty row."
  (check-type layout-function (or null function))
  (check-type source-characters (integer 0))
  (when (plusp (length text))
    (let* ((chunks (transcript-viewport--chunks viewport))
           (index  (+ (transcript-viewport--chunk-base viewport) (length chunks)))
           (chunk  (%make-viewport-chunk text display regions tag layout-function source-characters))
           (rows   (viewport--wrap-chunk chunk index (transcript-viewport-width viewport))))
      (vector-push-extend chunk chunks)
      (dolist (row rows)
        (vector-push-extend row (transcript-viewport--rows viewport)))
      (setf (viewport-chunk-weight chunk) (viewport--chunk-weight chunk rows))
      (incf (transcript-viewport--weight viewport) (viewport-chunk-weight chunk))
      (viewport--evict viewport)))
  viewport)

(defun transcript-viewport-prepend (viewport prefix &key (extra-rows 0))
  "Copy PREFIX's resident chunks before VIEWPORT, keeping the first visible row if retained.

Use VIEWPORT's width, laying out source-backed prefix chunks again only if the
widths differ. Keep the oldest chunk even if it alone exceeds the character
limit. If the next chunk would exceed the limit, discard it and the entire
newer suffix. Return VIEWPORT, the retained prefix tags, and the discarded
chunk tags, both lists oldest first. Do not call the front-eviction callback.
EXTRA-ROWS has the same meaning as for TRANSCRIPT-VIEWPORT-LAYOUT."
  (check-type extra-rows (integer 0))
  (let* ((prefix-chunks (transcript-viewport--chunks prefix))
         (width         (transcript-viewport-width viewport))
         (same-width    (= width (transcript-viewport-width prefix)))
         (old-base      (transcript-viewport--chunk-base viewport))
         (base          (- old-base (length prefix-chunks)))
         (old-chunks    (transcript-viewport--chunks viewport))
         (old-rows      (transcript-viewport--rows viewport))
         (maximum-top   (transcript-viewport-maximum-top viewport))
         (top           (min (or (transcript-viewport-top viewport) maximum-top) maximum-top))
         (limit         (transcript-viewport-character-limit viewport))
         (chunks        (make-array 0 :adjustable t :fill-pointer 0))
         (rows          (make-array 0 :adjustable t :fill-pointer 0))
         (weight        0)
         (added         nil)
         (discarded     nil))
    (when (zerop (length prefix-chunks))
      (return-from transcript-viewport-prepend (values viewport nil nil)))
    (flet ((keep (chunk)
             (if (or (not limit) (zerop (length chunks))
                     (<= (+ weight (viewport-chunk-weight chunk)) limit))
                 (progn
                   (vector-push-extend chunk chunks)
                   (incf weight (viewport-chunk-weight chunk))
                   t)
                 (progn
                   (push (viewport-chunk-tag chunk) discarded)
                   nil))))
      ;; Publish only after all required prefix layouts succeed.
      (loop for original across prefix-chunks
            for number from base
            do (if discarded
                   (push (viewport-chunk-tag original) discarded)
                   (let* ((chunk      (if same-width (viewport--copy-chunk original)
                                          (viewport--layout-chunk original width)))
                          (chunk-rows (if same-width
                                          (viewport--copy-rows
                                           (transcript-viewport--rows prefix) (- base (transcript-viewport--chunk-base prefix))
                                           :start (viewport--row-bound (transcript-viewport--rows prefix)
                                                                       (+ (transcript-viewport--chunk-base prefix) (- number base)))
                                           :end   (viewport--row-bound (transcript-viewport--rows prefix)
                                                                       (+ (transcript-viewport--chunk-base prefix) (- number base) 1)))
                                          (viewport--wrap-chunk chunk number width))))
                     (unless same-width
                       (setf (viewport-chunk-weight chunk) (viewport--chunk-weight chunk chunk-rows)))
                     (when (keep chunk)
                       (push (viewport-chunk-tag chunk) added)
                       (dolist (row chunk-rows)
                         (vector-push-extend row rows))))))
      (let ((added-rows (length rows))
            (kept       0))
        (loop for chunk across old-chunks
              do (if discarded
                     (push (viewport-chunk-tag chunk) discarded)
                     (when (keep chunk) (incf kept))))
        (loop for row across old-rows
              while (< (viewport-row-chunk row) (+ old-base kept))
              do (vector-push-extend row rows))
        (viewport--retain-selection viewport kept)
        (setf (transcript-viewport--chunks viewport) chunks
              (transcript-viewport--rows viewport) rows
              (transcript-viewport--chunk-base viewport) base
              (transcript-viewport--weight viewport) weight
              (transcript-viewport-top viewport) (and (plusp (length old-rows)) (+ added-rows top)))
        (incf (slot-value viewport 'evicted-count) (length discarded))
        (transcript-viewport-layout viewport (transcript-viewport-height viewport)
                                    :extra-rows extra-rows)))
    (values viewport (nreverse added) (nreverse discarded))))

(defgeneric transcript-viewport-replace
    (viewport tag &key text display regions layout-function source-characters start)
  (:documentation "Replace the resident chunk identified by TAG."))

(defmethod transcript-viewport-replace ((viewport transcript-viewport) tag
                                        &key text display regions layout-function
                                        (source-characters 0) start)
  "Replace the chunk at TAG and return true if TAG is resident.
Unchanged text retains character anchors. Changed text clears selections across
that chunk. Preserve follow mode.

If START is supplied, TEXT, DISPLAY and REGIONS describe only the new suffix.
START is a plain character offset after a newline, or zero. The caller must
provide an independently styled suffix at a reset style boundary. Regions must
be ordered and non-overlapping. Cuts through regions are rejected. Rows before
START are reused. Scrolling inside the changed suffix moves to the first new row."
  (check-type layout-function (or null function))
  (check-type source-characters (integer 0))
  (check-type start (or null (integer 0)))
  (let ((index (position tag (transcript-viewport--chunks viewport)
                         :key #'viewport-chunk-tag :test #'equal)))
    (when index
      (if start
          (viewport--replace-suffix viewport :index index :start start :text text :display display
                                            :regions regions :layout-function layout-function
                                            :source-characters source-characters)
          (nth-value 0
            (viewport--splice-chunks
             viewport :index index :count 1
                      :inserted (vector (%make-viewport-chunk text display regions tag
                                                             layout-function source-characters))))))))

(defgeneric transcript-viewport-splice (viewport tag replacement &key count)
  (:documentation
   "Replace COUNT consecutive chunks starting at TAG with chunks from REPLACEMENT.
COUNT defaults to one. Zero inserts before TAG. REPLACEMENT is a viewport whose
chunks are copied at the destination width, including source callbacks and tags.
Return true and the removed tags in transcript order, or NIL and NIL if TAG is
absent. An empty replacement removes the range. Explicit removals do not invoke
the eviction callback. Normal front eviction applies after insertion.
Preserve follow mode and anchors outside the changed range. Unchanged text in a
one-to-one replacement retains exact character anchors. Source layout failures
leave the destination unchanged."))

(define-condition viewport-splice-range-error (type-error)
  ()
  (:documentation "The splice count exceeds the resident chunks available at the target."))

(defmethod transcript-viewport-splice ((viewport transcript-viewport) tag
                                       (replacement transcript-viewport) &key (count 1))
  "Splice copied chunks from REPLACEMENT at the resident TAG in VIEWPORT."
  (check-type count (integer 0))
  (let* ((chunks (transcript-viewport--chunks viewport))
         (index  (position tag chunks :key #'viewport-chunk-tag :test #'equal)))
    (if index
        (let* ((available  (- (length chunks) index))
               (width      (transcript-viewport-width viewport))
               (same-width (= width (transcript-viewport-width replacement))))
          (unless (<= count available)
            (error 'viewport-splice-range-error :datum count :expected-type `(integer 0 ,available)))
          (let ((inserted (map 'vector
                               (if same-width #'viewport--copy-chunk
                                   (lambda (chunk) (viewport--layout-chunk chunk width)))
                               (transcript-viewport--chunks replacement))))
            (if same-width
                (viewport--splice-chunks
                 viewport :index index :count count :inserted inserted
                          :wrapped (viewport--copy-rows
                                    (transcript-viewport--rows replacement)
                                    (- (+ index (transcript-viewport--chunk-base viewport))
                                       (transcript-viewport--chunk-base replacement))))
                (viewport--splice-chunks viewport :index index :count count :inserted inserted))))
        (values nil nil))))

(defun viewport--splice-vector (vector &key start end replacement)
  "Replace the range from START to END in adjustable VECTOR with REPLACEMENT."
  (let* ((old-length (length vector))
         (delta      (- (length replacement) (- end start))))
    (dotimes (index (max 0 delta))
      (vector-push-extend nil vector))
    (replace vector vector :start1 (+ end delta) :start2 end :end2 old-length)
    (replace vector replacement :start1 start)
    (when (minusp delta)
      (viewport--clear-tail vector (+ old-length delta)))))

(defun viewport--splice-chunks (viewport &key index count inserted row-start
                                         (wrapped nil wrapped-p) (changed-p nil changed-supplied-p))
  "Replace COUNT chunks at INDEX in VIEWPORT with prepared INSERTED chunks.
WRAPPED is a list of prepared rows. ROW-START is the first row to replace.
An explicit CHANGED-P replaces the text comparison."
  (let* ((chunks      (transcript-viewport--chunks viewport))
         (rows        (transcript-viewport--rows viewport))
         (number      (+ index (transcript-viewport--chunk-base viewport)))
         (after       (+ number count))
         (start       (or row-start (viewport--row-bound rows number)))
         (end         (viewport--row-bound rows after))
         (replacement (if wrapped-p wrapped
                          (loop for chunk across inserted
                                for chunk-number from number
                                for wrapped = (viewport--wrap-chunk chunk chunk-number (transcript-viewport-width viewport))
                                do (setf (viewport-chunk-weight chunk) (viewport--chunk-weight chunk wrapped))
                                append wrapped)))
         (chunk-delta (- (length inserted) count))
         (row-delta   (- (length replacement) (- end start)))
         (changed-p   (if changed-supplied-p changed-p
                          (not (and (zerop chunk-delta)
                                    (loop for chunk across inserted for old from index
                                          always (string= (viewport-chunk-text chunk)
                                                          (viewport-chunk-text (aref chunks old))))))))
         (removed     (loop for old from index below (+ index count) collect (viewport-chunk-tag (aref chunks old))))
         (weight      (- (loop for chunk across inserted sum (viewport-chunk-weight chunk))
                         (loop for old from index below (+ index count) sum (viewport-chunk-weight (aref chunks old)))))
         (top         (transcript-viewport-top viewport))
         (anchor      (and top (< top (length rows)) (aref rows top))))
    (multiple-value-bind (selection-start selection-end) (viewport--selection-range viewport)
      (when (and changed-p selection-start
                 (if (zerop count)
                     (< (first selection-start) number (1+ (first selection-end)))
                     (and (< (first selection-start) after) (>= (first selection-end) number))))
        (transcript-viewport-selection-clear viewport)))
    (unless (zerop chunk-delta)
      (flet ((shift (position)
               (when position
                 (cons (+ (first position) (if (>= (first position) after) chunk-delta 0))
                       (rest position)))))
        (setf (transcript-viewport--selection-anchor viewport)
              (shift (transcript-viewport--selection-anchor viewport))
              (transcript-viewport--selection-head viewport)
              (shift (transcript-viewport--selection-head viewport))))
      (loop for offset from end below (length rows)
            for row = (aref rows offset)
            do (setf (aref rows offset)
                     (%make-viewport-row (viewport-row-display row) (+ (viewport-row-chunk row) chunk-delta)
                                         (viewport-row-offset row) (viewport-row-length row)))))
    (viewport--splice-vector rows :start start :end end :replacement replacement)
    (viewport--splice-vector chunks :start index :end (+ index count) :replacement inserted)
    (incf (transcript-viewport--weight viewport) weight)
    (when top
      (setf (transcript-viewport-top viewport)
            (min (max 0 (1- (length rows)))
                 (cond
                   ((>= top end)
                    (+ top row-delta))
                   ((and anchor (>= top start))
                    (if changed-p
                        start
                        (+ start (or (position-if
                                      (lambda (row)
                                        (and (= (viewport-row-chunk row) (viewport-row-chunk anchor))
                                             (or (and (zerop (viewport-row-length row))
                                                      (= (viewport-row-offset row) (viewport-row-offset anchor)))
                                                 (<= (viewport-row-offset row) (viewport-row-offset anchor)
                                                     (1- (+ (viewport-row-offset row) (viewport-row-length row)))))))
                                      replacement)
                                     (max 0 (1- (length replacement)))))))
                   (t
                    top)))))
    (viewport--evict viewport)
    (values t removed)))

(defun transcript-viewport-resize (viewport width)
  "Reflow VIEWPORT to WIDTH columns, keeping its first visible chunk in view.

Unchanged text retains exact character anchors. Changed source-backed text
anchors scrolling at the chunk's first row and clears selections spanning it.
Return true when the width changed."
  (check-type width (integer 1))
  (unless (= width (transcript-viewport-width viewport))
    (let* ((old               (transcript-viewport--rows viewport))
           (top               (transcript-viewport-top viewport))
           (anchor            (and top (< top (length old)) (aref old top)))
           (rows              (make-array 0 :adjustable t :fill-pointer 0))
           (chunks            (make-array 0 :adjustable t :fill-pointer 0))
           (weight            0)
           (clear-selection-p nil)
           (new-top           nil))
      ;; Publish only after every source callback and wrap succeeds.
      (loop for previous across (transcript-viewport--chunks viewport)
            for index from (transcript-viewport--chunk-base viewport)
            for chunk = (viewport--layout-chunk previous width)
            for changed-p = (not (string= (viewport-chunk-text previous) (viewport-chunk-text chunk)))
            do (let ((chunk-rows (viewport--wrap-chunk chunk index width)))
                 (when changed-p
                   (multiple-value-bind (start end) (viewport--selection-range viewport)
                     (when (and start (<= (first start) index (first end)))
                       (setf clear-selection-p t)))
                   (when (and anchor (= index (viewport-row-chunk anchor)))
                     (setf new-top (length rows))))
                 (dolist (row chunk-rows)
                   (when (and anchor
                              (= index (viewport-row-chunk anchor))
                              (not changed-p)
                              (<= (viewport-row-offset row) (viewport-row-offset anchor)))
                     (setf new-top (length rows)))
                   (vector-push-extend row rows))
                 (setf (viewport-chunk-weight chunk) (viewport--chunk-weight chunk chunk-rows))
                 (incf weight (viewport-chunk-weight chunk))
                 (vector-push-extend chunk chunks)))
      (setf (transcript-viewport--chunks viewport) chunks
            (transcript-viewport--rows viewport) rows
            (transcript-viewport--weight viewport) weight
            (slot-value viewport 'width) width
            (transcript-viewport-top viewport) (and top (or new-top top)))
      (when clear-selection-p
        (transcript-viewport-selection-clear viewport))
      (viewport--evict viewport)
      t)))

(defun transcript-viewport-layout (viewport height &key (extra-rows 0))
  "Fit VIEWPORT to HEIGHT rows and return the index of its first visible row.

EXTRA-ROWS counts rows the caller shows after the wrapped rows, such as
unfinished output, so following the newest output keeps them in view."
  (check-type height (integer 0))
  (check-type extra-rows (integer 0))
  (let* ((total       (+ (transcript-viewport-row-count viewport) extra-rows))
         (maximum-top (max 0 (- total height)))
         (top         (min (or (transcript-viewport-top viewport) maximum-top) maximum-top)))
    (setf (slot-value viewport 'height) height
          (slot-value viewport 'maximum-top) maximum-top)
    (when (transcript-viewport-top viewport)
      (setf (transcript-viewport-top viewport) top))
    top))

(defun transcript-viewport-scroll (viewport delta)
  "Move VIEWPORT DELTA rows; positive values move towards the newest output.

Reaching the last layout's maximum resumes following the newest output."
  (let* ((maximum (transcript-viewport-maximum-top viewport))
         (top     (max 0 (min maximum (+ (or (transcript-viewport-top viewport) maximum)
                                         delta)))))
    (setf (transcript-viewport-top viewport) (unless (= top maximum) top))
    viewport))

(defun transcript-viewport-scroll-to-top (viewport)
  "Show VIEWPORT's oldest row first."
  (setf (transcript-viewport-top viewport) 0)
  viewport)

(defun transcript-viewport-follow (viewport)
  "Make VIEWPORT follow its newest output again."
  (setf (transcript-viewport-top viewport) nil)
  viewport)

(defun transcript-viewport-page-rows (viewport)
  "Return how many rows one page of VIEWPORT moves, keeping one row of context."
  (max 1 (1- (transcript-viewport-height viewport))))

(defun transcript-viewport-jump (viewport direction predicate &key (align :top))
  "Scroll VIEWPORT to the nearest row in DIRECTION accepted by PREDICATE.

DIRECTION is -1 to search towards older rows and 1 towards newer ones.
PREDICATE receives a row's chunk text and the row's offset within it, and
accepts the first row of each section, such as a message header. With ALIGN
:TOP the accepted row becomes the first visible row, searching from the
current first row. With ALIGN :END the section it opens is shown ending on
the bottom row, so a reader's eyes stay where they were; the search starts
from the section under the bottom row, and a section taller than the window
shows its first row on top instead, and the newest section follows the newest
output again. A position inside the final page resumes following. Return true
when a row was found."
  (check-type direction (member -1 1))
  (check-type align (member :top :end))
  (let* ((rows    (transcript-viewport--rows viewport))
         (maximum (transcript-viewport-maximum-top viewport))
         (current (or (transcript-viewport-top viewport) maximum)))
    (labels ((accepted-p (index)
               (let ((row (aref rows index)))
                 (funcall predicate
                         (viewport--expose-text (viewport--row-chunk viewport row))
                         (viewport-row-offset row))))

             (above (index)
               (loop for candidate from (1- index) downto 0
                     when (accepted-p candidate)
                       return candidate))

             (below (index)
               (loop for candidate from (1+ index) below (length rows)
                     when (accepted-p candidate)
                       return candidate))

             (section-end (start)
               (let ((end (1- (or (below start) (length rows)))))
                 (loop while (and (> end start)
                                  (zerop (viewport-row-length (aref rows end))))
                       do (decf end))
                 end))

             (show (top)
               (let ((top (max 0 (min top maximum))))
                 (setf (transcript-viewport-top viewport) (unless (= top maximum) top)))))
      (let ((target nil))
        (if (eq align :top)
            (progn
              (setf target (if (minusp direction) (above current) (below current)))
              (when target
                (show target)))
            (let* ((bottom  (min (1- (length rows))
                                 (+ current (1- (transcript-viewport-height viewport)))))
                   (section (and (>= bottom 0)
                                 (if (accepted-p bottom) bottom (above bottom)))))
              (setf target
                    (cond
                      ((plusp direction)
                       (below (max bottom 0)))
                      ((null section)
                       nil)
                      ;; The newest section would only resume following, so
                      ;; a jump from the tail moves past it.
                      ((and (< section current) (below section))
                       section)
                      (t
                       (above section))))
              (when target
                (let ((end (section-end target)))
                  (cond
                    ((> (1+ (- end target)) (transcript-viewport-height viewport))
                     (show target))
                    ((null (below target))
                     (transcript-viewport-follow viewport))
                    (t
                     (show (1+ (- end (transcript-viewport-height viewport))))))))))
        (and target t)))))

(defun transcript-viewport-jump-tagged (viewport direction predicate)
  "Show the neighboring accepted chunk ending on the bottom row of VIEWPORT.

Call PREDICATE with the tag and plain text of each chunk considered. The
current section is the last accepted chunk starting at or above the bottom. Skip chunks
without nonempty rows and exclude trailing blank rows from each section.
DIRECTION is -1 for the previous section or 1 for the next. Follow the newest
output only if the target ends at the last resident row. Return true if a
section was found, NIL without moving otherwise."
  (check-type direction (member -1 1))
  (let* ((rows    (transcript-viewport--rows viewport))
         (height  (transcript-viewport-height viewport))
         (top     (or (transcript-viewport-top viewport)
                      (transcript-viewport-maximum-top viewport)))
         (bottom  (min (1- (length rows)) (+ top height -1)))
         (row     0)
         (current nil)
         (target  nil))
    (loop for chunk across (transcript-viewport--chunks viewport)
          for number from (transcript-viewport--chunk-base viewport)
          for start = row
          for end = nil
          for accepted-p = (funcall predicate (viewport-chunk-tag chunk)
                                           (viewport--expose-text chunk))
          do (loop while (and (< row (length rows))
                              (= (viewport-row-chunk (aref rows row)) number))
                   do (when (and accepted-p (plusp (viewport-row-length (aref rows row))))
                        (setf end row))
                      (incf row))
             (when end
               (cond
                 ((<= start bottom)
                  (when (minusp direction)
                    (setf target current
                          current end)))
                 ((plusp direction)
                  (setf target end)
                  (return))
                 (t
                  (return)))))
    (when target
      (if (= target (1- (length rows)))
          (transcript-viewport-follow viewport)
          (setf (transcript-viewport-top viewport) (max 0 (1+ (- target height)))))
      t)))

(defun transcript-viewport-hit (viewport column row)
  "Return what VIEWPORT shows at one-based screen COLUMN and ROW of the last layout.

Return three values: the action of the click region covering that character,
or NIL; the character's chunk text; and its index in that text. Positions past
the wrapped rows, outside the layout, or beyond a row's last cell return NIL."
  (block nil
    (let* ((rows       (transcript-viewport--rows viewport))
           (maximum    (transcript-viewport-maximum-top viewport))
           (top        (min (or (transcript-viewport-top viewport) maximum) maximum))
           (screen-row (1- row))
           (absolute   (+ top screen-row)))
      (when (or (minusp screen-row)
                (>= screen-row (transcript-viewport-height viewport))
                (>= absolute (length rows)))
        (return nil))
      (let* ((anchor (aref rows absolute))
             (chunk  (viewport--row-chunk viewport anchor))
             (text   (viewport-chunk-text chunk))
             (start  (viewport-row-offset anchor))
             (end    (min (length text) (+ start (viewport-row-length anchor))))
             (index  (viewport--column-character-index text column :start start :end end)))
        (when index
          (values (third (find-if (lambda (region)
                                    (and (<= (first region) index) (< index (second region))))
                                  (viewport-chunk-regions chunk)))
                  (viewport--expose-text chunk)
                  index))))))

;;; Selection

(defun transcript-viewport-selection-start (viewport column row)
  "Begin a selection at the character shown at one-based COLUMN and ROW of the last layout.

Return true when a row is there; otherwise any selection ends."
  (let ((position (viewport--screen-position viewport column row)))
    (setf (transcript-viewport--selection-anchor viewport) position
          (transcript-viewport--selection-head viewport)   position)
    (not (null position))))

(defun transcript-viewport-selection-extend (viewport column row)
  "Stretch the selection to the character shown at one-based COLUMN and ROW of the last layout.

A position above or below the shown rows reaches the first or last of them.
Return true when there is a selection to stretch."
  (when (transcript-viewport--selection-anchor viewport)
    (let ((position (viewport--screen-position viewport column row)))
      (when position
        (setf (transcript-viewport--selection-head viewport) position))
      t)))

(defun transcript-viewport-selection-edge (viewport row)
  "Return the scroll direction (-1 or 1) for a held selection at ROW, or NIL.

ROW is one-based. Rows at or above the top edge scroll towards older text.
Only the bottom row itself scrolls towards newer text; below it the caller
may have other controls. On a one-row display the top edge takes precedence."
  (let ((height (transcript-viewport-height viewport)))
    (when (and (plusp height) (transcript-viewport--selection-anchor viewport))
      (cond
        ((<= row 1)
         -1)
        ((= row height)
         1)))))

(defun transcript-viewport-selection-autoscroll (viewport column row)
  "Scroll a held selection one row at an edge and extend it under the pointer.

Return true if the visible position moved. The caller supplies repeated ticks
and controls when the gesture starts and ends."
  (let ((direction (transcript-viewport-selection-edge viewport row)))
    (when direction
      (let* ((maximum (transcript-viewport-maximum-top viewport))
             (before  (min (or (transcript-viewport-top viewport) maximum) maximum)))
        (transcript-viewport-scroll viewport direction)
        (unless (= before (or (transcript-viewport-top viewport) maximum))
          (transcript-viewport-selection-extend viewport column row)
          t)))))

(defun transcript-viewport-selection-clear (viewport)
  "End VIEWPORT's selection."
  (setf (transcript-viewport--selection-anchor viewport) nil
        (transcript-viewport--selection-head viewport)   nil)
  (values))

(defun transcript-viewport-selection-text (viewport)
  "Return the plain characters VIEWPORT's selection covers, or NIL without one.

Characters of successive chunks are joined with a newline unless the earlier
chunk ends with one."
  (multiple-value-bind (start end) (viewport--selection-range viewport)
    (when start
      (let ((pieces nil))
        (loop for number from (first start) to (first end)
              for text = (viewport-chunk-text
                          (aref (transcript-viewport--chunks viewport)
                                (- number (transcript-viewport--chunk-base viewport))))
              for from = (if (= number (first start)) (rest start) 0)
              for to = (if (= number (first end)) (rest end) (length text))
              do (when (and pieces
                            (not (zerop (length (first pieces))))
                            (char/= (char (first pieces) (1- (length (first pieces)))) #\Newline))
                   (push (string #\Newline) pieces))
                 (push (subseq text (min from (length text)) (min to (length text))) pieces))
        (let ((text (apply #'concatenate 'string (nreverse pieces))))
          (and (plusp (length text)) text))))))

(defun viewport--screen-position (viewport column row)
  "Return the (CHUNK . INDEX) of the character at one-based COLUMN and ROW, or NIL without rows.

ROW is clamped to the rows the last layout showed and COLUMN past a row's last
cell means the row's end."
  (let ((rows (transcript-viewport--rows viewport)))
    (when (plusp (length rows))
      (let* ((maximum  (transcript-viewport-maximum-top viewport))
             (top      (min (or (transcript-viewport-top viewport) maximum) maximum))
             (last     (min (1- (length rows)) (+ top (transcript-viewport-height viewport) -1)))
             (absolute (max top (min last (+ top (1- row))))))
        (when (<= absolute last)
          (let* ((anchor (aref rows absolute))
                 (text   (viewport-chunk-text (viewport--row-chunk viewport anchor)))
                 (start  (viewport-row-offset anchor))
                 (end    (min (length text) (+ start (viewport-row-length anchor)))))
            (cons (viewport-row-chunk anchor)
                  (or (viewport--column-character-index text (max 1 column) :start start :end end)
                      end))))))))

(defun viewport--position< (left right)
  "Return true when position LEFT comes before RIGHT."
  (or (< (first left) (first right))
      (and (= (first left) (first right))
           (< (rest left) (rest right)))))

(defun viewport--selection-range (viewport)
  "Return the selection's start and end positions, the end past its last character, or NIL.

Both are clamped to the resident chunks, so eviction and rollback shorten the
selection instead of breaking it."
  (let ((anchor (transcript-viewport--selection-anchor viewport))
        (head   (transcript-viewport--selection-head viewport))
        (base   (transcript-viewport--chunk-base viewport))
        (count  (length (transcript-viewport--chunks viewport))))
    (when (and anchor head (plusp count))
      (let* ((first  (if (viewport--position< head anchor) head anchor))
             (second (if (viewport--position< head anchor) anchor head))
             (last   (+ base count -1))
             (start  (if (< (first first) base) (cons base 0) first))
             (end    (if (> (first second) last)
                         (cons last (length (viewport-chunk-text
                                             (aref (transcript-viewport--chunks viewport) (1- count)))))
                         (cons (first second) (1+ (rest second))))))
        (unless (viewport--position< end start)
          (values start end))))))

(defun viewport--retain-selection (viewport count)
  "Restrict a selection to the first COUNT previous chunks before prepending."
  (let* ((anchor (transcript-viewport--selection-anchor viewport))
         (head   (transcript-viewport--selection-head viewport))
         (base   (transcript-viewport--chunk-base viewport))
         (chunks (transcript-viewport--chunks viewport))
         (last   (1- count)))
    (when (and anchor head)
      (loop while (and (>= last 0) (zerop (length (viewport-chunk-text (aref chunks last)))))
            do (decf last))
      (cond
        ((or (minusp last)
             (< (max (first anchor) (first head)) base)
             (> (min (first anchor) (first head)) (+ base last)))
         (transcript-viewport-selection-clear viewport))
        (t
         (flet ((clamp (position)
                  (cond
                    ((< (first position) base)
                     (cons base 0))
                    ((> (first position) (+ base last))
                     (cons (+ base last) (1- (length (viewport-chunk-text (aref chunks last))))))
                    (t
                     position))))
           (setf (transcript-viewport--selection-anchor viewport) (clamp anchor)
                 (transcript-viewport--selection-head viewport) (clamp head))))))))

(defun viewport--row-selection (viewport row)
  "Return the chunk indexes the selection covers in ROW, as FROM and TO, or NIL."
  (multiple-value-bind (start end) (viewport--selection-range viewport)
    (when start
      (let* ((number (viewport-row-chunk row))
             (offset (viewport-row-offset row))
             (limit  (+ offset (viewport-row-length row)))
             (from   (cond
                           ((< number (first start))
                            nil)
                           ((= number (first start))
                            (max offset (rest start)))
                           (t
                            offset)))
             (to     (cond
                           ((> number (first end))
                            nil)
                           ((= number (first end))
                            (min limit (rest end)))
                           (t
                            limit))))
        (when (and from to (< from to))
          (values from to))))))

(defun viewport--copy-chunk (chunk)
  "Copy mutable state of CHUNK while retaining its immutable contents."
  (setf (viewport-chunk-owned-p chunk) nil)
  (let ((copy (%make-viewport-chunk (viewport-chunk-text chunk)
                                    (viewport-chunk-display chunk)
                                    (viewport-chunk-regions chunk)
                                    (viewport-chunk-tag chunk)
                                    (viewport-chunk-layout-function chunk)
                                    (viewport-chunk-source-characters chunk))))
    (setf (viewport-chunk-weight copy) (viewport-chunk-weight chunk))
    copy))

(defun transcript-viewport-checkpoint (viewport)
  "Return an opaque state that TRANSCRIPT-VIEWPORT-ROLLBACK can restore.

The snapshot includes resident chunks and rows, so a failed publication can
undo replacements, evictions, appends, prepends, selections and scrolling."
  (list (map 'vector #'viewport--copy-chunk
             (transcript-viewport--chunks viewport))
        (copy-seq (transcript-viewport--rows viewport))
        (transcript-viewport--chunk-base viewport)
        (transcript-viewport-evicted-count viewport)
        (transcript-viewport--row-base viewport)
        (transcript-viewport--weight viewport)
        (transcript-viewport-width viewport)
        (transcript-viewport-top viewport)
        (transcript-viewport-height viewport)
        (transcript-viewport-maximum-top viewport)
        (transcript-viewport--selection-anchor viewport)
        (transcript-viewport--selection-head viewport)))

(defun transcript-viewport-rollback (viewport checkpoint)
  "Restore VIEWPORT to the complete state captured by CHECKPOINT.

Discarded chunks and rows release their storage."
  (destructuring-bind (chunks rows chunk-base evicted-count row-base weight width top height
                       maximum-top selection-anchor selection-head)
      checkpoint
    (setf (transcript-viewport--chunks viewport)
          (make-array (length chunks) :adjustable t :fill-pointer t
                      :initial-contents chunks)
          (transcript-viewport--rows viewport)
          (make-array (length rows) :adjustable t :fill-pointer t
                      :initial-contents rows)
          (transcript-viewport--chunk-base viewport) chunk-base
          (slot-value viewport 'evicted-count) evicted-count
          (transcript-viewport--row-base viewport) row-base
          (transcript-viewport--weight viewport) weight
          (slot-value viewport 'width) width
          (transcript-viewport-top viewport) top
          (slot-value viewport 'height) height
          (slot-value viewport 'maximum-top) maximum-top
          (transcript-viewport--selection-anchor viewport) selection-anchor
          (transcript-viewport--selection-head viewport) selection-head))
  viewport)

(defun viewport--row-chunk (viewport row)
  "Return the resident chunk ROW of VIEWPORT shows."
  (aref (transcript-viewport--chunks viewport)
        (- (viewport-row-chunk row) (transcript-viewport--chunk-base viewport))))

(defun viewport--chunk-content-weight (chunk)
  "Return the character charge of CHUNK without wrapped rows."
  (+ (length (viewport-chunk-text chunk))
     (viewport-chunk-source-characters chunk)
     (length (viewport-chunk-display chunk))
     (* 16 (length (viewport-chunk-regions chunk)))))

(defun viewport--chunk-weight (chunk rows)
  "Return the character charge of CHUNK and wrapped ROWS."
  (+ (viewport--chunk-content-weight chunk)
     (loop for row in rows sum (+ 8 (length (viewport-row-display row))))))

(defun viewport--clear-tail (vector start)
  "Shorten adjustable VECTOR to START elements, releasing the references past it."
  (fill vector nil :start start)
  (setf (fill-pointer vector) start)
  vector)

(defun viewport--evict (viewport)
  "Evict VIEWPORT's oldest chunks while it holds more than its character limit.

The newest chunk always stays. Eviction continues to three quarters of the
limit, so its cost spreads over many appends. The first visible row keeps its
place, and each evicted chunk's tag goes to the evict function."
  (let ((limit  (transcript-viewport-character-limit viewport))
        (chunks (transcript-viewport--chunks viewport))
        (rows   (transcript-viewport--rows viewport)))
    (when (and limit
               (> (transcript-viewport--weight viewport) limit)
               (> (length chunks) 1))
      (let* ((target      (floor (* 3 limit) 4))
             (base        (transcript-viewport--chunk-base viewport))
             (chunk-count (let ((count  0)
                                (weight (transcript-viewport--weight viewport)))
                            (loop while (and (< count (1- (length chunks))) (> weight target))
                                  do (decf weight (viewport-chunk-weight (aref chunks count)))
                                     (incf count))
                            count))
             (row-count   (or (position-if (lambda (row)
                                             (>= (viewport-row-chunk row) (+ base chunk-count)))
                                           rows)
                              (length rows)))
             (tags        (loop for index below chunk-count
                                collect (viewport-chunk-tag (aref chunks index)))))
        (loop for index below chunk-count
              do (decf (transcript-viewport--weight viewport)
                       (viewport-chunk-weight (aref chunks index))))
        (replace chunks chunks :start2 chunk-count)
        (viewport--clear-tail chunks (- (length chunks) chunk-count))
        (replace rows rows :start2 row-count)
        (viewport--clear-tail rows (- (length rows) row-count))
        (incf (transcript-viewport--chunk-base viewport) chunk-count)
        (incf (slot-value viewport 'evicted-count) chunk-count)
        (incf (transcript-viewport--row-base viewport) row-count)
        (let ((top (transcript-viewport-top viewport)))
          (when top
            (setf (transcript-viewport-top viewport) (max 0 (- top row-count)))))
        (let ((function (transcript-viewport-evict-function viewport)))
          (when function
            (dolist (tag tags)
              (funcall function tag)))))))
  viewport)

(define-condition viewport-layout-region-error (type-error)
  ()
  (:documentation "A source callback returned malformed or out-of-bounds click regions."))

(defun viewport--valid-regions-p (regions &optional (text-length most-positive-fixnum))
  "Accept proper lists of character-bound region triples within TEXT-LENGTH."
  (and (handler-case (integerp (list-length regions)) (type-error () nil))
       (every (lambda (region)
                (and (typep region '(cons (integer 0) (cons (integer 0) (cons t null))))
                     (<= (first region) (second region) text-length)))
              regions)))

(defun viewport--layout-chunk (chunk width)
  "Return CHUNK laid out for WIDTH, retaining its source callback and tag."
  (let ((layout (viewport-chunk-layout-function chunk)))
    (if layout
        (multiple-value-bind (text display regions) (funcall layout width)
          (check-type text string)
          (check-type display (or null string))
          (unless (viewport--valid-regions-p regions (length text))
            (error 'viewport-layout-region-error :datum regions
                   :expected-type                       '(satisfies viewport--valid-regions-p)))
          (%make-viewport-chunk text display regions (viewport-chunk-tag chunk)
                               layout (viewport-chunk-source-characters chunk)))
        (viewport--copy-chunk chunk))))

(defun viewport--wrap-chunk (chunk index width)
  "Wrap CHUNK, number INDEX, to WIDTH columns as rows anchored to its text."
  (let* ((text   (viewport-chunk-text chunk))
         (pairs  (wrap-styled-text text (viewport-chunk-display chunk) width))
         (offset 0))
    ;; A final newline begins the next append, rather than an extra empty row.
    (when (and (plusp (length text)) (char= (char text (1- (length text))) #\Newline))
      (setf pairs (butlast pairs)))
    (loop for (plain styled) in pairs
          for start = (or (search plain text :start2 offset) offset)
          collect (%make-viewport-row styled index start (length plain))
          do (setf offset (+ start (length plain)))
             (when (and (< offset (length text)) (char= (char text offset) #\Newline))
               (incf offset)))))

(defun viewport--column-character-index (text column &key start end)
  "Return the index of the character of TEXT between START and END shown at COLUMN.

COLUMN is one-based. Zero-width characters belong to the cell before them and
are never returned; a column past the row's last cell returns NIL."
  (loop with cells = 0
        for index from start below end
        for width = (text-cell-width (string (char text index)))
        do (when (and (plusp width)
                      (<= cells (1- column) (+ cells width -1)))
             (return index))
           (incf cells width)
        finally (return nil)))

(defun viewport--expose-text (chunk)
  "Return the plain text of CHUNK without exposing owned mutable storage."
  (setf (viewport-chunk-owned-p chunk) nil)
  (viewport-chunk-text chunk))

(defun viewport--row-bound (rows number &optional (offset 0))
  "Return the first index in ROWS at or after chunk NUMBER and plain OFFSET."
  (loop with low = 0
        with high = (length rows)
        while (< low high)
        do (let* ((middle (floor (+ low high) 2))
                  (row    (aref rows middle)))
             (if (or (< (viewport-row-chunk row) number)
                     (and (= (viewport-row-chunk row) number) (< (viewport-row-offset row) offset)))
                 (setf low (1+ middle))
                 (setf high middle)))
        finally (return low)))

(defun viewport--copy-rows (rows delta &key (start 0) (end (length rows)))
  "Copy ROWS from START to END and add DELTA to the chunk numbers."
  (loop for index from start below end
        for row = (aref rows index)
        collect (%make-viewport-row (viewport-row-display row) (+ (viewport-row-chunk row) delta)
                                    (viewport-row-offset row) (viewport-row-length row))))

(define-condition viewport-suffix-boundary-error (error)
  ((start
    :initarg       :start
    :reader        viewport-suffix-boundary-error-start
    :documentation "The rejected plain character offset.")
   (reason
    :initarg       :reason
    :reader        viewport-suffix-boundary-error-reason
    :documentation "The failed suffix boundary requirement."))
  (:report (lambda (condition stream)
             (format stream "Cannot replace the suffix at offset ~D: ~A."
                     (viewport-suffix-boundary-error-start condition)
                     (viewport-suffix-boundary-error-reason condition))))
  (:documentation "A suffix replacement has an invalid plain, display or region boundary."))

(defun viewport--ordered-regions-p (regions text-length)
  "Return true if REGIONS are ordered non-overlapping triples within TEXT-LENGTH."
  (and (viewport--valid-regions-p regions text-length)
       (loop with end = 0
             for region in regions
             always (prog1 (<= end (first region)) (setf end (second region))))))

(defun viewport--suffix-display-start (chunk start)
  "Return the display offset at plain START by scanning the discarded suffix of CHUNK."
  (if (zerop start)
      0
      (let ((text    (viewport-chunk-text chunk))
            (display (viewport-chunk-display chunk)))
        (loop with end = (length display)
              repeat (1+ (count #\Newline text :start start))
              do (setf end (or (position #\Newline display :end end :from-end t)
                              (error 'viewport-suffix-boundary-error :start start
                                     :reason                                "the display has no matching newline")))
              finally (return (1+ end))))))

(defun viewport--tail-buffer (sequence start suffix &key owned-p (element-type t))
  "Replace SEQUENCE after START with SUFFIX in owned storage that grows geometrically."
  (let* ((end    (+ start (length suffix)))
         (buffer (if (and owned-p (<= end (array-total-size sequence))) sequence
                     (let ((copy (make-array (max 64 end (* 2 (length sequence)))
                                             :element-type element-type :adjustable t :fill-pointer end)))
                       (replace copy sequence :end2 start)
                       copy))))
    (unless (eq element-type 'character)
      (fill buffer nil :start start))
    (setf (fill-pointer buffer) end)
    (replace buffer suffix :start1 start)
    buffer))

(defun viewport--replace-suffix (viewport &key index start text display regions layout-function source-characters)
  "Replace the suffix at plain START of resident chunk INDEX in VIEWPORT.
Validate the boundary and wrap the new suffix before changing resident storage."
  (let* ((old         (aref (transcript-viewport--chunks viewport) index))
         (plain       (viewport-chunk-text old))
         (owned-p     (viewport-chunk-owned-p old))
         (old-regions (viewport-chunk-regions old)))
    (check-type text string)
    (check-type display string)
    (unless (and (<= start (length plain))
                 (or (zerop start) (char= (char plain (1- start)) #\Newline)))
      (error 'viewport-suffix-boundary-error :start start :reason "the cut must follow a plain newline"))
    (unless (and (viewport--ordered-regions-p regions (length text))
                 (or owned-p (viewport--ordered-regions-p (coerce old-regions 'list) (length plain))))
      (error 'viewport-suffix-boundary-error :start start :reason "regions must be ordered and non-overlapping"))
    (let* ((old-regions   (coerce old-regions 'vector))
           (region-start  (loop for end from (length old-regions) downto 0
                                while (and (plusp end) (>= (first (aref old-regions (1- end))) start))
                                finally (return end)))
           (display-start (viewport--suffix-display-start old start)))
      (when (and (plusp region-start) (> (second (aref old-regions (1- region-start))) start))
        (error 'viewport-suffix-boundary-error :start start :reason "the cut crosses a click region"))
      (unless (string= plain (ansi-strip (subseq (viewport-chunk-display old) display-start)) :start1 start)
        (error 'viewport-suffix-boundary-error :start start :reason "the display cut does not match the plain suffix"))
      (let* ((rows           (transcript-viewport--rows viewport))
             (number         (+ index (transcript-viewport--chunk-base viewport)))
             (row-start      (viewport--row-bound rows number start))
             (row-end        (viewport--row-bound rows (1+ number)))
             (wrapped        (viewport--wrap-chunk (%make-viewport-chunk text display nil nil)
                                                   number (transcript-viewport-width viewport)))
             (replacement    (unless (and (plusp start) (zerop (length text)))
                               (loop for row in wrapped
                                     collect (%make-viewport-row (viewport-row-display row) number
                                                                 (+ start (viewport-row-offset row))
                                                                 (viewport-row-length row)))))
             (changed-p      (not (string= plain text :start1 start)))
             (old-weight     (viewport--chunk-content-weight old))
             (removed-weight (loop for index from row-start below row-end
                                   for row = (aref rows index)
                                   sum (+ 8 (length (viewport-row-display row)))))
             (new-regions    (map 'vector (lambda (region)
                                            (list (+ start (first region)) (+ start (second region)) (third region)))
                                  regions))
             (chunk          (%make-viewport-chunk
                               (viewport--tail-buffer plain start text :owned-p owned-p :element-type 'character)
                               (viewport--tail-buffer (viewport-chunk-display old) display-start display
                                                      :owned-p owned-p :element-type 'character)
                               (viewport--tail-buffer old-regions region-start new-regions :owned-p owned-p)
                               (viewport-chunk-tag old) layout-function source-characters)))
        (setf (viewport-chunk-owned-p chunk) t
              (viewport-chunk-weight chunk)
              (+ (- (viewport-chunk-weight old) old-weight removed-weight)
                 (viewport--chunk-weight chunk replacement)))
        (nth-value 0
          (viewport--splice-chunks viewport :index index :count 1 :inserted (vector chunk)
                                           :row-start row-start :wrapped replacement :changed-p changed-p))))))
