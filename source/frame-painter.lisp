;;;; -- Fullscreen frame painting --

(in-package #:clinedi)

(defclass frame-painter ()
  ((frame
    :initform      nil
    :accessor      frame-painter--frame
    :documentation "The last successfully written snapshot, or NIL to repaint fully.")
   (base-rendition
    :initform      ""
    :accessor      frame-painter--base-rendition
    :documentation "The base rendition used for the last successful paint."))
  (:documentation
   "Paint fullscreen frames by rewriting only the rows that changed.

Rows are drawn at absolute positions. If autowrap can be restored, it is
turned off while drawing so an overlong row cannot scroll the screen."))

(defun make-frame-painter ()
  "Return a painter whose first frame is painted completely."
  (make-instance 'frame-painter))

(defun frame-painter-frame (painter)
  "Return a fresh vector of fresh rows PAINTER last wrote, or NIL when unknown."
  (let ((frame (frame-painter--frame painter)))
    (and frame (frame-snapshot-rows frame))))

(defun frame-painter-invalidate (painter)
  "Make PAINTER's next frame repaint every row, as after the screen was disturbed."
  (setf (frame-painter--frame painter) nil)
  painter)

(defun frame-painter-paint (painter rows write
                            &key height width (cursor-row 0) (cursor-column 0)
                                  (cursor-visible-p t) terminal (base-rendition ""))
  "Paint trusted display ROWS on a HEIGHT by WIDTH screen through WRITE.

ROWS beyond HEIGHT are dropped and missing rows are blank. Only rows that
differ from the last frame are rewritten, unless that frame is unknown or
had another size. WRITE receives one control string and must write and flush
it. If WRITE fails, the next call repaints every row.

  For a real screen, supply TERMINAL and a WRITE function for that transport.
  The alternate screen must be active. Change only modes that can be restored.
  Without TERMINAL, generate ordinary frame controls for an offscreen sink.
  BASE-RENDITION contains trusted SGR controls applied before erasing each
  changed row. The row text supplies its own styles after the erase.
  CURSOR-ROW and CURSOR-COLUMN are zero-based. CURSOR-VISIBLE-P sets cursor
  visibility if that mode can be changed. Invalidate PAINTER before reusing it
  for a newly acquired screen."
  (when (and terminal (not (terminal--active-screen-state terminal)))
    (error 'terminal-error :message "Cannot paint without an active alternate screen."
           :operation               ':paint))
  (let ((recorded-p nil))
    (unwind-protect
         (let ((frame (make-frame-snapshot rows :height height :width width)))
           (multiple-value-bind (changed complete-p)
                (frame-snapshot-delta frame (when (string= base-rendition (frame-painter--base-rendition painter))
                                              (frame-painter--frame painter)))
             ;; Sparse complete frames omit blanks; a terminal repaint must clear them.
             (when complete-p
               (setf changed (loop for row across (frame-snapshot--rows frame)
                                   for index from 0
                                   collect (list index row))))
             (funcall write
                      (frame-painter--controls changed
                                               :height            height
                                               :width             width
                                               :cursor-row        cursor-row
                                               :cursor-column     cursor-column
                                                :cursor-visible-p cursor-visible-p
                                                :synchronized-p   (or (null terminal) (terminal--frame-mode-value terminal 2026))
                                                :cursor-mode-p    (or (null terminal) (terminal--frame-mode-value terminal 25))
                                                :autowrap-on-p    (or (null terminal) (eql (terminal--frame-mode-value terminal 7) 1))
                                                :base-rendition   base-rendition))
             (setf (frame-painter--frame painter) frame
                   (frame-painter--base-rendition painter) (copy-seq base-rendition)
                   recorded-p t)))
      (unless recorded-p
        (frame-painter-invalidate painter))))
  painter)

(defun frame-painter--controls (indexed-rows
                                &key height width cursor-row cursor-column cursor-visible-p
                                 synchronized-p cursor-mode-p autowrap-on-p base-rendition)
  "Return the controls drawing INDEXED-ROWS and positioning the cursor."
  (let ((close-link (format nil "~c]8;;~c\\" *escape-character* *escape-character*)))
    (with-output-to-string (output)
      (when synchronized-p (write-string (terminal--dec-mode 2026 t) output))
      (when cursor-mode-p (write-string (terminal--dec-mode 25 nil) output))
      (when autowrap-on-p (write-string (terminal--dec-mode 7 nil) output))
      (loop for (index row) in indexed-rows
            do (format output "~c[~d;1H~c[0m~a~a~c[2K~a~a~c[0m"
                       *escape-character* (1+ index) *escape-character* close-link
                       base-rendition *escape-character* row close-link *escape-character*))
      (format output "~c[~d;~dH" *escape-character*
              (1+ (max 0 (min cursor-row (1- height))))
              (1+ (max 0 (min cursor-column (1- width)))))
      (when autowrap-on-p (write-string (terminal--dec-mode 7 t) output))
      (when cursor-mode-p (write-string (terminal--dec-mode 25 cursor-visible-p) output))
      (when synchronized-p (write-string (terminal--dec-mode 2026 nil) output)))))
