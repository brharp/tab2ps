
(eval-when (:compile-toplevel)
  (load "config"))

(require "ps")

(defparameter *page-width* 612)
(defparameter *page-height* 792)
(defparameter *page-margin-left* 16)
(defparameter *page-margin-right* 16)
(defparameter *page-margin-top* 24)
(defparameter *page-margin-bottom* 16)

;; Tab matrix format - tab is arranged as a list of measures.
;; Each measure consists of n lists, one per string.
;; Each line is subdivided by number of beats, sub-beats, etc.
;; A line divided in half is two half notees.
;; Four divisions are quarter notes, setc.

;; Falls of Richmond
(defparameter falls-of-richmond
  '((( ( ( - - ) - - ( 0 - ) ) )
     ( ( ( - - ) - - ( 0 - ) ) )
     ( ( ( - - ) 0 0 ( - - ) ) )
     ( ( ( 0 3 ) - - ( - - ) ) )
     ( ( ( - - ) - - ( - 0 ) ) ))

    (( - ( - - ) ( - - - ) ( - - ) )
     ( - ( - - ) ( - - - ) ( - - ) )
     ( - ( 0 - ) ( 3 2 0 ) ( - - ) )
     ( 3 ( - - ) ( - - - ) ( 3 0 ) )
     ( - ( - - ) ( - - - ) ( - - ) ))
     
    (( ( ( - - ) ( - - ) - ( - - ) ) )
     ( ( ( - - ) ( - - ) - ( - - ) ) )
     ( ( ( - - ) ( 0 2 ) 0 ( 0 2 ) ) )
     ( ( ( 0 3 ) ( - - ) - ( - - ) ) )
     ( ( ( - - ) ( - - ) - ( - - ) ) ))

    (( ( - - - ) ( - - ) - ( - - ) )
     ( ( - - - ) ( - - ) - ( - - ) )
     ( ( 3 2 0 ) ( - - ) 0 ( 0 - ) )
     ( ( - - - ) ( 3 0 ) - ( - 3 ) )
     ( ( - - - ) ( - - ) - ( - - ) ))
    )

  ;; Rendering and layout is much easier if we transpose the matrix
  ;; so each note in a chord are aligned in a list.  Essentially we
  ;; want to transform from row order to column order.

  ;; Before transposing a matrix we need a predicate to determine
  ;; if an object is a matrix. We define a matrix as a list where
  ;; every element is a list. A better version would assert that
  ;; each row of the matrix has the same number of columns.

  (defun matrixp (matrix)
    (and (listp matrix)
         (every #'listp matrix))))

;; To transpose a matrix, we add the first element of each
;; row to a list, and concatenate this with the transposition
;; of the remaining lists.

(defun transpose-1 (tab)
  (cond ((null tab) ())
	((some #'null tab) ())
	(t (cons (mapcar #'car tab)
		 (transpose-1 (mapcar #'cdr tab))))))

;; Fully transpose a matrix.

(defun transpose (tab)
  (if (not (matrixp tab)) tab
      (mapcar #'transpose (transpose-1 tab))))

;; Transposing the staff gives us a list of measures
;; Transposing a measure gives a list of beats
;(let* ((measures (transpose falls-of-richmond))
;       (beats (transpose (first measures)))
;       (half-beats (transpose (first beats))))
;   (first half-beats))

;; The first step to rendering is to convert from a
;; transposed matrix to a box layout model.

;; Boxes have a width, height, type, and contents.
;; The type of box determines how it arranges its
;; children.

(defstruct box
  type
  height
  width
  contents)

;; hbox - a horizontal box.
(defun hbox (boxes)
  (make-box :type :hbox
	    :width (apply #'+ (mapcar #'box-width boxes))
	    :height (apply #'max (mapcar #'box-height boxes))
	    :contents boxes))

;; vbox - a vertical box
(defun vbox (boxes)
  (make-box :type :vbox
	    :width (apply #'max (mapcar #'box-width boxes))
	    :height (apply #'+ (mapcar #'box-height boxes))
	    :contents boxes))

;; text - a box holding text
(defun text-box (string)
  (make-box :type :text
	    :width 1
	    :height 1
	    :contents (tab-text string)))

;; staff - renders a staff line
(defun staff (content)
  (make-box :type :staff
	    :width (box-width content)
	    :height (box-height content)
	    :contents content))

;; measure - renders on measure
(defun measure (contents)
  (make-box :type :measure
	    :width (box-width contents)
	    :height (box-height contents)
	    :contents contents))


;;; List Building

(defun build-measure-list (measure)
  (if (matrixp tab)
      (hbox (mapcar #'layout tab))
      (vbox (mapcar #'text-box tab))))



;; layout - convert a (transposed) tab matrix into boxes
;; Recursively convert a matrix into a nested set of
;; boxes. Matrices are converted to horizontal boxes.
;; When we get to the level of a list, it is converted
;; into a vertical list of text boxes.

(defun tab-text (content)
  (if (eq content '-) ""
      (format nil "~a" content)))

(defun layout (tab)
  (if (matrixp tab)
      (hbox (mapcar #'layout tab))
      (vbox (mapcar #'text-box tab))))

;; Layout a measure by constructing a measure box that contains
;; a list of layout boxes.
(defun layout-measure (tab)
  (measure (hbox (mapcar #'layout tab))))

;; Layout a staff by constructing a staff box that contains
;; a set of horizontal and vertical boxes.
(defun layout-staff (tab)
  (staff (hbox (mapcar #'layout-measure tab))))

(defun layout-score (tab)
  (vbox (list (layout-staff tab))))

;; Graphic objects

;; Boxes are rendered to a scene graph of drawing objects.

(defstruct line x1 y1 x2 y2)

(defstruct text x y string)


;; Rendering

;; Render boxes to a scene graph. Boxes are provided
;; with a rect into which they can render.

(defstruct rect top left width height)

(defun rect-right (r) (+ (rect-left r) (rect-width r)))
(defun rect-bottom (r) (- (rect-top r) (rect-height r)))

;; rect-with - copy rect and modify attributes
(defun rect-with (r &key top left width height)
  (make-rect :top (or top (rect-top r))
	     :left (or left (rect-left r))
	     :width (or width (rect-width r))
	     :height (or height (rect-height r))))

(defun measure-box (measure)
  (hbox (mapcar #'chord-box measure)))

(defun staff-box (staff)
  (hbox (mapcar #'measure-box staff)))



(defun render-frontmatter ()
  (format *ps-output* "%!PS
/Palatino-Roman 11.000000 selectfont
1.000000 setlinewidth
"))

(defun render-hbox (box r)
  (do* ((left (rect-left r) (+ left child-width))
	(children (box-contents box) (cdr children))
	(child-count (length children))
	(child-width (floor (/ (rect-width r) child-count)))
	(child (car children) (car children))
	(g nil))
       ((null children) (reverse g))
    (push (render child (rect-with r :left left :width child-width)) g)))

(defun render-vertical-list (boxes r)
  (when boxes
    (let* ((box (car boxes))
	   (height (* 16 (box-height box)))
	   (bottom (- (rect-top r) height))
	   (rheight (rect-height r))
	   (height2 (- rheight height))
	   (r1 (rect-with r :height height))
	   (r2 (rect-with r :top bottom :height height2)))
      (cons (render box r1)
	    (render-vertical-list (rest boxes) r2)))))

(defun render-vbox (box r)
  (render-vertical-list (box-contents box) r))

(defun render-text (box r)
  (make-text :x (rect-left r) :y (rect-top r) :string (box-contents box)))

(defun render-staff (box r)
  (let ((g nil))
    (dotimes (i 5)
      (let* ((x1 (rect-left r))
	     (x2 (+ x1 (rect-width r)))
	     (y  (- (rect-top r) (* 16 i))))
	(push (make-line :x1 x1 :y1 y :x2 x2 :y2 y) g)))
    (cons (render (box-contents box) r) g)))

(defun render-measure (box r)
  (let ((right (rect-right r))
	(top (rect-top r))
	(bottom (rect-bottom r)))
    (cons (make-line :y1 top :x1 right
		     :y2 (- top (* 4 16)) :x2 right)
	  (render (box-contents box) r))))

(defun render (box r)
  (case (box-type box)
    (:hbox (render-hbox box r))
    (:vbox (render-vbox box r))
    (:text (render-text box r))
    (:measure (render-measure box r))
    (:staff (render-staff box r))))

(defun page-rect ()
  (make-rect :top (- *page-height* *page-margin-top*)
	     :left *page-margin-left*
	     :width (- *page-width* *page-margin-left* *page-margin-right*)
	     :height (- *page-height* *page-margin-top* *page-margin-bottom*)))

;; Scene drawing

(defun draw (g)
  (cond ((consp g) (mapc #'draw g))
	((line-p g) (progn (newpath)
			   (moveto (line-x1 g) (line-y1 g))
			   (lineto (line-x2 g) (line-y2 g))
			   (stroke)))
	((text-p g) (progn (moveto (text-x g) (text-y g))
			   (show (text-string g))))))


(defun render-score ()
  (draw
   (render
    (layout-score
     (mapcar #'transpose falls-of-richmond))
    (page-rect)))
  (showpage))

(defun main ()
  (unless *ps-output*
    (ps-open)
    (render-frontmatter))
  (render-score))

;;

(provide "tab")
