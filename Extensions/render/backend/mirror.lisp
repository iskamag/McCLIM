(in-package #:mcclim-render)

(defclass image-mirror-mixin ()
  ((image
    :initform nil
    :accessor image-mirror-image)
   (dirty-region
    :type region
    :initform +nowhere+
    :accessor image-dirty-region)
   (state
    :initform (aa:make-state)
    :reader image-mirror-state)
   (image-lock
    :initform (clim-sys:make-lock "image"))))

(defmethod image-mirror-image ((sheet sheet))
  (when-let ((mirror (sheet-mirror sheet)))
    (image-mirror-image mirror)))

(defmethod (setf image-mirror-image) (image (sheet sheet))
  (when-let ((mirror (sheet-mirror sheet)))
    (setf (image-mirror-image mirror) image)))

(defmacro with-image-locked ((mirror) &body body)
  `(clim-sys:with-lock-held ((slot-value ,mirror 'image-lock))
     ,@body))

;;; implementation

(defun %set-image-region (mirror region)
  (let ((image (image-mirror-image mirror)))
    (with-bounding-rectangle* (:width w :height h) region
      (setf w (ceiling w))
      (setf h (ceiling h))
      (if (or (null image)
              (/= w (pattern-width image))
              (/= h (pattern-height image)))
          (%create-mirror-image mirror w h)
          image))))

(defmethod %create-mirror-image (mirror width height)
  (setf width (ceiling width))
  (setf height (ceiling height))
  (let ((new-image  (make-image width height)))
    (setf (image-mirror-image mirror) new-image
          (image-dirty-region mirror) +nowhere+)
    new-image))

(defun %notify-image-updated (mirror region)
  ;; Repainting a pane usually starts by clearing it. Most subsequent
  ;; strokes and labels are already covered by that first rectangle.
  (let ((dirty (image-dirty-region mirror)))
    (cond ((eq region +nowhere+) dirty)
          ((eq dirty +nowhere+) (setf (image-dirty-region mirror) region))
          ((and (rectanglep dirty) (rectanglep region)
                (with-bounding-rectangle* (l top r b) dirty
                  (with-bounding-rectangle* (x1 y1 x2 y2) region
                    (and (<= l x1) (<= top y1) (>= r x2) (>= b y2)))))
           dirty)
          (t (setf (image-dirty-region mirror) (region-union dirty region))))))

(defun %draw-image (target source sx sy width height dx dy)
  ;; The source and destination may have resized since MEDIUM-COPY-AREA
  ;; computed the clip. Intersect both arrays in a common coordinate space
  ;; so that clipping the leading edge preserves the scroll displacement.
  (with-image-locked (target)
    (when-let* ((src (image-mirror-image source))
                (dst (image-mirror-image target)))
      (let ((l (max 0 (- sx) (- dx))) (top (max 0 (- sy) (- dy)))
            (r (min width (- (pattern-width src) sx) (- (pattern-width dst) dx)))
            (b (min height (- (pattern-height src) sy) (- (pattern-height dst) dy))))
        (when (and (< l r) (< top b))
          (%notify-image-updated
           target (copy-image src (+ sx l) (+ sy top) (- r l) (- b top)
                              dst (+ dx l) (+ dy top))))))))

(defun %fill-image-mask (mirror x1 y1 x2 y2 ink clip-region
                         stencil x-dest y-dest)
  (with-image-locked (mirror)
    (when-let ((image (image-mirror-image mirror)))
      (let ((region (fill-image-mask (pattern-array image) ink
                                     x1 y1 x2 y2 clip-region
                                     (pattern-array stencil)
                                     x-dest y-dest)))
        (%notify-image-updated mirror region)))))

(defun %fill-image (mirror x1 y1 x2 y2 ink clip-region)
  (with-image-locked (mirror)
    (when-let ((image (image-mirror-image mirror)))
      (let ((region (fill-image (pattern-array image)
                                ink x1 y1 x2 y2 clip-region)))
        (%notify-image-updated mirror region)))))

(defun %fill-paths (mirror paths transformation region ink)
  (with-image-locked (mirror)
    (when-let ((image (image-mirror-image mirror)))
      (let* ((state (image-mirror-state mirror))
             (region (aa-fill-paths image ink paths state transformation region)))
        (%notify-image-updated mirror region)))))

(defun %stroke-paths (medium mirror paths line-style transformation region ink)
  (with-image-locked (mirror)
    (when-let ((image (image-mirror-image mirror)))
      (let* ((state (image-mirror-state mirror))
             (region (aa-stroke-paths medium image ink paths line-style
                                      state transformation region)))
        (%notify-image-updated mirror region)))))
