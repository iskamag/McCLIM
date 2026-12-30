(in-package #:mcclim-render)

(defclass render-medium-mixin (ttf-medium-mixin basic-medium)
  ((%buffer% ;; stores the drawn string glyph ids.
    :initform (make-array 1024
                          :element-type 'mcclim-truetype::glyph-code
                          :adjustable nil
                          :fill-pointer nil)
    :accessor render-medium-%buffer%
    :type (simple-array mcclim-truetype::glyph-code))))

(defun glyph-codes-buffer (medium length)
  (let ((buffer (render-medium-%buffer% medium)))
    (when (< (length (the (simple-array mcclim-truetype::glyph-code)
                          (render-medium-%buffer% medium)))
             length)
      (setf buffer (make-array length
                               :element-type 'mcclim-truetype::glyph-code
                               :adjustable nil :fill-pointer nil)
            (render-medium-%buffer% medium) buffer))
    buffer))

(defun %medium-stroke-paths (medium paths)
  (when-let ((mirror (medium-drawable medium)))
    (%stroke-paths medium mirror paths
                   (medium-line-style medium)
                   (medium-device-transformation medium)
                   (medium-device-region medium)
                   (transform-region (medium-native-transformation medium)
                                     (medium-ink medium)))))

(defun %medium-fill-paths (medium paths)
  (when-let ((mirror (medium-drawable medium)))
    (%fill-paths mirror paths
                 (medium-device-transformation medium)
                 (medium-device-region medium)
                 (transform-region (medium-native-transformation medium)
                                   (medium-ink medium)))))

(defun %medium-draw-image (target source x y width height to-x to-y)
  (%draw-image target source
               (round x) (round y)
               (round width) (round height)
               (round to-x) (round to-y)))

;;; XXX: used only for medium-draw-text* for now.
(defun %medium-fill-image-mask (medium mask-image x1 y1 x2 y2 mask-dx mask-dy)
  (when-let ((mirror (medium-drawable medium)))
    (%fill-image-mask mirror x1 y1 x2 y2
                      (transform-region (medium-native-transformation medium)
                                        (medium-ink medium))
                      (medium-device-region medium)
                      ;; Stencil
                      mask-image (floor mask-dx) (floor mask-dy))))

(defun %medium-fill-image (medium x1 y1 x2 y2)
  (when-let ((mirror (medium-drawable medium)))
    (%fill-image mirror x1 y1 x2 y2
                 (transform-region (medium-native-transformation medium)
                                   (medium-ink medium))
                 (medium-device-region medium))))

;;; standard medium protocol

(defmethod medium-clear-area ((medium render-medium-mixin) x1 y1 x2 y2)
  (when-let ((mirror (medium-drawable medium)))
    (let ((background (medium-background medium))
          (clip (medium-device-region medium)))
      (with-image-locked (mirror)
        (when-let ((image (image-mirror-image mirror)))
          (%notify-image-updated
           mirror (clear-image (pattern-array image) background x1 y1 x2 y2 clip)))))))

(defmethod medium-draw-rectangle* ((medium render-medium-mixin) x1 y1 x2 y2 filled)
  (let ((transformation (medium-device-transformation medium)))
    (if (and filled (rectilinear-transformation-p transformation))
        (climi::with-transformed-positions* (transformation x1 y1 x2 y2)
          (when (< x2 x1) (rotatef x2 x1))
          (when (< y2 y1) (rotatef y2 y1))
          (%medium-fill-image medium x1 y1 x2 y2))
        (%medium-stroke-paths medium (let ((path (make-path x1 y1)))
                                       (line-to path x2 y1)
                                       (line-to path x2 y2)
                                       (line-to path x1 y2)
                                       (close-path path)
                                       (list path))))))

(defmethod medium-draw-polygon* ((medium render-medium-mixin) coord-seq closed filled)
  (let ((x (elt coord-seq 0))
        (y (elt coord-seq 1)))
    (let ((path (make-path x y)))
      (do ((v 2 (+ 2 v)))
          ((>= v (length coord-seq)))
        (let ((x (elt coord-seq v))
              (y (elt coord-seq (1+ v))))
          (line-to path x y)))
      (when closed
        (close-path path))
      (if filled
          (%medium-fill-paths medium (list path))
          (%medium-stroke-paths medium (list path))))))

(defmethod medium-draw-line* ((medium render-medium-mixin) x1 y1 x2 y2)
  (let ((path (make-path x1 y1)))
    (line-to path x2 y2)
    (%medium-stroke-paths medium (list path))))

(defmethod medium-draw-point* ((medium render-medium-mixin) x y)
  (let* ((line-style (medium-line-style medium))
         (thickness (line-style-effective-thickness line-style medium))
         (path (arc x y (max 1 (/ thickness 2)) pi (+ pi (* 2 pi)))))
    (%medium-fill-paths medium (list path))))

#+ (or)
(defun render-draw-circle*
    (medium center-x center-y radius start-angle end-angle filled)
  (let ((path (arc center-x center-y radius (+ pi start-angle) (+ pi end-angle))))
    (if filled
        (%medium-fill-paths medium (list path))
        (%medium-stroke-paths medium (list path)))))

(defmethod medium-draw-ellipse* ((medium render-medium-mixin) center-x center-y
                                 radius-1-dx radius-1-dy
                                 radius-2-dx radius-2-dy
                                 start-angle end-angle filled
                                 &aux (el (make-ellipse*
                                           center-x center-y
                                           radius-1-dx radius-1-dy
                                           radius-2-dx radius-2-dy
                                           :start-angle start-angle
                                           :end-angle end-angle)))
  (when (region-equal el +nowhere+)
    (return-from medium-draw-ellipse*))
  (multiple-value-bind (cx cy hx hy theta)
      (climi::ellipse-simplified-representation el)
    (declare (ignorable cx cy))
    (let* ((sa (- (* 2 pi) end-angle theta))
           (dalpha (- end-angle start-angle))
           (path (ellipse-arc center-x center-y hx hy theta
                              sa (+ sa dalpha))))
      (when filled
        (line-to path center-x center-y))
      (if filled
          (%medium-fill-paths medium (list path))
          (%medium-stroke-paths medium (list path))))))


(deftype index () `(integer 0 #.array-dimension-limit))
(define-modify-macro roundf () climi::round-coordinate)

#+mezzano
(defparameter +octet-mult-table+
  ;; Signed deltas keep exactly the rounding used by %LERP.
  (let ((table (make-array (* 256 512) :element-type '(signed-byte 16)
                                       :initial-element 0)))
    (dotimes (a 256 table)
      (loop for i from -255 to 255
            do (setf (aref table (+ 256 (ash a 9) i))
                     (* (signum i) (octet-mult a (abs i))))))))

#+mezzano
(defun blend-glyph-mask (pixels stride rgba x1 y1 x2 y2 mask gx gy mask-width)
  ;; DRAW-GLYPH-RUN has clipped to both simple arrays. Walk their backing
  ;; vectors to avoid multidimensional AREF dispatch in the inner loop.
  (declare (optimize (speed 3) (safety 0) (debug 1))
           (type argb-pixel-array pixels) (type stencil-array mask)
           (type argb-pixel rgba)
           (type fixnum stride x1 y1 x2 y2 gx gy mask-width))
  (let ((dst (mezzano.internals::%complex-array-storage pixels))
        (src (mezzano.internals::%complex-array-storage mask))
        (di (+ (* y1 stride) x1))
        (si (+ (* (- y1 gy) mask-width) (- x1 gx))))
    (declare (type (simple-array (unsigned-byte 32) (*)) dst)
             (type (simple-array (unsigned-byte 8) (*)) src)
             (type fixnum si di))
    (let ((fr (ldb (byte 8 16) rgba))
          (fg (ldb (byte 8 8) rgba))
          (fb (ldb (byte 8 0) rgba))
          (fa (ldb (byte 8 24) rgba))
          (table +octet-mult-table+))
      (declare (type (simple-array (signed-byte 16) (*)) table)
               (type fixnum fr fg fb fa))
      (loop for y fixnum from y1 below y2 do
        (loop for i fixnum below (- x2 x1)
              for index fixnum = (+ di i)
              for pixel fixnum = (aref dst index)
              for coverage fixnum = (aref src (the fixnum (+ si i)))
              for alpha fixnum = (if (= fa 255) coverage (octet-mult coverage fa))
              do (let ((r (ldb (byte 8 16) pixel))
                       (g (ldb (byte 8 8) pixel))
                       (b (ldb (byte 8 0) pixel))
                       (a (ldb (byte 8 24) pixel)))
                   (declare (type fixnum r g b a))
                   (cond ((zerop alpha))
                         ((= alpha 255) (setf (aref dst index) rgba))
                         ((/= a 255)
                          (setf (aref dst index)
                                (octet-blend-function* fr fg fb alpha r g b a)))
                         (t
                          ;; Same interpolation as %LERP, sharing the
                          ;; alpha row of the signed multiplication table.
                          (let ((base (+ 256 (ash alpha 9))))
                            (declare (type fixnum base))
                            (flet ((mix (bg ink)
                                     (declare (type octet bg ink))
                                     (+ bg (aref table
                                                 (the fixnum (+ base (- ink bg)))))))
                              (declare (inline mix))
                              (setf (aref dst index)
                                    (logior #xff000000
                                            (the fixnum (ash (the octet (mix r fr)) 16))
                                            (the fixnum (ash (the octet (mix g fg)) 8))
                                            (the octet (mix b fb))))))))))
        (incf di stride)
        (incf si mask-width)))))

#+mezzano
(defun draw-glyph-run (target x y rgba clip direction font glyph-codes length)
  ;; Clip to the actual storage while holding the image lock. The logical
  ;; clip and the native surface may disagree during a resize.
  (with-image-locked (target)
    (when-let* ((image (image-mirror-image target))
                (pixels (pattern-array image)))
      (let ((stride (array-dimension pixels 1)))
        (multiple-value-bind (left top right bottom)
            (clip-pixel-bounds pixels clip 0 0 stride (array-dimension pixels 0))
          (when (and (< left right) (< top bottom))
            (let ((min-x right) (min-y bottom) (max-x left) (max-y top))
              (loop with table = (mcclim-truetype::glyph-table font direction)
                    for i below length
                    for info = (font-glyph-info font (aref glyph-codes i) direction table)
                    for mask = (glyph-info-pixarray info)
                    for gx = (- x (glyph-info-origin-x info))
                    for gy = (- y (glyph-info-origin-y info))
                    for w = (array-dimension mask 1)
                    for h = (array-dimension mask 0)
                    for x1 = (max left gx) for x2 = (min right (+ gx w))
                    for y1 = (max top gy) for y2 = (min bottom (+ gy h))
                    do (when (and (< x1 x2) (< y1 y2))
                         (blend-glyph-mask pixels stride rgba x1 y1 x2 y2 mask gx gy w)
                         (minf min-x x1) (minf min-y y1)
                         (maxf max-x x2) (maxf max-y y2))
                       (incf x (glyph-info-advance-dx info))
                       (incf y (glyph-info-advance-dy info)))
              (when (and (< min-x max-x) (< min-y max-y))
                (%notify-image-updated target (make-rectangle* min-x min-y max-x max-y))))))))))

(defun soft-render-composite-glyphs
    (target x y ink clip direction font glyph-codes length)
  (loop
    for id fixnum from 0 below length
    for code = (aref glyph-codes id)
    ;; compute coordinates
    for x0 fixnum = x then (+ x0 (glyph-info-advance-dx info))
    for y0 fixnum = y then (+ y0 (glyph-info-advance-dy info))
    for info = (font-glyph-info font code direction)
    for glyf = (glyph-info-pixarray info)
    do (let* ((stencil (make-instance 'climi::%ub8-stencil :array glyf))
              (x1 (- x0 (glyph-info-origin-x info)))
              (y1 (- y0 (glyph-info-origin-y info)))
              (x2 (+ x1 (pattern-width stencil)))
              (y2 (+ y1 (pattern-height stencil))))
         (%fill-image-mask target x1 y1 x2 y2 ink clip
                           stencil (- 0 x1) (- 0 y1)))))

(defun draw-glyphs/fast (font glyph-codes length
                         medium x y transformation direction
                         xmin ymin xmax ymax)
  (declare (optimize (speed 3))
           (ignore xmin ymin xmax ymax)
           (type index length))
  (when-let ((mirror (medium-drawable medium)))
    (let ((ink (medium-ink medium))
          (clip (medium-device-region medium)))
      (climi::with-transformed-position (transformation x y)
        (roundf x)
        (roundf y)
        ;; Both paths record damage in device coordinates under the lock.
        #+mezzano
        (when (or (rectanglep clip) (eq clip +everywhere+))
          (when-let ((rgba (uniform-pixel ink)))
            (return-from draw-glyphs/fast
              (draw-glyph-run mirror x y rgba clip direction font glyph-codes length))))
        (soft-render-composite-glyphs
         mirror x y ink clip direction font glyph-codes length)))))

;;; This is conceptually ~similar to what medium-xrender does.
(defun draw-glyphs/ugly (font glyph-codes length
                         medium x y transformation direction
                         xmin ymin xmax ymax)
  (declare (optimize (speed 3))
           (type index length))
  (let* ((width (- xmax xmin))
         (height (- ymax ymin))
         (x0 (- x xmin))
         (y0 (- y ymin))
         (pixmap
           (with-output-to-pixmap (new-medium medium :width width :height height)
             (draw-glyphs/fast font glyph-codes length
                               new-medium x0 y0 +identity-transformation+ direction
                               0 0 width height)))
         (design (image-mirror-image pixmap))
         (transf (compose-translation-with-transformation transformation xmin ymin))
         (pattern (transform-region transf design)))
    (draw-design medium pattern)))

(defmethod medium-draw-text* ((medium render-medium-mixin) string x y
                              start end
                              align-x align-y
                              toward-x toward-y transform-glyphs)
  (if (null end)
      (setf end (length string))
      (minf end (length string)))
  (unless (medium-drawable medium)
    (return-from medium-draw-text*))
  (let* ((port (port medium))
         (text-style (medium-text-style medium))
         (font (text-style-mapping port text-style))
         (glyph-ids (glyph-codes-buffer medium (- end start)))
         (direction (medium-line-direction medium))
         (transformation (mcclim-truetype:text-transformation
                          medium x y toward-x toward-y
                          direction transform-glyphs)))
    (multiple-value-bind (x y xmin ymin xmax ymax)
        (font-prepare-glyphs medium font string start end align-x align-y glyph-ids)
      (with-identity-transformation (medium)
        (if (translation-transformation-p transformation)
            (draw-glyphs/fast font glyph-ids (- end start)
                              medium x y transformation direction
                              xmin ymin xmax ymax)
            (draw-glyphs/ugly font glyph-ids (- end start)
                              medium x y transformation direction
                              xmin ymin xmax ymax))))))
