(in-package #:clim-mezzano)

;; The port lock serializes native window registration, removal and events.
;; The image lock protects both the render image and its destination surface.
;; Always acquire the port lock first when both are needed.
(defclass mezzano-mirror (image-mirror-mixin)
  ((sheet :initarg :sheet :reader mirror-sheet)
   (window :initform nil :accessor native-window)
   (frame :initform nil :accessor native-frame)
   (mez-pixels :initform nil)
   (width :initform 0)
   (height :initform 0)
   (dx :initform 0)
   (dy :initform 0)
   (last-x :initform nil)
   (last-y :initform nil)
   (on-frame :initform nil)))

(defun copy-opaque-rows (rows columns src si src-stride dst di dst-stride)
  ;; The compositor needs opaque pixels even if an image has an alpha
  ;; channel. Offsets and strides are in pixels, and need not be aligned.
  (declare (type (simple-array (unsigned-byte 32) (*)) src dst)
           (type fixnum rows columns si src-stride di dst-stride)
           (optimize (speed 3) (safety 0) (debug 1)))
  (let* (#+x86-64 (alpha (mezzano.simd.x86-64:make-sse-vector #xff000000))
         #+x86-64 (mask (mezzano.simd.x86-64:pshufd alpha alpha 0)))
    (dotimes (row rows)
      (let ((i 0))
        (declare (type fixnum i))
        #+x86-64
        (macrolet ((copy-four (offset)
                     `(setf (mezzano.simd.x86-64:u32.4-aref dst (the fixnum (+ di i ,offset)))
                            (mezzano.simd.x86-64:por
                             mask (mezzano.simd.x86-64:u32.4-aref src (the fixnum (+ si i ,offset)))))))
          (loop while (<= (+ i 16) columns) do
            (copy-four 0) (copy-four 4) (copy-four 8) (copy-four 12)
            (incf i 16))
          (loop while (<= (+ i 4) columns) do
            (copy-four 0)
            (incf i 4)))
        (loop while (< i columns) do
          (setf (aref dst (the fixnum (+ di i)))
                (logior #xff000000 (aref src (the fixnum (+ si i)))))
          (incf i)))
      (incf si src-stride)
      (incf di dst-stride))))

(defun map-mirror-rectangles (function region width height)
  ;; Image operations use half-open pixel bounds.
  ;; Use the same outward rounding for copying and compositor damage.
  (map-over-region-set-regions
   (lambda (part)
     (unless (region-equal part +nowhere+)
       (with-bounding-rectangle* (x1 y1 x2 y2) part
         (let* ((x (max 0 (floor x1)))
                (y (max 0 (floor y1)))
                (w (- (min width (ceiling x2)) x))
                (h (- (min height (ceiling y2)) y)))
           (when (and (plusp w) (plusp h))
             (funcall function x y w h))))))
   region))

(defun image-mirror-pre-put (mirror mez-pixels dx dy width height dirty-r)
  (let ((image (image-mirror-image mirror)))
    (when (and mez-pixels image (>= dx 0) (>= dy 0))
      (let ((pixels (climi::pattern-array image)))
        (map-mirror-rectangles
         (lambda (x y w h)
           ;; During a resize the image, interior and surface can all
           ;; differ in size. Clamp to both arrays before the unsafe loop.
           (multiple-value-bind (rows columns src si sw dst di dw)
               (mezzano.gui::compute-blit-info-dest-src
                h w pixels y x mez-pixels (+ y dy) (+ x dx))
             (check-type src (simple-array (unsigned-byte 32) (*)))
             (check-type dst (simple-array (unsigned-byte 32) (*)))
             (when (and (plusp rows) (plusp columns))
               (copy-opaque-rows rows columns src si sw dst di dw))))
         dirty-r width height)))))

(defun flush-mirror (mirror)
  (with-image-locked (mirror)
    (with-slots (window mez-pixels dx dy width height) mirror
      (let ((dirty (image-dirty-region mirror)))
        (when (and mez-pixels (not (eq dirty +nowhere+)))
          (image-mirror-pre-put mirror mez-pixels dx dy width height dirty)
          (setf (image-dirty-region mirror) +nowhere+)
          (when window
            (map-mirror-rectangles
             (lambda (x y w h) (wm:damage-window window (+ dx x) (+ dy y) w h))
             dirty width height)))))))

(defmethod port-force-output ((port mezzano-port))
  ;; No compositor operations while iterating the port's live hash table.
  (dolist (mirror (with-port-locked (port)
                    (alexandria:hash-table-values (windows port))))
    (flush-mirror mirror)))

(defun resize-client (mirror w h origin)
  ;; Called under the port lock. Seed the replacement buffer before asking
  ;; the compositor to swap it in, so dragging never exposes a blank surface.
  (with-image-locked (mirror)
    (with-slots (window frame width height dx dy mez-pixels) mirror
      (when (and window (or (/= w width) (/= h height)))
        (multiple-value-bind (l r top b) (widgets:frame-size frame)
          (let* ((surface (gui:make-surface (+ l w r) (+ top h b)))
                 (pixels (gui:surface-pixels surface)))
            (gui::2d-array-bitset h w #xffffffff pixels top l)
            (gui::2d-array-bitblt (min h height) (min w width)
                                  mez-pixels dy dx pixels top l)
            (setf width w height h dx l dy top mez-pixels pixels)
            (widgets:resize-frame frame surface)
            (wm:resize-window window surface :origin origin)))))))

(defmethod set-mirror-geometry ((port mezzano-port) (sheet mirrored-sheet-mixin) region)
  ;; PUT-MIRROR-GEOMETRY is the compositor acknowledgement. Its inherited
  ;; render method updates the image without sending another resize request.
  (with-bounding-rectangle* (x y :width w :height h) region
    (let ((x (round x)) (y (round y)) (w (max 1 (ceiling w))) (h (max 1 (ceiling h)))
          (mirror (sheet-direct-mirror sheet)))
      (with-port-locked (port)
        (when (and (typep mirror 'mezzano-mirror) (native-window mirror))
          (resize-client mirror w h :top-left)
          (with-slots (window dx dy last-x last-y) mirror
            (unless (and (eql x last-x) (eql y last-y))
              (setf last-x x last-y y)
              (wm:move-window window (- x dx) (- y dy))))))
      (values x y (+ x w) (+ y h)))))

(defun open-client (port mirror)
  (let* ((sheet (mirror-sheet mirror))
         (managed (not (typep sheet 'unmanaged-sheet-mixin)))
         (title (if managed (sheet-pretty-name sheet) ""))
         (kind (cond ((not managed) :overlay)
                     ((string-equal title "Listener") :mcclim-listener)
                     (t :mcclim)))
         (border (mezzano.gui.scale:scale-px (if managed 19 2))))
    (with-bounding-rectangle* (x y :width w :height h) (climi::sheet-mirror-geometry sheet)
      (multiple-value-bind (l r top b) (widgets:frame-size (make-instance 'widgets:frame :top border))
        (let* ((fb (sup:current-framebuffer))
               (max-w (if managed (max 1 (- (sup:framebuffer-width fb) l r)) most-positive-fixnum))
               (max-h (if managed (max 1 (- (sup:framebuffer-height fb) top b)) most-positive-fixnum))
               (w (min max-w (max 1 (ceiling w))))
               (h (min max-h (max 1 (ceiling h))))
               (window (wm:make-window (inbox port) (+ l w r) (+ top h b) :name title :kind kind))
               (surface (wm:window-buffer window))
               (pixels (gui:surface-pixels surface))
               (frame (make-instance 'widgets:frame :top border :framebuffer surface
                                     :title title :close-button-p managed :resizablep managed
                                     :minimize-button-p managed
                                     :damage-function (widgets:default-damage-function window)
                                     :set-cursor-function (widgets:default-cursor-function window))))
          (with-image-locked (mirror)
            (setf (slot-value mirror 'width) w (slot-value mirror 'height) h
                  (slot-value mirror 'dx) l (slot-value mirror 'dy) top
                  (slot-value mirror 'last-x) nil (slot-value mirror 'last-y) nil
                  (slot-value mirror 'on-frame) nil
                  (slot-value mirror 'mez-pixels) pixels
                  (native-window mirror) window (native-frame mirror) frame
                  (gethash window (windows port)) mirror)
            (gui::2d-array-bitset h w #xffffffff pixels top l)
            (when (image-mirror-image mirror)
              (setf (image-dirty-region mirror) (make-rectangle* 0 0 w h))))
          (unless (and managed (zerop x) (zerop y))
            (wm:move-window window (- (round x) l) (- (round y) top)))
          (widgets:draw-frame frame))))))

(defun close-client (port mirror)
  (with-port-locked (port)
    (with-image-locked (mirror)
      (let ((window (native-window mirror)))
        (when window
          (remhash window (windows port))
          (setf (native-window mirror) nil (native-frame mirror) nil
                (slot-value mirror 'last-x) nil (slot-value mirror 'last-y) nil
                (slot-value mirror 'on-frame) nil
                (slot-value mirror 'mez-pixels) nil)
          (wm:close-window window))))))

(defmethod realize-mirror ((port mezzano-port) (sheet top-level-sheet-mixin))
  ;; CLIM adopts a disabled sheet before it has laid out its panes.
  ;; Wait until enablement to create the native window at its final size.
  (let ((mirror (make-instance 'mezzano-mirror :sheet sheet)))
    (setf (sheet-direct-mirror sheet) mirror)
    (climi::update-mirror-geometry sheet)
    (when (sheet-enabled-p sheet) (enable-mirror port sheet))
    mirror))

(defmethod enable-mirror ((port mezzano-port) (sheet top-level-sheet-mixin))
  (with-port-locked (port)
    (let* ((mirror (sheet-direct-mirror sheet))
           (window (native-window mirror)))
      (if window
          (wm:unminimize-window window)
          (open-client port mirror)))))

(defmethod disable-mirror ((port mezzano-port) (sheet top-level-sheet-mixin))
  (close-client port (sheet-direct-mirror sheet)))

(defmethod destroy-mirror ((port mezzano-port) (sheet top-level-sheet-mixin))
  (close-client port (sheet-direct-mirror sheet))
  (call-next-method))

(defmethod set-mirror-name ((port mezzano-port) (sheet top-level-sheet-mixin) name)
  (with-port-locked (port)
    (let ((frame (native-frame (sheet-direct-mirror sheet))))
      (when frame
        (setf (widgets:frame-title frame) name)
        (widgets:draw-frame frame)))))

(defmethod set-mirror-icon ((port mezzano-port) (sheet top-level-sheet-mixin) icon)
  ;; Mezzano associates application icons with the window kind.
  (declare (ignore icon)))

(defmethod raise-mirror ((port mezzano-port) (sheet top-level-sheet-mixin))
  (alexandria:when-let ((window (native-window (sheet-direct-mirror sheet))))
    (wm:raise-window window)))

(defmethod shrink-mirror ((port mezzano-port) (sheet top-level-sheet-mixin))
  (alexandria:when-let ((window (native-window (sheet-direct-mirror sheet))))
    (wm:minimize-window window)))

(defmethod unshrink-mirror ((port mezzano-port) (sheet top-level-sheet-mixin))
  (enable-mirror port sheet))

(defmethod set-sheet-pointer-cursor ((port mezzano-port) sheet cursor)
  (let* ((mirror (sheet-mirror sheet))
         (window (and (typep mirror 'mezzano-mirror) (native-window mirror))))
    (when (and window (not (slot-value mirror 'on-frame)))
      (wm:set-window-data
       window :cursor
       (case cursor
         (:none :none)
         ((:scroll-left :horizontal-scroll) :arrow-left)
         (:scroll-right :arrow-right)
         ((:scroll-up :vertical-scroll) :arrow-up)
         (:scroll-down :arrow-down)
         (otherwise :default))))))

(defmethod port-grab-pointer ((port mezzano-port) pointer sheet &key multiple-window)
  (declare (ignore pointer sheet multiple-window))
  t)

(defmethod port-ungrab-pointer ((port mezzano-port) pointer sheet)
  (declare (ignore pointer sheet))
  t)
