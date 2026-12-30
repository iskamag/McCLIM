(in-package #:clim-mezzano)

(defun clim-buttons (bits)
  ;; Mezzano numbers the right button before the middle one.
  (logior (if (logbitp 0 bits) +pointer-left-button+ 0)
          (if (logbitp 1 bits) +pointer-right-button+ 0)
          (if (logbitp 2 bits) +pointer-middle-button+ 0)))

(defmethod pointer-button-state ((pointer mezzano-pointer))
  (clim-buttons (wm:global-mouse-state)))

(defmethod port-modifier-state ((port mezzano-port))
  (modifiers port))

(defun modifier-bits (keys)
  (let ((bits 0))
    (dolist (key keys bits)
      (setf bits (logior bits (case key
                               (:shift +shift-key+)
                               (:control +control-key+)
                               (:meta +meta-key+)
                               (:super +super-key+)
                               (otherwise 0)))))))

(defun key-character (char)
  ;; Mezzano encodes non-character PC keys (arrows, Home/End, F-keys) in
  ;; #x104000+. Also leave Escape as a key-name-only gesture for CLIM menus.
  (unless (or (eql char #\Escape)
              (>= (char-code char) #x104000))
    char))

(defun key-name (char)
  (case char
    (#\Newline :return)
    (#\Rubout :delete)
    (#\Left-Arrow :left)
    (#\Right-Arrow :right)
    (#\Down-Arrow :down)
    (#\Up-Arrow :up)
    (otherwise
     (or (climi::find-keysym-keyname (char-code (char-downcase char)))
         (intern (string-upcase (if (graphic-char-p char)
                                    (string char)
                                    (or (char-name char)
                                        (format nil "U~4,'0X" (char-code char)))))
                 :keyword)))))

(defun client-configuration (mirror)
  (with-slots (window dx dy width height last-x last-y) mirror
    (let ((x (+ (wm:window-x window) dx))
          (y (+ (wm:window-y window) dy)))
      (unless (and (eql x last-x) (eql y last-y))
        (setf last-x x last-y y)
        (make-instance 'window-configuration-event :sheet (mirror-sheet mirror)
                       :region (make-bounding-rectangle x y (+ x width) (+ y height)))))))

(defun mouse-event (port mirror event)
  (let* ((x (wm:mouse-x-position event)) (y (wm:mouse-y-position event))
         (frame (native-frame mirror))
         (sheet (mirror-sheet mirror))
         (change (wm:mouse-button-change event))
         (state (wm:mouse-button-state event))
         (pressed (logand change state)))
    (flet ((pointer (class &rest args)
             (apply #'make-instance class :sheet sheet :pointer (port-pointer port)
                    :x (- x (slot-value mirror 'dx)) :y (- y (slot-value mirror 'dy))
                    :modifier-state (modifiers port) args)))
      (when (or (widgets:in-frame-header-p frame x y)
                (widgets:in-frame-border-p frame x y))
        (setf (slot-value mirror 'on-frame) t)
        (return-from mouse-event
          (handler-case (progn (widgets:frame-mouse-event frame event) nil)
            (widgets:close-button-clicked ()
              (make-instance 'window-manager-delete-event :sheet sheet)))))
      ;; Let the widget clear its hover state and cached border cursor once.
      (when (shiftf (slot-value mirror 'on-frame) nil)
        (widgets:frame-mouse-event frame event))
      (cond ((zerop change) (pointer 'pointer-motion-event))
            ;; PS/2 encodes positive (down) ticks in bit 3 and negative
            ;; (up) ticks in bit 4. Silex applies the scroll quantum.
            ((logbitp 3 pressed)
             (pointer 'pointer-scroll-event :button +pointer-wheel-down+ :delta-y 1))
            ((logbitp 4 pressed)
             (pointer 'pointer-scroll-event :button +pointer-wheel-up+ :delta-y -1))
            ((plusp (clim-buttons change))
             (pointer (if (zerop (clim-buttons pressed))
                          'pointer-button-release-event
                          'pointer-button-press-event)
                      :button (clim-buttons change)))))))

(defun translate-event (port event mirror)
  ;; Return up to two events in delivery order. In particular a compositor
  ;; drag changes the native position without sending a separate move notice.
  (let ((sheet (mirror-sheet mirror)))
    (typecase event
      (wm:key-event
       (let ((key (wm:key-key event)))
         (setf (modifiers port) (modifier-bits (wm:key-modifier-state event)))
         (when key
           (make-instance (if (wm:key-releasep event) 'key-release-event 'key-press-event)
                          :sheet sheet :key-name (key-name key)
                          :key-character (key-character key)
                          :modifier-state (modifiers port)))))
      (wm:mouse-event
       (values (client-configuration mirror) (mouse-event port mirror event)))
      (wm:window-create-event
       (client-configuration mirror))
      (wm:window-activation-event
       (let ((frame (native-frame mirror)))
         (setf (widgets:activep frame) (wm:state event))
         (widgets:draw-frame frame)
         (when (wm:state event)
           (make-instance 'window-manager-focus-event :sheet sheet))))
      (wm:quit-event
       (make-instance 'window-manager-delete-event :sheet sheet))
      (wm:resize-request-event
       (multiple-value-bind (l r top b) (widgets:frame-size (native-frame mirror))
         (resize-client mirror (max 1 (- (max 100 (wm:width event)) l r))
                        (max 1 (- (max 100 (wm:height event)) top b))
                        (wm:resize-origin event)))
       nil)
      (wm:resize-event
       ;; Only acknowledge the most recent surface, not an earlier request.
       (when (eq (slot-value mirror 'mez-pixels)
                 (gui:surface-pixels (wm::resize-new-fb event)))
         (setf (slot-value mirror 'last-x) nil)
         (values (client-configuration mirror)
                 (make-instance 'window-repaint-event :sheet sheet :region +everywhere+)))))))

(defun next-native-event (inbox)
  (let ((event (sync:mailbox-receive inbox :wait-p nil)))
    ;; Coalesce only adjacent resize requests for this same window and
    ;; anchor. Never skip a drag endpoint, key or button transition.
    (when (typep event 'wm:resize-request-event)
      (loop for next = (sync:mailbox-peek inbox :wait-p nil)
            while (and (typep next 'wm:resize-request-event)
                       (eq (wm:window next) (wm:window event))
                       (eq (wm:resize-origin next) (wm:resize-origin event)))
            do (setf event (sync:mailbox-receive inbox :wait-p nil))))
    event))

(defmethod process-next-event ((port mezzano-port) &key wait-function timeout)
  (let* ((inbox (inbox port))
         (deadline (and timeout (+ (get-internal-real-time)
                                   (ceiling (* timeout internal-time-units-per-second))))))
    (loop
      (when (and wait-function (funcall wait-function))
        (return (values nil :wait-function)))
      (let ((event (next-native-event inbox)))
        (when event
          (multiple-value-bind (first second)
              (with-port-locked (port)
                (alexandria:when-let ((mirror (gethash (wm:window event) (windows port))))
                  (translate-event port event mirror)))
            (when first (distribute-event port first))
            (when second (distribute-event port second))
            (when (or first second) (return t))))
        ;; A stream of stale window notifications must not starve a timeout.
        (let ((remaining (and deadline (/ (- deadline (get-internal-real-time))
                                          internal-time-units-per-second))))
          (when (and remaining (not (plusp remaining)))
            (return (values nil :timeout)))
          (unless event
            ;; An arbitrary predicate has no waitable object. Poll it only
            ;; when supplied. Normal event threads sleep until mail arrives.
            (sync:wait-for-objects-with-timeout
             (if wait-function (min 1/100 (or remaining 1/100)) remaining)
             (sync:mailbox-receive-possible-event inbox))))))))
