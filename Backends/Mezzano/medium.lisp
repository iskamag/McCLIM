(in-package #:clim-mezzano)

(defclass mezzano-medium (render-medium-mixin) ())

(defmethod make-medium ((port mezzano-port) sheet)
  (make-instance 'mezzano-medium :port port :sheet sheet))

(defmethod medium-force-output ((medium mezzano-medium))
  (let ((mirror (medium-drawable medium)))
    (when (typep mirror 'mezzano-mirror)
      (flush-mirror mirror))))

(defmethod medium-finish-output ((medium mezzano-medium))
  (medium-force-output medium))
