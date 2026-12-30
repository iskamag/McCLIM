(in-package #:clim-mezzano)

(defclass mezzano-pointer (standard-pointer) ())

(defmethod pointer-position ((pointer mezzano-pointer))
  (multiple-value-bind (buttons x y) (wm:global-mouse-state)
    (declare (ignore buttons))
    (values x y)))

(defclass mezzano-port (render-port-mixin)
  ((windows :initform (make-hash-table :test #'eq) :reader windows)
   (inbox :initform (sync:make-mailbox :name "McCLIM events") :reader inbox)
   (modifiers :initform 0 :accessor modifiers))
  (:default-initargs :dpi (mezzano.gui.scale:scale-px 72)))

(defmethod find-port-type ((type (eql :mezzano)))
  (values 'mezzano-port nil))

(defmethod initialize-instance :after ((port mezzano-port) &key)
  (setf (port-pointer port) (make-instance 'mezzano-pointer :port port))
  (restart-port port))

(defmethod destroy-port :before ((port mezzano-port))
  (map-over-grafts (lambda (graft)
                     (dolist (sheet (copy-list (sheet-children graft)))
                       (sheet-disown-child graft sheet)))
                   port))
