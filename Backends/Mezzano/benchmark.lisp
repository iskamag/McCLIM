;;;; Load manually after mcclim-mezzano. Exercise a real window and its mirror.
(in-package #:clim-mezzano)

(defun measure-render (name repetitions thunk)
  (funcall thunk)
  (let ((samples
          (loop repeat 5
                for start = (get-internal-real-time)
                do (dotimes (i repetitions) (funcall thunk))
                collect (round (* 1000000 (- (get-internal-real-time) start))
                               (* repetitions internal-time-units-per-second)))))
    (format t "~&~A us/op ~S median ~D~%" name samples
            (third (sort (copy-list samples) #'<)))
    (finish-output)))

(defun benchmark-render (stream)
  "Use a fresh 720 x 480 OPEN-WINDOW-STREAM with :SCROLL-BARS NIL.
Times include the port flush for PAGE, but do not wait for scanout."
  (let* ((port (port stream))
         (mirror (sheet-mirror stream))
         (image (image-mirror-image mirror))
         (region (make-rectangle* 0 0 640 400)))
    (with-output-recording-options (stream :record nil :draw t)
      (flet ((paint-page ()
               (draw-rectangle* stream 0 0 690 450 :ink +white+)
               (draw-rectangle* stream 12 12 678 48 :ink +blue+)
               (draw-text* stream "McCLIM on Mezzano" 25 36 :ink +white+)
               (dotimes (i 16)
                 (draw-text* stream "The quick brown fox jumps over the lazy dog.  0123456789"
                             25 (+ 75 (* i 23)) :ink +black+))
               (port-force-output port)))
        (measure-render "Solid fill 640x400" 2500
                        (lambda () (clim-render:fill-image (pattern-array image) +blue+
                                                           0 0 640 400 +everywhere+)))
        (measure-render "Scroll up 640x400" 1000
                        (lambda () (clim-render:copy-image image 0 16 640 400 image 0 0)))
        (with-slots (mez-pixels dx dy width height) mirror
          (measure-render "Mirror copy 640x400" 1000
                          (lambda () (image-mirror-pre-put mirror mez-pixels dx dy
                                                           width height region))))
        (measure-render "Text only, four rows" 80
                        (lambda ()
                          (dotimes (i 4)
                            (draw-text* stream "The quick brown fox jumps over the lazy dog.  0123456789"
                                        25 (+ 75 (* i 23)) :ink +black+))
                          (port-force-output port)))
        (measure-render "Page" 32 #'paint-page)))))

(defun benchmark-frame (frame)
  (let* ((*application-frame* frame)
         (sheet (frame-top-level-sheet frame))
         (port (port sheet)))
    (measure-render "Frame repaint" 3
                    (lambda ()
                      (repaint-sheet sheet (sheet-region sheet))
                      (port-force-output port)))))
