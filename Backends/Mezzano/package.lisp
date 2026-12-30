(defpackage #:clim-mezzano
  (:use #:clim-lisp #:clim #:clime #:climb)
  (:local-nicknames (#:gui #:mezzano.gui)
                    (#:wm #:mezzano.gui.compositor)
                    (#:widgets #:mezzano.gui.widgets)
                    (#:sup #:mezzano.supervisor)
                    (#:sync #:mezzano.sync))
  (:import-from #:mcclim-render
                #:render-port-mixin #:render-medium-mixin #:image-mirror-mixin
                #:image-mirror-image #:image-dirty-region #:with-image-locked))
