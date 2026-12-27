;;; ui-layout/gallery: programs that use the constrained container, with a
;;; script and checks each, in the shape of ui-protocol/gallery (brief: "UY
;;; contract", Gallery). Plain ui-protocol programs; no backend code.
(defpackage #:ui-layout/gallery
  (:use #:cl)
  (:local-nicknames (#:ui #:ui-protocol)
                    (#:layout #:ui-layout))
  (:export #:layout-gallery-names #:layout-gallery-program
           #:layout-gallery-script #:layout-gallery-checks
           ;; the same under the names of ui-protocol/gallery
           #:gallery-names #:gallery-program #:gallery-script #:gallery-checks
           #:gallery-agent-script))
