(defpackage #:ui-layout/tests
  (:use #:cl #:rove #:ui-layout)
  (:import-from #:rove-fixtures #:deffixture #:yield #:with-fixtures)
  (:local-nicknames (#:ui #:ui-protocol)
                    (#:headless #:ui-protocol/headless)
                    (#:opt #:optimize-protocol)
                    (#:acc #:optimize-protocol/acceptance)
                    (#:lh #:ui-layout/headless)
                    (#:gallery #:ui-layout/gallery)))
