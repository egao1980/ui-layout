;;; ui-layout/headless: layouts solved for a headless run, so tests assert
;;; rectangles and cores on every platform (brief: "UY contract", The headless
;;; solve). Only exported names of ui-layout, ui-protocol and
;;; ui-protocol/headless are used.
(defpackage #:ui-layout/headless
  (:use #:cl)
  (:local-nicknames (#:ui #:ui-protocol)
                    (#:headless #:ui-protocol/headless)
                    (#:layout #:ui-layout))
  (:export #:headless-layout #:headless-rectangles))
