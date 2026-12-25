(define-module (x-files android magisk)
 #:use-module (guix packages)
 #:use-module (guix download)
 #:use-module (gnu packages compression)
 #:use-module (guix build-system copy)
 #:use-module ((guix licenses) #:prefix license:))

(define-public magisk
 (package
  (name "magisk")
  (version "31.1")
  (source
   (origin
    (method url-fetch)
    (uri (string-append "https://github.com/topjohnwu/Magisk/releases/download/v31.1/Magisk-v" version ".apk"))
    (sha256 (base32 "1ry6db1dgy5p2nksf0mz3sy0av03gg44a348nfgs7bqqlg0gmkl9"))))
  (build-system copy-build-system)
  (synopsis "The Magic Mask for Android")
  (home-page "https://github.com/topjohnwu/Magisk")
  (description "Magisk is a suite of open source software for customizing Android, supporting devices higher than Android 6.0.
Some highlight features:

@itemize
@item MagiskSU: Provide root access for applications
@item Magisk Modules: Modify read-only partitions by installing modules
@item MagiskBoot: The most complete tool for unpacking and repacking Android boot images
@item Zygisk: Run code in every Android applications' processes
@end itemize")
  (license license:gpl3)))
