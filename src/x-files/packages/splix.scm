(define-module (x-files packages splix)
  #:use-module ((guix packages) #:select (package origin base32))
  #:use-module ((guix download) #:select (url-fetch))
  #:use-module ((guix build-system gnu) #:select (gnu-build-system))
  #:use-module ((guix gexp) #:select (gexp))
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module ((gnu packages cups) #:select (cups))
  #:use-module ((gnu packages image) #:select (jbigkit))
  #:use-module ((gnu packages pkg-config) #:select (pkg-config))
  #:use-module ((gnu packages textutils) #:select (recode))
  #:use-module ((gnu packages compression) #:select (zlib))
  #:export (splix))

;;; SpliX 2.0.2 — the OpenPrinting continuation of the old Sourceforge SVN
;;; driver (guix's own splix is pinned to a 2013 fork, svn r315).  The 2.0.x
;;; releases add the models the ML-1865W needs: ml1860/ml1865/ml1865w,
;;; ml1670, m2020/m2070/m262x/m267x/m283x, scx3400, ph3020/ph3052/ph3260,
;;; wc3025/wc3215/wc3225 and the Samsung-based HP Laser 10x/13x.
;;; https://github.com/OpenPrinting/splix
;;;
;;; The release tarball ships pre-generated PPDs only for the legacy set;
;;; everything new is produced at build time from the .drv.in sources with
;;; cups' ppdc (+ recode for the fr/pt_BR variants), hence the extra
;;; `make -C ppd ppd' phase before install — upstream's ppd/Makefile install
;;; target expects the generated files to already exist.

(define splix
  (package
    (name "splix")
    (version "2.0.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://github.com/OpenPrinting/splix/releases/download/"
             version "/splix-" version ".tar.xz"))
       (sha256
        (base32 "0s7h724rljadbwsv7769ywq688lil45199n0c9cmdlmqi9gw6wb2"))))
    (build-system gnu-build-system)
    ;; PPDs have been obsolete since CUPS 1.2 and make up 90% of total size.
    (outputs (list "out" "ppd"))
    (arguments
     (list
      #:make-flags
      #~(list (string-append "CUPSDRV=" #$output "/share/cups/drv")
              (string-append "CUPSFILTER=" #$output "/lib/cups/filter")
              (string-append "CUPSPPD=" #$output:ppd "/share/cups/model")
              "CACHESIZE=100"           ; pages in RAM, ±300 KiB each
              "THREADS=4")              ; compress and print faster
      #:phases
      #~(modify-phases %standard-phases
          (delete 'configure)           ; no configure script
          (add-before 'build 'generate-ppd-files
            ;; The tarball ships pre-generated PPDs only for the legacy
            ;; model set; ml1865w & co. are generated from the .drv.in
            ;; sources with ppdc + recode.  The shipped files' mtimes make
            ;; make skip the master/fr targets (only pt_BR rebuilds), so
            ;; wipe them and force a full regeneration.
            (lambda _
              (for-each delete-file (find-files "ppd" "\\.ppd$"))
              (invoke "make" "-C" "ppd" "ppd")))
          (add-before 'install 'build-drv-files
            (lambda _
              (invoke "make" "-C" "ppd" "drv")))
          (add-after 'install 'install-drv-files
            (lambda* (#:key make-flags #:allow-other-keys)
              (apply invoke "make" "install" "DRV_ONLY=1" make-flags)))
          (add-after 'install 'compress-ppds
            (lambda _
              (for-each (lambda (ppd) (invoke "gzip" "-9" ppd))
                        (find-files #$output:ppd "\\.ppd$")))))
      #:tests? #f))                     ; no test suite
    ;; Full cups (not cups-minimal) in natives: cups-minimal strips the
    ;; share/locale/<lang>/cups_<lang>.po catalogs, and ppdc refuses to
    ;; compile the fr/pt_BR language variants without them ("Unable to find
    ;; localization").  pkg-config: upstream's module.mk resolves cflags/libs
    ;; through it (the old Sourceforge fork hardcoded them).
    (native-inputs (list cups jbigkit pkg-config recode zlib))
    (inputs (list cups))
    (synopsis "QPDL (SPL2) printer driver")
    (description
     "SpliX is a set of CUPS drivers for printers that speak @acronym{QPDL,
Quick Page Description Language}, also called @acronym{SPL2, Samsung Printer
Language version 2}.  These include many laser printers sold by Samsung,
Xerox, Lexmark, Toshiba, and Dell — among them the Samsung ML-1865W.

Colour printers need colour profile files to get better results.  These
``cms'' files are provided by the printer's manufacturer and must be obtained
and installed separately.")
    (home-page "https://openprinting.github.io/splix/")
    (license license:gpl2)))
