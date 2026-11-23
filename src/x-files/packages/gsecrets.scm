(define-module (x-files packages gsecrets)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module ((gnu packages bash) #:select (bash-minimal))
  #:use-module ((gnu packages freedesktop) #:select (desktop-file-utils))
  #:use-module ((gnu packages gettext) #:select (gettext-minimal))
  #:use-module ((gnu packages glib) #:select (glib
                                               gobject-introspection
                                               python-pygobject))
  #:use-module ((gnu packages gnome) #:select (libadwaita))
  #:use-module ((gnu packages gtk) #:select (gtk gtksourceview))
  #:use-module ((gnu packages pkg-config) #:select (pkg-config))
  #:use-module ((gnu packages python) #:select (python))
  #:use-module ((gnu packages python-crypto) #:select (python-pykcs11
                                                         python-pykeepass
                                                         python-pyotp
                                                         python-zxcvbn-rs-py))
  #:use-module ((gnu packages python-xyz) #:select (python-validators))
  #:use-module ((gnu packages security-token) #:select (opensc python-yubico))
  #:use-module ((gnu packages python-build) #:select (python-setuptools
                                                       python-wheel))
  #:use-module ((gnu packages python-web) #:select (python-requests))
  #:use-module (guix build-system meson)
  #:use-module ((guix build-system pyproject) #:select (pyproject-build-system))
  #:use-module ((guix download) #:select (url-fetch))
  #:use-module (guix gexp)
  #:use-module (guix git-download)
  #:use-module (guix packages))

;; New in GSecrets 14.1: the password-audit feature checks breaches through
;; pyhibp (Have I Been Pwned client).
(define-public python-pyhibp
  (package
    (name "python-pyhibp")
    (version "4.2.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://files.pythonhosted.org/packages/3a/4a/"
             "2bebc8a6f3230b0b0c39aae4cd05eed23cdb9ccf5914e08277f443a66c4a/"
             "pyhibp-" version ".tar.gz"))
       (sha256
        (base32 "1vb75hzlhsb6qn53np0vpd7pawspnkfyb0mdim1w6fn418z3hp42"))))
    (build-system pyproject-build-system)
    ;; Tests query the live HIBP API.
    (arguments (list #:tests? #f))
    (native-inputs (list python-setuptools python-wheel))
    (propagated-inputs (list python-requests))
    (home-page "https://gitlab.com/kitsunix/pyHIBP/pyHIBP")
    (synopsis "Have I Been Pwned API client")
    (description "Python client for the Have I Been Pwned breach and
password-range APIs, used by GSecrets to check stored passwords against
known breaches.")
    (license license:agpl3+)))

;; Upstream (GNOME World / Secrets, aka "GSecrets") does not tag releases in
;; git; `meson.build' carries the released version number as plain data.
;; Pin to the commit the "14.1" tag resolves to (tags are mutable refs; the
;; commit is not).
(define %gsecrets-version "14.1")
(define %gsecrets-commit "ff241d11d91c9528eba8c132c3310b5253132f9a")

(define gsecrets-source
  (origin
    (method git-fetch)
    (uri (git-reference
          (url "https://gitlab.gnome.org/World/secrets")
          (commit %gsecrets-commit)))
    (file-name (git-file-name "gsecrets" %gsecrets-version))
    (sha256
     (base32 "0276gz4hmclqf44y4hn8yj5jgfh87n8myi72xyafvqd014qz32d9"))))

(define-public gsecrets
  (package
    (name "gsecrets")
    (version %gsecrets-version)
    (source gsecrets-source)
    (build-system meson-build-system)
    (arguments
     (list
      #:glib-or-gtk? #t
      ;; The meson tests shell out to pytest (not a build dependency here)
      ;; and exercise SafeGroup/SafeEntry against a live GSettings schema;
      ;; not worth wiring up for a first packaging pass.
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          ;; `gsecrets/main.py.in' bakes the exact python3 path found at
          ;; configure time straight into the installed script's shebang
          ;; (`#!@PYTHON@'), so PyGObject/GTK/pykeepass etc. must already be
          ;; on that python's search path.  `glib-or-gtk-wrap' only takes
          ;; care of GSettings-schema/typelib search paths for compiled
          ;; binaries; add PYTHONPATH ourselves the same way komikku does.
          (add-after 'glib-or-gtk-wrap 'python-and-gi-wrap
            (lambda* (#:key outputs #:allow-other-keys)
              ;; Since 14.1 the launcher no longer inserts its own module
              ;; directory into sys.path, so prepend the output's
              ;; site-packages to GUIX_PYTHONPATH explicitly.
              (let ((site (string-append
                           (car (find-files (string-append #$output "/lib")
                                            "^python3\\." #:directories? #t))
                           "/site-packages")))
                (wrap-program (search-input-file outputs "bin/secrets")
                  `("GUIX_PYTHONPATH" = (,site ,(getenv "GUIX_PYTHONPATH")))
                  `("GI_TYPELIB_PATH" = (,(getenv "GI_TYPELIB_PATH")))))))
          ;; `const.py' hardcodes PKCS11_LIB as $prefix/lib/opensc-pkcs11.so
          ;; for the hardware-key unlock provider, which never exists inside
          ;; this package's own output.  Point it at the real opensc module
          ;; instead so PKCS11/YubiKey unlock works out of the box.
          (add-after 'install 'fix-pkcs11-lib-path
            (lambda* (#:key outputs #:allow-other-keys)
              (let* ((out (assoc-ref outputs "out"))
                     (site (car (find-files out "^const\\.py$"))))
                (substitute* site
                  (("PKCS11_LIB = .*")
                   (string-append
                    "PKCS11_LIB = \""
                    #$(file-append opensc "/lib/opensc-pkcs11.so")
                    "\"\n")))))))))
    (native-inputs
     (list desktop-file-utils
           gettext-minimal
           `(,glib "bin")
           `(,gtk "bin")
           gobject-introspection
           pkg-config))
    (inputs
     (list bash-minimal
           gtk
           gtksourceview
           libadwaita
           opensc
           python
           python-pygobject
           python-pykcs11
           python-pykeepass
           python-pyotp
           python-pyhibp
           python-validators
           python-yubico
           python-zxcvbn-rs-py))
    (home-page "https://apps.gnome.org/Secrets/")
    (synopsis "Password and KeePass database manager for GNOME")
    (description
     "GSecrets (upstream project name @code{Secrets}) is a password manager
for GNOME, compatible with the KeePass @file{.kdbx} database format.  It can
unlock databases with a password, a key file, a hardware PKCS#11 token, or a
combination of these, generate strong passwords, and check saved entries
against Have I Been Pwned's leaked-password database.")
    (license license:gpl3+)))
