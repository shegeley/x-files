(define-module (x-files packages emacs prometheus)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix packages)
  #:use-module (guix git-download)
  #:use-module ((guix build-system emacs) #:select (emacs-build-system))

  #:export (emacs-prometheus-mode))

;; emacs-prometheus-mode -- upstream has no releases/tags, so the elisp
;; header version (0.0.1) is combined with the pinned main-branch commit.
;; Two files ship in one package: prometheus-data-mode.el (the actual
;; major mode: font-lock + imenu for the text exposition format) and
;; prometheus-mode.el (only an autoloaded `magic-mode-alist' entry
;; routing buffers starting with "# HELP"/"# TYPE" to it).  Zero
;; dependencies beyond built-in rx/imenu.
(define-public emacs-prometheus-mode
  (let ((url "https://gitlab.com/peterhoeg/prometheus-mode")
        (commit "7d7d9111f785d63873fbf58de7c0f01f0d30cea9")
        (version "0.0.1")
        (hash "1cswykrbh1r5i50c9f72g9xd2qjlzrz35gwaprhy1c8vc2mqq265"))
    (package
      (name "emacs-prometheus-mode")
      (version (git-version version "1" commit))
      (source
       (origin
        (method git-fetch)
        (uri (git-reference
              (url url)
              (commit commit)))
        (sha256 (base32 hash))
        (file-name (git-file-name name version))))
      (build-system emacs-build-system)
      (arguments (list #:tests? #f)) ; no test suite upstream
      (home-page url)
      (synopsis "Major mode for Prometheus text exposition format")
      (description
       "Font-locking and imenu support for buffers holding Prometheus
exporter output (the line-oriented text exposition format): metric names,
@code{# HELP}/@code{# TYPE} directives, metric types, label names and sample
values get dedicated faces; an imenu index is built from the metric families;
buffers are made read-only.  The companion @file{prometheus-mode.el} only
registers an autoloaded @code{magic-mode-alist} entry, so files starting with
@code{# HELP} or @code{# TYPE} are auto-detected regardless of file name.")
      (license license:gpl3+))))
