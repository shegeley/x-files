(define-module (x-files packages emacs kubernetes)
 #:use-module ((guix packages) #:select (package origin base32))
 #:use-module ((guix download) #:select (url-fetch))
 #:use-module ((guix gexp) #:select (gexp))
 #:use-module ((guix build-system emacs) #:select (emacs-build-system))
 #:use-module ((guix licenses) #:prefix license:)
 #:use-module ((gnu packages emacs-build) #:select (emacs-dash emacs-s))
 #:use-module ((gnu packages emacs-xyz) #:select (emacs-magit-popup
                                                  emacs-magit-section
                                                  emacs-request
                                                  emacs-transient
                                                  emacs-with-editor))

 #:export (emacs-kubernetes))

;; MELPA "kubernetes" minus kubernetes-evil.el, per the upstream recipe.
(define emacs-kubernetes
  (package
    (name "emacs-kubernetes")
    (version "0.19.0")
    (source (origin
              (method url-fetch)
              (uri (string-append
                    "https://api.github.com/repos/kubernetes-el/kubernetes-el"
                    "/tarball/refs/tags/" version))
              (file-name (string-append name "-" version ".tar.gz"))
              (sha256
               (base32 "0161xwfsm06sjqhlgn8q91py0swxj7g21xsqpr9avbbfxi9navhv"))))
    (build-system emacs-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'chdir-and-strip
            (lambda _
              ;; GitHub tarballs extract to <owner>-<repo>-<sha>/; emacs
              ;; 'unpack' may or may not chdir into it already.
              (chdir (dirname (car (find-files "." "kubernetes\\.el$"))))
              (delete-file "kubernetes-evil.el")
              (delete-file-recursively "tests"))))))
    (propagated-inputs
     (list emacs-dash
           emacs-magit-popup
           emacs-magit-section
           emacs-request
           emacs-s
           emacs-transient
           emacs-with-editor))
    (home-page "https://github.com/kubernetes-el/kubernetes-el")
    (synopsis "Magit-style porcelain for Kubernetes")
    (description
     "Kubernetes client for Emacs: overview buffers for pods, deployments,
config maps and their logs/exec/describe. For Helm releases see the separate
emacs-kubernetes-helm package.")
    (license license:gpl3+)))
