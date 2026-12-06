(define-module (x-files packages emacs kubernetes-helm)
 #:use-module ((guix packages) #:select (package origin base32))
 #:use-module ((guix download) #:select (url-fetch))
 #:use-module ((guix gexp) #:select (gexp))
 #:use-module ((guix build-system emacs) #:select (emacs-build-system))
 #:use-module ((guix licenses) #:prefix license:)
 #:use-module ((gnu packages emacs-xyz) #:select (emacs-yaml-mode))

 #:export (emacs-kubernetes-helm))

;; Helm-the-package-manager (NOT the emacs framework) for Emacs: edit chart
;; values in a yaml buffer and helm upgrade --install through the helm CLI.
;; kubernetes-el itself ships no helm support in 0.19 — this is the MELPA
;; kubernetes-helm by abrochard, pinned to commit.
(define emacs-kubernetes-helm
  (package
    (name "emacs-kubernetes-helm")
    (version "0.0.1-1.f70e2ef")
    (source (origin
              (method url-fetch)
              (uri (string-append
                    "https://api.github.com/repos/abrochard/kubernetes-helm"
                    "/tarball/f70e2efa6ef869143ccb2f158f4ab7df91dcc58f"))
              (file-name (string-append name "-" version ".tar.gz"))
              (sha256
               (base32 "1warwjdyqczy1vcr2rw3hp69q8gcvq2wyq9lz3arch7r1aahnd6x"))))
    (build-system emacs-build-system)
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'chdir
            (lambda _
              ;; GitHub tarballs extract to <owner>-<repo>-<sha>/; emacs
              ;; 'unpack' may or may not chdir into it already.
              (chdir (dirname (car (find-files "." "kubernetes-helm\\.el$")))))))))
    (propagated-inputs (list emacs-yaml-mode))
    (home-page "https://github.com/abrochard/kubernetes-helm")
    (synopsis "Manage Kubernetes Helm charts and releases from Emacs")
    (description
     "Utility functions and bindings to interact with Helm, the Kubernetes
package manager: list releases, edit values in a yaml buffer, and run
@command{helm upgrade --install} on charts through the helm CLI.")
    (license license:gpl3+)))
