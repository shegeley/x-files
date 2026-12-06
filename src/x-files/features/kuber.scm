(define-module (x-files features kuber)
  #:use-module (rde features)
  #:use-module (gnu packages emacs-xyz)

  #:use-module (gnu services)
  #:use-module (gnu home services)

  #:use-module (guix gexp)
  #:use-module (guix packages)
  #:use-module (rde features emacs)

  #:use-module (rde home services shells)

  #:use-module ((x-files packages kuber) #:select (helm kubectl))

  #:use-module ((x-files packages emacs kubernetes) #:select (emacs-kubernetes))
  #:use-module ((x-files packages emacs kubernetes-helm) #:select (emacs-kubernetes-helm))

  #:use-module ((x-files services kuber) #:select (k0s-worker-service-type
                                                   k0s-worker-configuration
                                                   k0s-controller-service-type
                                                   k0s-controller-configuration))

  #:export (feature-kuber))

(define-public (emacs-kuber config)
  (if
   (get-value 'emacs config #f)
   (list
    (rde-elisp-configuration-service 'kuber config `()
                                     #:summary "Emacs configuration to control kuber"
                                     #:commentary ""
                                     #:keywords '(k0s k8s kuber docker kubernetes system services control)
                                     #:elisp-packages (list emacs-kubed emacs-kubernetes emacs-kubernetes-helm)))
   '()))

(define zsh:k0s-kubectl-alias
  (simple-service 'kubectl-k0s-alias home-zsh-service-type
                  (home-zsh-extension (zshrc (list "alias kubectl=\"k0s kubectl\"")))))

(define* (feature-kuber
          #:key
          (kubectl kubectl)
          (k0s-controller-config (k0s-controller-configuration
                                  (extra-arguments '("--enable-worker"))))
          (k0s-worker-config (k0s-worker-configuration))
          (kubectl-alias? #t)
          (helm helm)
          ;; Set to #f on client machines that only need kubectl/helm,
          ;; not a local k0s controller/worker (e.g. laptops/desktops
          ;; managing a remote cluster).
          (server? #t)
          ;; ONLY for standalone worker hosts joining a remote controller.
          ;; Never combine with server?: the default controller config runs
          ;; --enable-worker, and two k0s processes fight over the single
          ;; /run/k0s.yaml.lock (zone51 crash-looped on exactly that
          ;; 2026-04..11 until the controller was disabled 2026-11-13).
          ;; Workers on the controller host come from --enable-worker.
          (worker? #f))

  (define (get-home-services config)
    (append (emacs-kuber config)
            (list
             (when (and (get-value 'zsh config #f)
                        kubectl-alias?)
               zsh:k0s-kubectl-alias)
             (simple-service 'packages-for-kuber
                             home-profile-service-type (list helm)))))

  (define (get-system-services config)
    (append
     (list (simple-service 'packages-for-kuber
                           profile-service-type (list kubectl)))
     (if server?
         (list (service k0s-controller-service-type k0s-controller-config))
         '())
     (if worker?
         (list (service k0s-worker-service-type k0s-worker-config))
         '())))

  (feature
   (name 'kuber)
   (home-services-getter get-home-services)
   (system-services-getter get-system-services)
   (values `((kuber? . #t)
             (kuber-provider . k0s)))))
