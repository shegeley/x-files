(define-module (x-files packages terraform)
  #:use-module (guix download)
  #:use-module (guix gexp)
  #:use-module (guix build-system copy)
  #:use-module (guix packages)
  #:use-module ((gnu packages compression) #:select (unzip))
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (nonguix licenses))

(define terraform-version "1.17.3")

(define target->terraform-target
  '(("x86_64-linux"  . "amd64")
    ("aarch64-linux" . "arm64")))

(define target->terraform-hash
  '(("x86_64-linux"  . "0405rl605vfxbr2y447wd4b2paik8bz4n0qr854b2sly5czdl860")
    ("aarch64-linux" . "1nw5m625i7p3w5n7wvxm1b6zji4bgg1a58inxzfw5fcazndwfxpp")))

(define-public terraform
  (let* [(target          (or (%current-target-system) (%current-system)))
         (terraform-target (assoc-ref target->terraform-target target))
         (hash             (assoc-ref target->terraform-hash target))]
    (package
      (name "terraform")
      (version terraform-version)
      (source
       (origin
         (method url-fetch)
         (uri (string-append
               "https://releases.hashicorp.com/terraform/" version
               "/terraform_" version "_linux_" terraform-target ".zip"))
         (sha256 (base32 hash))))
      (build-system copy-build-system)
      (native-inputs (list unzip))
      (arguments
       (list
        #:install-plan #~'(("terraform" "bin/"))
        #:phases
        #~(modify-phases %standard-phases
            (replace 'unpack
              (lambda* (#:key source #:allow-other-keys)
                (invoke "unzip" source)
                (chmod "terraform" #o755))))))
      (supported-systems (map car target->terraform-target))
      (home-page "https://www.terraform.io")
      (synopsis "Infrastructure as code tool to build, change, and version infrastructure")
      (description
       "Terraform is an infrastructure as code tool that lets you define both
cloud and on-premises resources in human-readable configuration files that you
can version, reuse, and share.  It uses a declarative configuration language
(HCL) to describe the desired state of infrastructure, then plans and applies
the changes needed to reach that state, tracking resource dependencies and
state across runs.")
      (license (nonfree "https://www.hashicorp.com/bsl")))))
