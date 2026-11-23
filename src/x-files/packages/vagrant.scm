(define-module (x-files packages vagrant)
  #:use-module (guix packages)
  #:use-module (guix gexp)
  #:use-module (guix git-download)
  #:use-module (guix utils)
  #:use-module ((gnu packages virtualization) #:prefix upstream:)
  #:use-module ((gnu packages ruby-xyz) #:prefix ruby-xyz:))

;; Guix's `vagrant' and a few of its transitive Ruby dependencies pin exact
;; gem versions in their installed .gemspec files that have since drifted
;; from what the channel actually provides -- so the real `vagrant` binary
;; fails at runtime with Gem::MissingSpecVersionError before it even gets to
;; parse argv. Each fix below relaxes exactly the pin that broke, the same
;; way upstream's own `relax-requirements' phase already does for
;; rgl/vagrant_cloud/rexml.

;; google-protobuf's own installed gemspec has a *runtime* dependency on
;; rake "~> 13.3"; the channel provides rake 13.1.0. Propagated by both
;; googleapis-common-protos-types and ruby-grpc, below.
(define-public ruby-google-protobuf
  (package
    (inherit ruby-xyz:ruby-google-protobuf)
    (arguments
     (substitute-keyword-arguments
         (package-arguments ruby-xyz:ruby-google-protobuf)
       ((#:phases phases #~%standard-phases)
        #~(modify-phases #$phases
            (add-after 'install 'relax-rake-requirement
              (lambda* (#:key outputs #:allow-other-keys)
                (let* ((out (assoc-ref outputs "out"))
                       (specs (string-append
                               out "/lib/ruby/vendor_ruby/specifications")))
                  (for-each
                   (lambda (f)
                     (substitute* f (("~> 13\\.3") ">= 13.1")))
                   (find-files specs "\\.gemspec$")))))))))))

;; googleapis-common-protos-types pins google-protobuf to "~> 3.18" in its
;; installed gemspec; the channel provides google-protobuf 4.35.1. Propagated
;; by both `vagrant' directly and by `ruby-grpc'.
(define-public ruby-googleapis-common-protos-types
  (package
    (inherit ruby-xyz:ruby-googleapis-common-protos-types)
    (arguments
     (substitute-keyword-arguments
         (package-arguments ruby-xyz:ruby-googleapis-common-protos-types)
       ((#:phases phases #~%standard-phases)
        #~(modify-phases #$phases
            (add-after 'install 'relax-protobuf-requirement
              (lambda* (#:key outputs #:allow-other-keys)
                (let* ((out (assoc-ref outputs "out"))
                       (specs (string-append
                               out "/lib/ruby/vendor_ruby/specifications")))
                  (for-each
                   (lambda (f)
                     (substitute* f (("~> 3\\.18") ">= 3.18")))
                   (find-files specs "\\.gemspec$")))))))))
    (propagated-inputs
     (modify-inputs
         (package-propagated-inputs ruby-xyz:ruby-googleapis-common-protos-types)
       (replace "ruby-google-protobuf" ruby-google-protobuf)))))

;; ruby-grpc itself is fine (its own protobuf pin is ">= 3.25, < 5.0"), but
;; it propagates the broken google-protobuf/googleapis-common-protos-types
;; above.
(define-public ruby-grpc
  (package
    (inherit ruby-xyz:ruby-grpc)
    (propagated-inputs
     (modify-inputs (package-propagated-inputs ruby-xyz:ruby-grpc)
       (replace "ruby-google-protobuf" ruby-google-protobuf)
       (replace "ruby-googleapis-common-protos-types"
         ruby-googleapis-common-protos-types)))))

;; vagrant 2.4.9 needs ruby-vagrant-cloud >= 3.1.2; the channel's 3.1.3
;; propagates ruby-excon, whose test harness builds ruby-puma 7.2.0 -- and
;; puma's gemspec shells out to git, which the build sandbox lacks.  With
;; tests off, drop the harness from excon and skip excon/vagrant-cloud
;; tests (they need live network services).
(define ruby-excon-no-tests
  (package
    (inherit ruby-xyz:ruby-excon)
    (arguments (list #:tests? #f))
    ;; With tests off the whole test harness is dead weight -- and
    ;; ruby-puma 7.2.0's gemspec shells out to git, which the sandbox
    ;; lacks, so it cannot even build.  Drop the harness entirely.
    (native-inputs
     (modify-inputs (package-native-inputs ruby-xyz:ruby-excon)
       (delete "ruby-puma" "ruby-rspec" "ruby-shindo" "ruby-sinatra"
               "ruby-webrick" "ruby-activesupport" "ruby-eventmachine"
               "ruby-open4")))))

(define ruby-vagrant-cloud-fixed
  (package
    (inherit ruby-xyz:ruby-vagrant-cloud)
    (arguments (list #:tests? #f))
    (propagated-inputs
     (modify-inputs (package-propagated-inputs ruby-xyz:ruby-vagrant-cloud)
       (replace "ruby-excon" ruby-excon-no-tests)))))

;; vagrant 2.4.9 (Guix proper still carries 2.3.7): the gemspec switched to
;; s.add_dependency syntax, dropped rgl and the direct grpc/protobuf deps,
;; and pins childprocess ~> 5.1 (which the channel now provides).  Relax the
;; remaining drifted pins (vagrant_cloud, rexml) and the Windows-only gems.
(define-public vagrant
  (package
    (inherit upstream:vagrant)
    (version "2.4.9")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/hashicorp/vagrant")
             (commit (string-append "v" version))))
       (file-name (git-file-name "vagrant" version))
       (sha256
        (base32 "1xhhmcknr9hq61pp34gcdys31f001akbhm56wpgv7r688li09jzi"))))
    (arguments
     (substitute-keyword-arguments (package-arguments upstream:vagrant)
       ((#:phases phases)
        #~(modify-phases #$phases
            (replace 'relax-requirements
              (lambda _
                (substitute* "vagrant.gemspec"
                  (("s\\.required_ruby_version ") "# s.required_ruby_version ")
                  (("s.add_dependency \"vagrant_cloud\", \"~> 3.1.2\"")
                   "s.add_dependency \"vagrant_cloud\"")
                  (("s.add_dependency \"rexml\", \"~> 3.2\"")
                   "s.add_dependency \"rexml\"")
                  ((".*s.add_dependency \"(wdm|winrm(|-elevated|-fs)|rb-kqueue)\".*") "")
                  (("^  gitignore_path = " line)
                   (string-append
                    "all_files.reject! { |file| file.match?(\"vagrant-.*\\.gem\") }\n"
                    line)))))))))
    (propagated-inputs
     (modify-inputs (package-propagated-inputs upstream:vagrant)
       (replace "ruby-googleapis-common-protos-types"
         ruby-googleapis-common-protos-types)
       (replace "ruby-grpc" ruby-grpc)
       (replace "ruby-vagrant-cloud" ruby-vagrant-cloud-fixed)))))

;; vagrant-libvirt depends on `vagrant' as a plain input; rewire it to the
;; fixed package above instead of upstream's broken one.
(define-public vagrant-libvirt
  (package
    (inherit upstream:vagrant-libvirt)
    (inputs
     (modify-inputs (package-inputs upstream:vagrant-libvirt)
       (replace "vagrant" vagrant)))))
