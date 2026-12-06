(define-module (x-files packages containerfile-lsp)
 #:use-module ((guix packages) #:select (package origin base32))
 #:use-module ((guix download) #:select (url-fetch))
 #:use-module ((guix gexp) #:select (gexp))
 #:use-module ((guix licenses) #:prefix license:)
 #:use-module ((guix build-system trivial) #:select (trivial-build-system))
 #:use-module ((gnu packages base) #:select (tar))
 #:use-module ((gnu packages compression) #:select (gzip))
 #:use-module ((gnu packages bash) #:select (bash-minimal))
 #:use-module ((gnu packages node) #:select (node))

 #:export (dockerfile-language-server-nodejs))

;; There is no podman-native LSP; Containerfile IS Dockerfile syntax, so the
;; podman dev story is this server + emacs-dockerfile-mode + eglot. The npm
;; package has 8 pure-JS runtime deps and no prebuilt bundle, so the builder
;; assembles the flat node_modules tree from pinned registry tarballs (node
;; resolves deps by walking parent node_modules dirs — no npm needed).
(define (npm-tarball name version hash)
  (origin
    (method url-fetch)
    (uri (string-append "https://registry.npmjs.org/" name "/-/" name "-" version ".tgz"))
    (sha256 (base32 hash))))

(define %dockerfile-ls-deps
  '(("dockerfile-utils" "0.16.3" "14s5jwwziim5dh81lnkycic3q59qmgbjjnnvvhd1piklr128prmx")
    ("dockerfile-language-service" "0.16.1" "03w9knl3ks7hwfb67brdm7v2y72lc8w7zlz1r5gns8fbh4ckibb4")
    ("dockerfile-ast" "0.7.1" "0acb2yy9y4bw4p19qshpwaga0h8090c6wfk91ry93idcmr70bmc6")
    ("vscode-languageserver" "8.0.2" "1896afy7vv8qjf7damfdichr92zrjc2cfdarfydv0z6dj7akviqz")
    ("vscode-languageserver-protocol" "3.17.3" "1xz8wiwzl3gi5mv80h4jyvq47vhxy90zp6l6payvrxvl93jsdw4f")
    ("vscode-jsonrpc" "8.2.1" "1g1gw6nngkv3daywldnc4lr7gw6crjmrs3zfgn4z34xqx1izk64i")
    ("vscode-languageserver-types" "3.17.3" "1999qlc1dyaii73z5w114caachmlw0arkax5jckrzzql9baphq71")
    ("vscode-languageserver-textdocument" "1.0.8" "1l50cshwhxl6vxk5d013192rq6ib38qb8m5nv62kp5cscjy1q4q7")))

(define dockerfile-language-server-nodejs
  (package
    (name "dockerfile-language-server-nodejs")
    (version "0.15.0")
    (source
     (npm-tarball "dockerfile-language-server-nodejs" version
                  "03a8dxklk7a4lwn482137ax96d965b8px6q1fc1ddn23iywr7vij"))
    (build-system trivial-build-system)
    (arguments
     (list
      #:modules '((guix build utils))
      #:builder
      #~(begin
          (use-modules (guix build utils))
          (let* ((out    #$output)
                 (nm     (string-append out "/lib/node_modules"))
                 (node   (string-append #+node "/bin/node"))
                 (tarbin (string-append #+tar "/bin/tar"))
                 (unpack
                  (lambda (name input)
                    (mkdir-p (string-append nm "/" name))
                    (invoke tarbin "-xf" input
                            "-C" (string-append nm "/" name)
                            "--strip-components=1"))))
            (setenv "PATH" (string-append #+gzip "/bin"))
            (unpack #$name (assoc-ref %build-inputs "source"))
            (for-each
             (lambda (dep-name)
               (unpack dep-name
                       (assoc-ref %build-inputs (string-append "dep-" dep-name))))
             '#$(map car %dockerfile-ls-deps))
            (mkdir-p (string-append out "/bin"))
            (let ((bin (string-append out "/bin/docker-langserver")))
              (call-with-output-file bin
                (lambda (port)
                  (format port "#!~a~%exec ~a ~a \"$@\"~%"
                          (string-append #+bash-minimal "/bin/sh")
                          node
                          (string-append nm "/" #$name "/bin/docker-langserver"))))
              (chmod bin #o555))))))
    (native-inputs
     `(("source" ,source)
       ("node" ,node)
       ("tar" ,tar)
       ("gzip" ,gzip)
       ("bash" ,bash-minimal)
       ,@(map (lambda (dep)
                (list (string-append "dep-" (car dep))
                      (apply npm-tarball dep)))
              %dockerfile-ls-deps)))
    (home-page "https://github.com/rcjsuen/dockerfile-language-server-nodejs")
    (synopsis "Language server for Dockerfiles and Containerfiles")
    (description
     "A language server for Dockerfiles powered by NodeJS, TypeScript, and
VSCode technologies. Works for Podman Containerfiles: the syntax is Dockerfile,
so wire it to @code{dockerfile-mode} via eglot.")
    (license license:expat)))
