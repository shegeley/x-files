(define-module (x-files packages emacs)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix packages)
  #:use-module (guix gexp)
  #:use-module (guix download)
  #:use-module (guix git-download)
  #:use-module ((guix build-system emacs) #:select (emacs-build-system))
  #:use-module ((gnu packages emacs) #:select (emacs))
  #:use-module ((gnu packages emacs-xyz) #:select (emacs-gptel
                                                   emacs-org-ql
                                                   emacs-tramp))
  #:use-module ((gnu packages admin) #:select (ansible-core))
  #:use-module ((gnu packages bash) #:select (bash-minimal))
  #:use-module ((gnu packages tree-sitter) #:select (tree-sitter-prisma))
  #:use-module (gnu packages))

(define-public emacs-prisma-ts-mode
  (let [(url "https://github.com/nverno/prisma-ts-mode")
        (commit "c63117764dc9e177aea7ddbef23c47feba1523d8")
        (version "1.0.0")
        (hash "19mhcr7v11shhzf1p5b6wbb9b8hx1q0wpzwrxhgypmzvx9837mgz")]
    (package
      (name "emacs-prisma-ts-mode")
      (version (git-version version "1" commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
                (url url)
                (commit commit)))
         (file-name (git-file-name name version))
         (sha256 (base32 hash))))
      (build-system emacs-build-system)
      (arguments (list #:tests? #f))
      (propagated-inputs (list tree-sitter-prisma))
      (home-page url)
      (synopsis "Major mode for Prisma using tree-sitter")
      (description "Tree-sitter based major mode for Prisma schema files.
Provides support for indentation, font-locking, imenu, and structural navigation.")
      (license license:gpl3+))))

(define-public emacs-ultra-scroll
  (let [(url "https://github.com/jdtsmith/ultra-scroll")
        (commit "8aa8e7496b06fd7c3585fcae8275300a77e57730")
        (version "0.7.1")
        (hash "10gnwssk8s8y4krpiqipj2s12v17zslkik0h36b1wfrdvlqp5hmn")]
    (package
      (name "emacs-ultra-scroll")
      (version (git-version version "1" commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
                (url url)
                (commit commit)))
         (file-name (git-file-name name version))
         (sha256 (base32 hash))))
      (build-system emacs-build-system)
      (arguments (list #:tests? #f)) ;; no test suite in repo
      (home-page url)
      (synopsis "Fast, smooth pixel-precision scrolling")
      (description "Ultra-scroll provides smooth, flicker-free pixel scrolling
for Emacs 29.1+, replacing the scrolling of pixel-scroll-precision-mode with a
faster implementation that correctly handles images taller than the window and
works with native compilation.  It requires pixel-level scroll data from the
window system (verified with @code{M-x ultra-scroll-check}).")
      (license license:gpl3+))))

(define-public emacs-gptel-got
  (let [(url "https://codeberg.org/bajsicki/gptel-got")
        (commit "f25c56c4b3fae3bf435e3a82723438b49ac6878b")
        (version "0.0.2")
        (hash "1n0gpzi1liz38xxy2l3cp2jwcw5j2qf1vfz5i29pvhvffqxsz4kh")]
    (package
      (name "emacs-gptel-got")
      (version (git-version version "1" commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
                (url url)
                (commit commit)))
         (file-name (git-file-name name version))
         (sha256 (base32 hash))))
      (build-system emacs-build-system)
      (arguments (list #:tests? #f)) ;; no tests
      (propagated-inputs (list emacs-gptel emacs-org-ql))
      (home-page url)
      (synopsis "LLM Tools for org-mode interaction")
      (description "This is a package which expands the functionality of gptel for interacting with org-mode")
      (license license:gpl3+))))

(define-public emacs-ansible-vault
  (let [(url "https://github.com/freehck/ansible-vault-mode")
        (commit "74f96ce226f51bec203af343f73182ea132749a6")
        (version "0.6.1")
        (hash "1mj07znw8chdxcg0hi07mgay0i9p55sy8fwaw1waxfp47izqvq1x")]
    (package
      (name "emacs-ansible-vault")
      (version (git-version version "1" commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
                (url url)
                (commit commit)))
         (file-name (git-file-name name version))
         (sha256 (base32 hash))))
      (build-system emacs-build-system)
      (arguments
       (list
        #:tests? #f ;; no tests
        #:phases
        #~(modify-phases %standard-phases
            ;; The mode's only external call is the `ansible-vault' CLI, taken
            ;; from a `defcustom' defaulting to the bare name on PATH.  Bake in
            ;; the absolute store path so it works without extra profile setup.
            (add-after 'unpack 'hardcode-ansible-vault-command
              (lambda _
                (substitute* "ansible-vault.el"
                  (("\"ansible-vault\"")
                   (string-append
                    "\"" #$(file-append ansible-core "/bin/ansible-vault")
                    "\""))))))))
      ;; ansible-vault ships in ansible-core; propagate it so the CLI is present
      ;; in the profile as well (the hardcoded path already pins the closure).
      (propagated-inputs (list ansible-core))
      (home-page url)
      (synopsis "Minor mode for editing ansible-vault encrypted files")
      (description "This package provides @code{ansible-vault-mode}, an Emacs
minor mode for transparently editing files encrypted with Ansible Vault.  On
opening an encrypted file it decrypts the buffer with the
@command{ansible-vault} command and re-encrypts it on save, so the plaintext of
a secret never touches disk.")
      (license license:gpl3+))))

;; MessagePack serialization for Emacs (xuchunyang/msgpack.el, the MELPA
;; "msgpack" package); needed by emacs-tramp-rpc >= 0.16 for its binary
;; JSON-RPC framing.  Not in Guix proper.
(define-public emacs-msgpack
  (let ((commit "5353a7b2da854c843cbec4536996242001f63471")
        (revision "0"))
    (package
      (name "emacs-msgpack")
      (version (git-version "0.1.1" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://github.com/xuchunyang/msgpack.el")
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "08pr8ijvfpnzx4bxbj8cjmibk2mlx0ksjwm3dv3lzp3i6cg5mhsw"))))
      (build-system emacs-build-system)
      (arguments (list #:tests? #f))
      (home-page "https://github.com/xuchunyang/msgpack.el")
      (synopsis "MessagePack serialization for Emacs Lisp")
      (description "This package implements the MessagePack binary
serialization format in Emacs Lisp, providing @code{msgpack-pack} and
@code{msgpack-unpack} along with binary object helpers.")
      (license license:gpl3+))))

(define-public emacs-tramp-rpc
  (package
    (name "emacs-tramp-rpc")
    (version "0.16.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/ArthurHeymans/emacs-tramp-rpc")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "06dwikwmw4fzzf6lnfyj6n0cd8ql20swvpdbbvf4zp2fi6vg8rlj"))))
    (build-system emacs-build-system)
    (propagated-inputs (list emacs-tramp emacs-msgpack))
    ;; 0.16's elisp references /bin/sh (eglot raw-mode wrapper, process
    ;; transport); patch-el-files resolves it against this input.
    (inputs (list bash-minimal))
    (arguments
     (list
      #:emacs emacs
      #:lisp-directory "lisp"
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'strip-load-time-autoload-cookies
            ;; tramp-rpc.el marks two forms `;;;###autoload' that call into
            ;; tramp at load time: `tramp-register-foreign-file-name-handler'
            ;; and `add-to-list' on `tramp-methods' (referencing the not-yet-
            ;; defined `tramp-rpc-method').  Copied verbatim into the generated
            ;; autoloads, they void-function/void-variable when the emacs-build-
            ;; system loads the compiled autoloads in isolation to validate
            ;; them.  They are pointless as autoloads anyway: both forms also run
            ;; when tramp-rpc.el itself is loaded, where `tramp' is required and
            ;; `tramp-rpc-method' is defined.  Drop the cookies so the forms live
            ;; only in the library body (as the Commentary's `(require
            ;; 'tramp-rpc)' intends).  Both cookies in this file are these
            ;; load-time tramp calls.
            ;;
            ;; NB: `#:lisp-directory "lisp"' makes the emacs-build-system `unpack'
            ;; phase chdir INTO "lisp" (guix commit acf3d19+), so at this point
            ;; the cwd IS the lisp dir — a literal "lisp/tramp-rpc.el" resolves to
            ;; lisp/lisp/tramp-rpc.el and mkstemp fails ENOENT.  Locate the file
            ;; with `find-files' so the phase works from either cwd.
            (lambda _
              (for-each (lambda (f) (substitute* f ((";;;###autoload") "")))
                        (find-files "." "(^|/)tramp-rpc\\.el$"))))
          (add-before 'patch-el-files 'patch-bin-sh
            ;; 0.16 references /bin/sh in code AND in docstrings as
            ;; \"/bin/sh\"; the standard patch-el-files regex captures the
            ;; trailing escape backslash and fails to resolve "bin/sh\".
            ;; Rewrite the quoted path (matches inside the escaped form too,
            ;; leaving the docstring escapes intact) to the store bash.
            (lambda* (#:key inputs #:allow-other-keys)
              (let ((sh (string-append (assoc-ref inputs "bash-minimal")
                                       "/bin/sh")))
                (substitute* (find-files "." "\\.el$")
                  (("/bin/sh") sh))))))))
    (home-page "https://github.com/ArthurHeymans/emacs-tramp-rpc")
    (synopsis "High-performance TRAMP frontend using JSON-RPC")
    (description
     "A high-performance TRAMP backend for Emacs that uses a binary RPC server
instead of parsing shell command output.")
    (license license:gpl3+)))
