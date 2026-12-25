(define-module (x-files packages flutter)
  #:use-module ((guix packages) #:select (package origin base32
                                          package-version package-license))
  #:use-module ((guix download) #:select (url-fetch))
  #:use-module ((guix gexp) #:select (gexp computed-file))
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module ((guix build-system trivial) #:select (trivial-build-system))
  #:use-module ((gnu packages) #:select (specification->package
                                         specification->package+output))
  #:use-module ((nonguix build-system binary) #:select (binary-build-system))
  #:use-module ((nonguix multiarch-container)
                #:select (fhs-union fhs-min-libs
                          nonguix-container nonguix-container->package))

  #:export (flutter flutter-bin))

;;; Flutter SDK — official binary repack + nonguix FHS container, modelled on
;;; (gundroid studio): the read-only SDK in the store is copied into the
;;; sandbox home on first launch (flutter tool self-manages bin/cache,
;;; artifacts and pub downloads there — it cannot live read-only), then runs
;;; from that writable copy with FLUTTER_ROOT set.
;;;
;;; Layout mirrors nixpkgs only in spirit; unlike their source-bootstrapped
;;; flutter-tool + per-platform artifacts, this is a straight FHS sandbox for
;;; the vendor SDK, same technique as Steam/Android Studio in nonguix.

(define %flutter-version "3.50.4")

(define flutter-bin
  (package
    (name "flutter-bin")
    (version %flutter-version)
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://storage.googleapis.com/flutter_infra_release/releases/"
             "stable/linux/flutter_linux_" version "-stable.tar.xz"))
       (sha256
        (base32 "0s7lmfw0n5gqbrlkxl0jnhzwq48dngvxa5qbax9icjxi3ypcbqj2"))))
    (build-system binary-build-system)
    (supported-systems '("x86_64-linux"))
    (arguments (list #:validate-runpath? #f))
    (inputs
     ;; Runtime deps of the flutter TOOL (a bash script family around the dart
     ;; binaries).  Deps for building linux-desktop apps live in the FHS
     ;; union below, not here.
     (map specification->package
      '("bash" "coreutils" "findutils" "grep" "sed" "which" "file"
        "git" "curl" "nss-certs" "procps"
        "tar" "xz" "gzip" "bzip2" "unzip" "zlib")))
    (synopsis "Flutter SDK (official binary, unpatched)")
    (description
     "The official Flutter SDK tarball: the @command{flutter} tool, the Dart
SDK, and the engine artifacts, repacked unmodified.  Use @code{flutter} (the
FHS container) for a runnable toolchain.")
    (home-page "https://flutter.dev")
    (license license:bsd-3)))

(define flutter-launcher
  (computed-file
   "flutter-fhs-run"
   #~(begin
       (call-with-output-file #$output
         (lambda (port)
           (format port "#!/bin/sh
# Materialize a writable SDK copy on first launch: the flutter tool
# self-manages bin/cache and downloads artifacts — it cannot live
# read-only in the store.
set -e
DATA_HOME=${XDG_DATA_HOME:-$HOME/.local/share}
SDK=${FLUTTER_ROOT:-$DATA_HOME/flutter-sdk}
if [ ! -x \"$SDK/bin/flutter\" ]; then
  mkdir -p \"$DATA_HOME\"
  cp -a \"~a\" \"$SDK\"
  chmod -R u+rwX,go-w \"$SDK\"
fi
export FLUTTER_ROOT=\"$SDK\"
exec \"$SDK/bin/flutter\" \"$@\"
" #$flutter-bin)))
       ;; computed-file outputs land in the store mode 0444; this one is
       ;; exec'd directly (execvp) by the FHS container entrypoint.
       (chmod #$output #o755))))

(define flutter-sdk
  (package
    (name "flutter-sdk")
    (version %flutter-version)
    (source #f)
    (build-system trivial-build-system)
    (inputs (list flutter-bin))
    (arguments
     (list
      #:modules '((guix build utils))
      #:builder
      #~(begin
          (use-modules (guix build utils))
          (let* ((out #$output)
                 (bin-dir (string-append out "/bin")))
            (mkdir-p bin-dir)
            (symlink #$flutter-launcher
                     (string-append bin-dir "/flutter-fhs-run"))))))
    (synopsis "flutter-bin with the FHS launcher script")
    (description "Union of the Flutter SDK repack and the launcher that
materializes a writable SDK copy in the sandbox home.")
    (home-page "https://flutter.dev")
    (license license:bsd-3)))

;; Libraries the flutter tool and built linux-desktop apps link against at
;; runtime.  Extends the nixpkgs wrapper's appRuntimeDeps/buildTools lists.
;; specification->package+output returns TWO values (package + output); keep
;; the output as the third tuple element or output-qualified specs like
;; "glib:bin" and "util-linux:lib" silently fall back to "out".
(define flutter:specs
  (map (lambda (s)
         (call-with-values (lambda () (specification->package+output s))
           (lambda (pkg output)
             (if (string=? output "out")
                 (list s pkg)
                 (list s pkg output)))))
       '("bash" "coreutils" "findutils" "grep" "sed" "which" "file"
         "git" "curl" "nss-certs" "procps"
         "tar" "xz" "gzip" "bzip2" "unzip" "zlib"
         ;; linux-desktop app toolchain (flutter build linux)
         "clang" "cmake" "ninja" "pkg-config"
         "gtk+" "glib" "glib:bin" "pango" "cairo" "at-spi2-core" "gdk-pixbuf"
         "harfbuzz" "libepoxy" "libx11" "libdeflate"
         "util-linux:lib"   ;; libblkid, libuuid
         ;; running the built apps
         "mesa" "fontconfig" "freetype")))

(define flutter:union
  (fhs-union (append fhs-min-libs flutter:specs) #:name "flutter-fhs"))

(define flutter:exposed '("/etc/machine-id"))

(define flutter:shared
  '("/tmp/.X11-unix"
    "/dev/shm"
    "/dev/dri"))      ;; GPU render nodes for `flutter run' on linux desktop

(define flutter:preserved-env
  '("^DISPLAY$" "^XAUTHORITY$" "^WAYLAND_DISPLAY$"
    "^XDG_RUNTIME_DIR$" "^PULSE_SERVER$"
    "^DRI_PRIME$" "^MESA_" "^LIBVA_DRIVER_NAME$"
    "^RADV_" "^AMD_" "^ANV_" "^INTEL_"
    "^VK_ICD_FILENAMES$" "^VK_DRIVER_FILES$" "^VK_LOADER_"
    "^__GLX_VENDOR_LIBRARY_NAME$" "^__GL_" "^__NV_PRIME_RENDER_OFFLOAD$"
    "^__VK_LAYER_NV_" "^NVD_BACKEND$"
    ;; flutter tool + pub downloads may need the host's proxy
    "_PROXY$" "_proxy$"))

(define flutter-container
  (nonguix-container
   (name "flutter-fhs")
   (binary-name "flutter")
   (wrap-package flutter-sdk)
   (run "/bin/flutter-fhs-run")
   (union64 flutter:union)
   (union32 flutter:union)          ; x86_64-only SDK — reuse the 64-bit union
   (exposed flutter:exposed)
   (shared flutter:shared)
   (preserved-env flutter:preserved-env)
   (synopsis "Flutter SDK running in a Guix FHS container")
   (description
    "Flutter packaged as a nonguix multiarch (FHS) container, mirroring
(gundroid studio).  Launch it with @command{flutter}.  On first launch the
read-only store SDK is copied to @file{~/.local/share/flutter-sdk} (inside
the sandbox home, @file{~/.local/share/guix-sandbox-home} by default), which
the tool then self-manages: artifact downloads, pub cache and project builds
all live in the sandbox.")))

(define-public flutter
  (nonguix-container->package flutter-container))

flutter
