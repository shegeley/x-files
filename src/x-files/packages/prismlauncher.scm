(define-module (x-files packages prismlauncher)
  #:use-module (guix build-system cmake)
  #:use-module (gnu packages compression)
  #:use-module (gnu packages pulseaudio)
  #:use-module (gnu packages qt)
  #:use-module (gnu packages xorg)
  #:use-module (gnu packages gl)
  #:use-module (gnu packages java)
  #:use-module (gnu packages kde-frameworks)
  #:use-module ((gnu packages aidc) #:select (qrencode))
  #:use-module ((gnu packages backup) #:select (libarchive))
  #:use-module ((gnu packages cpp) #:select (tomlplusplus))
  #:use-module ((gnu packages linux) #:select (gamemode))
  #:use-module ((gnu packages markup) #:select (cmark))
  #:use-module ((gnu packages pkg-config) #:select (pkg-config))
  #:use-module (gnu packages bash)
  #:use-module (guix packages)
  #:use-module (guix gexp)
  #:use-module (guix git-download)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module ((nonguix licenses) #:prefix non-license:))

;; Vendored from guix-gaming-channels/games.git (games/packages/minecraft.scm)
;; rather than pulling that whole channel: it also carries a few unrelated
;; broken modules (missing (past packages tls), unbound scons-3) that break
;; a `guix pull' of the channel as a whole, even though prismlauncher itself
;; resolves fine standalone.
(define-public prismlauncher
  (package
    (name "prismlauncher")
    (version "11.1.1")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/PrismLauncher/PrismLauncher")
                    (recursive? #t)
                    (commit version)))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "1dm1fdb2z6jyb04ml2jxdqgaxr14a6a4i41r89fdpg22ngx12kkk"))))
    (build-system cmake-build-system)
    (arguments
     `(#:configure-flags
       ;; GCC 14 emits false-positive -Warray-bounds diagnostics in Qt 6.9's
       ;; QVariant rvalue casts (qvariant.h std::exchange inlining); upstream
       ;; builds with -Werror, so downgrade just these to warnings.
       (list "-DCMAKE_CXX_FLAGS=-Wno-error=array-bounds -Wno-error=stringop-overread")
       #:phases
       (modify-phases %standard-phases
         (add-after 'install 'patch-paths
           (lambda* (#:key inputs outputs #:allow-other-keys)
             (let* ((out            (assoc-ref outputs "out"))
                    (bin            (string-append out "/bin/prismlauncher"))
                    (xrandr         (assoc-ref inputs "xrandr"))
                    (jdk            (assoc-ref inputs "openjdk"))
                    (qtwayland      (assoc-ref inputs "qtwayland"))
                    (qtsvg          (assoc-ref inputs "qtsvg")))
               (wrap-program bin
                 ;; jdk on PATH (not propagated -- avoids clobbering whatever
                 ;; other openjdk version is already in the caller's profile).
                 `("PATH" ":" prefix (,(string-append xrandr "/bin")
                                      ,(string-append jdk "/bin")))
                 `("QT_PLUGIN_PATH" ":" prefix ,(map (lambda (package)
                                                       (string-append package "/lib/qt6/plugins"))
                                                     (list qtwayland qtsvg)))
                 `("LD_LIBRARY_PATH" ":" prefix
                   (,@(map (lambda (dep)
                             (string-append (assoc-ref inputs dep)
                                            "/lib"))
                           '("libx11" "libxext" "libxcursor"
                             "libxrandr" "libxxf86vm" "pulseaudio" "mesa")))))
               #t))))))
    (native-inputs (list extra-cmake-modules pkg-config))
    (inputs (list bash-minimal ; for wrap-program
                  cmark                  ;Markdown rendering, new in 11.x
                  gamemode               ;gamemode client library, new in 11.x
                  libarchive             ;archive handling, new in 11.x
                  qrencode               ;QR code rendering, new in 11.x
                  tomlplusplus           ;TOML config parsing, new in 11.x
                  zlib
                  qtbase
                  qt5compat
                  qtnetworkauth
                  qtwayland
                  qtsvg
                  xrandr
                  libx11
                  libxext
                  libxcursor
                  libxrandr
                  libxxf86vm
                  pulseaudio
                  mesa
                  `(,openjdk17 "jdk")))
    (home-page "https://prismlauncher.org/")
    (synopsis "Free, open source launcher for Minecraft")
    (description
     "Allows you to have multiple, separate instances of Minecraft (each with
their own mods, texture packs, saves, etc), and helps you manage them and
their associated options with a simple interface.")
    (license (list license:gpl3          ; PolyMC, launcher
                   license:expat         ; MinGW runtime, lionshead, tomlc99
                   license:lgpl3         ; Qt 5/6
                   license:lgpl3+        ; libnbt++
                   license:lgpl2.1+      ; rainbow (KGuiAddons)
                   license:isc           ; Hoedown
                   license:silofl1.1     ; Material Design Icons
                   license:lgpl2.1       ; Quazip
                   license:public-domain ; xz-minidec, murmur2, xz-embedded
                   license:bsd-3         ; ColumnResizer, O2 (Katabasis fork),
                                         ; gamemode, localpeer
                   license:asl2.0        ; classparser, systeminfo
                   ;; Batch icon set:
                   (non-license:nonfree "file://COPYING.md")))))
