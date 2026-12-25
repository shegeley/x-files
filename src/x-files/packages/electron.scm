(define-module (x-files packages electron)
  #:use-module ((nongnu packages electron)  #:select (electron-36))
  #:use-module ((guix packages)             #:select (package
                                                      origin
                                                      base32))
  #:use-module ((guix download)             #:select (url-fetch/zipbomb)))

;; (x-files packages kadr) pins this exact version in its
;; package-lock.json.  nongnu's own (nongnu packages electron) tops out at
;; electron-36; every major bump there from 27..36 has been a mechanical
;; (inherit ...) + new version/source with no chromium-binary-build-system
;; or install-plan changes (confirmed via nonguix's own git history for
;; electron.scm), so the same mechanical bump is applied here for 42.
(define-public electron-42
  (package
    (inherit electron-36)
    (version "42.11.18")
    (source
     (origin
       (method url-fetch/zipbomb)
       (uri (string-append "https://github.com/electron/electron/releases/download/v"
                           version "/electron-v" version "-linux-x64.zip"))
       (sha256
        (base32 "15hs9280xskz097nwvgv01q7lly8mfxqhj26s0yl26plblz6j0y7"))))))

;; kadr v0.9.0 moved its package-lock to Electron 44; same mechanical bump
;; as electron-42 above.
(define-public electron-44
  (package
    (inherit electron-42)
    (version "44.12.0")
    (source
     (origin
       (method url-fetch/zipbomb)
       (uri (string-append "https://github.com/electron/electron/releases/download/v"
                           version "/electron-v" version "-linux-x64.zip"))
       (sha256
        (base32 "18r1mh2j2zw6s6jfcsaigswraflw4rm1fk791lxvcnkk0a8bmqbw"))))))
