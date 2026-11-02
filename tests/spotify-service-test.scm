(use-modules ((ares suitbl) #:select (current-test-runner get-state
                                    is make-suitbl suite test))
             ((ares suitbl state) #:select (get-run-history))
             (guix gexp)
             ((guix derivations) #:select (build-derivations derivation->output-path))
             ((guix store) #:select (run-with-store set-build-options with-store))
             ((ice-9 popen) #:select (close-pipe open-pipe*))
             ((ice-9 ports) #:select (OPEN_READ))
             ((ice-9 textual-ports) #:select (get-string-all))
             ((srfi srfi-1) #:select (every find))
             ((srfi srfi-13) #:select (string-prefix?))
             ((x-files services spotify) #:select (spotify-default-config)))

(define %probe
  (program-file "spotify-arguments"
                #~(write (cdr (command-line)))))

(define %package
  (computed-file "spotify-fixture"
    #~(begin
        (for-each mkdir
                  (map (lambda (suffix) (string-append #$output suffix))
                       '("" "/bin" "/share" "/share/applications")))
        (symlink #$%probe (string-append #$output "/bin/spotify"))
        (call-with-output-file
            (string-append #$output "/share/applications/spotify.desktop")
          (lambda (port)
            (display "[Desktop Entry]\nName=Spotify\nType=Application\nExec=spotify %U\nTryExec=spotify\nIcon=spotify\nMimeType=x-scheme-handler/spotify;\n" port))))))

(define (realize file)
  (with-store store
    (set-build-options store #:offload? #f #:use-substitutes? #f)
    (let ((drv (run-with-store store (lower-object file))))
      (unless (build-derivations store (list drv))
        (error "Could not build Spotify fixture" file))
      (derivation->output-path drv))))

(define (arguments launcher arguments)
  (let* ((pipe (apply open-pipe* OPEN_READ launcher arguments))
         (result (read pipe))
         (status (close-pipe pipe)))
    (and (zero? status) result)))

(define (desktop-value path key)
  (let* ((text (call-with-input-file path get-string-all))
         (prefix (string-append key "="))
         (line (find (lambda (line) (string-prefix? prefix line))
                     (string-split text #\newline))))
    (and line (substring line (string-length prefix)))))

(define %extra
  '("--proxy-server=http://127.0.0.1:1012"
    "--proxy-bypass-list=<local>;10.0.0.0/8;192.168.0.0/16"
    "$(printf wrong)" "`printf wrong`" "quote'and\"double\\path" ""))

(define %config
  `((package . ,%package)
    (data-dir . "/tmp/Spotify user's data")
    (cache-size . #f)
    (extra-args . ,%extra)))

(define runner (make-suitbl))
(current-test-runner runner)
(suite "Spotify configured launcher"
  (test "unconfigured service leaves the package desktop entry alone" ()
    (is (null? ((@@ (x-files services spotify) spotify-home-files)
                spotify-default-config))))
  (test "configured and runtime arguments reach Spotify literally" ()
    (let ((launcher (realize ((@@ (x-files services spotify) spotify-launcher)
                             %config))))
      (is (equal? (append '("--datapath=/tmp/Spotify user's data")
                          %extra '("spotify:track:test" "runtime argument"))
                  (arguments launcher '("spotify:track:test" "runtime argument"))))))
  (test "desktop entry uses the same configured launcher and forwards URLs" ()
    (let* ((files ((@@ (x-files services spotify) spotify-home-files) %config))
           (desktop (assoc-ref files ".local/share/applications/spotify.desktop")))
      (is (pair? desktop))
      (when (pair? desktop)
        (let* ((path (realize (car desktop)))
               (launcher (realize (cadr (assoc ".local/bin/spotify" files)))))
          (is (equal? (string-append launcher " %U") (desktop-value path "Exec")))
          (is (equal? launcher (desktop-value path "TryExec")))
          (is (equal? "x-scheme-handler/spotify;" (desktop-value path "MimeType")))
          (is (equal? "spotify" (desktop-value path "Icon")))
          (is (equal? (append '("--datapath=/tmp/Spotify user's data")
                              %extra '("spotify:track:test"))
                      (arguments (desktop-value path "TryExec")
                                 '("spotify:track:test")))))))))

(let ((history (get-run-history (get-state runner))))
  (exit (if (and (pair? history)
                 (every (lambda (run) (eq? 'pass (assq-ref run 'test-run/outcome))) history))
            0 1)))
