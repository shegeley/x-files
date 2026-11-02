(use-modules ((ares suitbl) #:select (current-test-runner get-state
                                    is make-suitbl suite test))
             ((ares suitbl state) #:select (get-run-history))
             ((guix build syscalls) #:select (mkdtemp!))
             ((guix build utils) #:select (delete-file-recursively substitute*
                                          which))
             ((guix utils) #:select (with-environment-variables))
             ((srfi srfi-1) #:select (every)))

(define %audio-probes
  '(("libpulse.so.0" . "pa_context_new")
    ("libpipewire-0.3.so.0" . "pw_init")))

(define (spotify-loader-tests package directory)
  (suite (string-append "Spotify audio loader: " package)
    (test "launcher resolves PulseAudio and PipeWire without ambient libraries" ()
      ;; Exercise the installed wrapper without opening Spotify or its profile.
      (let ((launcher (string-append directory "/spotify")))
        (copy-file (string-append package "/bin/spotify") launcher)
        (chmod launcher #o700)
        (substitute* launcher
          (((string-append package "/share/spotify/spotify"
                           " --no-sandbox --disable-gpu-sandbox --disable-dev-shm-usage"))
           (which "guile")))
        (with-environment-variables '(("DISPLAY" ":0") ("XAUTHORITY" "/dev/null")
                                      ("LD_LIBRARY_PATH" #f) ("LD_BIND_NOW" "1"))
          (is (zero?
               (system* launcher "--no-auto-compile" "-c"
                        (object->string
                         `(for-each
                           (lambda (probe)
                             (dynamic-func (cdr probe) (dynamic-link (car probe))))
                           ',%audio-probes))))))))))

(let ((runner (make-suitbl))
      (directory (mkdtemp! "/tmp/spotify-loader-test-XXXXXX")))
  (dynamic-wind
    (lambda () #t)
    (lambda ()
      (parameterize ((current-test-runner runner))
        (for-each (lambda (package) (spotify-loader-tests package directory))
                  (cdr (command-line)))))
    (lambda () (delete-file-recursively directory)))
  (let ((history (get-run-history (get-state runner))))
    (exit (if (and (pair? history)
                   (every (lambda (run) (eq? 'pass (assq-ref run 'test-run/outcome)))
                          history)) 0 1))))
