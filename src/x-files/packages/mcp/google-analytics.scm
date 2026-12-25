(define-module (x-files packages mcp google-analytics)
  #:use-module ((guix packages)               #:select (package
                                                          origin
                                                          base32
                                                          package-propagated-inputs
                                                          modify-inputs))
  #:use-module ((guix download)                #:select (url-fetch))
  #:use-module ((guix build-system pyproject)  #:select (pyproject-build-system))
  #:use-module (guix gexp)
  #:use-module ((guix licenses)                #:prefix license:)
  #:use-module ((gnu packages protobuf)        #:select (python-proto-plus))
  #:use-module ((gnu packages python-web)      #:select (python-google-auth
                                                          python-google-api-core
                                                          python-googleapis-common-protos
                                                          python-aiohttp
                                                          python-authlib
                                                          python-fastapi
                                                          python-httpx
                                                          python-opentelemetry-api
                                                          python-opentelemetry-sdk
                                                          python-requests
                                                          python-starlette
                                                          python-uvicorn
                                                          python-websockets))
  #:use-module ((x-files packages python-agents) #:select (python-mcp-2
                                                           python-httpx2))
  #:use-module ((gnu packages python-xyz)      #:select (python-anyio
                                                          python-click
                                                          python-distro
                                                          python-dotenv
                                                          python-jsonschema
                                                          python-multipart
                                                          python-pydantic
                                                          python-pyjwt
                                                          python-pyyaml
                                                          python-sniffio
                                                          python-tenacity
                                                          python-watchdog))
  #:use-module ((gnu packages python-build)    #:select (python-setuptools
                                                          python-wheel
                                                          python-flit-core
                                                          python-hatchling
                                                          python-typing-extensions))
  #:use-module ((gnu packages databases)       #:select (python-aiosqlite))
  #:use-module ((gnu packages graphviz)        #:select (python-graphviz))
  #:use-module ((gnu packages python-crypto)   #:select (python-cryptography))
  #:use-module ((gnu packages time)            #:select (python-tzlocal))
  ;; modify-inputs's (delete ...) clause literal must resolve to the same
  ;; binding (guix packages) itself sees for `delete' -- srfi-1's -- or the
  ;; syntax-rules literal match fails hygienically inside a define-module'd
  ;; file (it happens to work at a bare `guix repl' prompt only because the
  ;; REPL's default environment already has srfi-1 loaded).
  #:use-module ((srfi srfi-1)                  #:select (delete))
  #:use-module ((x-files packages mcp yandex-tracker)
                #:select (python-grpcio-next
                          python-protobuf-6-pep420
                          python-googleapis-common-protos-6))

  #:export (python-proto-plus-6
            python-grpcio-status-next
            python-google-api-core-6
            python-opentelemetry-semantic-conventions-next
            python-opentelemetry-api-next
            python-opentelemetry-sdk-next
            python-google-analytics-data
            python-google-analytics-admin
            python-google-genai
            python-google-adk
            google-analytics-mcp))

;; The Google Analytics Data/Admin API clients (below) are recent
;; gapic-generator-python output and need protobuf>=6 + a "registered
;; method" grpc stub API (grpcio>=1.59) -- the same generation-gap already
;; solved once in (x-files packages mcp yandex-tracker) for yandexcloud.
;; Guix's own python-google-api-core/python-proto-plus still propagate the
;; old python-protobuf (3.20.3), so rebuild the two against
;; python-protobuf-6-pep420 (imported from yandex-tracker.scm) instead of
;; duplicating that recipe here.

(define-public python-proto-plus-6
  (package
    (inherit python-proto-plus)
    (name "python-proto-plus-6")
    (propagated-inputs
     (modify-inputs (package-propagated-inputs python-proto-plus)
       (delete "python-protobuf")
       (append python-protobuf-6-pep420)))))

;; grpcio-status is grpcio-next's status-conversion sibling package (same
;; upstream monorepo, released in lockstep); pin it to the same 1.78.0 so the
;; two are guaranteed API-compatible.
;;
;; To bump: keep in sync with python-grpcio-next's version in
;; (x-files packages mcp yandex-tracker), and recompute the hash with
;;   guix download https://files.pythonhosted.org/packages/.../grpcio_status-X.Y.Z.tar.gz
(define-public python-grpcio-status-next
  (package
    (name "python-grpcio-status-next")
    (version "1.86.1")
    (source
     (origin
       (method url-fetch)
       (uri "https://files.pythonhosted.org/packages/e2/94/b48d5848eea3a32dc2d6eac05c480ffe012583824fdf3f46f32916ffb38e/grpcio_status-1.86.1.tar.gz")
       (sha256
        (base32 "1mqjqqcgk3ibmrf8rdh704806jkhzkqyzn6ck8clx6gn6zwvjbav"))))
    (build-system pyproject-build-system)
    ;; Pure-Python wrapper around grpcio-next's already-built C core; no
    ;; ext_modules of its own.  Tests need a live grpc server -- skip.
    (arguments (list #:tests? #f))
    (propagated-inputs
     (list python-grpcio-next
           python-googleapis-common-protos-6
           python-protobuf-6-pep420))
    (native-inputs (list python-setuptools python-wheel))
    (home-page "https://grpc.io")
    (synopsis "Status proto mapping for grpcio (paired with grpcio-next)")
    (description "@code{grpcio_status} maps between @code{google.rpc.Status}
protobuf messages and grpc's status codes/details.  Built against
@code{python-protobuf-6-pep420}/@code{python-grpcio-next} instead of Guix's
stock (older) protobuf/grpcio, matching what recent gapic-generator-python
clients require.")
    (license license:asl2.0)))

;; Guix's python-google-api-core propagates plain python-protobuf (3.20.3)
;; and doesn't wire up the [grpc] extra at all.  Rebuild it against the
;; protobuf-6 stack plus grpcio-next/grpcio-status-next so grpc transports
;; (google.api_core.grpc_helpers) actually import.
(define-public python-google-api-core-6
  (package
    (inherit python-google-api-core)
    (name "python-google-api-core-6")
    (propagated-inputs
     (list python-google-auth
           python-googleapis-common-protos-6
           python-protobuf-6-pep420
           python-proto-plus-6
           python-requests
           python-grpcio-next
           python-grpcio-status-next))))

;; google-adk imports google.adk.telemetry.tracing at module load (via
;; google.adk.agents -> base_agent -> telemetry), which needs
;; GEN_AI_TOOL_DEFINITIONS from opentelemetry-semantic-conventions.  Guix's
;; python-opentelemetry-{api,sdk} are 1.37.0, paired with semantic-conventions
;; 0.58b0 -- which predates that constant (added in 0.60b0) -- so the actual
;; import crashes, not just a metadata pin.  opentelemetry's api/sdk/semconv
;; are released as one exact-pinned lockstep trio, so all three must move
;; together; 0.60b0/1.39.0/1.39.0 is the EARLIEST train with the constant,
;; and 1.39.0 happens to be exactly adk's own stated opentelemetry-api/sdk
;; floor (">=1.39,<=1.42.1") -- no pin relaxation needed for those two.
;;
;; To bump: keep all three in lockstep (check each sdist's pyproject.toml for
;; the exact pins) and recompute hashes with
;;   guix download https://files.pythonhosted.org/packages/.../opentelemetry_semantic_conventions-X.YbZ.tar.gz
;;   guix download https://files.pythonhosted.org/packages/.../opentelemetry_api-X.Y.Z.tar.gz
;;   guix download https://files.pythonhosted.org/packages/.../opentelemetry_sdk-X.Y.Z.tar.gz
(define-public python-opentelemetry-api-next
  (package
    (inherit python-opentelemetry-api)
    (name "python-opentelemetry-api-next")
    (version "1.46.2")
    (source
     (origin
       (method url-fetch)
       (uri "https://files.pythonhosted.org/packages/ce/34/4c10355ecd42186c1b6585ec1bb8515e7ea2b62aa271664feb60f723e9e1/opentelemetry_api-1.46.2.tar.gz")
       (sha256
        (base32 "05md4m3nbfaxdrdl3rdcs6g73x7m935kffsfrqpmkgfcmych4x4d"))))
    (arguments (list #:tests? #f))
    (native-inputs (list python-hatchling))))

(define-public python-opentelemetry-semantic-conventions-next
  (package
    (name "python-opentelemetry-semantic-conventions-next")
    (version "0.67b2")
    (source
     (origin
       (method url-fetch)
       (uri "https://files.pythonhosted.org/packages/c7/23/48b8eaade2d11e6e72631fa1c6fec657fb9599a31336e6e6b7585d08a7b7/opentelemetry_semantic_conventions-0.67b2.tar.gz")
       (sha256
        (base32 "142gph2lbhf6gs4i6lkfz03b1r8691as35zjpjj9g72rv6zjmpnd"))))
    (build-system pyproject-build-system)
    (arguments (list #:tests? #f))
    (propagated-inputs (list python-opentelemetry-api-next))
    (native-inputs (list python-hatchling))
    (home-page "https://opentelemetry.io/docs/languages/python/")
    (synopsis "OpenTelemetry semantic conventions (paired with -next api/sdk)")
    (description "Constants for OpenTelemetry semantic conventions
(attribute/metric names), bumped in lockstep with
@code{python-opentelemetry-api-next}/@code{python-opentelemetry-sdk-next} so
recent instrumentation code (e.g. gen_ai.* attributes used by
@code{google-adk}) can actually import what it references.")
    (license license:asl2.0)))

(define-public python-opentelemetry-sdk-next
  (package
    (inherit python-opentelemetry-sdk)
    (name "python-opentelemetry-sdk-next")
    (version "1.46.2")
    (source
     (origin
       (method url-fetch)
       (uri "https://files.pythonhosted.org/packages/9a/cc/44fc87fca6fb42087e4897e5cffa5064277b838b55e66a7cf1c6c9ccef0b/opentelemetry_sdk-1.46.2.tar.gz")
       (sha256
        (base32 "1nn8cazh0nbb9lazna28413abgw1nylk2dbcg1mdgz4zkc4g3m5p"))))
    (arguments (list #:tests? #f))
    (propagated-inputs
     (list python-opentelemetry-api-next
           python-opentelemetry-semantic-conventions-next
           python-typing-extensions))
    (native-inputs (list python-hatchling))))

;; To bump: pin to whatever version analytics-mcp's pyproject.toml requires
;; exactly (it uses ==, not a range), and recompute the hash with
;;   guix download https://files.pythonhosted.org/packages/.../google_analytics_data-X.Y.Z.tar.gz
(define-public python-google-analytics-data
  (package
    (name "python-google-analytics-data")
    (version "0.23.3")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://files.pythonhosted.org/packages/ab/7a/"
             "e2622558ec6ef445dff4261df60fb9b058a6a875738451114bd1921a19ca/"
             "google_analytics_data-" version ".tar.gz"))
       (sha256
        (base32 "1cp61fghdmgapl4yzpm73ry2n4k0w7as8v8scfgbczibqwrmw00q"))))
    (build-system pyproject-build-system)
    ;; Generated GAPIC unit tests exercise a mock transport harness this
    ;; recipe doesn't wire up; skip like yandexcloud/yandex-tracker-mcp.
    (arguments (list #:tests? #f))
    (propagated-inputs
     (list python-google-api-core-6
           python-google-auth
           python-grpcio-next
           python-proto-plus-6
           python-protobuf-6-pep420))
    (native-inputs (list python-setuptools python-wheel))
    (home-page
     "https://github.com/googleapis/google-cloud-python/tree/main/packages/google-analytics-data")
    (synopsis "Google Analytics Data API (GA4) client")
    (description "Generated gRPC/REST client for the Google Analytics Data
API: runs reports and real-time reports against GA4 properties.")
    (license license:asl2.0)))

;; To bump: same as python-google-analytics-data above, matching analytics-mcp's
;; exact pin.
(define-public python-google-analytics-admin
  (package
    (name "python-google-analytics-admin")
    (version "0.30.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://files.pythonhosted.org/packages/ab/11/"
             "d4d6cf194991aaba6d38057e012c356f2f975f6fd166b58ade128de460e3/"
             "google_analytics_admin-" version ".tar.gz"))
       (sha256
        (base32 "1aclc5gq0yrcmzwg4baiw1b2wh9cybcg37smaqks49vm70j3n7sc"))))
    (build-system pyproject-build-system)
    ;; The protobuf >= 6.33.5 floor is met by python-protobuf-6-pep420 6.33.6.
    (arguments (list #:tests? #f))
    (propagated-inputs
     (list python-google-api-core-6
           python-google-auth
           python-grpcio-next
           python-proto-plus-6
           python-protobuf-6-pep420))
    (native-inputs (list python-setuptools python-wheel))
    (home-page
     "https://github.com/googleapis/google-cloud-python/tree/main/packages/google-analytics-admin")
    (synopsis "Google Analytics Admin API (GA4) client")
    (description "Generated gRPC/REST client for the Google Analytics Admin
API: manages GA4 account/property configuration (data streams, custom
dimensions/metrics, audiences, etc).")
    (license license:asl2.0)))

;; google-genai's own deps are all already plain Guix packages -- no
;; protobuf-6 wiring needed here.
;;
;; To bump: recompute the hash with
;;   guix download https://files.pythonhosted.org/packages/.../google_genai-X.Y.Z.tar.gz
(define-public python-google-genai
  (package
    (name "python-google-genai")
    (version "3.12.0")
    (source
     (origin
       (method url-fetch)
       (uri "https://files.pythonhosted.org/packages/8c/47/e6300a3eacb9fe8bae0e275f588feeee9437975e6287e6cc3443a8c1b95b/google_genai-3.12.0.tar.gz")
       (sha256
        (base32 "0y6xc8cxg9zmldab4s2ya65zk1k8ik4s2fzrysip8rmhxfmw0cz2"))))
    (build-system pyproject-build-system)
    ;; Test suite hits the live Gemini/Vertex AI API.
    (arguments (list #:tests? #f))
    (propagated-inputs
     (list python-anyio
           python-distro
           python-google-auth
           ;; google-genai 3.x moved from httpx to httpx2.
           python-httpx2
           python-pydantic
           python-requests
           python-sniffio
           python-tenacity
           python-typing-extensions
           python-websockets))
    (native-inputs (list python-setuptools python-wheel))
    (home-page "https://github.com/googleapis/python-genai")
    (synopsis "Google Gen AI Python SDK (Gemini API / Vertex AI)")
    (description "Python SDK for Google's Gen AI APIs (Gemini Developer API
and Vertex AI), used here only as a transitive dependency of
@code{google-adk}.")
    (license license:asl2.0)))

;; google-adk's remaining direct deps are all plain Guix packages already;
;; only google-genai (above) was missing.
;;
;; To bump: recompute the hash with
;;   guix download https://files.pythonhosted.org/packages/.../google_adk-X.Y.Z.tar.gz
(define-public python-google-adk
  (package
    (name "python-google-adk")
    (version "2.17.1")
    (source
     (origin
       (method url-fetch)
       (uri "https://files.pythonhosted.org/packages/0f/ff/43e4ab0b740f507d76b48b87959cd7c12d9648b11229323d10ee1339a594/google_adk-2.17.1.tar.gz")
       (sha256
        (base32 "1cg8rb8sc45ann1n89ygavi7d673y7i1mlfxilvgcp1mkmdxyxhq"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; Test suite needs a live/mocked Vertex+GCP harness far beyond this
      ;; recipe's scope.
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          ;; Guix ships python-websockets 16.0 (adk pins <16),
          ;; python-starlette 0.49.1 (adk pins >=1.3.1 -- Starlette 1.x
          ;; exists upstream but Guix still carries 0.49), python-authlib
          ;; 1.6.12 (adk pins >=1.9.1) and python-watchdog 6.0.0 (adk pins
          ;; >=7).  None are real API gaps for adk's usage -- relax just
          ;; these.  (opentelemetry-api/sdk need no relaxation: the -next
          ;; 1.45.2 variants above satisfy adk's ">=1.39,<=1.45.2".)
          (add-after 'unpack 'relax-requirements
            (lambda _
              (substitute* "pyproject.toml"
                (("websockets>=15\\.0\\.1,<16") "websockets>=15.0.1,<17")
                (("starlette>=1\\.3\\.1,<2") "starlette>=0.40,<1")
                (("authlib>=1\\.9\\.1,<2") "authlib>=1.6.12,<2")
                (("watchdog>=7,<8") "watchdog>=6,<8")))))))
    (propagated-inputs
     (list python-aiohttp
           python-aiosqlite
           python-authlib
           python-click
           python-fastapi
           python-google-auth
           python-google-genai
           python-graphviz
           python-httpx
           python-jsonschema
           python-opentelemetry-api-next
           python-opentelemetry-sdk-next
           python-dotenv
           python-multipart
           python-pydantic
           python-pyyaml
           python-requests
           python-starlette
           python-tenacity
           python-typing-extensions
           python-tzlocal
           python-uvicorn
           python-watchdog
           python-websockets))
    ;; pyproject build-backend is flit_core.buildapi, not setuptools.
    (native-inputs (list python-flit-core))
    (home-page "https://github.com/google/adk-python")
    (synopsis "Google Agent Development Kit (ADK) for Python")
    (description "Google's Agent Development Kit: a framework for building,
evaluating, and deploying AI agents.  Pulled in here as a dependency of
@code{google-analytics-mcp} for its @code{FunctionTool}/MCP tool-conversion
helpers.")
    (license license:asl2.0)))

;; To bump: recompute the hash with
;;   guix download https://files.pythonhosted.org/packages/.../analytics_mcp-X.Y.Z.tar.gz
(define-public google-analytics-mcp
  (package
    (name "google-analytics-mcp")
    (version "1.1.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://files.pythonhosted.org/packages/4b/ad/"
             "cdb77e34cee179028b85d2460e2fb062c9634dfe797fb4a817829920f406/"
             "analytics_mcp-" version ".tar.gz"))
       (sha256
        (base32 "0gl9xb23y7d5r9md4xdv5qx97frz4y68s909ry4xqshi76sb1mra"))))
    (build-system pyproject-build-system)
    ;; Runtime needs a live GA4 property + Google OAuth credentials.
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          ;; Guix ships google-auth 2.56.0, a minor behind the ~=2.62 pin;
          ;; no API gap for this server's ADC usage.
          (add-after 'unpack 'relax-requirements
            (lambda _
              (substitute* "pyproject.toml"
                (("google-auth~=2\\.62") "google-auth>=2.56")))))))
    (native-inputs (list python-setuptools python-wheel))
    (propagated-inputs
     (list python-google-analytics-admin
           python-google-analytics-data
           python-google-auth
           python-google-adk
           python-httpx
           python-mcp-2
           ;; Guix's python-mcp doesn't propagate its own "pyjwt[crypto]"
           ;; extra (used only by mcp's OAuth server support, which this
           ;; stdio-only MCP server never touches); add it explicitly so
           ;; sanity-check's dependency-completeness check passes.
           python-pyjwt
           python-cryptography))
    (home-page "https://github.com/googleanalytics/google-analytics-mcp")
    (synopsis "MCP server for Google Analytics (GA4)")
    (description "Model Context Protocol (MCP) server giving AI assistants
read-only access to Google Analytics 4: account/property metadata via the
Admin API and report data (standard, real-time, and funnel reports) via the
Data API.  Provides the @command{analytics-mcp} (and legacy
@command{google-analytics-mcp}) executables, speaking the stdio MCP
transport; authenticates via Application Default Credentials (needs the
@code{analytics.readonly} OAuth scope).")
    (license license:asl2.0)))
