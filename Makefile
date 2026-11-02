root :=$(shell dirname $(realpath $(firstword $(MAKEFILE_LIST))))
tests :=$(root)/tests
src := $(root)/src
tmp := $(root)/tmp

nrepl:
	guix shell \
	guix \
	guile-next \
	guile-ares-rs \
	-- guile \
	-l nrepl.scm

check:
	if [ -d $(tmp) ]; then rm -rf $(tmp); fi
	guile --no-auto-compile -L $(tests) -L $(src) $(tests)/runner.scm

.PHONY: check/recovery
check/recovery:
	guix repl -L $(src) -L $(tests) $(tests)/recovery-test.scm

.PHONY: check/podman-storage system-test-podman-storage
check/podman-storage:
	guix repl -L $(src) $(tests)/podman-storage-test.scm

.PHONY: check/nix-feature-elisp
check/nix-feature-elisp:
	guix repl -L $(src) $(tests)/nix-feature-elisp-test.scm

.PHONY: check/nix-trusted-users
check/nix-trusted-users:
	guix repl -L $(src) $(tests)/nix-trusted-users-test.scm

.PHONY: check/max
check/max:
	@mesa=$$(guix build -L $(src) --no-offload \
	    -e '(@ (x-files packages max) max-messenger)') && \
	  nvidia=$$(guix build -L $(src) --no-offload \
	    -e '((@ (nongnu packages nvidia) replace-mesa) (@ (x-files packages max) max-messenger))') && \
	  guix shell guile-ares-rs patchelf -- \
	    guix repl -- $(tests)/max-test.scm "$$mesa" "$$nvidia"

.PHONY: check/spotify-loader
check/spotify-loader:
	@mesa=$$(guix build -L $(src) --no-offload \
	    -e '(@ (x-files packages spotify) spotify)') && \
	  nvidia=$$(guix build -L $(src) --no-offload \
	    -e '((@ (nongnu packages nvidia) replace-mesa) (@ (x-files packages spotify) spotify))') && \
	  guix shell guile-ares-rs -- \
	    guix repl -- $(tests)/spotify-loader-test.scm "$$mesa" "$$nvidia"

system-test-podman-storage:
	guix build -L $(src) -L $(tests) --no-offload \
	  -e '(@ (x-files tests services podman-storage) %test-podman-storage)'

.PHONY: system-test-rs-key
system-test-rs-key:
	guix build -L $(src) -L $(tests) \
	  -e '(@ (x-files tests services rs-key) %test-rs-key)'

.PHONY: check/portal-guard
check/portal-guard: check/recovery
	guix repl -L $(src) $(tests)/portal-guard-test.scm

.PHONY: check/portal-guard-dbus
check/portal-guard-dbus:
	@artifacts=$$(guix build -L $(src) -f $(tests)/portal-guard-artifact.scm) && \
	  guix repl -- $(tests)/portal-guard-dbus.scm "$$artifacts" \
	  $(tests)/portal-dbus-fixture.scm "$$artifacts/libgio.so"

guix-shell/check:
	if [ -d $(tmp) ]; then rm -rf $(tmp); fi
	guix shell guix guile-next guile-ares-rs -- \
	  guile --no-auto-compile -L $(tests) -L $(src) $(tests)/runner.scm

system/check:
	guix build -L $(src) -L $(tests) --no-grafts \
	  -e '(@ (x-files tests services datomic) %test-datomic-dev)'
	guix build -L $(src) -L $(tests) --no-grafts \
	  -e '(@ (x-files tests services datomic) %test-datomic-postgres)'

system-test-datomic-dev:
	guix build -L $(src) -L $(tests) --no-grafts \
	  -e '(@ (x-files tests services datomic) %test-datomic-dev)'

system-test-datomic-postgres:
	guix build -L $(src) -L $(tests) --no-grafts \
	  -e '(@ (x-files tests services datomic) %test-datomic-postgres)'

test-datomic:
	guix shell guile-ares-rs guile -- guix repl -L src tests/datomic-test.scm

system-test-datomic-migration:
	guix build -L src -L tests --no-grafts \
	  -e '(@ (x-files tests services datomic-migration) %test-datomic-migration)'

system-test-datomic-backup:
	guix build -L $(src) -L $(tests) --no-grafts \
	  -e '(@ (x-files tests services datomic-backup) %test-datomic-backup)'

system-test-datomic-backup-names:
	guix build -L $(src) -L $(tests) --no-grafts \
	  -e '(@ (x-files tests services datomic-backup) %test-datomic-backup-names)'

system-test-datomic-clone-safety:
	guix build -L $(src) -L $(tests) --no-grafts \
	  -e '(@ (x-files tests services datomic-clone) %test-datomic-clone-safety)'

system-test-clickhouse:
	guix build -L $(src) -L $(tests) --no-grafts \
	  -e '(@ (x-files tests services clickhouse) %test-clickhouse)'

system-test-pgbouncer:
	guix build -L $(src) -L $(tests) \
	  -e '(@ (x-files tests packages pgbouncer) %test-pgbouncer)'

system-test-etcd:
	guix build -L $(src) -L $(tests) \
	  -e '(@ (x-files tests packages etcd) %test-etcd)'

system-test-remark42:
	guix build -L $(src) -L $(tests) --no-grafts --no-offload \
	  -e '(@ (x-files tests services remark42) %test-remark42)'

system-test-stalwart:
	guix build -L $(src) -L $(tests) --no-grafts --no-offload \
	  -e '(@ (x-files tests services stalwart) %test-stalwart)'

system-test-jackett:
	guix build -L $(src) -L $(tests) --no-grafts --no-offload \
	  -e '(@ (x-files tests services jackett) %test-jackett)'

# --- OnePlus 6T (fajita) Phosh VM ----------------------------------------
# The VM cannot emulate the Snapdragon 845; it exercises the transferable
# software stack (greetd autologin -> Phosh/phoc, logind, mobile services).
# aarch64 matches the device CPU but runs under TCG (no KVM) and is slow;
# build/run x86_64 instead by overriding ARCH (e.g. make ARCH=x86_64-linux ...).
ARCH        := aarch64-linux
oneplus6t-os := '(@ (x-files systems oneplus-6t-vm) oneplus-6t-vm-os)'

image-oneplus-6t:
	guix system image -L $(src) --image-type=efi-raw --system=$(ARCH) \
	  -e $(oneplus6t-os)

run-oneplus-6t:
	@img=$$(guix system image -L $(src) --image-type=efi-raw --system=$(ARCH) -e $(oneplus6t-os)); \
	qemu=$$(guix build qemu | grep -vE '(-doc|-static)$$' | grep 'qemu-[0-9]'); \
	code=$$qemu/share/qemu/edk2-aarch64-code.fd; \
	disk=$(tmp)/oneplus-6t.qcow2; vars=$(tmp)/oneplus-6t-vars.fd; \
	mkdir -p $(tmp); \
	qemu-img convert -O qcow2 $$img $$disk; qemu-img resize $$disk +8G; \
	[ -f $$vars ] || truncate -s 64M $$vars; \
	echo "SSH: ssh -p 5555 phone@localhost  (password: 1234)"; \
	$$qemu/bin/qemu-system-aarch64 -M virt -cpu max -smp 4 -m 4096 \
	  -drive if=pflash,format=raw,unit=0,file=$$code,readonly=on \
	  -drive if=pflash,format=raw,unit=1,file=$$vars \
	  -drive file=$$disk,format=qcow2,if=virtio \
	  -device virtio-gpu-pci,xres=720,yres=1440 \
	  -device virtio-keyboard-pci -device virtio-tablet-pci \
	  -device virtio-net-pci,netdev=n0 -netdev user,id=n0,hostfwd=tcp::5555-:22 \
	  -display gtk

.PHONY: check/gitlab-runner system-test-gitlab-runner
check/gitlab-runner:
	@runner=$$(guix build -L $(src) -e '(@ (x-files packages gitlab-runner) gitlab-runner-bin)') && \
	  guix shell --pure guile guix guile-ares-rs guile-toml guile-gcrypt -- \
	    guile --no-auto-compile -L $(src) -s $(tests)/gitlab-runner-config-test.scm "$$runner/bin/gitlab-runner"

system-test-gitlab-runner:
	guix build -L $(src) -L $(tests) --no-offload \
	  -e '(@ (x-files tests services gitlab-runner) %test-gitlab-runner)'

# --- Bun: packages, bun-mode (ERT, incl. live tsc+biome eglot) and feature ---
bun-packages := bun biome typescript-native emacs-bun-mode

.PHONY: check/bun check/bun-feature build/bun
build/bun:
	guix build -L $(src) $(bun-packages)

check/bun:
	@cache=$$(mktemp -d) && trap 'rm -rf "$$cache"' EXIT && \
	  guix shell -L $(src) --pure emacs emacs-lsp-mode $(bun-packages) \
	    tree-sitter-typescript tree-sitter-javascript tree-sitter-jsdoc coreutils -- \
	    env HOME="$$cache" XDG_CACHE_HOME="$$cache/cache" \
	    emacs --batch -l ert \
	      -l $(tests)/bun-mode-test.el -l $(tests)/bun-lsp-test.el \
	      -l $(tests)/bun-lsp-mode-test.el \
	      -f ert-run-tests-batch-and-exit

check/bun-feature:
	guix repl -L $(src) $(tests)/bun-feature-test.scm
