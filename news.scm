(channel-news
 (version 0)
 (entry
  (commit "d3602681b83920a51ca35a2a5b29b4d4ef35d3c2")
  (title (en "Twenty-five package upgrades plus new flutter 3.50.4 FHS container; three GNOME/Rust apps blocked on glib")
         (ru "Двадцать пять обновлений пакетов плюс новый flutter 3.50.4 FHS-контейнер; три GNOME/Rust-приложения заблокированы glib"))
  (body
   (en "Each upgraded package was built and smoke-tested on its exact store output.
New: @code{flutter} 3.50.4, an FHS container wrapping the official
SDK (@code{flutter-bin} repacked unmodified); the first launch
materializes a writable SDK copy in the sandbox home.
Binaries: @code{biblioteca} 1.7 -> 1.8, @code{biome} 2.6.4 -> 2.6.12,
@code{bun} 1.4.4 -> 1.5.0, @code{clickhouse-bin} 26.8.31.2 -> 26.11.31.17
(moved from the lts to the stable release track), @code{coder} 2.39.6 ->
2.40.4, @code{deno} 2.9.9 -> 2.9.10, @code{glab} 1.124.0 -> 1.141.0,
@code{gsecrets} 14.1 -> 14.2, @code{jackett} 0.25.118 -> 0.25.273,
@code{magisk} 28.0 -> 31.1, @code{max-messenger} 26.36.0 -> 26.46.0 (needed
@code{libpng} added to the wrapper libs), @code{nixd} 2.9.3 -> 2.9.5,
@code{pgbouncer} 1.26.1 -> 1.26.2, @code{xray-core} v26.3.27 -> v26.12.22,
@code{zellij} 0.46.1 -> 0.46.2, @code{clojure-tools} 1.12.6.1673 ->
1.12.8.1691, @code{clojureism} 0.0.3 -> 0.0.7, @code{vscode-js-debug} 1.140.1
-> 1.151.0.  @code{kadr} 0.8.1 -> 0.9.0 moved to a new @code{electron-44}
44.12.0 package (upstream's package-lock left Electron 42; the native
node-pty addon is now compiled via npm's bundled node-gyp against pre-seeded
Electron headers, and npm goes through the npmmirror registry because
registry.npmjs.org keeps idling out from this network).  @code{phoc} 0.57.0
-> 0.59.0 and @code{phosh} 0.58.0 -> 0.59.0 needed upstream's four
text-input-v2 wlroots patches applied in wrap order plus new @code{dconf} and
@code{pipewire} inputs.  @code{rs-key} 0.4.11 -> 0.5.0 (all fifteen firmware
images re-verified against upstream SHA256SUMS; new @code{romu} variant).
@code{emacs-mcp-server-lib} 0.4.0 -> 0.5.0, @code{google-analytics-mcp}
1.1.0 -> 1.1.1.  Python: @code{anthropic} 2.12.0 -> 2.25.0,
@code{httpcore2}/@code{httpx2} 2.16.2 -> 2.18.2, @code{mcp} +
@code{mcp-types} 2.3.0 -> 2.4.1, @code{starlette-hermes} 1.10.0 -> 1.11.2,
@code{grpcio-next} + @code{grpcio-status-next} 1.85.3 -> 1.86.1,
@code{yandexcloud} 0.416.0 -> 0.421.0, @code{yandex-tracker-mcp} 0.10.0 ->
0.11.0, @code{google-genai} 2.34.0 -> 3.12.0 (upstream switched from httpx to
httpx2; propagated inputs updated), @code{google-adk} 2.15.0 -> 2.17.1,
@code{opentelemetry-*} 1.45.2 -> 1.46.2 and 0.66b2 -> 0.67b2,
@code{recurring-ical-events} 3.8.2 -> 3.10.3.  Also @code{electron-42}
42.11.6 -> 42.11.18 (still the pinned major for other consumers).
Deferred: @code{citations} 0.11.0, @code{mission-center} 1.2.0 and
@code{newsflash} 6.1.0 all require GTK 4.24+ / GLib >= 2.88 while this Guix
still has GTK 4.22.1 / GLib 2.86.5 -- retry after the next channel float.
@code{k0s} stays at 1.36.6 (live-cluster operator decision, as before),
@code{minio} stays pinned (upstream downloads are 410 Gone), the Emacs
snapshot packages keep their snapshot policy, and @code{polkit-next} stays at
124 (upstream's newest tag is 124; the 0.120 the updater found is the old
numbering scheme).")
   (ru "Каждый обновлённый пакет собран и проверен смоук-тестом на точном
store-выводе.  Новое: @code{flutter} 3.50.4, FHS-контейнер вокруг
официального SDK (@code{flutter-bin} переупакован без изменений); при
первом запуске в домашнем каталоге песочницы материализуется
записываемая копия SDK.  Бинарники: @code{biblioteca} 1.7 -> 1.8, @code{biome} 2.6.4 ->
2.6.12, @code{bun} 1.4.4 -> 1.5.0, @code{clickhouse-bin} 26.8.31.2 ->
26.11.31.17 (переход с lts на stable-трек), @code{coder} 2.39.6 -> 2.40.4,
@code{deno} 2.9.9 -> 2.9.10, @code{glab} 1.124.0 -> 1.141.0,
@code{gsecrets} 14.1 -> 14.2, @code{jackett} 0.25.118 -> 0.25.273,
@code{magisk} 28.0 -> 31.1, @code{max-messenger} 26.36.0 -> 26.46.0
(потребовалось добавить @code{libpng} в библиотеки обёртки), @code{nixd}
2.9.3 -> 2.9.5, @code{pgbouncer} 1.26.1 -> 1.26.2, @code{xray-core}
v26.3.27 -> v26.12.22, @code{zellij} 0.46.1 -> 0.46.2, @code{clojure-tools}
1.12.6.1673 -> 1.12.8.1691, @code{clojureism} 0.0.3 -> 0.0.7,
@code{vscode-js-debug} 1.140.1 -> 1.151.0.  @code{kadr} 0.8.1 -> 0.9.0
переехал на новый пакет @code{electron-44} 44.12.0 (package-lock апстрима
ушёл с Electron 42; нативный node-pty теперь собирается через встроенный в
npm node-gyp по заранее подложенным заголовкам Electron, а npm идёт через
реестр npmmirror, потому что registry.npmjs.org из этой сети постоянно
отваливается по таймауту).  @code{phoc} 0.57.0 -> 0.59.0 и @code{phosh}
0.58.0 -> 0.59.0 потребовали четыре патча wlroots из серии text-input-v2 в
порядке wrap-файла плюс новые входы @code{dconf} и @code{pipewire}.
@code{rs-key} 0.4.11 -> 0.5.0 (все пятнадцать образов прошивки заново сверены
с SHA256SUMS апстрима; новый вариант @code{romu}).
@code{emacs-mcp-server-lib} 0.4.0 -> 0.5.0, @code{google-analytics-mcp} 1.1.0
-> 1.1.1.  Python: @code{anthropic} 2.12.0 -> 2.25.0,
@code{httpcore2}/@code{httpx2} 2.16.2 -> 2.18.2, @code{mcp} +
@code{mcp-types} 2.3.0 -> 2.4.1, @code{starlette-hermes} 1.10.0 -> 1.11.2,
@code{grpcio-next} + @code{grpcio-status-next} 1.85.3 -> 1.86.1,
@code{yandexcloud} 0.416.0 -> 0.421.0, @code{yandex-tracker-mcp} 0.10.0 ->
0.11.0, @code{google-genai} 2.34.0 -> 3.12.0 (апстрим перешёл с httpx на
httpx2; propagated-входы обновлены), @code{google-adk} 2.15.0 -> 2.17.1,
@code{opentelemetry-*} 1.45.2 -> 1.46.2 и 0.66b2 -> 0.67b2,
@code{recurring-ical-events} 3.8.2 -> 3.10.3.  Также @code{electron-42}
42.11.6 -> 42.11.18 (всё ещё прибитый мажор для остальных потребителей).
Отложено: @code{citations} 0.11.0, @code{mission-center} 1.2.0 и
@code{newsflash} 6.1.0 требуют GTK 4.24+ / GLib >= 2.88, а в этом Guix пока
GTK 4.22.1 / GLib 2.86.5 -- повторить после ближайшего обновления каналов.
@code{k0s} остаётся на 1.36.6 (решение оператора живого кластера, как и
раньше), @code{minio} остаётся прибитым (загрузки апстрима отвечают 410
Gone), Emacs-пакеты на snapshot-политике сохраняют её, а @code{polkit-next}
остаётся на 124 (новейший тег апстрима -- 124; найденный апдейтером 0.120 --
старая схема нумерации).")))
 (entry
  (commit "29a95f9")
  (title (en "New package: terraform-ls 0.39.1")
         (ru "Новый пакет: terraform-ls 0.39.1"))
  (body
   (en "Added @code{terraform-ls} 0.39.1 — HashiCorp's official Terraform
language server (MPL-2.0 binary; hover, completion, diagnostics for HCL).
The interactive half of the terraform dev story: g-files wires it into
eglot's @code{eglot-server-programs} for @code{terraform-mode}.  The
release zip was injected into the store with @command{guix download
file://} because releases.hashicorp.com is blocked from this network.")
   (ru "Добавлен @code{terraform-ls} 0.39.1 — официальный языковой
сервер Terraform от HashiCorp (MPL-2.0 бинарник; hover, автодополнение,
диагностика для HCL).  Интерактивная половина terraform-инструментария:
g-files подключает его в @code{eglot-server-programs} для
@code{terraform-mode}.  Релизный zip подложен в store через
@command{guix download file://}, так как releases.hashicorp.com
заблокирован из этой сети.")))
 (entry
  (commit "5ed0916")
  (title (en "New package: splix 2.0.2")
         (ru "Новый пакет: splix 2.0.2"))
  (body
   (en "Added @code{splix} 2.0.2 — the OpenPrinting continuation of the
QPDL/SPL2 CUPS driver (guix's own splix is pinned to a 2013 SVN fork).
The 2.0.x series adds the models the fork lacks: Samsung ml1860, ml1865,
ml1865w, ml1670, m2020/m2070/m262x/m267x/m283x, scx3400, Xerox ph3020,
ph3052, ph3260, wc3025, wc3215, wc3225 and the Samsung-based HP Laser
10x/13x.  Built and smoke-tested on the exact store output:
@file{ml1865w.ppd.gz} reports ModelName \"Samsung ML-1865W Series\" and
passes @command{cupstestppd} with warnings only.")
   (ru "Добавлен @code{splix} 2.0.2 — продолжение QPDL/SPL2-драйвера
CUPS от OpenPrinting (splix в guix прибит к форку 2013 года).  Серия
2.0.x добавляет модели, которых в форке нет: Samsung ml1860, ml1865,
ml1865w, ml1670, m2020/m2070/m262x/m267x/m283x, scx3400, Xerox ph3020,
ph3052, ph3260, wc3025, wc3215, wc3225 и HP Laser 10x/13x на базе
Samsung.  Собран и проверен смоук-тестом на точном store-выводе:
@file{ml1865w.ppd.gz} отдаёт ModelName \"Samsung ML-1865W Series\" и
проходит @command{cupstestppd} только с предупреждениями.")))
 (entry
  (commit "c786a5c")
  (title (en "Binary package bumps across the toolchain")
         (ru "Обновления бинарных пакетов"))
  (body
   (en "Eighteen packages bumped, each built and smoke-tested on its
exact store output: @code{go2rtc} 1.9.15 → 1.10.0, @code{task} 3.54.0 →
3.55.0, @code{officecli} 1.0.163 → 1.0.164, @code{zellij} 0.45.1 → 0.46.1,
@code{remark42} 1.18.0 → 1.19.0, @code{coder} 2.37.5 → 2.39.6,
@code{stalwart} 1.1.1 → 1.2.4, @code{jackett} 0.24.2884 → 0.25.118,
@code{deno} 2.9.7 → 2.9.9, @code{grafana-bin} 13.2.4 → 13.4.0,
@code{kubectl} 1.37.1 → 1.37.4, @code{helm} 4.3.1 → 4.3.3,
@code{node-vscode-js-debug-latest} 1.140.0 → 1.140.1,
@code{rust-mcp-filesystem} 0.4.5 → 0.5.1, @code{penguin-mail} 1.0.12 →
1.1.1, @code{pluely} 1.1.0 → 1.2.0, @code{vault} 2.0.4 → 2.2.2, and
@code{zeroclaw} v0.1.7-beta.30 → v0.9.0.  Also added @code{terraform}
1.17.3 (BUSL binary zip, mirroring the vault recipe).  @code{zeroclaw}
needed two fixes: stable tags are single-v (@code{v0.9.0}, the old beta
tag was literally @code{vv0.1.7-beta.30}), and its 0.9.0 tarball adds a
single @file{web/} subdir that GNU @code{unpack} would chdir into, so
unpack is replaced with a flat extraction.  The @code{vault} and
@code{terraform} source hashes were fetched through the local xray HTTP
proxy because releases.hashicorp.com is blocked from this network.
Deferred: @code{k0s} 1.36 → 1.37 (live-cluster minor bump, needs an
operator decision), @code{minio} (intentional pin, upstream open-source
downloads are 410 Gone), and @code{ntfyr} (Rust cargo-vendor closure
regeneration plus a heavy source build).")
   (ru "Обновлены восемнадцать пакетов; каждый собран и проверен
смоук-тестом на точном store-выводе: @code{go2rtc} 1.9.15 → 1.10.0,
@code{task} 3.54.0 → 3.55.0, @code{officecli} 1.0.163 → 1.0.164,
@code{zellij} 0.45.1 → 0.46.1, @code{remark42} 1.18.0 → 1.19.0,
@code{coder} 2.37.5 → 2.39.6, @code{stalwart} 1.1.1 → 1.2.4,
@code{jackett} 0.24.2884 → 0.25.118, @code{deno} 2.9.7 → 2.9.9,
@code{grafana-bin} 13.2.4 → 13.4.0, @code{kubectl} 1.37.1 → 1.37.4,
@code{helm} 4.3.1 → 4.3.3, @code{node-vscode-js-debug-latest} 1.140.0 →
1.140.1, @code{rust-mcp-filesystem} 0.4.5 → 0.5.1, @code{penguin-mail}
1.0.12 → 1.1.1, @code{pluely} 1.1.0 → 1.2.0, @code{vault} 2.0.4 → 2.2.2
и @code{zeroclaw} v0.1.7-beta.30 → v0.9.0.  Также добавлен
@code{terraform} 1.17.3 (BUSL-бинарник в zip, по образцу рецепта vault).
Для @code{zeroclaw} понадобились две правки: стабильные теги с одной v
(@code{v0.9.0}; старый бета-тег был буквально @code{vv0.1.7-beta.30}), а
тарбол 0.9.0 добавляет единственный подкаталог @file{web/}, в который GNU
@code{unpack} сделал бы chdir, поэтому распаковка заменена на плоскую.
Хэши исходников @code{vault} и @code{terraform} получены через локальный
HTTP-прокси xray, поскольку releases.hashicorp.com заблокирован из этой
сети.  Отложено: @code{k0s} 1.36 → 1.37 (минорный bump живого кластера,
нужно решение оператора), @code{minio} (намеренный пин, upstream-загрузки
открытой версии 410 Gone) и @code{ntfyr} (регенерация Rust cargo-vendor
замыкания плюс тяжёлая сборка из исходников).")))
 (entry
  (commit "36369af")
  (title (en "Major bumps, hermes, and closure regenerations")
         (ru "Мажорные обновления, hermes и регенерация замыканий"))
  (body
   (en "Major version bumps: @code{stalwart} 0.16.27 → 1.1.1 (its VM test
passes unchanged), @code{prismlauncher} 9.2 → 11.1.1 (new cmark, gamemode,
libarchive, qrencode and tomlplusplus dependencies; GCC 14's false-positive
@code{-Warray-bounds} on Qt 6.9 downgraded from error), @code{python-anthropic}
0.87.0 → 2.12.0 (now httpx2-based; note hermes's own extra still pins 0.87.0,
so verify the anthropic backend with a live key), and @code{hermes-agent}
0.21.4 (v2026.9.21) → 2026.9.24 with five new core dependencies; its test
suite passes and the @code{agent-client-protocol} 0.9.0 pin is still required
upstream.  The google-analytics stack moved together: @code{analytics-mcp}
1.1.0 on @code{python-mcp-2}, @code{google-adk} 2.15.0, @code{google-genai}
2.34.0 (3.x is blocked by adk's <3 cap), analytics-data 0.23.3 / admin 0.30.2,
opentelemetry 1.45.2/0.66b2, and @code{python-starlette-hermes} 1.10.0.
@code{python-protobuf-6-pep420} 6.33.6 (lockstep with guix-ai-cloud) cleared
the gencode floor, unblocking @code{googleapis-common-protos} 1.76.0,
@code{grpcio-next}/@code{grpcio-status-next} 1.85.3 and @code{yandexcloud}
0.416.0.

Closure regenerations: @code{tramp-rpc-server}/@code{emacs-tramp-rpc} 0.3.0 →
0.16.0 (crate table rebuilt from the v0.16.0 Cargo.lock; new
@code{emacs-msgpack} dependency packaged from xuchunyang/msgpack.el; server
tests disabled because they spawn /bin/sh, absent in the sandbox),
@code{vagrant} 2.3.7 → 2.4.9 (gemspec relaxations rewritten for the
s.add_dependency syntax; excon's test harness dropped because puma's gemspec
shells out to git), @code{kadr} 0.4.4 → 0.8.1 (vendor FOD regenerated; the
locked Electron 42.4.0 headers are pre-seeded into node-gyp's devDir with the
installVersion marker because sandbox fetches abort; the app now ships its
full production node_modules), and @code{sunshine} 2026.516.143833 →
2026.914.233613 (build-deps v2026.910.121303 bundle, Qt6 tray, ffnvcodec
n13.1.15.0 headers in the unvendored tree).

Still deferred: @code{newsflash} 6.0.2 (its documented blockers remain:
clapper/libmicrodns are unpackaged and Guix's rustc is below the MSRV) and
@code{google-genai} 3.x (adk caps it at <3).")
   (ru "Мажорные обновления: @code{stalwart} 0.16.27 → 1.1.1 (VM-тест
проходит без изменений), @code{prismlauncher} 9.2 → 11.1.1 (новые
зависимости cmark, gamemode, libarchive, qrencode, tomlplusplus;
ложноположительный @code{-Warray-bounds} GCC 14 на Qt 6.9 понижен с ошибки
до предупреждения), @code{python-anthropic} 0.87.0 → 2.12.0 (теперь на
httpx2; внимание: extra самого hermes всё ещё пинит 0.87.0 --- проверьте
anthropic-бэкенд с живым ключом), и @code{hermes-agent} 0.21.4 (v2026.9.21)
→ 2026.9.24 с пятью новыми core-зависимостями; набор тестов проходит, пин
@code{agent-client-protocol} 0.9.0 по-прежнему требуется upstream.  Стек
google-analytics обновлён вместе: @code{analytics-mcp} 1.1.0 на
@code{python-mcp-2}, @code{google-adk} 2.15.0, @code{google-genai} 2.34.0
(3.x блокируется ограничением adk <3), analytics-data 0.23.3 / admin
0.30.2, opentelemetry 1.45.2/0.66b2 и @code{python-starlette-hermes} 1.10.0.
@code{python-protobuf-6-pep420} 6.33.6 (синхронно с guix-ai-cloud) снял
пол gencode и разблокировал @code{googleapis-common-protos} 1.76.0,
@code{grpcio-next}/@code{grpcio-status-next} 1.85.3 и @code{yandexcloud}
0.416.0.

Регенерация замыканий: @code{tramp-rpc-server}/@code{emacs-tramp-rpc}
0.3.0 → 0.16.0 (таблица крейтов пересобрана из Cargo.lock v0.16.0;
упакована новая зависимость @code{emacs-msgpack} из xuchunyang/msgpack.el;
тесты сервера отключены --- они запускают /bin/sh, отсутствующий в
песочнице), @code{vagrant} 2.3.7 → 2.4.9 (ослабления gemspec переписаны под
синтаксис s.add_dependency; тестовый harness excon убран, так как gemspec
puma вызывает git), @code{kadr} 0.4.4 → 0.8.1 (vendor FOD пересобран;
заголовки Electron 42.4.0 из lockfile заранее подкладываются в devDir node-gyp
с маркером installVersion, потому что сетевые загрузки в песочнице
срываются; приложение теперь несёт полный production node_modules), и
@code{sunshine} 2026.516.143833 → 2026.914.233613 (бандл build-deps
v2026.910.121303, Qt6-трей, заголовки ffnvcodec n13.1.15.0 в unvendored
дереве).

По-прежнему отложено: @code{newsflash} 6.0.2 (документированные блокеры
остаются: clapper/libmicrodns не упакованы, rustc в Guix ниже MSRV) и
@code{google-genai} 3.x (adk ограничивает <3).")))
 (entry
  (commit "09de3fc")
  (title (en "November 2026 package refresh")
         (ru "Обновление пакетов, ноябрь 2026"))
  (body
   (en "Upgraded: @code{etcd} 3.7.4 (versioned binding renamed to
@code{etcd-3.7.4}; the generic @code{etcd} binding remains), @code{go2rtc}
1.9.15, @code{officecli} 1.0.163, @code{penguin-mail} 1.0.12, @code{yaak}
2026.9.1, @code{python-httpx2}/@code{python-httpcore2} 2.16.2,
@code{gmobile-next} 0.7.5, @code{feedbackd-next} 0.8.11,
@code{yandex-tracker-mcp} 0.10.0, and @code{gsecrets} 14.1.  GSecrets 14.1
adds the @code{python-pyhibp} dependency (Have I Been Pwned breach audit)
and its launcher no longer inserts its own module directory into
@code{sys.path}, so the package now wraps its own site-packages into
@code{GUIX_PYTHONPATH}.  All bumps were built (offloaded to base.home) and
smoke-tested against their exact store outputs.

Deferred: @code{python-googleapis-common-protos-6} 1.76.0,
@code{python-grpcio-next}/@code{python-grpcio-status-next} 1.85.3 and
@code{python-yandexcloud} 0.416.0 all hit the protobuf gencode floor
(generated code requires runtime >= 6.33.5; Guix ships 6.31.1) -- bump the
shared @code{python-protobuf-6-pep420} recipe in x-files and guix-ai-cloud
in lockstep first.  Major jumps left for a dedicated pass: @code{stalwart}
1.x, @code{newsflash} 6, @code{prismlauncher} 11, @code{python-anthropic}
2.x, the @code{google-genai}/@code{google-adk}/@code{google-analytics-mcp}
pin-coupled set, and the @code{kadr}/@code{tramp-rpc-server}/@code{sunshine}
closures needing vendor/subproject regeneration.  Intentional pins kept:
@code{python-agent-client-protocol} 0.9.0 (hermes ACP),
@code{mission-center} 1.1.0 (GNOME 49 stack).")
   (ru "Обновлены: @code{etcd} 3.7.4 (версионная переменная переименована в
@code{etcd-3.7.4}; общая переменная @code{etcd} сохранена), @code{go2rtc}
1.9.15, @code{officecli} 1.0.163, @code{penguin-mail} 1.0.12, @code{yaak}
2026.9.1, @code{python-httpx2}/@code{python-httpcore2} 2.16.2,
@code{gmobile-next} 0.7.5, @code{feedbackd-next} 0.8.11,
@code{yandex-tracker-mcp} 0.10.0 и @code{gsecrets} 14.1.  В GSecrets 14.1
появилась зависимость @code{python-pyhibp} (проверка паролей по Have I Been
Pwned), а запускающий скрипт больше не добавляет собственный каталог
модулей в @code{sys.path} --- пакет теперь сам оборачивает свои
site-packages в @code{GUIX_PYTHONPATH}.  Все обновления собраны (с
offload на base.home) и проверены на точных store-выводах.

Отложено: @code{python-googleapis-common-protos-6} 1.76.0,
@code{python-grpcio-next}/@code{python-grpcio-status-next} 1.85.3 и
@code{python-yandexcloud} 0.416.0 упираются в пол protobuf gencode
(сгенерированный код требует runtime >= 6.33.5; в Guix 6.31.1) --- сначала
нужно синхронно поднять общий рецепт @code{python-protobuf-6-pep420} в
x-files и guix-ai-cloud.  Мажорные переходы оставлены на отдельный проход:
@code{stalwart} 1.x, @code{newsflash} 6, @code{prismlauncher} 11,
@code{python-anthropic} 2.x, связанный пинами набор
@code{google-genai}/@code{google-adk}/@code{google-analytics-mcp}, а также
замыкания @code{kadr}/@code{tramp-rpc-server}/@code{sunshine}, требующие
регенерации vendor/subproject.  Намеренные пины сохранены:
@code{python-agent-client-protocol} 0.9.0 (hermes ACP),
@code{mission-center} 1.1.0 (стек GNOME 49).")))
 (entry
  (commit "d67bf75d0e64cbe8a19a5c3d9cf0f48e43000254")
  (title (en "Bun with TypeScript and Biome language servers")
         (ru "Bun с языковыми серверами TypeScript и Biome"))
  (body
   (en "New packages @code{bun} 1.4.4, @code{biome} 2.6.4 and @code{typescript-native} 7.0.2 (the Go TypeScript compiler, whose @command{tsc --lsp --stdio} is a language server needing no Node.js), and @code{feature-bun}.  Bun ships no language server, so @code{emacs-bun-mode} gives files inside Bun projects (@file{bun.lock}, @file{bun.lockb} or @file{bunfig.toml}) @code{bun/ts-mode} and friends with both servers: TypeScript (types, completion, navigation) and Biome (lint, formatting, fixes).  Pick the client with @code{#:lsp-client}: @code{eglot} (default; rassumfrassum multiplexes both into one server) or @code{lsp-mode} (native multi-server clients @code{bun-tsc} and @code{bun-biome}).  Either way only Biome formats.  Other files keep their usual modes, so deno-mode setups are unaffected.  @kbd{C-c C-b} runs package.json scripts, tests, @command{bun install}, @command{bun add} and @command{bun x}.  Covered by @command{make check/bun} (including live eglot and lsp-mode tests against the real servers) and @command{make check/bun-feature}.")
   (ru "Новые пакеты @code{bun} 1.4.4, @code{biome} 2.6.4 и @code{typescript-native} 7.0.2 (компилятор TypeScript на Go, чей @command{tsc --lsp --stdio} работает языковым сервером без Node.js), а также @code{feature-bun}.  У Bun нет языкового сервера, поэтому @code{emacs-bun-mode} даёт файлам внутри Bun-проектов (@file{bun.lock}, @file{bun.lockb} или @file{bunfig.toml}) режимы @code{bun/ts-mode} и др. с обоими серверами: TypeScript (типы, дополнение, навигация) и Biome (линтер, форматирование, исправления).  Клиент выбирается через @code{#:lsp-client}: @code{eglot} (по умолчанию; rassumfrassum объединяет оба в один сервер) или @code{lsp-mode} (нативные клиенты @code{bun-tsc} и @code{bun-biome}).  В обоих случаях форматирует только Biome.  Остальные файлы сохраняют свои режимы, настройки deno-mode не затронуты.  @kbd{C-c C-b} запускает скрипты package.json, тесты, @command{bun install}, @command{bun add} и @command{bun x}.  Покрыто @command{make check/bun} (включая живые тесты eglot и lsp-mode с настоящими серверами) и @command{make check/bun-feature}.")))
 (entry
  (commit "f81dd85942667ca0e65716e75b7635121c679697")
  (title (en "GitLab Runner service")
         (ru "Сервис GitLab Runner"))
  (body
   (en "New @code{gitlab-runner-service-type}: a declarative GitLab CI runner.  Runners are declared with public TOML settings while authentication tokens stay in runtime files outside the store; rotated tokens survive reconfigures and retired runners are kept so a rollback can restore them.  The manager runs as a dedicated unprivileged user, drains jobs via SIGQUIT on stop with a configurable timeout, and its activation keeps existing state on failure.  The @code{gitlab-runner-bin} package pins the official static binary 19.5.1 per architecture.  Covered by a configuration test suite (34 assertions against the real binary's lint) and an offline VM lifecycle test (@command{make check/gitlab-runner}, @command{make system-test-gitlab-runner}).")
   (ru "Новый @code{gitlab-runner-service-type}: декларативный GitLab CI runner.  Раннеры описываются публичными TOML-настройками, а токены аутентификации остаются в runtime-файлах вне store; ротированные токены переживают реконфигурации, а снятые раннеры сохраняются, чтобы откат мог их восстановить.  Менеджер работает отдельным непривилегированным пользователем, при остановке завершает задачи через SIGQUIT с настраиваемым таймаутом, а активация при ошибке сохраняет существующее состояние.  Пакет @code{gitlab-runner-bin} фиксирует официальный статический бинарник 19.5.1 для каждой архитектуры.  Покрыто набором тестов конфигурации (34 проверки через lint настоящего бинарника) и офлайн VM-тестом жизненного цикла (@command{make check/gitlab-runner}, @command{make system-test-gitlab-runner}).")))
 (entry
  (commit "d3aaf731e06776f4bcf0be900f1686e84a512131")
  (title (en "Datomic 1.0.7745 and backup safety")
         (ru "Datomic 1.0.7745 и безопасность резервного копирования"))
  (body
   (en "Updated @code{datomic} from 1.0.7705 to 1.0.7745. CLI wrappers preserve argument boundaries, including Clojure expressions and filenames containing spaces. Transactor services accept a @code{package} configuration entry and correctly handle omitted metrics settings. Activation failures are contained and reported.

Backup and restore helpers propagate child-process failures instead of reporting success. PostgreSQL restore checks gzip integrity before dropping the database and stops on SQL errors; invalid SQL can still leave a recreated empty database, so keep a verified recovery dump.

The existing same-storage clone job now refuses to run before touching credentials, databases, or backups. Datomic restores preserve database identity: a staging copy requires separate SQL storage and its own transactor. Existing timers must be replaced after deployment before relying on this guard.

VM tests cover SQL data across 7705/7745 upgrade and downgrade, service lifecycle and recovery, queryable backup restores, and clone refusal. This validates the fixture's schema features, not arbitrary production migrations; no base-schema upgrade is performed.")
   (ru "Пакет @code{datomic} обновлён с 1.0.7705 до 1.0.7745. Обёртки CLI сохраняют границы аргументов, включая выражения Clojure и имена файлов с пробелами. Сервисы транзактора принимают параметр @code{package} и корректно обрабатывают отсутствие настроек метрик. Ошибки активации перехватываются и выводятся в журнал.

Команды резервного копирования и восстановления передают ошибки дочерних процессов вместо ложного сообщения об успехе. Восстановление PostgreSQL проверяет gzip до удаления базы и останавливается при ошибке SQL; неверный SQL всё ещё может оставить заново созданную пустую базу, поэтому сохраняйте проверенный дамп для восстановления.

Существующая задача клонирования внутри одного хранилища теперь отказывается работать до доступа к секретам, базам и резервным копиям. Восстановление Datomic сохраняет идентичность базы: копии для staging нужны отдельное SQL-хранилище и свой транзактор. После развёртывания нужно заменить уже работающие таймеры, прежде чем полагаться на эту защиту.

Тесты в виртуальных машинах проверяют данные при обновлении и откате 7705/7745, жизненный цикл сервисов, восстановление с чтением данных и отказ небезопасного клонирования. Проверены возможности схемы тестового набора, а не произвольные производственные миграции; базовая схема не обновляется.")))
 (entry
  (commit "940c66255892a91481771407379c82a1806c0bfd")
  (title (en "October 2026 package updates")
         (ru "Обновления пакетов за октябрь 2026"))
  (body
   (en "Updated @code{clickhouse-bin} 26.8.31.2, @code{coder} 2.37.5, @code{commit} 4.6, @code{emacs-canvas-diagram} 0.1.0-1.5c6d2cd, @code{emacs-lab} 3.10.0-1.180148f, @code{emacs-macher} 0.5.2-1.66fac13, @code{emacs-macher-agent} 0.8.3.12-0.f607863, @code{emacs-ntfy} 0.3.0, @code{errands} 46.2.10-2.c8a6729, @code{etcd} 3.7.2, @code{feedbackd-next} 0.8.10, @code{glab} 1.124.0, @code{gmobile-next} 0.7.4, @code{grafana-bin} 13.2.4, @code{guile-ares-rs-hot-reload} 0.1.0-0.9fcdbac, @code{guile-fsnotify} 3.0.0-0.2c203ec, @code{helm} 4.3.1, @code{iotas} 2026.10-0.6c0819a, @code{jackett} 0.24.2884, @code{kubectl} 1.37.1, @code{libayatana-appindicator} 0.6.1, @code{max-messenger} 26.36.0, @code{node-vscode-js-debug-latest} 1.140.0, @code{ntfyr} 0.8.0, @code{officecli} 1.0.158, @code{penguin-mail} 1.0.10, @code{pgbouncer} 1.26.1, @code{phosh} 0.58.0, @code{python-agent-client-protocol} 0.12.1, @code{python-google-genai} 2.31.0, @code{python-httpcore2} 2.15.1, @code{python-httpx2} 2.15.1, @code{python-mcp-2} 2.3.0, @code{python-mcp-types} 2.3.0, @code{python-recurring-ical-events} 3.8.2, @code{python-starlette-hermes} 1.9.0, @code{python-yandexcloud} 0.412.0, @code{remark42} 1.18.0, @code{rust-mcp-filesystem} 0.4.5, @code{spotify} 1.2.95.453.g0eeebbed, @code{stalwart} 0.16.27, @code{task} 3.54.0, @code{yaak} 2026.9.0, @code{yandex-cloud-cli} 1.41.0.

The versioned etcd binding is now @code{etcd-3.7.2} instead of @code{etcd-3.7.1}; the generic @code{etcd} binding remains available.

Iotas now includes its installed Python modules in its launcher search path. The ntfy Emacs command again supplies its default notification title. Guile file watching and hot reload were updated together.

PgBouncer now handles DNS resolver initialization failure without a segmentation fault. The new @command{make system-test-pgbouncer} target checks pooling, restart, invalid configuration and missing resolver configuration in an isolated VM.

Grafana installs bundled plugins from the release's data directory, without requiring the removed top-level plugin directory.

The upstream Stalwart binary now requires an x86-64-v2 compatible CPU on x86_64. Its VM test uses a Nehalem CPU model to exercise this requirement.

Ntfyr creates the database parent directory on first launch, avoiding a crash when the XDG data directory does not yet exist.")
   (ru "Обновлены @code{clickhouse-bin} 26.8.31.2, @code{coder} 2.37.5, @code{commit} 4.6, @code{emacs-canvas-diagram} 0.1.0-1.5c6d2cd, @code{emacs-lab} 3.10.0-1.180148f, @code{emacs-macher} 0.5.2-1.66fac13, @code{emacs-macher-agent} 0.8.3.12-0.f607863, @code{emacs-ntfy} 0.3.0, @code{errands} 46.2.10-2.c8a6729, @code{etcd} 3.7.2, @code{feedbackd-next} 0.8.10, @code{glab} 1.124.0, @code{gmobile-next} 0.7.4, @code{grafana-bin} 13.2.4, @code{guile-ares-rs-hot-reload} 0.1.0-0.9fcdbac, @code{guile-fsnotify} 3.0.0-0.2c203ec, @code{helm} 4.3.1, @code{iotas} 2026.10-0.6c0819a, @code{jackett} 0.24.2884, @code{kubectl} 1.37.1, @code{libayatana-appindicator} 0.6.1, @code{max-messenger} 26.36.0, @code{node-vscode-js-debug-latest} 1.140.0, @code{ntfyr} 0.8.0, @code{officecli} 1.0.158, @code{penguin-mail} 1.0.10, @code{pgbouncer} 1.26.1, @code{phosh} 0.58.0, @code{python-agent-client-protocol} 0.12.1, @code{python-google-genai} 2.31.0, @code{python-httpcore2} 2.15.1, @code{python-httpx2} 2.15.1, @code{python-mcp-2} 2.3.0, @code{python-mcp-types} 2.3.0, @code{python-recurring-ical-events} 3.8.2, @code{python-starlette-hermes} 1.9.0, @code{python-yandexcloud} 0.412.0, @code{remark42} 1.18.0, @code{rust-mcp-filesystem} 0.4.5, @code{spotify} 1.2.95.453.g0eeebbed, @code{stalwart} 0.16.27, @code{task} 3.54.0, @code{yaak} 2026.9.0, @code{yandex-cloud-cli} 1.41.0.

Версионная переменная etcd теперь называется @code{etcd-3.7.2} вместо @code{etcd-3.7.1}; общая переменная @code{etcd} по-прежнему доступна.

В запуск Iotas добавлен путь к установленным модулям Python. Команда ntfy для Emacs снова передаёт заголовок уведомления по умолчанию. Наблюдение за файлами и горячая перезагрузка Guile обновлены совместно.

PgBouncer теперь обрабатывает ошибку инициализации DNS без сегментации. Новая цель @command{make system-test-pgbouncer} проверяет пул соединений, повторный запуск, неверную конфигурацию и отсутствие конфигурации DNS в изолированной виртуальной машине.

Grafana устанавливает встроенные плагины из каталога data дистрибутива и больше не требует удалённый каталог плагинов верхнего уровня.

Готовый бинарный файл Stalwart для x86_64 теперь требует процессор с поддержкой x86-64-v2. Тест в виртуальной машине использует модель процессора Nehalem.

Ntfyr создаёт родительский каталог базы данных при первом запуске и больше не падает, если каталог данных XDG ещё не существует.")))
 (entry
  (commit "b2590f32a29f8e4bd6db627146350027a9daeed8")
  (title (en "+ OpenSnitch eBPF modules")
         (ru "+ eBPF-модули OpenSnitch"))
  (body
   (en "Guix's @code{opensnitch-daemon} ships no eBPF objects, so the daemon
silently falls back to its @code{proc} monitor, which scans @file{/proc} on
every new connection and can saturate a CPU.

@code{(x-files packages opensnitch)} provides @code{opensnitch-ebpf-modules}
(connection, process and DNS probes) and @code{opensnitch-daemon/ebpf}, the
daemon with those objects installed where it already looks for them.  The
modules are not CO-RE and only load on the kernel they were built against:
use @code{make-opensnitch-ebpf-modules} and @code{make-opensnitch-daemon/ebpf}
with your system's kernel package (e.g. nonguix's @code{linux}).")
   (ru "@code{opensnitch-daemon} из Guix поставляется без eBPF-объектов,
поэтому демон молча переходит на монитор @code{proc}: он сканирует
@file{/proc} при каждом новом соединении и может загрузить ядро процессора
целиком.

@code{(x-files packages opensnitch)} предоставляет
@code{opensnitch-ebpf-modules} (пробы соединений, процессов и DNS) и
@code{opensnitch-daemon/ebpf} -- демон с этими объектами там, где он их уже
ищет.  Модули не CO-RE и загружаются только на ядре, под которое собраны:
используйте @code{make-opensnitch-ebpf-modules} и
@code{make-opensnitch-daemon/ebpf} с пакетом ядра вашей системы (например,
@code{linux} из nonguix).")))
 (entry
  (commit "bb477a284e45877e21ed9d07bfd4833692ea78e0")
  (title (en "+ RS-Key hardware passkey support")
         (ru "+ Поддержка аппаратного ключа RS-Key"))
  (body
   (en "@code{(x-files packages rs-key)} provides @code{ccid-rs-key} (the CCID
driver with the key's USB identity in its reader list -- without it pcscd
skips the key silently and its OpenPGP, PIV, OATH and Yubico-OTP applets look
absent), @code{rs-key-udev-rules}, the @command{rsk} host CLI, and
@code{rs-key-firmware-for}: the upstream-signed UF2 images of release 0.4.11.

@code{feature-rs-key} wires all of it: udev rules, @command{pcscd} with the
patched driver, and the tooling on the profile.  @code{#:firmware-variants}
selects which images to install, @code{#:pcscd? #f} leaves the smart-card
daemon alone.  @code{make system-test-rs-key} checks the booted result.

The firmware is NOT built from source: that needs a thumbv8m rust-std Guix
does not ship, 291 vendored crates, and @code{picotool}/@code{flip-link}.")
   (ru "Модуль @code{(x-files packages rs-key)} предоставляет
@code{ccid-rs-key} (драйвер CCID со USB-идентификатором ключа в списке
считывателей: без него pcscd молча пропускает ключ, а его апплеты OpenPGP,
PIV, OATH и Yubico-OTP выглядят отсутствующими), @code{rs-key-udev-rules},
CLI @command{rsk} и @code{rs-key-firmware-for} -- подписанные образы UF2
выпуска 0.4.11.

@code{feature-rs-key} связывает всё вместе: правила udev, @command{pcscd} с
патченым драйвером и инструменты в профиле.  @code{#:firmware-variants}
выбирает образы, @code{#:pcscd? #f} не трогает демон смарт-карт.
@code{make system-test-rs-key} проверяет результат в загруженной системе.

Прошивка НЕ собирается из исходников: нужен rust-std для thumbv8m, которого
нет в Guix, 291 вендоренный crate и @code{picotool}/@code{flip-link}.")))
 (entry
  (commit "b0da82feef3629d3487244b375d5a5e0a89bf0ab")
  (title (en "+ Offline Nix manuals and Emacs documentation lookup")
         (ru "+ Офлайн-руководства Nix и поиск документации в Emacs"))
  (body
   (en "@code{(x-files packages nix)} provides @code{nix-manuals} and
@code{nix-manuals-index}: Nix 2.35.2, a Nixpkgs snapshot, and NixOS
26.05, 25.11 and 25.05, with a prebuilt Recoll index of the HTML manuals.

@code{feature-nix-dev} enables @code{nix-docs/open},
@code{nix-docs/search}, and @code{nix-docs/at-point} (@kbd{C-c C-d}).
Tree-sitter reads static Nix attribute paths; asynchronous Eldoc excerpts
coexist with Eglot and lsp-mode.  Search with @kbd{C-u} adds snippets;
extracting them from large manuals can take several seconds, while
repeated lookups are cached.  Set @code{#:documentation? #f} to opt out.")
   (ru "Модуль @code{(x-files packages nix)} предоставляет
@code{nix-manuals} и @code{nix-manuals-index}: Nix 2.35.2, снимок Nixpkgs
и NixOS 26.05, 25.11, 25.05 с готовым индексом HTML для Recoll.

@code{feature-nix-dev} подключает @code{nix-docs/open},
@code{nix-docs/search}, @code{nix-docs/at-point} (@kbd{C-c C-d}).
Tree-sitter читает статические пути атрибутов; асинхронные фрагменты Eldoc
работают вместе с Eglot и lsp-mode.  Префикс @kbd{C-u} добавляет фрагменты
к поиску: первый запрос большого руководства может занять несколько
секунд, повторные берутся из кэша.  Отключение: @code{#:documentation? #f}.")))
 (entry
  (commit "ddc386cc44ee24efddd2ee5e3ad2b146c622682a")
  (title (en "+ GNOME ScreenCast portal recovery"))
  (body (en "@code{(x-files features desktop)} now provides
@code{feature-desktop-services}, including a login guard for GNOME
ScreenCast portals.  It waits for GNOME Shell, checks the backend and
public portal in dependency order, and restarts each unhealthy owner at
most once.  This recovers portals activated before the compositor and
public portals retaining a zero source mask.  Recovery was tested with
the stock GNOME portal 49.0 under GNOME 49.4 Wayland.

Add the feature to your RDE configuration.  Home activation installs
@file{~/.config/autostart/gnome-portal-backend-guard.desktop}; run its
@code{Exec} command with @option{--check} to inspect source masks without
restarting existing owners.  Reopen OBS if it loaded its PipeWire module
before portal recovery.  Activation safely replaces read-only entries
from earlier generations and catches installation failures.")))
 (entry
  (commit "b6cc3c46c8890713db6b8d2477e418a18eaecad8")
  (title (en "+ Reusable ordered recovery plans"))
  (body (en "@code{(x-files utils recovery)} provides
@code{recover-in-order!} for dependency-ordered health checks and repair.
Describe each step with an alist containing @code{name}, @code{probe},
@code{healthy?}, and optional @code{repair!} and @code{attempts} fields.

The runner polls before repairing, attempts each repair at most once,
checks its result by probing again, and stops at the first unavailable
dependency.  Its result is an alist containing status, the failed step,
last observations, and attempted actions.  Injected callbacks and a
@code{pause} procedure support REPL use and tests without touching live
services.  The GNOME ScreenCast recovery policy uses this runner.")))
 (entry
  (commit "a913a642703c4b61ff68742d4d8ea6b0053bc6e7")
  (title (en "+ emacs-dslide (declarative org-mode presentations)"))
  (body (en "Packaged @code{emacs-dslide}
(@url{https://github.com/positron-solutions/dslide}), a presentation
system that turns org mode headings into programmable, extensible
slides and presentation steps: per-element actions, Org Babel
scripting, and keyboard-macro playback, so live demos of real Emacs
workflows become part of the deck.  A descendant of org-tree-slide;
needs Emacs >= 29.2 and nothing else.  Upstream tags no releases
(development happens on an @code{unstable} branch), so this pins
master @code{be47f2d} -- one commit past the 0.6.1 bump, whose
@file{dslide.el} header already declares 0.6.2.")))
 (entry
  (commit "be2e09c")
  (title (en "2026-09 version bumps (28 packages)"))
  (body (en "Updated @code{officecli} 1.0.151, @code{remark42} 1.17.1,
@code{zellij} 0.45.1, @code{wg-fake} 1.0.1, @code{kubectl} 1.36.4,
@code{k0s} 1.36.4+k0s.1, @code{helm} 4.3.0, @code{coder} 2.37.2,
@code{deno} 2.9.7, @code{stalwart} 0.16.23, @code{task} 3.53.1,
@code{jackett} 0.24.2631, @code{yaak} 2026.8.0, @code{postman}
12.26.3, @code{grafana-bin} 13.2.2, @code{vscode-js-debug} 1.117.0,
@code{electron-42} 42.11.6 (patch-level, ABI major 42 kept for kadr's
@code{electron-rebuild}), @code{bsl-language-server} 1.0.7 (0.29 to
1.x), @code{yandex-cloud-cli} 0.199.0, @code{clickhouse-bin}
26.8.10.6-lts (the 26.3 LTS line has no newer patch), @code{nixd}
2.9.3, @code{gsecrets} 14.0, @code{gmobile-next} 0.7.3, @code{phoc}
0.57.0, @code{phosh} 0.57.0, @code{ntfyr} 0.7.2, @code{clojure-tools}
1.12.6.1673, and @code{valentina} 1.1.1 -- every one verified with a
real @command{guix build}; hashes recomputed from the actual artifacts
as nix-base32 (careful: @command{guix hash -f base32} emits RFC-4648,
which origins reject -- @code{invalid-base32-character} at load).  The
non-mechanical ones: @code{valentina} 1.1.1 grew a hard dependency on
the header-only @code{immer} library and its qbs module probes only
FHS prefixes, so the probe is pointed at the guix input;
@code{phoc} 0.57.0 wants wlroots 0.20.2 and its
@file{examples/wlls.c} uses the @code{pidfd_info} uapi newer than
Guix's kernel headers, so the uninstalled example is stubbed out;
@code{ntfyr} 0.7.2 needed its vendored-crates fixed-output derivation
re-hashed; @code{clojure-tools}' tarball now comes from the
@code{clojure/brew-install} GitHub release (byte-identical to
download.clojure.org, sha256 cross-checked against nixpkgs, whose host
resets mid-transfer from some networks).  Checked but deliberately
held back: @code{vault} 2.1.1 exists but HashiCorp geo-blocks this
region -- even the currently-packaged 2.0.4 zip is unreachable, so
there is no verifiable hash here; MinIO OSS is archived upstream and
@code{dl.min.io} now answers 410 Gone for both packaged RELEASE tags,
so @code{minio-server}/@code{minio-client} can no longer be rebuilt
from upstream binaries at all; @code{citations} 0.11.0 still
hard-requires gtk4 >= 4.23 (devel); @code{emacs-tramp-rpc} and
@code{tramp-rpc-server} 0.13.1 need a full rust-crates regen;
@code{sunshine}, @code{prismlauncher} 11.x, @code{mission-center}
1.2.0 and @code{rust-mcp-filesystem} 0.4.5 need vendored-deps
regeneration; @code{yandex-tracker-mcp} 0.10.0 drags its python dep
pins along; @code{gpaste} 50.x/51.0 exists but this channel's GI2
compat patches must be reworked against it first; @code{max-messenger}
version discovery is blocked from this network.")))
 (entry
  (commit "790f567")
  (title (en "+ emacs-org-mcp (Org-mode MCP server) + emacs-mcp-server-lib 0.4.0 override"))
  (body (en "Packaged @code{emacs-org-mcp}
(@url{https://github.com/laurynas-biveinis/org-mcp}), a Model Context
Protocol server for Org-mode: MCP clients such as AI assistants get a
structured read/write API over Org files (raw files, outlines,
headlines, Org-ID nodes, grep, agenda views; TODO state updates,
headlines/bodies editing, SCHEDULED/DEADLINE timestamps, refile,
archive), restricted to the absolute paths in
@code{org-mcp-allowed-files}.  Its hard dependency wants
@code{mcp-server-lib} >= 0.4.0 per @code{Package-Requires}, while
@code{(gnu packages emacs-xyz)} is still at 0.3.0, so the channel
redefines @code{emacs-mcp-server-lib} at the tagged 0.4.0 (recipe
modeled on upstream's: @code{#:include} ships the
@file{emacs-mcp-stdio.sh} stdio transport wrapper next to the .el
files, since @code{mcp-server-lib-install} copies it out of the
package directory) and shadows the Guix one by name -- mind that any
other consumer of @code{emacs-mcp-server-lib} in a profile built from
this channel silently gets 0.4.0 too.  Both packages' ERT suites
assert English day-of-week abbreviations inside org-generated
timestamps, so they fail under any non-C time locale (observed live:
@code{<2020-01-02 Чт +1d>} vs the expected @code{... Thu ...}); tests
are off, run them under @code{LC_TIME=C} if you hack on upstream.")))
 (entry
  (commit "eb59b98")
  (title (en "+ dozor (polkit authentication agent) + dozor-service-type"))
  (body (en "Packaged @code{dozor} (@url{https://github.com/Toxblh/dozor}), a
GTK4/libadwaita polkit authentication agent that shows what is actually
asking for root (application, command, process ancestry, cwd, tty) before
prompting.  Upstream ships no build system at all, just @file{agent.py} plus
a root/sudo/systemd @file{install.sh}; this pins a commit and wraps the
script with @code{GI_TYPELIB_PATH}/@code{GUIX_PYTHONPATH} for its
GTK4/libadwaita/Polkit/PyGObject/cairo typelibs.  Its two PAM helper scripts
(@file{dozor-sudo.sh}, @file{lid-open.sh}) run as root from @command{pam_exec.so}
with whatever minimal @code{PATH} @command{sudo}/PAM hands them, so every
external command they call is patched to its exact store path at build time
instead of trusted to @code{$PATH}.  Added @code{dozor-service-type}
(@code{(x-files services dozor)}), which registers the polkit action and
extends @code{sudo}'s PAM stack with a @code{sufficient pam_exec.so} entry
that falls through to the normal password prompt on any failure, and,
when @code{fingerprint?} is set, gates @code{polkit-1}'s
@code{pam_fprintd.so} behind @file{lid-open.sh}.  GNOME Shell extension
enablement (dconf) and autostarting the agent are per-user desktop
concerns, left to a home feature (see how @code{(x-files packages ntfyr)}
is wired up in @code{(g-files features ntfyr)}), not this service.")))
 (entry
  (commit "7112a66")
  (title (en "+ max-messenger (MAX Qt6/QML desktop client)"))
  (body (en "Packaged @code{max-messenger} (@url{https://max.ru}), the
Russian MAX messenger's desktop client.  Ships upstream only as a prebuilt
Debian package (a Qt6/QML app bundling its own private Qt6, ffmpeg, and
OpenSSL, plus a separate @code{max-service} background helper for calls and
notifications), installed here via nonguix's @code{binary-build-system}.
RPATHs are set in a custom phase invoking @command{patchelf} directly rather
than through @code{#:patchelf-plan} (that field silently drops runpaths when
given a plain, non-gexp Scheme value).  Needed several SONAME/ABI
compatibility symlinks found by actually launching the built package and
iterating on what crashed: Guix's non-glvnd-split mesa needs
libGLX.so.0/libOpenGL.so.0 symlinked at its own libGL.so.1, and
libffi/pcre2-posix needed symlinks bridging a SONAME bump from whatever
Debian build upstream links against.")))
 (entry
  (commit "59e578b")
  (title (en "+ kadr (AI video editor) + electron-42"))
  (body (en "Packaged @code{kadr} (@url{https://github.com/HelpFreedom/kadr}),
a GPU-accelerated multi-track video editor (Electron/React/TypeScript) with
an embedded interactive @command{claude} session wired to the live project
over MCP, so an AI agent can edit clips, transcribe audio, and create
@url{https://www.remotion.dev/,Remotion} compositions on the same timeline
the user is watching.  Upstream ships no prebuilt release, so this builds it
from its npm/Vite source tree: a network-enabled fixed-output derivation
runs @command{npm ci} plus @code{@@electron/rebuild} (node-pty's native
addon has to be recompiled against Electron's ABI) once and pins the
resulting @file{node_modules} tree by hash, then the real package build is
fully offline.  Getting that FOD reproducible took stripping node-gyp's
intermediate build tree (embeds this derivation's own absolute build
directory) and its bundled Python's @file{__pycache__} (embeds source
mtimes) before hashing.  Also required @code{(x-files packages electron)}'s
new @code{electron-42} (kadr pins 42.4.0; @code{(nongnu packages electron)}
tops out at 36 -- a mechanical version bump, same
@code{chromium-binary-build-system} recipe), and a @code{substitute*} patch
for one upstream assumption that breaks on Guix System: the embedded Claude
session hardcodes @command{/bin/bash}, which doesn't exist here (only
@command{/bin/sh}).  @code{make-kadr}'s @code{#:claude} argument lets a
caller supply a @command{claude} CLI package for that session; @code{kadr}
itself is the plain default.  The @file{.desktop} entry is generated from
guile-ini data, matching @code{(x-files packages postman)}/spotify.")))
 (entry
  (commit "796e89e")
  (title (en "+ postman (API client)"))
  (body (en "Packaged @url{https://www.postman.com/,Postman} from upstream's
prebuilt Electron tarball, pinned by version rather than the \"latest\"
alias for reproducibility (@code{binary-build-system}, same recipe as
@code{(x-files packages spotify)}/slojka for prebuilt Electron apps).
Simpler than either of those: a plain @code{.tar.gz} is a format
@code{binary-build-system}'s inherited unpack phase already understands,
so no custom unpack phase is needed. One subtlety worth knowing if you
hit it elsewhere: Postman's own binary rpath is @code{$ORIGIN} (its
bundled @code{libffmpeg.so} lives alongside it), which
@code{#:patchelf-plan}'s @code{--set-rpath} overwrites; the wrapper
script's @code{LD_LIBRARY_PATH} restores it by listing the app directory
itself first.")))
 (entry
  (commit "524a61f")
  (title (en "+ yaak-home-service-type (auto-start service)"))
  (body (en "@code{(x-files services yaak)} adds @code{yaak-home-service-type},
which installs @code{yaak} and auto-starts it as a home Shepherd service
(a real window comes up at login, and its built-in MCP server stays
reachable for the whole session). Optionally installs and registers
Yaak's official MCP-server plugin
(@url{https://github.com/mountain-loop/yaak/tree/main/plugins-external/mcp-server})
if a prebuilt copy is supplied via the @code{mcp-plugin-index-js}/
@code{mcp-plugin-package-json} config keys -- upstream's in-app download
for that plugin 500s, so there is no way to fetch it live.")))
 (entry
  (commit "55d24f2")
  (title (en "+ yaak (offline-first API client)"))
  (body (en "Packaged @url{https://yaak.app,Yaak}, a Tauri/WebKitGTK desktop
client for REST, GraphQL, SSE, WebSocket, and gRPC, from upstream's
prebuilt .deb release (@code{binary-build-system}, same recipe as
@code{(x-files packages spotify)}). The bundled ~120MB Node runtime that
hosts Yaak's JS plugins (@code{vendored/node/yaaknode}) turned out to be
un-patchelf-able -- @code{patchelf --set-interpreter} corrupts it on both
0.16.1 and 0.18.0 -- so it is discarded at install time in favor of a thin
wrapper around this package's own @code{node} input; all 35 bundled
plugins load correctly through it.")))
 (entry
  (commit "b7f257f")
  (title (en "feature-nix-dev: + interactive nix-repl service"))
  (body (en "@code{feature-nix-dev} now wires up an interactive Nix REPL
(comint-based @code{nix-repl}, bundled with @code{nix-mode}).
@code{packages/aux/nix-repl/nix-repl-config.el} adds the
eval-region/eval-buffer convention every other REPL integration in this
config uses (@code{nix-repl-send-region}/@code{-line}/@code{-buffer}) and
turns on @code{nix-prettify-global-mode}. No keybindings are assigned by
default.")))
 (entry
  (commit "d08297f")
  (title (en "+ emacs-lab (GitLab integration)"))
  (body (en "Packaged @url{https://github.com/isamert/lab.el,lab.el}: GitLab
projects, merge requests, code review, and CI/CD pipelines/jobs from Emacs.
@code{lab-watch-pipeline-for-last-commit} polls the pipeline for your most
recently pushed commit and notifies on status change;
@code{lab-act-on-last-failed-pipeline-job}/@code{lab-show-job-logs} pull up a
failing job's log in a formatted buffer.")))
 (entry
  (commit "332b470")
  (title (en "feature-nix-dev moved from g-files, + nixd LSP wiring"))
  (body (en "@code{feature-nix-dev} (a throwaway/dev Nix daemon via
@code{nix-service-type}, plus a udev rule granting sandboxed builds
@file{/dev/kvm} access for @command{nixos-generators}/nixosTest VM builds)
moved here from g-files, since it's a general-purpose dev-environment
feature, not g-files-specific.  The move also folds in Emacs LSP
integration: @code{(x-files packages emacs nix-lsp)} wires @code{nixd} (see
below) into both @code{lsp-mode} (@code{lsp-nix-nixd-server-path}) and
@code{eglot} (overriding its built-in @code{nix-mode} entry, which falls
back to unpackaged @code{nil}/@code{rnix-lsp} off @env{PATH}). Built from
@code{packages/aux/nix-lsp/nix-lsp.el} via @code{emacs-substitute-variables},
same convention as the new @code{dape-deno}/@code{dape-typescript}
packages.")))
 (entry
  (commit "4f57c6d")
  (title (en "dape debug configs extracted into standalone emacs packages"))
  (body (en "@code{feature-deno}'s inline, gexp-spliced @code{dape-configs}
elisp (the @code{deno}/@code{chrome-frontend}/@code{deno-attach} debug
configurations) is now a real, standalone
@code{(x-files packages emacs dape-deno)} package, built from
@code{packages/aux/dape-deno/dape-deno.el} via @code{emacs-build-system} +
@code{emacs-substitute-variables} baking in the @code{dapDebugServer}/@code{deno}
store paths at build time, instead of splicing gexp'd string literals into
generated elisp.  @code{node-vscode-js-debug-latest} also moved out of
@code{features/deno.scm} into its own
@code{(x-files packages vscode-js-debug)}, so packages consuming it don't
need to import a feature module (and so @code{features/deno.scm} and
@code{dape-deno.scm} don't form a module import cycle).  The equivalent
@code{js-attach} config for the Atlas project's TypeScript feature got the
same treatment on the g-files side
(@code{(atlas packages emacs-dape-typescript)}).")))
 (entry
  (commit "cacb8ed")
  (title (en "nixd: Nix language server"))
  (body (en "Added @code{nixd} 2.9.2 (nix-community/nixd), an
evaluation-backed Language Server Protocol implementation for the Nix
language -- unlike scope-based servers (@code{nil}), it links directly
against @code{libnixexpr} (the same C++ library @code{nix} itself is built
from) via the @code{nix-main}/@code{nix-expr}/@code{nix-cmd}/@code{nix-flake}
pkg-config modules @code{nix} already exports, so completion/diagnostics
reflect real evaluation against a live nix store.  Meson build; three source
patches adapt it to Guix's @code{nix} 2.32.8 and @code{llvm} 22.1.8, both
slightly behind the nixpkgs snapshot nixd 2.9.2 was built against upstream
(@code{PrimOp::doc} optional@tie{}->@tie{}raw-pointer,
@code{Value::type} template@tie{}->@tie{}runtime-bool,
@code{cl::ParseCommandLineOptions} gained a @code{vfs::FileSystem*}
parameter).")))
 (entry
  (commit "75bd159")
  (title (en "guile-ares-rs-hot-reload + guile-fsnotify pin fix"))
  (body (en "Added @code{(x-files packages guile-ares-rs-hot-reload)}: a
guile-ares-rs nREPL extension that watches a directory tree of Guile
@code{.scm} files and @code{load}s changed ones, and watches a CSS file to
invoke a callback on change, both via @code{inotify(7)} (no polling) ---
exposing @code{nrepl.hot-reload/start}/@code{/stop}/@code{/status} ops
parameterized entirely through the nREPL message, so it carries no
project-specific assumptions (extracted from hatis, where it drives live
@code{.scm}/CSS reload in its UI-only dev mode).  Newly pushed to
@url{https://codeberg.org/shegeley/guile-ares-rs-hot-reload}.  Also fixed
@code{(x-files packages guile-fsnotify)}, which was still pinned to the
pre-restructure commit with @code{#:source-directory \"linux\"} --- upstream
moved @file{linux/} under @file{guile/}, so the old pin's @code{tests.scm}
would fail to find its own modules; repinned to the current commit with
@code{#:source-directory \"guile\"}.")))
 (entry
  (commit "892336b")
  (title (en "glab: aarch64-linux"))
  (body (en "Added @code{aarch64-linux} support to @code{glab} via a
@code{target->arch}/@code{target->hash} alist keyed on
@code{(or (%current-target-system) (%current-system))}, mirroring the
per-target pattern already used by @code{officecli.scm}.  Selects
@code{glab_<version>_linux_arm64.tar.gz} for that target; both tarball
layouts (@file{bin/glab} + docs) are identical, so the install-plan needed no
changes.  The @code{aarch64-linux} hash was independently recomputed with
@command{guix hash} against the real downloaded tarball, not guessed; the
@code{x86_64-linux} variant was rebuilt end to end and @code{glab --version}
still runs.")))
 (entry
  (commit "2f5233d")
  (title (en "xray-checker: aarch64-linux"))
  (body (en "Added @code{aarch64-linux} support to @code{xray-checker} the
same way as @code{glab}: a @code{target->arch}/@code{target->hash} alist
selecting @code{xray-checker-v<version>-linux-arm64.tar.gz}.  Hash recomputed
with @command{guix hash} against the real tarball; @code{x86_64-linux}
rebuilt end to end and @code{xray-checker --version} still runs.")))
 (entry
  (commit "86edd70")
  (title (en "go2rtc: aarch64-linux"))
  (body (en "Added @code{aarch64-linux} support to @code{go2rtc} via the same
@code{target->bin-name}/@code{target->hash} alist pattern, selecting the bare
@code{go2rtc_linux_arm64} release asset for that target (go2rtc ships raw
per-arch binaries, not tarballs).  Hash independently recomputed with
@command{guix hash} against the real downloaded binary; the
@code{aarch64-linux} derivation was confirmed to lower cleanly via
@command{guix build -n --system=aarch64-linux} (no aarch64 emulation
available to actually build it here).")))
 (entry
  (commit "85d6c6d")
  (title (en "go2rtc: RTSP/WebRTC/HomeKit camera streaming server"))
  (body (en "Added @code{go2rtc} (AlexxIT/go2rtc 1.9.14), a real-time media
streaming server and camera gateway that converts between RTSP, RTMP,
WebRTC, HomeKit, HLS/MSE, FFmpeg, and other sources/sinks -- the streaming
backend behind Frigate NVR and Home Assistant's camera integration.
Upstream ships a statically-linked linux amd64 Go binary as a bare release
asset (no archive), packaged via @code{nonguix} @code{binary-build-system}
the same way as @code{xray-checker}/@code{glab}: no patchelf or rpath
surgery needed, just install the binary.")))
 (entry
  (commit "3747e8e")
  (title (en "OfficeCLI: openssl for .NET libssl dlopen"))
  (body (en "@code{officecli open <file>} (and any other command touching a
document) would fail outright with @samp{No usable version of libssl was
found}.  OfficeCLI's .NET crypto stack @code{dlopen}s @code{libssl} at
runtime instead of linking it, so it never showed up as a missing
dependency to @command{patchelf}/RUNPATH -- Guix's sandboxing simply hid it.
Added @code{openssl} to the package's inputs and its
@env{LD_LIBRARY_PATH} wrapper, alongside a routine
@tie{}1.0.129@tie{}->@tie{}1.0.143 version bump.  Verified end to end: the
rebuilt binary now starts and reaches real application logic instead of
aborting at startup.")))
 (entry
  (commit "80609b7")
  (title (en "rust-crates: bumped, but nix/serde/wasi/tokio-macros held back"))
  (body (en "Bumped most of the vendored crates in
@code{(x-files packages rust-crates)} (consumed by @code{tramp-rpc-server})
to their latest minor/patch release.  Four were deliberately left at their
prior version after real build failures, not just skipped: @code{nix}
(tramp-rpc-server's own @file{Cargo.toml} pins @samp{version = \"0.29\"} --
0.31.3 falls outside that range), @code{serde}/@code{serde_core}/
@code{serde_derive} (the 1.0.229 patch release itself raised
@code{serde_derive}'s @code{syn} requirement to @samp{^3}, which is a major
bump out of scope here), @code{wasi} (@code{mio} pins @samp{wasi = \"^0.11.0\"}
and 0.14.x is a different, incompatible WASI API generation), and
@code{tokio}/@code{tokio-macros} (@code{tokio} 1.53 requires
@code{tokio-macros ~2.7.0}, whose 2.7.2 also needs @code{syn ^3}).  Each was
confirmed by a real @command{guix build} failure, not guessed from
changelogs.")))
 (entry
  (commit "ddf8184")
  (title (en "Package version bumps"))
  (body (en "Updated @code{clickhouse-bin} 26.3.17.110, @code{clojureism}
0.0.3, @code{coder} 2.35.3, @code{datomic} 1.0.7705, @code{deno} 2.9.4,
@code{ayatana-ido} 0.10.4, @code{valentina} 1.1.0, @code{etcd} 3.7.1,
@code{geckodriver} 0.37.1, @code{glab} 1.112.0, @code{grafana-bin} 13.1.2,
@code{jackett} 0.24.2330, @code{k0s} 1.36.3+k0s.0, @code{kubectl} 1.36.3,
@code{helm} 4.2.3, @code{rust-mcp-filesystem} 0.4.2,
@code{python-yandexcloud} 0.402.0, @code{yandex-tracker-mcp} 0.7.3,
@code{qbs} 3.3.1, @code{remark42} 1.16.4, @code{slojka} 0.2.2,
@code{stalwart} 0.16.16, @code{task} 3.52.0, @code{vault} 2.0.4,
@code{gmobile-next} 0.7.2, @code{libmbim-next} 1.34.0, @code{libqmi-next}
1.38.0, @code{phoc} 0.56.0, and @code{phosh} 0.56.0 -- all pure
version@tie{}+@tie{}sha256 bumps, sha256 recomputed with
@command{guix build} against each package's real source, not guessed.
@code{polkit-next} was checked too but stays at 124: upstream's git repo has
no tag past @samp{124} at all, so there is no @samp{127} to bump to.
@code{gpaste} was intentionally left untouched at 45.6 -- see the dedicated
comment in @code{(x-files packages gpaste)} for why a naive bump breaks the
GNOME Shell extension.")))
 (entry
  (commit "cca156d")
  (title (en "Mission Center"))
  (body (en "Packaged @code{mission-center}, a GTK4/libadwaita system monitor
showing CPU, memory, disk, network and GPU usage plus running apps and
processes.  It is a Rust app whose meson build (and its @code{magpie} gatherer
subproject, pulled in as a git submodule) shell out to @code{cargo}, so all
crates from both @file{Cargo.lock} files are vendored into one fixed-output
derivation and consumed offline; the gatherer's @code{build.rs} would fetch
nvtop's GPU-info C sources over the network, so those are supplied from a
pinned tarball via @env{MC_NVTOP_TARBALL}.  The installed @code{missioncenter}
is wrapped to put its own @file{bin} on @env{PATH} (so it finds the
@code{missioncenter-magpie} gatherer) and to point @env{MC_MAGPIE_HW_DB} at the
bundled hardware-name database.  This is 1.1.0 (GNOME 48 stack); 1.2.0 targets
glib >= 2.88 / GNOME 50, newer than Guix currently ships.")))
 (entry
  (commit "1a725a1")
  (title (en "Jackett service"))
  (body (en "Added @code{(x-files services jackett)}: a system
@code{jackett-service-type} that runs the Jackett tracker-proxy daemon as a
dedicated system user.  Its configuration is a plain alist (no record types) —
a @code{jackett-configuration} helper fills defaults (data folder, port,
@code{--ListenPrivate}/@code{--ListenPublic}, @code{--NoUpdates}, extra CLI
options) and the shepherd/activation/account builders read it back with
@code{assoc-ref}.  The store is read-only, so the bundled self-updater is
disabled by default and .NET is given a writable @env{HOME}.  A marionette
system test boots a VM and asserts the daemon starts, listens, writes its
@file{ServerConfig.json} into a data folder owned by the @code{jackett} user,
and logs.")))
 (entry
  (commit "d227373")
  (title (en "Jackett"))
  (body (en "Packaged @code{jackett}, a proxy server that translates queries
from @acronym{PVR, Personal Video Recorder} apps (Sonarr, Radarr, Lidarr, ...)
into tracker-site-specific HTTP requests and returns Torznab/TorrentPotato
results.  The package installs upstream's self-contained .NET folder
deployment (the whole runtime is bundled): it patches the ELF interpreter of
the native launchers and wraps the entry point with an @env{LD_LIBRARY_PATH}
that hands the bundled @code{libSystem.*.Native.so} their glibc/gcc-lib
dependencies plus the OpenSSL and ICU they @code{dlopen} at runtime.  Provides
@code{x86_64-linux} and @code{aarch64-linux}.")))
 (entry
  (commit "a1b1140")
  (title (en "Browser history manager + guile-fsnotify"))
  (body (en "Added @code{(x-files features browser-history-manager)}: a Guix
Home feature that periodically (shepherd timer) and in near-real-time (a native
@code{guile-fsnotify} inotify watcher on Fibers) deletes browser history and
other per-domain traces (history, autocomplete, cookies, downloads, plus a
best-effort cache scan) matching declarative patterns, across Firefox- and
Chromium-family profiles.  Deletion uses guile-sqlite3 with @code{PRAGMA
foreign_keys=ON} (so a real Firefox @code{places.sqlite} is left with no
dangling references), keeps bookmarks by default, and skips locked/running DBs;
a marionette system test seeds and asserts against both schemas.  Also added
@code{(x-files packages guile-fsnotify)} (pinned Linux inotify/fanotify FFI
bindings).")))
 (entry
  (commit "08924a2")
  (title (en "yandex-tracker-mcp 0.7.2"))
  (body (en "Packaged @code{yandex-tracker-mcp}, a Model Context Protocol
server exposing Yandex Tracker issues, queues, comments, worklogs and search to
AI assistants over stdio, streamable-http or SSE.  Full functionality — down to
the service-account (IAM-key) auth path — needs a current gRPC: the generated
Yandex stubs use the registered-method API and guard for @code{grpcio>=1.78},
but Guix ships 1.52.  So the change also carries @code{python-grpcio-next}
(1.78, built from the sdist with the vendored C-core at @code{-O1}),
@code{python-yandexcloud} on protobuf@tie{}6, a protobuf-6 rebuild of
@code{googleapis-common-protos} (1.70, with the legacy @file{google/}
@code{pkg_resources} namespace stub restored so @code{google.api} coexists with
@code{google.protobuf}), @code{python-aiocache}, and a completed
@code{python-mcp} dependency closure.")))
 (entry
  (commit "6b1e6dd")
  (title (en "emacs-ansible-vault"))
  (body (en "Packaged @code{emacs-ansible-vault} (ansible-vault-mode 0.6.1), an
Emacs minor mode that transparently decrypts Ansible Vault files on open and
re-encrypts them on save.  Its @code{ansible-vault-command} @code{defcustom} is
patched to the absolute @command{ansible-vault} path from @code{ansible-core}
(also a propagated input), so it works without any extra @env{PATH} setup.")))
 (entry
  (commit "0bed1c2")
  (title (en "slojka 0.2.1"))
  (body (en "Packaged @code{slojka} (Слойка), an Electron-based AI-first raster
graphics editor.  Upstream ships only a prebuilt AppImage, so — like
@code{spotify} — the package unpacks the appended squashfs image (offset
computed from the AppImage's ELF section-header table), patchelfs the Electron
binary and @code{chrome_crashpad_handler}, and wraps @command{slojka} with the
required @code{LD_LIBRARY_PATH} and @code{FONTCONFIG_FILE}.  The single 512x512
icon is rendered down to the full @code{hicolor} ladder with ImageMagick and the
@file{.desktop} entry is generated from guile-ini data.  Only the editor core is
packaged; the optional SAM@tie{}2.1 / polza.ai AI features self-provision into
@file{~/.local/share/slojka/venv} at runtime.")))
 (entry
  (commit "4aba6a4")
  (title (en "Spotify: desktop entry generated with guile-ini"))
  (body (en "The @code{spotify} @file{.desktop} entry is now serialised from
guile-ini data with @code{scm->ini} instead of a hand-written string, matching
the new @code{slojka} package and @code{(x-files services dconf)}.  No
user-visible change.")))
 (entry
  (commit "3fc3452")
  (title (en "Spotify: fixed missing libayatana tray libraries"))
  (body (en "@code{spotify} would not start with @code{libayatana-indicator3.so.7:
cannot open shared object file}.  The binary hard-links three Ayatana tray
libraries (@code{libayatana-ido3-0.4.so.0}, @code{libayatana-indicator3.so.7},
@code{libayatana-appindicator3.so.1}); Guix proper ships none of them and the
old package only faked the appindicator one with a symlink to classic
@code{libappindicator3}, leaving the other two unresolved.  Added the Ayatana
Indicators stack to the channel (@code{ayatana-ido} 0.9.3,
@code{libayatana-indicator} 0.9.5, @code{libayatana-appindicator} 0.6.0) and
wired the real libraries into Spotify's launcher, restoring startup and the
system-tray icon.")))
 (entry
  (commit "bcd7d1c")
  (title (en "Ntfyr: app icon shows up in GNOME"))
  (body (en "Fixed the missing @code{ntfyr} icon on the GNOME desktop.  The
@file{.desktop} file and @code{hicolor} icons installed fine, but meson's
@code{post_install} baked a per-package
@file{share/icons/hicolor/icon-theme.cache}.  With store mtimes reset to 1970,
GTK treated that cache as authoritative and stopped scanning the directory, so
the profile's @code{gtk-icon-themes} hook could not rebuild a merged cache over
it and GNOME never resolved the icon.  The cache is now deleted in a
post-install phase so the profile hook regenerates a correct one.")))
 (entry
  (commit "4e9885a")
  (title (en "kubectl 1.36.2"))
  (body (en "Bumped @code{kubectl} 1.35.4@tie{}->@tie{}1.36.2 (dl.k8s.io release
binary), sha256 recomputed with @command{guix download}.")))
 (entry
  (commit "728a926")
  (title (en "k0s 1.36.2"))
  (body (en "Bumped @code{k0s} 1.35.4@tie{}->@tie{}1.36.2 (@code{+k0s.0}
upstream binary), sha256 recomputed with @command{guix download}.")))
 (entry
  (commit "b2f8cc2")
  (title (en "vault 2.0.3"))
  (body (en "Bumped @code{vault} 2.0.1@tie{}->@tie{}2.0.3 (HashiCorp release
zip, x86_64 and aarch64), sha256 recomputed with @command{guix download}.")))
 (entry
  (commit "5f22d64")
  (title (en "stalwart 0.16.12"))
  (body (en "Bumped @code{stalwart} 0.16.11@tie{}->@tie{}0.16.12 (upstream
release binary, x86_64 and aarch64), sha256 recomputed with
@command{guix download}.")))
 (entry
  (commit "cf5f7a3")
  (title (en "grafana 13.1.0"))
  (body (en "Bumped @code{grafana-bin} 13.0.3@tie{}->@tie{}13.1.0 (dl.grafana.com
release tarball, x86_64 and aarch64), sha256 recomputed with
@command{guix download}.")))
 (entry
  (commit "1fbc40e")
  (title (en "etcd 3.7.0"))
  (body (en "Bumped @code{etcd} 3.6.12@tie{}->@tie{}3.7.0; the public symbol is
now @code{etcd-3.7.0} (with @code{etcd} aliased to it).  sha256 for x86_64 and
aarch64 recomputed with @command{guix download}.")))
 (entry
  (commit "e4f7125")
  (title (en "coder 2.34.5"))
  (body (en "Bumped @code{coder} 2.33.11@tie{}->@tie{}2.34.5 (upstream release
tarball, x86_64/aarch64/armv7), sha256 recomputed with
@command{guix download}.")))
 (entry
  (commit "71ad417")
  (title (en "deno 2.9.2"))
  (body (en "Bumped @code{deno} 2.8.2@tie{}->@tie{}2.9.2 (upstream release zip,
x86_64 and aarch64), sha256 recomputed with @command{guix download}.")))
 (entry
  (commit "ca3081f")
  (title (en "xray-checker: Xray/VLESS proxy quality monitor"))
  (body (en "Added @code{xray-checker} (kutovoys/xray-checker 1.3.1), a Prometheus
exporter that dials through each node in an Xray/VLESS/V2Ray/Sing-box/Clash
subscription and measures latency + connectivity, exposing @code{/metrics} and a
web status page.  Statically-linked linux amd64 Go binary packaged via
@code{nonguix} @code{binary-build-system}.  Intended for benchmarking VPN
providers (feed it multiple @option{--subscription-url}s).")))
 (entry
  (commit "b7d0b5b")
  (title (en "GitLab CLI (glab)"))
  (body (en "Added @code{glab}, the official GitLab command-line client
(gitlab-org/cli 1.107.0), a statically-linked linux amd64 binary packaged via
@code{nonguix} @code{binary-build-system}.  It works with merge requests,
issues, pipelines, releases, and the raw GitLab API against gitlab.com or a
self-hosted instance (selected via @env{GITLAB_HOST}).  Relocated from
@code{(g-files packages glab)} so it lives with the other shared packages.")))
 (entry
  (commit "bec1d12")
  (title (en "OfficeCLI: AI-agent Office suite"))
  (body (en "Added @code{officecli} (iOfficeAI/OfficeCLI 1.0.129), a
self-contained CLI for reading, editing, and automating Word, Excel, and
PowerPoint files.  It is a prebuilt .NET single-file binary: only its
interpreter is patched (rpath/strip would corrupt the appended bundle) and it
runs through a wrapper providing @code{glibc}, @code{gcc:lib}, and
@code{icu4c}.")))
 (entry
  (commit "103fa18")
  (title (en "ntfy clients: Ntfyr desktop app and emacs-ntfy"))
  (body (en "Added two clients for @url{https://ntfy.sh,ntfy} push
notifications.  @code{ntfyr} is a native GTK4/libadwaita desktop application
(tobagin/Ntfyr 0.7.1), built from its meson+cargo sources with the crate
dependencies vendored in a fixed-output derivation.  @code{emacs-ntfy}
(shombando/ntfy) sends notifications from Emacs, with @command{curl} pinned to
the store.")))
 (entry
  (commit "c4c1cdccf82a3870c52bcebca836e7f002132816")
  (title (en "Emacs 1s: feature-emacs-1s loads again"))
  (body (en "Fixed @code{feature-emacs-1s}.  A digit-leading token in the rde
elisp-config name made guix's @code{emacs-build-system} truncate the elpa name
(@code{rde-emacs-1s} was installed as @file{rde-emacs.el}), so the feature-loader's
@code{(require 'rde-emacs-1s)} failed with \"Cannot open load file: rde-emacs-1s\".
The config is now named @code{emacs-bsl} (after the @code{bsl-language-server} it
wraps); @code{feature-emacs-1s} is unchanged.  Also keeps the earlier fix for
@code{1s-mode} symbols being written as @code{#{1s-mode}#}.")))
 (entry
  (commit "23a9d3e")
  (title (en "GPaste 45.6"))
  (body (en "Updated @code{gpaste} from 45.3 to 45.6.")))
 (entry
  (commit "0c1022f")
  (title (en "ClickHouse 26.3.12.3-lts"))
  (body (en "Updated @code{clickhouse-bin} from 25.8.22.28-lts to 26.3.12.3-lts.")))
 (entry
  (commit "e61c6b0")
  (title (en "Package version bumps"))
  (body (en "Updated @code{deno} 2.8.2, @code{geckodriver} 0.37.0 (dropped i686),
@code{task} 3.51.1, @code{xray-core} 26.3.27 (+aarch64),
@code{coder} 2.33.6, @code{clojure-tools} 1.12.5.1654, @code{etcd} 3.6.12,
@code{zellij} 0.44.3, @code{remark42} 1.16.1 (+aarch64), @code{amneziawg-go} 0.2.18,
@code{wireproxy-awg} 1.0.15, @code{k0s} 1.35.4, @code{kubectl} 1.35.4,
@code{helm} 4.2.0, @code{vault} 2.0.1, @code{zapret2} 0.9.5.2,
@code{grafana} 13.0.2.")))
 (entry
  (commit "aaf3072")
  (title (en "Deno 2.8.0"))
  (body (en "Updated @code{deno} from 2.7.11 to 2.8.0.  Also fixed aarch64 binary URL typo.")))
 (entry
  (commit "dadd21d")
  (title (en "Emacs: prisma-ts-mode + tree-sitter-prisma"))
  (body (en "Added @code{tree-sitter-prisma} as a propagated input to @code{emacs-prisma-ts-mode}.")))
 (entry
  (commit "a9168e5")
  (title (en "Valentina: desktop integration"))
  (body (en "Fixed @code{valentina} install prefix, added desktop files and icons,
fixed RUNPATH for puzzle and tape binaries.")))
 (entry
  (commit "6fefafacb5825f4879a7d7ccedc17dc84be4f5a2")
  (title (en "Phosh: phone shell and compositor"))
  (body (en "Added @code{phosh} 0.55.0 and @code{phoc} 0.55.0 (Wayland compositor)
for mobile devices.  Includes bumped dependencies: @code{polkit-next} 124,
@code{gmobile-next} 0.7.1, @code{feedbackd-next} 0.8.9, @code{libmbim-next} 1.32,
@code{libqmi-next} 1.36, and @code{modem-manager-next} 1.24.2.
Based on the old Guix issue #44400, updated from 0.14 to current.")))
 (entry
  (commit "3b358d3a4cd87970f074bc4a2b35d2cc93ef2cdc")
  (title (en "Valentina: pattern-making software"))
  (body (en "Added @code{valentina} package for open-source pattern-making
for sewing.")))
 (entry
  (commit "40f882e1006b90949cd78a95558e2df3cec9bc54")
  (title (en "Qbs: Qt Build Suite"))
  (body (en "Added @code{qbs} package.")))
 (entry
  (commit "e2f7c7648bd054dc9553bd64cecf117d53a9d1c0")
  (title (en "ClickHouse: fix data directory permissions"))
  (body (en "The ClickHouse service now chowns all data-dir subdirectories.")))
 (entry
  (commit "52cecdfec45bece4528ff61b61d28cacb3e87afe")
  (title (en "ClickHouse: package, service, system test"))
  (body (en "Added @code{clickhouse-bin} package (version 25.8.22.28 LTS, x86_64 and aarch64)
using @code{binary-build-system} from nonguix.  Added @code{clickhouse-service-type}
with configurable ports, listen address, data/log directories, and log rotation.
Config is generated via Guile's @code{(sxml simple)}.  Includes a passing system test.")))
 (entry
  (commit "87077ee3a13656289caa66d172a3b63153ac4f4d")
  (title (en "Remark42: package, service, system test"))
  (body (en "Added @code{remark42} package and @code{remark42-service-type} for the
self-hosted comment engine.  Includes a passing system test.")))
 (entry
  (commit "aebbe148d6b32a374787bc41fccb84ff1fc2cfe1")
  (title (en "Grafana: package, service, feature"))
  (body (en "Added @code{grafana} package, @code{grafana-service-type}, and
@code{feature-grafana} for the observability dashboard.")))
 (entry
  (commit "e7c0e42a0e77086af6dd5dc75119de1b522e015a")
  (title (en "Spotify: package and service"))
  (body (en "Added @code{spotify} binary package and @code{spotify-service-type}.")))
 (entry
  (commit "76bccadc3c4ec1c362160ba1c3a120833b52005c")
  (title (en "Kubernetes via k0s: packages, service, feature"))
  (body (en "Added @code{k0s} package and @code{kuber-service-type} /
@code{feature-kuber} for lightweight Kubernetes cluster management.")))
 (entry
  (commit "9592864")
  (title (en "llama-cpp service"))
  (body (en "Added @code{llama-cpp-service-type} for running local LLM inference
via llama.cpp as a Shepherd service.")))
 (entry
  (commit "4d578cfddd66070e8c243077dd3bf4a82d8faa89")
  (title (en "Datomic: Postgres transactor + tests"))
  (body (en "Added @code{datomic-postgres-transactor-service-type} for running
Datomic against a PostgreSQL storage backend.  Both dev and postgres transactor
variants now have passing system tests.")))
 (entry
  (commit "ba4fe3072689b55a2de679ae75d50e7d03ff5e50")
  (title (en "dconf service: compose and merging"))
  (body (en "@code{dconf-service-type} now supports @code{compose} and config
merging, making it easier to extend dconf settings across multiple service
consumers.")))
 (entry
  (commit "c79e074ca8a07c8a18f76ed443809ebc24b23bdb")
  (title (en "MCP packages: filesystem and browser"))
  (body (en "Added @code{rust-mcp-filesystem} and @code{rust-mcp-browser}
packages for Model Context Protocol server tools.")))
 (entry
  (commit "da6ac8a945556f6b6210273fb7a173d5d5869144")
  (title (en "Docker: re-implementation + fresh packages"))
  (body (en "Tweaked the original @code{(@@ (gnu services docker) docker-service-type)} to support @code{/etc/docker/daemon.json} settings file")))
 (entry
  (commit "ea6f74f6e287774d0723748ab8a610ee4fe7a2c7")
  (title (en "Storage: first implementation"))
  (body (en "First attempt at unifying URI RFC 3986-based resource access")))
 (entry
  (commit "cab1244d30b8ec268e3bef6ef8d4d3a689b20318")
  (title (en "Breaking @code{news}!"))
  (body (en "Add news to this channel. TODO: automatize the management"))))
