all: core-fast web
core-debug:; cd core && zig build
core-fast:; cd core && zig build -Doptimize=fast
test:; cd core && zig build test
bench:; cd core && zig build bench -Doptimize=fast
bench-sweep:; python3 benchmarks/cross-language/sweep.py

.PHONY: web core dev dev-native pages bench bench-sweep press agent town processes

processes:
	cd core && zig build -Doptimize=fast -Dbytecode
	node web/processes/server.mjs
town:
	cd core && zig build -Doptimize=fast -Dbytecode
	node web/town/server.mjs
agent:
	cd core && zig build -Doptimize=fast -Dbytecode
	node web/agent/server.mjs
press:
	cd core && zig build -Doptimize=fast -Dbytecode
	node web/press/server.mjs
web: core-fast
	cd web && ./build
pages: web
	rm -rf web/pages
	mkdir -p web/pages/lib web/pages/dist
	cp web/index.html web/index.css web/index.js \
	  web/wisp.js web/wasi.js web/service-worker.js \
	  web/js.wisp web/dexp.wisp web/dexp.js web/dexp.css web/demo.wisp \
	  web/render.mjs web/transcript.wisp web/transcript.js web/transcript.css \
	  web/pages/
	cp web/lib/*.js web/lib/*.js.map web/pages/lib/
	cp web/dist/wisp.wasm web/pages/dist/
	mkdir -p web/pages/cassette
	cp web/cassette/index.html web/cassette/player.css web/cassette/night-orchard.mp4 \
	  web/cassette/signal.png web/cassette/starwake.png \
	  web/vendor/dm-mono/exports/DMMono-Medium.ttf web/vendor/inter/Inter-roman.var.woff2 \
	  web/dist/cassette/*.js web/pages/cassette/
	cat web/cassette/notices.txt web/node_modules/brotli-dec-wasm/LICENSE-MIT.txt \
	  web/node_modules/raptorq/LICENSE > web/pages/cassette/notices.txt
	mkdir -p web/pages/essay
	cp web/essay/cover.jpg web/pages/essay/
	node web/essay/build.mjs
	touch web/pages/.nojekyll
dev: web
	cd web && deno run \
	  --watch=server.js,dev-server.wisp,http.wisp,static.wisp,../core/lisp/routes.wisp,deno-base.wisp,js.wisp \
	  --no-clear-screen \
	  --allow-read --allow-net --allow-run --allow-env \
	  server.js dev-server.wisp
dev-native:
	cd core && zig build -Doptimize=fast -Dbytecode
	cd web && ../core/zig-out/bin/wisp serve 8767 static.wisp \
	  index.html index.js index.css service-worker.js dist/wisp.wasm=../core/zig-out/bin/wisp.wasm \
	  dexp.js dexp.css render.mjs transcript.wisp transcript.js transcript.css \
	  lib/idom.js lib/codemirror.js lib/git.js lib/wisplang.js wisp.js wasi.js js.wisp dexp.wisp demo.wisp
clean:; rm -rf web/dist/* core/zig-*
deploy:; cp web/dist/* /restless/www/wisp/
deploy-nodetown: web; scp web/dist/* wisp.town:/restless/www/wisp/

wasm-sanity:
	cd core && zig build -Dtarget=wasm32-wasi && \
	  wasmtime zig-out/bin/wisp.wasm eval "(+ 1 1)"
