.PHONY: all build buck2-gen buck2-test build-check cabal-check test parser-check syntax-check bench microbench bench-product flamegraph fmt fmt-check lint weeder stan dhall-gen dhall-check doc-check harness-check census-check proof-check check hooks dev example clean completions install-completions

all: build

build:
	cabal build

# Generate the local graph from the canonical Cabal manifest. Re-run after
# changing package dependencies or components.
buck2-gen:
	cabal buck2 --enable-tests --enable-benchmarks --with-gcc="$$(command -v gcc)"

buck2-test:
	buck2 test //:occam-test -- --env "PATH=$$PATH" --env "OCCAM_DUCKDB_LIB=$$OCCAM_DUCKDB_LIB" --env "OCCAM_PG_QUERY_LIB=$$OCCAM_PG_QUERY_LIB" --env "OCCAM_SQLITE_LIB=$$OCCAM_SQLITE_LIB"

build-check:
	cabal build all --enable-tests --enable-benchmarks

# The test suite intentionally uses -O0 for fast iteration; ignore Cabal's
# suggestion to move that flag to the configure command.
cabal-check:
	cabal check --ignore=option-optimize

test:
	cabal test all

parser-check:
	cabal test occam-test --test-options='-p "/Engine-free frontend/"' --test-show-details=direct

syntax-check:
	cabal test occam-test --test-options=--native --test-show-details=direct

bench:
	cabal bench --benchmark-options="-p corpus --stdev 20 --timeout 5s"

microbench:
	cabal bench --benchmark-option=-p --benchmark-option='$$2 == "parse" || $$2 == "dag" || $$2 == "surgery" || $$2 == "cache"' --benchmark-options="--stdev 20 --timeout 5s"

bench-product:
	cabal bench --benchmark-option=-p --benchmark-option='$$2 == "reduction-audit-validation" || $$2 == "audit-product"' --benchmark-options="--stdev 20 --timeout 5s"

FLAMEGRAPH_DIR ?= dist-newstyle/flamegraph
FLAMEGRAPH_SQL ?= benchmarks/corpus/06_views_and_aggregates.sql

flamegraph:
	cabal build exe:occam --builddir="$(FLAMEGRAPH_DIR)" --enable-profiling --profiling-detail=none --library-profiling-detail=toplevel-functions
	@bin=$$(cabal list-bin exe:occam --builddir="$(FLAMEGRAPH_DIR)" --enable-profiling) && \
		"$$bin" "$(FLAMEGRAPH_SQL)" --dialect sqlite --result-oracle --jobs 1 --scope syntax --quiet \
			--out /dev/null --stats "$(FLAMEGRAPH_DIR)/stats.json" \
			+RTS -N1 -pj "-po$(abspath $(FLAMEGRAPH_DIR))/occam" -RTS
	@printf 'Open %s in https://www.speedscope.app/ (Left Heavy view).\n' "$(FLAMEGRAPH_DIR)/occam.prof"

fmt:
	@if command -v fourmolu >/dev/null 2>&1; then \
		fourmolu -m inplace $$(find src app test bench eval-lib -name "*.hs"); \
	else \
		nix develop --command fourmolu -m inplace $$(find src app test bench eval-lib -name "*.hs"); \
	fi
	@if command -v cabal-gild >/dev/null 2>&1; then \
		cabal-gild --mode=format occam.cabal; \
	else \
		nix develop --command cabal-gild --mode=format occam.cabal; \
	fi

fmt-check:
	@if command -v fourmolu >/dev/null 2>&1; then \
		fourmolu --mode check $$(find src app test bench eval-lib -name "*.hs"); \
	else \
		nix develop --command fourmolu --mode check $$(find src app test bench eval-lib -name "*.hs"); \
	fi
	@if command -v cabal-gild >/dev/null 2>&1; then \
		cabal-gild --mode=check occam.cabal; \
	else \
		nix develop --command cabal-gild --mode=check occam.cabal; \
	fi

lint:
	@if command -v hlint >/dev/null 2>&1; then \
		hlint -j src app test bench eval-lib; \
	else \
		nix develop --command hlint -j src app test bench eval-lib; \
	fi

weeder:
	@if command -v weeder >/dev/null 2>&1; then \
		weeder --require-hs-files --hie-directory dist-newstyle -N; \
	else \
		nix develop --command weeder --require-hs-files --hie-directory dist-newstyle -N; \
	fi

stan:
	@if command -v stan >/dev/null 2>&1; then \
		stan --hiedir=dist-newstyle --cabal-file-path=occam.cabal -s; \
	else \
		nix develop --command stan --hiedir=dist-newstyle --cabal-file-path=occam.cabal -s; \
	fi

harness-check:
	@if command -v shellcheck >/dev/null 2>&1; then \
		shellcheck -S style harness/*.sh; \
	else \
		echo "shellcheck not installed; skipping harness shell checks"; \
	fi

proof-check:
	@if command -v lake >/dev/null 2>&1; then \
		(cd proofs && lake build); \
	else \
		nix develop --command bash -c "cd proofs && lake build"; \
	fi

dhall-gen:
	@gen_cmd=' \
		set -e; \
		mkdir -p config/generated/profiles config/generated/plans; \
		dhall-to-json --file config/dhall/Harness.dhall > config/generated/harness.json; \
		dhall-to-json --file config/dhall/OccamDefaultsJson.dhall > config/generated/occam_defaults.json; \
		for f in config/dhall/profiles/*.dhall; do \
			name=$$(basename "$$f" .dhall); \
			dhall-to-json --file "$$f" > "config/generated/profiles/$${name}.json"; \
		done; \
		for f in config/dhall/plans/*.dhall; do \
			name=$$(basename "$$f" .dhall); \
			dhall-to-json --file "$$f" > "config/generated/plans/$${name}.json"; \
		done; \
	'; \
	if command -v dhall-to-json >/dev/null 2>&1; then \
		bash -c "$$gen_cmd"; \
	else \
		nix develop .#dhall --command bash -c "$$gen_cmd"; \
	fi

dhall-check:
	@chk_cmd=' \
		set -eo pipefail; \
		for f in config/dhall/*.dhall config/dhall/profiles/*.dhall config/dhall/plans/*.dhall; do \
			dhall type --quiet --file "$$f" > /dev/null; \
		done; \
		tmp=$$(mktemp -d); \
		trap "rm -rf \"$$tmp\"" EXIT; \
		mkdir -p "$$tmp/profiles" "$$tmp/plans"; \
		dhall-to-json --file config/dhall/Harness.dhall > "$$tmp/harness.json"; \
		dhall-to-json --file config/dhall/OccamDefaultsJson.dhall > "$$tmp/occam_defaults.json"; \
		for f in config/dhall/profiles/*.dhall; do \
			name=$$(basename "$$f" .dhall); \
			dhall-to-json --file "$$f" > "$$tmp/profiles/$${name}.json"; \
		done; \
		for f in config/dhall/plans/*.dhall; do \
			name=$$(basename "$$f" .dhall); \
			dhall-to-json --file "$$f" > "$$tmp/plans/$${name}.json"; \
		done; \
		diff -ru config/generated "$$tmp"; \
	'; \
	if command -v dhall >/dev/null 2>&1 && command -v dhall-to-json >/dev/null 2>&1; then \
		bash -c "$$chk_cmd"; \
	else \
		nix develop .#dhall --command bash -c "$$chk_cmd"; \
	fi

DOC_FILES := \
	README.md \
	docs/ARCHITECTURE.md \
	docs/DIALECTS.md \
	docs/FRONTEND_GRAMMAR.md \
	docs/RELEASING.md \
	benchmarks/README.md \
	benchmarks/real_fuzz_corpus/README.md \
	harness/README.md \
	packaging/aur/occam-bin/README.md \
	proofs/README.md

doc-check:
	@doc_cmd=' \
		set -euo pipefail; \
		rumdl check $(DOC_FILES); \
		lychee --config .lychee.toml $(DOC_FILES); \
		vale --config .vale.ini $(DOC_FILES); \
		typos --config .typos.toml $(DOC_FILES); \
	'; \
	if command -v rumdl >/dev/null 2>&1 && command -v lychee >/dev/null 2>&1 && command -v vale >/dev/null 2>&1 && command -v typos >/dev/null 2>&1; then \
		bash -c "$$doc_cmd"; \
	else \
		nix develop .#docs --command bash -c "$$doc_cmd"; \
	fi

census-check:
	cabal run -v0 occam-harness -- barrier-census benchmarks/real_fuzz_corpus --check > /dev/null

check: cabal-check fmt-check lint build-check weeder stan dhall-check doc-check test harness-check census-check proof-check


hooks:
	git config core.hooksPath .githooks

dev:
	nix develop

example:
	bash tui/demo.sh

clean:
	cabal clean

completions:
	@mkdir -p completions
	cabal build exe:occam
	BIN=$$(cabal list-bin exe:occam); \
	$$BIN --completion=bash > completions/occam.bash && \
	$$BIN --completion=zsh > completions/_occam && \
	$$BIN --completion=fish > completions/occam.fish

install-completions: completions
	install -D -m 644 completions/occam.bash ~/.local/share/bash-completion/completions/occam
	install -D -m 644 completions/_occam ~/.zsh/completions/_occam
	install -D -m 644 completions/occam.fish ~/.config/fish/completions/occam.fish
