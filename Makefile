project_name = ocaml-toon

.PHONY: help
help: ## Print this help message
	@echo "";
	@echo "List of available make commands";
	@echo "";
	@grep -E '^[a-zA-Z_-]+:.*?## .*$$' $(MAKEFILE_LIST) | sort | awk 'BEGIN {FS = ":.*?## "}; {printf "  \033[36m%-15s\033[0m %s\n", $$1, $$2}';
	@echo "";

.PHONY: build
build: ## Build the project
	@dune build --root . --profile=dev

.PHONY: build-prod
build-prod: ## Build for production (--profile=prod)
	@dune build --root . --profile=prod

.PHONY: dev watch
dev watch: ## Build in watch mode (--profile=dev)
	@dune build --root . -w --profile=dev

.PHONY: clean
clean: ## Clean artifacts
	@dune clean --root .

.PHONY: test
test: ## Run the unit tests
	@dune runtest --root .

.PHONY: test-watch
test-watch: ## Run the unit tests in watch mode
	@dune runtest --root . -w

.PHONY: format
format: ## Format the codebase with ocamlformat
	@dune build --root . @fmt --auto-promote

.PHONY: format-check
format-check: ## Checks if format is correct
	@dune build --root . @fmt

.PHONY: setup-githooks
setup-githooks: ## Setup githooks
	@git config core.hooksPath .githooks

.PHONY: lock
lock: ## Lock dependencies
	@dune pkg lock --root .

.PHONY: install
install: lock ## Install dependencies (lock and build)
	@dune build --root . @pkg-install

.PHONY: init
init: setup-githooks lock install ## Create a local dev environment

.PHONY: utop
utop: ## Run a REPL with the project loaded
	@dune utop --root . lib

.PHONY: bench
bench: build ## Run benchmarks
	@dune exec --root . benchmarks/main.exe

.PHONY: bench-watch
bench-watch: ## Run benchmarks in watch mode
	@dune exec --root . benchmarks/main.exe -w

.PHONY: subst
subst: ## Run dune substitute (for version strings)
	@dune subst

.PHONY: release-lint
release-lint: ## Lint the release metadata with dune-release (built via dune pkg)
	@dune build --root .github/release-tools @pkg-install
	@dune exec --root .github/release-tools -- dune-release lint -p toon
