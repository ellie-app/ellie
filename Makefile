.PHONY: help

VERSION ?= `grep 'version' mix.exs | sed -e 's/ //g' -e 's/version://' -e 's/[",]//g'`
IMAGE_NAME ?= ellie
PWD ?= `pwd`
BUILD ?= `git rev-parse --short HEAD`

help:
	@echo "$(IMAGE_NAME):$(VERSION)"
	@perl -nle'print $& if m{^[a-zA-Z_-]+:.*?## .*$$}' $(MAKEFILE_LIST) | sort | awk 'BEGIN {FS = ":.*?## "}; {printf "\033[36m%-30s\033[0m %s\n", $$1, $$2}'

compile: ## Build the application
	mix do deps.get + compile
	mix generate_schema
	cd assets && \
		npm ci && \
		npm run graphql && \
		npm run build
	mix phx.digest

clean: ## Clean up generated artifacts
	@rm -rf \
		_build \
		assets/node_modules \
		assets/elm-stuff \
		priv/graphql \
		priv/static \
		priv/bin
	mix deps.clean --all

image: ## Mimic CodeBuild build
	$(MAKE) clean
	docker run --rm -e BUILD_DIR=/app -v $(PWD):/app -it centos:7 /app/scripts/build all

release: ## Build a release of the application with MIX_ENV=prod
	MIX_ENV=prod mix do deps.get + compile
	mix generate_schema
	cd assets && \
		npm ci && \
		npm run graphql && \
		npm run build
	MIX_ENV=prod mix phx.digest
	MIX_ENV=prod mix release --overwrite
	@cp _build/prod/$(IMAGE_NAME)-$(VERSION).tar.gz $(IMAGE_NAME).tar.gz

bootstrap: ## Setup the app dev
	scripts/bootstrap

serve: ## Run the app locally for dev
	scripts/server
