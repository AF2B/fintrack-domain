# The tests of the shared service code need PostgreSQL. The Makefile includes this file.

DB_PORT ?= 54330
TEST_DB := postgres://postgres:postgres@127.0.0.1:$(DB_PORT)/test
export DB_PORT

.PHONY: db-up db-down test-integration

db-up: ## Start the local PostgreSQL
	docker compose up --detach --wait

db-down: ## Stop the local PostgreSQL and delete its data
	docker compose down --volumes

test-integration: db-up ## Run every test, the ones that need PostgreSQL included
	TEST_DATABASE_URL="$(TEST_DB)" cabal test all $(STRICT) --test-show-details=direct

ci: test-integration
