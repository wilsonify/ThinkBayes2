PROJECT_NAME = ThinkBayes2
PYTHON_VERSION = 3.13
PYTHON_INTERPRETER = uv run python
JEKYLL ?= jekyll
DOCS_DIR = docs
SITE_DIR = _site

all: clean check build

create_environment:
	uv venv --python $(PYTHON_VERSION)
	uv pip install -e .[all]
	@echo ">>> uv environment created. Activate with:\nsource .venv/bin/activate"

requirements:
	uv pip install -e .[all]

clean:
	echo "Delete all compiled Python files"
	find . -type f -name "*.py[co]" -delete
	find . -type d -name "__pycache__" -delete
	find . -type d -name "*.egg-info" -exec rm -rf {} +
	rm -rf build/
	rm -rf dist/
	rm -rf $(SITE_DIR) $(DOCS_DIR)/_site $(DOCS_DIR)/.jekyll-cache $(DOCS_DIR)/.jekyll-metadata

test:
	uv sync --extra all
	uv pip install -e src/think-bayes -e src/think-plot
	uv run --no-sync pytest tests

check: test

install-dev:
	uv pip install -e .[dev]

install-all:
	uv pip install -e .[all]

lint:
	uv run ruff check .
	uv run black --check .

format:
	uv run ruff check . --fix
	uv run black .

build:
	uv build

docs:
	$(JEKYLL) build --source $(DOCS_DIR) --destination $(SITE_DIR)

.PHONY: all create_environment requirements clean test check install-dev install-all lint format build docs
