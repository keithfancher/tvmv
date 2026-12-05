.PHONY: all test build smoke-test format check-format

all: test

test: build
	# Runs all unit and integration tests. Note that this does NOT connect to any
	# external servers or require an API key.
	stack test

build:
	stack build

smoke-test: build
	# THESE tests, on the other hand, run against the real TMDB API and require a
	# valid API key, etc. TODO: automate the success/failure checks!
	#
	# NOTE: The final step here will remove *any* tvmv log files lying around.
	# Probably fine?! Watch out!
	@echo "--- Running real smoke-test against TMDB API..."
	@echo
	stack exec tvmv -- mv -n poirot -s 12 test/data
	@echo
	@echo "--- You should see 4/4 successes above."
	@echo "--- Attempting to undo the rename operations we just executed..."
	@echo
	stack exec tvmv -- undo
	@echo
	@echo "--- You should see 4/4 successes above."
	@echo "--- Now let's try it with some poorly-named files, using auto-detection, and include the year..."
	@echo
	stack exec tvmv -- mv -y test/data/poorly-named
	@echo
	@echo "--- You should see 6/6 successes above."
	@echo "--- Now another undo..."
	@echo
	stack exec tvmv -- undo
	@echo "--- You should see 6/6 successes above."
	@echo "--- Smoke tests complete! Check above output for errors."
	@echo
	@echo "--- Removing all tvmv log files..."
	rm -f tvmv-log-*
	@echo "--- Complete!"

format:
	# This will install/use the version of `ormolu` in the Stackage resolver,
	# ensuring consistency across users and environments, in theory.
	find . -path './.stack-work' -prune -o -type f -name '*.hs' -print0 | xargs -0 stack exec --package ormolu -- ormolu --mode inplace

format-check:
	# Note that `--mode check` will fail with an error code if it finds
	# formatting changes to be made. This is expected, though it's a little weird
	# because it presents as a `make` error.
	find . -path './.stack-work' -prune -o -type f -name '*.hs' -print0 | xargs -0 stack exec --package ormolu -- ormolu --mode check
	@echo "All source files already formatted! :)"
