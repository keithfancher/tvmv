.PHONY: all format check-format

all:

format:
	# This will install the version of `ormolu` in the Stackage resolver,
	# ensuring consistency across users and environments, in theory.
	find . -path './.stack-work' -prune -o -type f -name '*.hs' -print0 | xargs -0 stack exec --package ormolu -- ormolu --mode inplace

format-check:
	# Note that `--mode check` will fail with an error code if it finds
	# formatting changes to be made. This is expected, though it's a little weird
	# because it presents as a `make` error.
	find . -path './.stack-work' -prune -o -type f -name '*.hs' -print0 | xargs -0 stack exec --package ormolu -- ormolu --mode check
	@echo "All source files already formatted! :)"
