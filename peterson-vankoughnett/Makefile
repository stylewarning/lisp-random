SBCL ?= sbcl

.PHONY: all release test clean

all: release

release clean:
	"$(SBCL)" --noinform --script build.lisp $@

test: release
	"$(SBCL)" --noinform --script build.lisp test
