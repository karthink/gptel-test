EMACS ?= emacs
GPTEL_DIR ?= ..

.PHONY: test
test:
	$(EMACS) -Q --eval '(package-initialize)' -L $(GPTEL_DIR) -L . \
	$$(find $(GPTEL_DIR) -mindepth 1 -maxdepth 1 \( -name '.*.el' -prune -o -name '*.el' -type f -printf ' -l %p' \)) \
	$$(find .  -mindepth 1 -maxdepth 1 \( -name '.*.el' -prune -o -name '*.el' -type f -printf ' -l %p' \)) \
	-l ert --batch -f ert-run-tests-batch-and-exit
