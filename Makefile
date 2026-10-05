EMACS ?= emacs
AGENTS ?= opencode claude codex cline
# Extra directories to load from, such as Evil's, to include its tests.
LOAD_PATH ?=
BATCH = $(EMACS) --batch -Q -L . -L test $(foreach dir,$(LOAD_PATH),-L $(dir))

.PHONY: all compile test gui live record screenshots clean

all: compile test

# Byte-compile everything, treating warnings as errors.
# The .elc files go even when compiling fails, so tests never load stale ones.
compile:
	@$(BATCH) --eval '(setq byte-compile-error-on-warn t)' \
	  -f batch-byte-compile alcove*.el test/*.el; \
	  status=$$?; rm -f *.elc test/*.elc; exit $$status

# Replay recorded agent sessions through the real popup.  Fast; no quota.
test:
	$(BATCH) -l test/alcove-test.el -f ert-run-tests-batch-and-exit

# Test popup frames in a graphical Emacs on a virtual X display.
gui:
	xvfb-run -a -s '-screen 0 1920x1080x24' env -u WAYLAND_DISPLAY \
	  $(EMACS) -Q -L . -L test -l test/alcove-gui-test.el -f alcove-gui-run

# Run the same flow against the real agents.  Costs a little quota.
live:
	ALCOVE_LIVE="$(AGENTS)" $(BATCH) -l test/alcove-live-test.el \
	  --eval '(ert-run-tests-batch-and-exit (quote (tag live)))'

# Re-record an agent's transcripts: make record AGENT=opencode
record:
	$(BATCH) -l test/alcove-record.el -f alcove-record $(AGENT)

# Redraw docs/*.png in a graphical Emacs on a virtual X display.
screenshots:
	xvfb-run -a -s '-screen 0 1920x1080x24' env -u WAYLAND_DISPLAY \
	  $(EMACS) -Q -L . -L test -l test/alcove-screenshots.el -f alcove-shots

clean:
	rm -f *.elc test/*.elc
