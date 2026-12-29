.PHONY: deps third-party test test-ecl test-mobile ios test-ios bench-portable compile-clean mutate bench-null image bench-run bench-overhead bench-app bench-compile bench-report snapshots replay 7guis 7guis-smoke 7guis-repl-smoke 7guis-hot-smoke examples-smoke windows-smoke accessibility-smoke bundle bundle-smoke smoke clean

# ASDF looks only in this tree (project and vendored/), never in ~/common-lisp/.
SBCL = sbcl --noinform --non-interactive --no-sysinit --no-userinit
REGISTRY = --eval '(require :asdf)' \
	--eval '(asdf:initialize-source-registry (list :source-registry (list :exclude ".claude") (list :tree (uiop:getcwd)) :ignore-inherited-configuration))'

# Optional runtime heap size, for example HEAP='--dynamic-space-size 4096'.
HEAP =
SBCL_APP = sbcl $(HEAP) --noinform --disable-debugger --no-sysinit --no-userinit

# vend stops on float-features naming a system only DotCL needs (dotcl-float).
# The converter guide's remedy is to take it out of the vendored .asd and go on.
# (sed -i.bak and not -i '', which BSD's sed takes and GNU's does not.)
FLOAT_FEATURES = vendored/float-features/float-features.asd
VEND_GET = vend get || { sed -i.bak 's/ (:feature :dotcl (:require :dotcl-float))//' $(FLOAT_FEATURES) && rm $(FLOAT_FEATURES).bak && vend get; }

# What the library needs, and the design system that its examples, its designers and its tests are drawn
# in, almighty-bolt-almighty: the checkout beside this one, if there is one, so that a change to it is
# seen here at once. If there is none, vend clones it, from where .vend-registry says (vend 0.4 or later).
deps:
	mkdir -p vendored
	@[ -e vendored/almighty-bolt-almighty ] || [ ! -d ../almighty-bolt-almighty ] || \
	  ln -s ../../almighty-bolt-almighty vendored/almighty-bolt-almighty
	$(VEND_GET)

# Only what others wrote. The make deps of a design system and of the studio runs this, in the library it
# has fetched. An empty system stands in for almighty-bolt-almighty while vend runs, as a clone of it here
# would be a second one in the tree of the studio, and in that of Almighty itself.
third-party:
	@stand=; if [ ! -e vendored/almighty-bolt-almighty ]; then \
	  stand=vendored/almighty-bolt-almighty; mkdir -p $$stand && \
	  echo '(defsystem "almighty-bolt-almighty")' > $$stand/almighty-bolt-almighty.asd || exit 1; fi; \
	$(VEND_GET); \
	status=$$?; \
	[ -z "$$stand" ] || { rm $$stand/almighty-bolt-almighty.asd && rmdir $$stand; }; \
	exit $$status

# Integration and end-to-end tests, the only kind for now: the
# real operating system, text engine and GPU, and the apps driven by events and replay scripts. No
# window is opened; make smoke does that. scripts/test.lisp runs them (compile-clean first, each
# system in a Lisp of its own), so that Windows, which has no make, runs the same with
# sbcl --load scripts/test.lisp.
test:
	$(SBCL) --load scripts/test.lisp

# The project compiled from nothing, into a directory that is thrown away, without a warning of any
# kind (scripts/compile-clean.lisp). make test starts with it.
compile-clean:
	sbcl --noinform --non-interactive --no-sysinit --no-userinit --load scripts/compile-clean.lisp

# Run deliberate-defect mutations in one SBCL process without touching source files or ASDF fasls:
#   make mutate SPEC=path/to/mutations.sexp   (or pipe a spec on stdin)
mutate:
	$(SBCL) --load scripts/mutate.lisp -- $(SPEC)

# The window checks, which need a window server (a logged-in Mac) and nobody at the keyboard: the
# app opens, draws and rests; the REPL entry; a saved file made into the app again with its state.
smoke:
	$(MAKE) 7guis-smoke TASK=counter
	$(MAKE) 7guis-repl-smoke TASK=crud
	$(MAKE) 7guis-hot-smoke
	$(MAKE) examples-smoke
	$(MAKE) windows-smoke
	$(MAKE) accessibility-smoke
	$(MAKE) bundle-smoke

# The null app in a window: the library's own cost. Run it from a terminal of your
# own and leave the window alone while it runs.
bench-null:
	$(SBCL_APP) $(REGISTRY) --load bench/null/run.lisp

# The benchmark protocol on the example replay scripts: REPS repetitions (10)
# after WARMUPS (3), a result record for each in results/ (OUT=dir), never edited, only
# superseded. bench-report prints the latest record of each run.
bench-run:
	WHICH=results $(SBCL) $(REGISTRY) --load bench/run.lisp

# What the instrumentation costs: the phases and build timing on and off, on the example scripts
# and on the null app through the host. Written to results/ as a record.
bench-overhead:
	WHICH=overhead $(SBCL) $(REGISTRY) --load bench/run.lisp

# Startup, idle CPU and frames, memory and image size of the executable running each
# task in a window (make image first). TASKS=counter,cells IDLE=10 REPS=5.
bench-app:
	WHICH=app $(SBCL) $(REGISTRY) --load bench/run.lisp

# The core's tests under ECL (see scripts/test-ecl.lisp), and what a frame of the stress apps costs
# to build on any Lisp the core runs on (see bench/portable.lisp): LISP=ecl for ECL.
ECL = ecl
LISP = sbcl
test-ecl:
	$(ECL) -norc -shell scripts/test-ecl.lisp

# The C interface a phone's shell calls (native/include/bolt_mobile.h): the library and the example
# apps built into a static library by ECL, linked with a C shell that has no screen (harness.c), and
# what it sees held against the same scripts run through the same entry points on SBCL.
ECL_CONFIG = $(patsubst %ecl,%ecl-config,$(ECL))
MOBILE_SCRIPTS = native/test/scripts/counter.txt native/test/scripts/todo.txt native/test/scripts/probe.txt \
                 native/test/scripts/panels.txt native/test/scripts/files.txt native/test/scripts/reload.txt
test-mobile:
	$(ECL) -norc -shell native/build.lisp
	$(CC) -O1 -g -w $$($(ECL_CONFIG) --cflags) -Inative/include -Inative/src native/test/harness.c \
	  native/src/bolt_mobile.c build/mobile/libbolt_app.a $$($(ECL_CONFIG) --libs) -o build/mobile/harness
	build/mobile/harness $(MOBILE_SCRIPTS) > build/mobile/ecl.out
	$(SBCL) --load native/test/reference.lisp --end-toplevel-options build/mobile/sbcl.out $(MOBILE_SCRIPTS)
	diff build/mobile/sbcl.out build/mobile/ecl.out
	@echo "The C interface does on ECL what it does on SBCL."

# The iOS shell and its sample app (native/ios/), and the sample's UI tests in the Simulator. They
# need ECL built for the targets (native/build-ecl.sh): ECL=, ECL_IOS_SIM= and, for a device, ECL_IOS=.
ios:
	ECL="$(ECL)" native/ios/build.sh simulator

test-ios:
	ECL="$(ECL)" native/ios/build.sh test

bench-portable:
ifeq ($(LISP),ecl)
	$(ECL) -norc -shell bench/portable.lisp
else
	$(SBCL) --load bench/portable.lisp
endif

# How long the library takes to compile from nothing and after a change to one file, in new
# processes with empty fasl caches (REPS=3).
bench-compile:
	WHICH=compile $(SBCL) $(REGISTRY) --load bench/run.lisp

bench-report:
	WHICH=report $(SBCL) $(REGISTRY) --load bench/run.lisp

# A picture of each task after a few events: make snapshots OUT=/tmp/shots/
snapshots:
	OUT=$(OUT) sbcl --noinform --non-interactive --no-sysinit --no-userinit --load scripts/snapshot-apps.lisp

# An executable of the example apps: make image, then
# TASK=counter build/apps (MEASURE=1 reports to the process that started it).
image:
	sbcl --noinform --non-interactive --no-sysinit --no-userinit --load scripts/build-image.lisp

# A 7GUIs task in a window: make 7guis TASK=counter
# LOG=1 prints the presses, releases and keys that reach it and what is under the
# pointer. RECORD=session.script writes what you do as a replay script, after each press,
# release and key (make replay SCRIPT=session.script plays it back). 7guis-smoke opens it, draws,
# waits and reports, with nobody at the window, and says whether a key typed would reach it (the view
# is the first responder, the window is the key window and the application is active).
# HOT=1 makes the app again, in the same window, when code is compiled into the process or a
# source file is saved; the state the app keeps (session-let) stays.
7guis:
	TASK=$(TASK) LOG=$(LOG) RECORD=$(RECORD) HOT=$(HOT) $(SBCL_APP) $(REGISTRY) --load examples/7guis/run.lisp

# Play a replay script back with the real text engine and no window, and say what happened:
#   make replay SCRIPT=examples/7guis/replay/counter-clicks.script [FREEZE=golden.script]
# FREEZE plays the script twice, and if the frames are the same, writes a copy with a checkpoint
# after each event that holds the hash of the frame there, to check later runs against.
replay:
	SCRIPT=$(SCRIPT) FREEZE=$(FREEZE) sbcl $(HEAP) --noinform --non-interactive --no-sysinit --no-userinit --eval '(require :asdf)' --eval '(asdf:initialize-source-registry (list :source-registry (list :exclude ".claude") (list :tree (uiop:getcwd)) :ignore-inherited-configuration))' --load scripts/replay.lisp

7guis-smoke:
	SMOKE=1 TASK=$(TASK) $(SBCL_APP) $(REGISTRY) --load examples/7guis/run.lisp

# What an editor's REPL does: open the task in a window and get the REPL back, compile a
# definition and see the app made again, close the window and keep the Lisp, open it again.
# It is judged by what it says, not by its exit code: AppKit's quit ends a process with code 0.
7guis-repl-smoke:
	@out=$$(mktemp); \
	TASK=$(TASK) $(SBCL_APP) $(REGISTRY) --load examples/7guis/repl-smoke.lisp > $$out 2>&1; \
	grep -v -e '^;' -e '^$$' $$out; \
	grep -q "The REPL check passed" $$out && ! grep -q "FAIL" $$out; status=$$?; rm -f $$out; exit $$status

# What saving a file does, in a real window: the CRUD app is used, its file is saved with a change,
# and the app must be made again with its entries, the keyboard and the caret where they were
# (examples/7guis/hot-smoke.lisp). Judged by what it says, as 7guis-repl-smoke is. It writes
# examples/7guis/crud/app.lisp and puts it back.
7guis-hot-smoke:
	@out=$$(mktemp); \
	$(SBCL_APP) $(REGISTRY) --load examples/7guis/hot-smoke.lisp > $$out 2>&1; \
	grep -v -e '^;' -e '^$$' $$out; \
	grep -q "The hot reload check passed" $$out && ! grep -q "FAIL" $$out; status=$$?; rm -f $$out; exit $$status

# The same for a program that uses only the public package: run-app on the main thread, the example
# used, redefined while it runs, worked as an agent works it (the machine interface; the MCP server over
# a socket and over nc; a screenshot that macOS decodes), and closed (examples/smoke.lisp). Judged by
# what it says.
examples-smoke:
	@out=$$(mktemp); \
	$(SBCL_APP) $(REGISTRY) --load examples/smoke.lisp > $$out 2>&1; \
	grep -v -e '^;' -e '^$$' $$out; \
	grep -q "The run-app check passed" $$out && ! grep -q "FAIL" $$out; status=$$?; rm -f $$out; exit $$status

# More than one window, in real windows: a second opened by a button of the first and drawn when the
# first changes what it shows, one opened from the REPL, both made again when code is compiled, a
# window closing with the one it belongs to, Quit closing them all and leaving the Lisp, and the loop
# starting again (examples/windows-smoke.lisp). Judged by what it says.
windows-smoke:
	@out=$$(mktemp); \
	$(SBCL_APP) $(REGISTRY) --load examples/windows-smoke.lisp > $$out 2>&1; \
	grep -v -e '^;' -e '^$$' $$out; \
	grep -q "The windows check passed" $$out && ! grep -q "FAIL" $$out; status=$$?; rm -f $$out; exit $$status

# What a screen reader gets, in a real window: the to-do example read, and pressed and focused, through
# the system's accessibility API (AXUIElement), as VoiceOver does it (examples/accessibility-smoke.lisp). The
# process must be allowed to use that API; if it is not, the check says so and is skipped. Judged by
# what it says.
accessibility-smoke:
	@out=$$(mktemp); \
	$(SBCL_APP) $(REGISTRY) --load examples/accessibility-smoke.lisp > $$out 2>&1; \
	grep -v -e '^;' -e '^$$' $$out; \
	grep -q -e "The accessibility check passed" -e "The accessibility check was skipped" $$out && ! grep -q "FAIL" $$out; status=$$?; rm -f $$out; exit $$status

# An app described by a bundle.sexp, made into a system's deliverable (docs/bundling.md):
#   make bundle APP=path/to/bundle.sexp TARGET=macos
APP = examples/bundle/bundle.sexp
TARGET = macos
bundle:
	sbcl --script scripts/bundle.lisp $(TARGET) $(APP)

# The sample app bundled for macOS and started away from this checkout (examples/bundle/smoke.lisp).
# BOLT_SBCL says which SBCL goes in it.
bundle-smoke:
	$(SBCL_APP) $(REGISTRY) --load examples/bundle/smoke.lisp

clean:
	find . -name '*.fasl' -not -path './vendored/*' -delete
