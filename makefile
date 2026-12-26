LISP ?= $(if $(wildcard $(HOME)/repos/sbcl-512/run-sbcl.sh),$(HOME)/repos/sbcl-512/run-sbcl.sh,sbcl)
SBCL_ROOT ?= $(HOME)/repos/sbcl-512
DYNAMIC_SPACE_SIZE ?= 1024
COMPILE_DYNAMIC_SPACE_SIZE ?= 2048
LISPFLAGS := --dynamic-space-size $(DYNAMIC_SPACE_SIZE) --noinform --no-userinit --non-interactive
COMPILE_LISPFLAGS := --dynamic-space-size $(COMPILE_DYNAMIC_SPACE_SIZE) --noinform --no-userinit --non-interactive

CC ?= cc
SHRINKWRAP_PIE ?= 0
ifeq ($(SHRINKWRAP_PIE),1)
  ELFTOOL_FLAGS := --pie
  SHRINKWRAP_PIE_FLAG := -pie
else
  ELFTOOL_FLAGS :=
  SHRINKWRAP_PIE_FLAG := -no-pie
endif

SBCL_RT_DIR := $(SBCL_ROOT)/src/runtime
SBCL_MK := $(SBCL_RT_DIR)/sbcl.mk
SBCL_OS_LIBS := $(if $(wildcard $(SBCL_MK)),$(shell sed -n 's/^LIBS[[:space:]]*=[[:space:]]*//p;s/^OS_LIBS[[:space:]]*=[[:space:]]*//p' $(SBCL_MK)),-ldl -lpthread -lzstd -lm)
SBCL_RT_OBJS := $(filter-out $(SBCL_RT_DIR)/shrinkwrap-%.o $(SBCL_RT_DIR)/standalone-%.o $(SBCL_RT_DIR)/%.pic.o $(SBCL_RT_DIR)/sbcl.o,$(wildcard $(SBCL_RT_DIR)/*.o)) $(wildcard $(SBCL_ROOT)/tlsf-bsd/tlsf/tlsf.o)
SHRINKWRAP_LDFLAGS ?= $(SHRINKWRAP_PIE_FLAG) -Wl,--export-dynamic
SHRINKWRAP_LIBS ?= $(SBCL_OS_LIBS)

DEPS := cons-sed.asd $(wildcard src/*.cl ../conslib/*.asd ../conslib/src/*.cl ../cons-re/*.asd ../cons-re/src/*.cl)

# Direct save-lisp-and-die: skips UIOP restore-image wrapper and strips ASDF/UIOP hooks.
# Compile under COMPILE_LISPFLAGS first, as a build needs more heap than the
# program does, then load the compiled FASLs and dump under LISPFLAGS, so that
# the program keeps a heap of DYNAMIC_SPACE_SIZE.
COMPILE_FLAGS := \
  --eval '(require :asdf)' \
  --eval '(let ((fasl (sb-ext:posix-getenv "SED_FASL_DIR"))) \
            (when (and fasl (plusp (length fasl))) \
              (asdf:initialize-output-translations \
               (list :output-translations (list t (list fasl :implementation)) :ignore-inherited-configuration))))' \
  --eval '(push (uiop:getcwd) asdf:*central-registry*)' \
  --eval '(asdf:load-system :cons-sed/cli)'

SAVE_FLAGS := \
  --eval '(require :asdf)' \
  --eval '(let ((fasl (sb-ext:posix-getenv "SED_FASL_DIR"))) \
            (when (and fasl (plusp (length fasl))) \
              (asdf:initialize-output-translations \
               (list :output-translations (list t (list fasl :implementation)) :ignore-inherited-configuration))))' \
  --eval '(push (uiop:getcwd) asdf:*central-registry*)' \
  --eval '(defmethod asdf:perform ((o asdf:compile-op) (c asdf:cl-source-file)) (declare (ignore o c)))' \
  --eval '(asdf:load-system :cons-sed/cli)' \
  --eval '(progn \
            (flet ((asdf-or-uiop-p (fn) \
                     (let* ((name (typecase fn (symbol fn) (function (sb-kernel:%fun-name fn)))) \
                            (sym (cond ((symbolp name) name) \
                                       ((and (consp name) (symbolp (second name))) (second name)))) \
                            (pkg (and sym (symbol-package sym))) \
                            (pname (and pkg (package-name pkg)))) \
                       (and pname (>= (length pname) 4) \
                            (or (string= pname "UIOP" :end1 4) (string= pname "ASDF" :end1 4)))))) \
              (setf sb-ext:*init-hooks* (remove-if (function asdf-or-uiop-p) sb-ext:*init-hooks*) \
                    sb-ext:*exit-hooks* (remove-if (function asdf-or-uiop-p) sb-ext:*exit-hooks*))) \
            (sb-ext:gc :full t) \
            (let ((exec (string= (sb-ext:posix-getenv "SED_EXEC") "1"))) \
              (sb-ext:save-lisp-and-die (sb-ext:posix-getenv "SED_OUT") \
                                        :toplevel (function sed.cli::main) \
                                        :executable exec \
                                        :compression nil \
                                        :save-runtime-options t \
                                        :purify t)))'

.PHONY: all generic shrinkwrap clean test

all: bin/lsed

test: bin/lsed
	$(LISP) --dynamic-space-size $(COMPILE_DYNAMIC_SPACE_SIZE) --noinform --non-interactive --load tests/test-kernels.lisp
	$(LISP) --script tests/test-repl.lisp
	$(LISP) --script tests/test-quoted.lisp
	sh tests/test-gnu-cli.sh
	bash tests/test-gnu-scripts.sh

generic: bin/lsed-generic

shrinkwrap: bin/lsed-shrinkwrap

bin/lsed: $(DEPS)
	@mkdir -p bin
	rm -f $@
	$(LISP) $(COMPILE_LISPFLAGS) $(COMPILE_FLAGS)
	SED_OUT=$@ SED_EXEC=1 $(LISP) $(LISPFLAGS) $(SAVE_FLAGS)

bin/lsed-generic: $(DEPS)
	@mkdir -p bin /tmp/sed-generic-fasl
	rm -f $@
	CONS_RE_NO_SIMD=1 SED_FASL_DIR=/tmp/sed-generic-fasl/ $(LISP) $(COMPILE_LISPFLAGS) $(COMPILE_FLAGS)
	CONS_RE_NO_SIMD=1 SED_FASL_DIR=/tmp/sed-generic-fasl/ SED_OUT=$@ SED_EXEC=1 \
		$(LISP) $(LISPFLAGS) $(SAVE_FLAGS)

bin/lsed.core: $(DEPS)
	@mkdir -p bin
	rm -f $@
	$(LISP) $(COMPILE_LISPFLAGS) $(COMPILE_FLAGS)
	SED_OUT=$@ SED_EXEC=0 $(LISP) $(LISPFLAGS) $(SAVE_FLAGS)

bin/lsed-shrinkwrap.s: bin/lsed.core
	@test -f $(SBCL_ROOT)/tools-for-build/elftool.lisp || \
		{ echo "elftool.lisp not found under SBCL_ROOT=$(SBCL_ROOT)" >&2; exit 1; }
	$(LISP) --script $(SBCL_ROOT)/tools-for-build/elftool.lisp split $(ELFTOOL_FLAGS) \
		bin/lsed.core bin/lsed-shrinkwrap.s

bin/lsed-shrinkwrap-core.o: bin/lsed-shrinkwrap.s
	@test -f $@

bin/lsed-shrinkwrap: bin/lsed-shrinkwrap.s bin/lsed-shrinkwrap-core.o
	@test -f $(SBCL_RT_DIR)/runtime.o || \
		{ echo "Build runtime objects first: make -C $(SBCL_RT_DIR) sbcl" >&2; exit 1; }
	$(CC) $(SHRINKWRAP_LDFLAGS) -o $@ \
		bin/lsed-shrinkwrap.s bin/lsed-shrinkwrap-core.o \
		$(SBCL_RT_OBJS) \
		$(SHRINKWRAP_LIBS)

clean:
	rm -f bin/lsed bin/lsed-generic bin/lsed-shrinkwrap \
		bin/lsed.core bin/lsed-shrinkwrap.s bin/lsed-shrinkwrap-core.o \
		*.fasl src/*.fasl
