# Builds the front end with F1 of FortOS and with gfortran, and tests it. FortOS and the standard stand beside FortFront or are given.
FORTOS := ../../fortos
STANDARD := ../standard
CHAIN := $(FORTOS)/build/x86_64
RUN := $(CHAIN)/starter
B := build/front_end
PROGRAM_FOLDERS :=
vpath %.f90 src
.DELETE_ON_ERROR:

PARSER := buffers.f90 names.f90 fortran_tokens.f90 tree.f90 expressions.f90 syntax.f90
TREE := $(PARSER) syntax_rules.f90 messages.f90 front_end.f90
MEANING := symbols.f90 intrinsics.f90 expression_types.f90 declarations.f90 program_units.f90
PROGRAMS := make_syntax_rules fortran_to_tree check_fortran
RULES := $(STANDARD)/syntax/fortran-2023.txt src/syntax_changes.txt

all: $(PROGRAMS:%=$(B)/%) $(PROGRAMS:%=$(B)/host-%)

$(B)/make_syntax_rules.f90: $(PARSER) make_syntax_rules.f90
$(B)/fortran_to_tree.f90: $(TREE) fortran_to_tree.f90
$(B)/check_fortran.f90: $(TREE) $(MEANING) check_fortran.f90
$(B)/%.f90:
	@mkdir -p $(B)
	cat $^ > $@

# After a change of the rules
syntax-rules: $(B)/host-make_syntax_rules
	cat $(RULES) | $< > $(B)/syntax_rules.new
	mv $(B)/syntax_rules.new src/syntax_rules.f90

# By the chain
$(PROGRAMS:%=$(B)/%): $(B)/%: $(B)/%.f90
	$(RUN) $(CHAIN)/f1 < $< > $@.a2
	cat $@.a2 $(FORTOS)/chain/runtime.a2 | $(RUN) $(CHAIN)/a2 > $@

# By gfortran, with all checks
$(PROGRAMS:%=$(B)/host-%): $(B)/host-%: $(B)/%.f90 $(FORTOS)/tests/host/bytes.f90
	@mkdir -p $@-files
	gfortran -std=f2018 -Wall -Werror -O1 -g -fcheck=all -fsanitize=undefined -fno-sanitize-recover -J $@-files -o $@ $^

test: test-compilers test-rules test-front-end
test-compilers: all
	sh test/compilers.sh $(B)
test-rules: all
	cat $(RULES) | $(RUN) $(B)/make_syntax_rules | cmp - src/syntax_rules.f90
	cat $(RULES) | $(B)/host-make_syntax_rules | cmp - src/syntax_rules.f90
test-front-end: all
	python3 test/front_end.py $(B) $(CHAIN) $(PROGRAM_FOLDERS)

.PHONY: all syntax-rules test test-compilers test-rules test-front-end
