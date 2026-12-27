# Builds the front end with F1 of FortOS and with gfortran, and tests it. FortOS stands beside FortFront or is given.
FORTOS := ../../fortos
CHAIN := $(FORTOS)/build/x86_64
RUN := $(CHAIN)/starter
B := build/front_end
PROGRAM_FOLDERS :=
vpath %.f90 src app
.DELETE_ON_ERROR:

PARSER := buffers.f90 names.f90 languages.f90 fixed_form.f90 fortran_tokens.f90 tree.f90 expressions.f90 syntax.f90
TREE := $(PARSER) syntax_rules.f90 messages.f90 front_end.f90
MEANING := symbols.f90 intrinsics.f90 constant_values.f90 array_sizes.f90 references.f90 constraints.f90 expression_types.f90 shared_names.f90 declarations.f90 \
  labels.f90 transfers.f90 statements.f90 program_units.f90
PROGRAMS := fortran_to_tree check_fortran write_module_interfaces

all: $(PROGRAMS:%=$(B)/%) $(PROGRAMS:%=$(B)/host-%)

$(B)/fortran_to_tree.f90: $(TREE) fortran_to_tree.f90
$(B)/write_module_interfaces.f90: $(TREE) directive_lines.f90 omp_directives.f90 module_interfaces.f90 write_module_interfaces.f90
$(B)/check_fortran.f90: $(TREE) $(MEANING) directive_lines.f90 contracts.f90 omp_directives.f90 check_fortran.f90
$(B)/%.f90:
	@mkdir -p $(B)
	cat $^ > $@

# After a change of the rules. fortgram and the standard stand beside FortFront
syntax-rules:
	@mkdir -p $(B)
	cd rules && fpm install --prefix ../$(B) >&2
	$(B)/bin/write_syntax_rules > $(B)/syntax_rules.new
	mv $(B)/syntax_rules.new src/syntax_rules.f90
	$(B)/bin/write_syntax_rules languages > $(B)/languages.new
	mv $(B)/languages.new src/languages.f90

# By the chain
$(PROGRAMS:%=$(B)/%): $(B)/%: $(B)/%.f90
	$(RUN) $(CHAIN)/f1 < $< > $@.a2
	cat $@.a2 $(FORTOS)/chain/runtime.a2 | $(RUN) $(CHAIN)/a2 > $@

# By gfortran, with all checks
$(PROGRAMS:%=$(B)/host-%): $(B)/host-%: $(B)/%.f90 $(FORTOS)/tests/host/bytes.f90
	@mkdir -p $@-files
	gfortran -std=f2018 -Wall -Werror -O1 -g -fcheck=all -fsanitize=undefined -fno-sanitize-recover -J $@-files -o $@ $^

test: test-compilers test-front-end test-module-interfaces
test-compilers: all
	sh test/compilers.sh $(B)
test-front-end: all
	python3 test/front_end.py $(B) $(CHAIN) $(PROGRAM_FOLDERS)
test-module-interfaces: all
	python3 test/module_interfaces.py $(B) $(CHAIN)

.PHONY: all syntax-rules test test-compilers test-front-end test-module-interfaces
