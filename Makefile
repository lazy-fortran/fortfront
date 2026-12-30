# Builds the front end with F1 and with gfortran, and tests it. ffc, which has F1, stands beside FortFront or is given.

# gfortran takes a module file of this folder before those of -J, also an old one
STRAY := $(wildcard *.mod *.smod)
ifneq ($(STRAY),)
$(info removed module files of other builds: $(STRAY))
$(shell rm -f $(STRAY))
endif

FFC := ../ffc
F1 := $(FFC)/build/compiler/f1
FORTSEED := $(FFC)/build/fortseed-$(shell sed -n 's/^FORTSEED_COMMIT := //p' $(FFC)/Makefile)
CHAIN := $(FORTSEED)/build/x86_64
RUN := $(CHAIN)/starter
B := build/front_end
PROGRAM_FOLDERS :=
vpath %.f90 src app
.DELETE_ON_ERROR:

PARSER := buffers.f90 names.f90 languages.f90 fixed_form.f90 fortran_tokens.f90 tree.f90 expressions.f90 syntax.f90
TREE := $(PARSER) syntax_rules.f90 messages.f90 clause_rules.f90 directive_constructs.f90 old_structures.f90 chosen_directives.f90 construct_ends.f90 front_end.f90
MEANING := symbols.f90 region_rules.f90 declared_directives.f90 intrinsics.f90 gnu_procedures.f90 constant_values.f90 array_sizes.f90 references.f90 part_checks.f90 value_checks.f90 argument_rules.f90 generic_names.f90 specification_checks.f90 constraints.f90 storage_checks.f90 outer_calls.f90 expression_types.f90 argument_hints.f90 shared_names.f90 templates.f90 declarations.f90 \
  branch_rules.f90 labels.f90 data_checks.f90 transfers.f90 list_rules.f90 value_rules.f90 loop_rules.f90 body_rules.f90 directive_meaning.f90 statements.f90 program_units.f90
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
	$(B)/bin/write_syntax_rules gnu > $(B)/gnu_procedures.new
	mv $(B)/gnu_procedures.new src/gnu_procedures.f90

# By F1, which ffc builds from the seed
$(F1) $(FORTSEED)/tests/bytes.f90 &: $(FFC)/Makefile $(FFC)/chain/f1.f90
	+$(MAKE) -C $(FFC) build/compiler/f1
$(PROGRAMS:%=$(B)/%): $(B)/%: $(B)/%.f90 $(F1)
	$(RUN) $(F1) < $< > $@.a2
	cat $@.a2 $(FFC)/chain/f1_runtime.a2 $(FORTSEED)/runtime.a2 | $(RUN) $(CHAIN)/a2 > $@

# By gfortran, with all checks
$(PROGRAMS:%=$(B)/host-%): $(B)/host-%: $(B)/%.f90 $(FORTSEED)/tests/bytes.f90
	@mkdir -p $@-files
	gfortran -std=f2018 -Wall -Werror -O1 -g -fcheck=all -fsanitize=undefined -fno-sanitize-recover -J $@-files -o $@ $^

# In Fortran, with fpm and fortstd
test-programs:
	cd test && fpm install --prefix ../$(B)

test: test-compilers test-front-end test-module-interfaces
test-compilers: all test-programs
	$(B)/bin/test_compilers $(B)
test-front-end: all test-programs
	$(B)/bin/test_front_end test $(B) $(CHAIN) $(PROGRAM_FOLDERS)
test-module-interfaces: all test-programs
	$(B)/bin/test_module_interfaces test $(B) $(CHAIN)

.PHONY: all syntax-rules test-programs test test-compilers test-front-end test-module-interfaces
