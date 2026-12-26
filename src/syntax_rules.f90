! Made by make_syntax_rules from the rules of the standard and syntax_changes.txt. Do not change it.
module rule_numbers
  implicit none
  public
  integer, parameter :: r_program = 501
  integer, parameter :: r_program_unit = 502
  integer, parameter :: r_external_subprogram = 503
  integer, parameter :: r_specification_part = 504
  integer, parameter :: r_implicit_part = 505
  integer, parameter :: r_implicit_part_stmt = 506
  integer, parameter :: r_declaration_construct = 507
  integer, parameter :: r_specification_construct = 508
  integer, parameter :: r_execution_part = 509
  integer, parameter :: r_execution_part_construct = 510
  integer, parameter :: r_internal_subprogram_part = 511
  integer, parameter :: r_internal_subprogram = 512
  integer, parameter :: r_other_specification_stmt = 513
  integer, parameter :: r_executable_construct = 514
  integer, parameter :: r_action_stmt = 515
  integer, parameter :: r_keyword = 516
  integer, parameter :: r_type_param_value = 701
  integer, parameter :: r_type_spec = 702
  integer, parameter :: r_declaration_type_spec = 703
  integer, parameter :: r_intrinsic_type_spec = 704
  integer, parameter :: r_integer_type_spec = 705
  integer, parameter :: r_kind_selector = 706
  integer, parameter :: r_char_selector = 721
  integer, parameter :: r_length_selector = 722
  integer, parameter :: r_char_length = 723
  integer, parameter :: r_derived_type_def = 726
  integer, parameter :: r_derived_type_stmt = 727
  integer, parameter :: r_type_attr_spec = 728
  integer, parameter :: r_private_or_sequence = 729
  integer, parameter :: r_end_type_stmt = 730
  integer, parameter :: r_sequence_stmt = 731
  integer, parameter :: r_type_param_def_stmt = 732
  integer, parameter :: r_type_param_decl = 733
  integer, parameter :: r_type_param_attr_spec = 734
  integer, parameter :: r_component_part = 735
  integer, parameter :: r_component_def_stmt = 736
  integer, parameter :: r_data_component_def_stmt = 737
  integer, parameter :: r_component_attr_spec = 738
  integer, parameter :: r_component_decl = 739
  integer, parameter :: r_component_array_spec = 740
  integer, parameter :: r_proc_component_def_stmt = 741
  integer, parameter :: r_proc_component_attr_spec = 742
  integer, parameter :: r_component_initialization = 743
  integer, parameter :: r_private_components_stmt = 745
  integer, parameter :: r_type_bound_procedure_part = 746
  integer, parameter :: r_binding_private_stmt = 747
  integer, parameter :: r_type_bound_proc_binding = 748
  integer, parameter :: r_type_bound_procedure_stmt = 749
  integer, parameter :: r_type_bound_proc_decl = 750
  integer, parameter :: r_type_bound_generic_stmt = 751
  integer, parameter :: r_binding_attr = 752
  integer, parameter :: r_final_procedure_stmt = 753
  integer, parameter :: r_derived_type_spec = 754
  integer, parameter :: r_type_param_spec = 755
  integer, parameter :: r_enum_def = 759
  integer, parameter :: r_enum_def_stmt = 760
  integer, parameter :: r_enumerator_def_stmt = 761
  integer, parameter :: r_enumerator = 762
  integer, parameter :: r_end_enum_stmt = 763
  integer, parameter :: r_enum_type_spec = 764
  integer, parameter :: r_enumeration_type_def = 766
  integer, parameter :: r_enumeration_type_stmt = 767
  integer, parameter :: r_enumeration_enumerator_stmt = 768
  integer, parameter :: r_end_enumeration_type_stmt = 769
  integer, parameter :: r_enumeration_type_spec = 770
  integer, parameter :: r_type_declaration_stmt = 801
  integer, parameter :: r_attr_spec = 802
  integer, parameter :: r_entity_decl = 803
  integer, parameter :: r_initialization = 805
  integer, parameter :: r_access_spec = 807
  integer, parameter :: r_language_binding_spec = 808
  integer, parameter :: r_coarray_spec = 809
  integer, parameter :: r_deferred_coshape_spec = 810
  integer, parameter :: r_explicit_coshape_spec = 811
  integer, parameter :: r_lower_cobound = 812
  integer, parameter :: r_upper_cobound = 813
  integer, parameter :: r_array_spec = 814
  integer, parameter :: r_explicit_shape_spec = 815
  integer, parameter :: r_lower_bound = 816
  integer, parameter :: r_upper_bound = 817
  integer, parameter :: r_explicit_shape_bounds_spec = 818
  integer, parameter :: r_assumed_shape_spec = 820
  integer, parameter :: r_assumed_shape_bounds_spec = 821
  integer, parameter :: r_deferred_shape_spec = 822
  integer, parameter :: r_assumed_implied_spec = 823
  integer, parameter :: r_assumed_size_spec = 824
  integer, parameter :: r_implied_shape_or_assumed_size_spec = 825
  integer, parameter :: r_implied_shape_spec = 826
  integer, parameter :: r_assumed_rank_spec = 827
  integer, parameter :: r_intent_spec = 828
  integer, parameter :: r_rank_clause = 829
  integer, parameter :: r_access_stmt = 830
  integer, parameter :: r_access_id = 831
  integer, parameter :: r_allocatable_stmt = 832
  integer, parameter :: r_allocatable_decl = 833
  integer, parameter :: r_asynchronous_stmt = 834
  integer, parameter :: r_bind_stmt = 835
  integer, parameter :: r_bind_entity = 836
  integer, parameter :: r_codimension_stmt = 837
  integer, parameter :: r_codimension_decl = 838
  integer, parameter :: r_contiguous_stmt = 839
  integer, parameter :: r_data_stmt = 840
  integer, parameter :: r_data_stmt_set = 841
  integer, parameter :: r_data_stmt_object = 842
  integer, parameter :: r_data_implied_do = 843
  integer, parameter :: r_data_i_do_object = 844
  integer, parameter :: r_data_stmt_value = 846
  integer, parameter :: r_dimension_stmt = 851
  integer, parameter :: r_intent_stmt = 852
  integer, parameter :: r_optional_stmt = 853
  integer, parameter :: r_parameter_stmt = 854
  integer, parameter :: r_named_constant_def = 855
  integer, parameter :: r_pointer_stmt = 856
  integer, parameter :: r_pointer_decl = 857
  integer, parameter :: r_protected_stmt = 858
  integer, parameter :: r_save_stmt = 859
  integer, parameter :: r_saved_entity = 860
  integer, parameter :: r_target_stmt = 862
  integer, parameter :: r_target_decl = 863
  integer, parameter :: r_value_stmt = 864
  integer, parameter :: r_volatile_stmt = 865
  integer, parameter :: r_implicit_stmt = 866
  integer, parameter :: r_implicit_spec = 867
  integer, parameter :: r_letter_spec = 868
  integer, parameter :: r_implicit_none_spec = 869
  integer, parameter :: r_import_stmt = 870
  integer, parameter :: r_namelist_stmt = 871
  integer, parameter :: r_namelist_group_object = 872
  integer, parameter :: r_equivalence_stmt = 873
  integer, parameter :: r_equivalence_set = 874
  integer, parameter :: r_equivalence_object = 875
  integer, parameter :: r_common_stmt = 876
  integer, parameter :: r_common_block_object = 877
  integer, parameter :: r_data_ref = 911
  integer, parameter :: r_part_ref = 912
  integer, parameter :: r_structure_component = 913
  integer, parameter :: r_subscript = 919
  integer, parameter :: r_multiple_subscript = 920
  integer, parameter :: r_section_subscript = 921
  integer, parameter :: r_subscript_triplet = 922
  integer, parameter :: r_multiple_subscript_triplet = 923
  integer, parameter :: r_stride = 924
  integer, parameter :: r_vector_subscript = 925
  integer, parameter :: r_image_selector = 926
  integer, parameter :: r_cosubscript = 927
  integer, parameter :: r_image_selector_spec = 928
  integer, parameter :: r_allocate_stmt = 929
  integer, parameter :: r_alloc_opt = 930
  integer, parameter :: r_allocation = 933
  integer, parameter :: r_allocate_object = 934
  integer, parameter :: r_nullify_stmt = 942
  integer, parameter :: r_pointer_object = 943
  integer, parameter :: r_deallocate_stmt = 944
  integer, parameter :: r_dealloc_opt = 945
  integer, parameter :: r_assignment_stmt = 1033
  integer, parameter :: r_pointer_assignment_stmt = 1034
  integer, parameter :: r_where_stmt = 1042
  integer, parameter :: r_where_construct = 1043
  integer, parameter :: r_where_construct_stmt = 1044
  integer, parameter :: r_where_body_construct = 1045
  integer, parameter :: r_where_assignment_stmt = 1046
  integer, parameter :: r_masked_elsewhere_stmt = 1048
  integer, parameter :: r_elsewhere_stmt = 1049
  integer, parameter :: r_end_where_stmt = 1050
  integer, parameter :: r_forall_construct = 1051
  integer, parameter :: r_forall_construct_stmt = 1052
  integer, parameter :: r_forall_body_construct = 1053
  integer, parameter :: r_forall_assignment_stmt = 1054
  integer, parameter :: r_end_forall_stmt = 1055
  integer, parameter :: r_forall_stmt = 1056
  integer, parameter :: r_block = 1101
  integer, parameter :: r_associate_construct = 1102
  integer, parameter :: r_associate_stmt = 1103
  integer, parameter :: r_association = 1104
  integer, parameter :: r_selector = 1105
  integer, parameter :: r_end_associate_stmt = 1106
  integer, parameter :: r_block_construct = 1107
  integer, parameter :: r_block_stmt = 1108
  integer, parameter :: r_block_specification_part = 1109
  integer, parameter :: r_end_block_stmt = 1110
  integer, parameter :: r_change_team_construct = 1111
  integer, parameter :: r_change_team_stmt = 1112
  integer, parameter :: r_coarray_association = 1113
  integer, parameter :: r_end_change_team_stmt = 1114
  integer, parameter :: r_team_value = 1115
  integer, parameter :: r_critical_construct = 1116
  integer, parameter :: r_critical_stmt = 1117
  integer, parameter :: r_end_critical_stmt = 1118
  integer, parameter :: r_do_construct = 1119
  integer, parameter :: r_label_do_stmt = 1121
  integer, parameter :: r_nonlabel_do_stmt = 1122
  integer, parameter :: r_loop_control = 1123
  integer, parameter :: r_concurrent_header = 1125
  integer, parameter :: r_concurrent_control = 1126
  integer, parameter :: r_concurrent_limit = 1127
  integer, parameter :: r_concurrent_step = 1128
  integer, parameter :: r_concurrent_locality = 1129
  integer, parameter :: r_locality_spec = 1130
  integer, parameter :: r_reduce_operation = 1131
  integer, parameter :: r_end_do_stmt = 1134
  integer, parameter :: r_cycle_stmt = 1135
  integer, parameter :: r_if_construct = 1136
  integer, parameter :: r_if_then_stmt = 1137
  integer, parameter :: r_else_if_stmt = 1138
  integer, parameter :: r_else_stmt = 1139
  integer, parameter :: r_end_if_stmt = 1140
  integer, parameter :: r_if_stmt = 1141
  integer, parameter :: r_case_construct = 1142
  integer, parameter :: r_select_case_stmt = 1143
  integer, parameter :: r_case_stmt = 1144
  integer, parameter :: r_end_select_stmt = 1145
  integer, parameter :: r_case_selector = 1147
  integer, parameter :: r_case_value_range = 1148
  integer, parameter :: r_case_value = 1149
  integer, parameter :: r_select_rank_construct = 1150
  integer, parameter :: r_select_rank_stmt = 1151
  integer, parameter :: r_select_rank_case_stmt = 1152
  integer, parameter :: r_end_select_rank_stmt = 1153
  integer, parameter :: r_select_type_construct = 1154
  integer, parameter :: r_select_type_stmt = 1155
  integer, parameter :: r_type_guard_stmt = 1156
  integer, parameter :: r_end_select_type_stmt = 1157
  integer, parameter :: r_exit_stmt = 1158
  integer, parameter :: r_goto_stmt = 1159
  integer, parameter :: r_computed_goto_stmt = 1160
  integer, parameter :: r_continue_stmt = 1161
  integer, parameter :: r_stop_stmt = 1162
  integer, parameter :: r_error_stop_stmt = 1163
  integer, parameter :: r_stop_code = 1164
  integer, parameter :: r_fail_image_stmt = 1165
  integer, parameter :: r_notify_wait_stmt = 1166
  integer, parameter :: r_sync_all_stmt = 1168
  integer, parameter :: r_sync_stat = 1169
  integer, parameter :: r_sync_images_stmt = 1170
  integer, parameter :: r_image_set = 1171
  integer, parameter :: r_sync_memory_stmt = 1172
  integer, parameter :: r_sync_team_stmt = 1173
  integer, parameter :: r_event_post_stmt = 1174
  integer, parameter :: r_event_wait_stmt = 1176
  integer, parameter :: r_event_wait_spec = 1177
  integer, parameter :: r_until_spec = 1178
  integer, parameter :: r_form_team_stmt = 1179
  integer, parameter :: r_team_number = 1180
  integer, parameter :: r_form_team_spec = 1182
  integer, parameter :: r_lock_stmt = 1183
  integer, parameter :: r_lock_stat = 1184
  integer, parameter :: r_unlock_stmt = 1185
  integer, parameter :: r_io_unit = 1201
  integer, parameter :: r_file_unit_number = 1202
  integer, parameter :: r_open_stmt = 1204
  integer, parameter :: r_connect_spec = 1205
  integer, parameter :: r_close_stmt = 1208
  integer, parameter :: r_close_spec = 1209
  integer, parameter :: r_read_stmt = 1210
  integer, parameter :: r_write_stmt = 1211
  integer, parameter :: r_print_stmt = 1212
  integer, parameter :: r_io_control_spec = 1213
  integer, parameter :: r_format = 1215
  integer, parameter :: r_input_item = 1216
  integer, parameter :: r_output_item = 1217
  integer, parameter :: r_wait_stmt = 1222
  integer, parameter :: r_wait_spec = 1223
  integer, parameter :: r_backspace_stmt = 1224
  integer, parameter :: r_endfile_stmt = 1225
  integer, parameter :: r_rewind_stmt = 1226
  integer, parameter :: r_position_spec = 1227
  integer, parameter :: r_flush_stmt = 1228
  integer, parameter :: r_flush_spec = 1229
  integer, parameter :: r_inquire_stmt = 1230
  integer, parameter :: r_inquire_spec = 1231
  integer, parameter :: r_format_stmt = 1301
  integer, parameter :: r_main_program = 1401
  integer, parameter :: r_program_stmt = 1402
  integer, parameter :: r_end_program_stmt = 1403
  integer, parameter :: r_module = 1404
  integer, parameter :: r_module_stmt = 1405
  integer, parameter :: r_end_module_stmt = 1406
  integer, parameter :: r_module_subprogram_part = 1407
  integer, parameter :: r_module_subprogram = 1408
  integer, parameter :: r_use_stmt = 1409
  integer, parameter :: r_module_nature = 1410
  integer, parameter :: r_rename = 1411
  integer, parameter :: r_only = 1412
  integer, parameter :: r_submodule = 1416
  integer, parameter :: r_submodule_stmt = 1417
  integer, parameter :: r_parent_identifier = 1418
  integer, parameter :: r_end_submodule_stmt = 1419
  integer, parameter :: r_block_data = 1420
  integer, parameter :: r_block_data_stmt = 1421
  integer, parameter :: r_end_block_data_stmt = 1422
  integer, parameter :: r_interface_block = 1501
  integer, parameter :: r_interface_specification = 1502
  integer, parameter :: r_interface_stmt = 1503
  integer, parameter :: r_end_interface_stmt = 1504
  integer, parameter :: r_interface_body = 1505
  integer, parameter :: r_procedure_stmt = 1506
  integer, parameter :: r_specific_procedure = 1507
  integer, parameter :: r_generic_spec = 1508
  integer, parameter :: r_defined_io_generic_spec = 1509
  integer, parameter :: r_generic_stmt = 1510
  integer, parameter :: r_external_stmt = 1511
  integer, parameter :: r_procedure_declaration_stmt = 1512
  integer, parameter :: r_proc_interface = 1513
  integer, parameter :: r_proc_attr_spec = 1514
  integer, parameter :: r_proc_decl = 1515
  integer, parameter :: r_proc_pointer_init = 1517
  integer, parameter :: r_intrinsic_stmt = 1519
  integer, parameter :: r_call_stmt = 1521
  integer, parameter :: r_prefix = 1529
  integer, parameter :: r_prefix_spec = 1530
  integer, parameter :: r_proc_language_binding_spec = 1531
  integer, parameter :: r_function_subprogram = 1532
  integer, parameter :: r_function_stmt = 1533
  integer, parameter :: r_suffix = 1535
  integer, parameter :: r_end_function_stmt = 1536
  integer, parameter :: r_subroutine_subprogram = 1537
  integer, parameter :: r_subroutine_stmt = 1538
  integer, parameter :: r_dummy_arg = 1539
  integer, parameter :: r_end_subroutine_stmt = 1540
  integer, parameter :: r_separate_module_subprogram = 1541
  integer, parameter :: r_mp_subprogram_stmt = 1542
  integer, parameter :: r_end_mp_subprogram_stmt = 1543
  integer, parameter :: r_entry_stmt = 1544
  integer, parameter :: r_return_stmt = 1545
  integer, parameter :: r_contains_stmt = 1546
  integer, parameter :: r_stmt_function_stmt = 1547
  integer, parameter :: r_data_value = 1600
  integer, parameter :: r_include_stmt = 1601
end module rule_numbers

module syntax_rules
  use syntax, only: add_part, add_rule
  implicit none
  private
  public :: add_all_rules

contains

  subroutine add_all_rules()
    call add_rule(501, 'program = program-unit [ program-unit ] ...')
    call add_rule(502, 'program-unit = main-program')
    call add_rule(502, 'program-unit = external-subprogram')
    call add_rule(502, 'program-unit = module')
    call add_rule(502, 'program-unit = submodule')
    call add_rule(502, 'program-unit = block-data')
    call add_rule(502, 'program-unit = include-stmt')
    call add_rule(503, 'external-subprogram = function-subprogram')
    call add_rule(503, 'external-subprogram = subroutine-subprogram')
    call add_part('specification-part = [ use-stmt ] ... [ import-stmt ] ... [ implicit-part ] [ ')
    call add_rule(504, 'declaration-construct ] ...')
    call add_rule(505, 'implicit-part = implicit-part-stmt [ implicit-part-stmt ] ...')
    call add_rule(506, 'implicit-part-stmt = implicit-stmt')
    call add_rule(506, 'implicit-part-stmt = parameter-stmt')
    call add_rule(506, 'implicit-part-stmt = format-stmt')
    call add_rule(506, 'implicit-part-stmt = entry-stmt')
    call add_rule(507, 'declaration-construct = specification-construct')
    call add_rule(507, 'declaration-construct = data-stmt')
    call add_rule(507, 'declaration-construct = format-stmt')
    call add_rule(507, 'declaration-construct = entry-stmt')
    call add_rule(507, 'declaration-construct = stmt-function-stmt')
    call add_rule(508, 'specification-construct = derived-type-def')
    call add_rule(508, 'specification-construct = enum-def')
    call add_rule(508, 'specification-construct = enumeration-type-def')
    call add_rule(508, 'specification-construct = generic-stmt')
    call add_rule(508, 'specification-construct = interface-block')
    call add_rule(508, 'specification-construct = parameter-stmt')
    call add_rule(508, 'specification-construct = procedure-declaration-stmt')
    call add_rule(508, 'specification-construct = other-specification-stmt')
    call add_rule(508, 'specification-construct = type-declaration-stmt')
    call add_rule(509, 'execution-part = executable-construct [ execution-part-construct ] ...')
    call add_rule(510, 'execution-part-construct = executable-construct')
    call add_rule(510, 'execution-part-construct = format-stmt')
    call add_rule(510, 'execution-part-construct = entry-stmt')
    call add_rule(510, 'execution-part-construct = data-stmt')
    call add_rule(511, 'internal-subprogram-part = contains-stmt [ internal-subprogram ] ...')
    call add_rule(512, 'internal-subprogram = function-subprogram')
    call add_rule(512, 'internal-subprogram = subroutine-subprogram')
    call add_rule(513, 'other-specification-stmt = access-stmt')
    call add_rule(513, 'other-specification-stmt = allocatable-stmt')
    call add_rule(513, 'other-specification-stmt = asynchronous-stmt')
    call add_rule(513, 'other-specification-stmt = bind-stmt')
    call add_rule(513, 'other-specification-stmt = codimension-stmt')
    call add_rule(513, 'other-specification-stmt = contiguous-stmt')
    call add_rule(513, 'other-specification-stmt = dimension-stmt')
    call add_rule(513, 'other-specification-stmt = external-stmt')
    call add_rule(513, 'other-specification-stmt = intent-stmt')
    call add_rule(513, 'other-specification-stmt = intrinsic-stmt')
    call add_rule(513, 'other-specification-stmt = namelist-stmt')
    call add_rule(513, 'other-specification-stmt = optional-stmt')
    call add_rule(513, 'other-specification-stmt = pointer-stmt')
    call add_rule(513, 'other-specification-stmt = protected-stmt')
    call add_rule(513, 'other-specification-stmt = save-stmt')
    call add_rule(513, 'other-specification-stmt = target-stmt')
    call add_rule(513, 'other-specification-stmt = volatile-stmt')
    call add_rule(513, 'other-specification-stmt = value-stmt')
    call add_rule(513, 'other-specification-stmt = common-stmt')
    call add_rule(513, 'other-specification-stmt = equivalence-stmt')
    call add_rule(513, 'other-specification-stmt = include-stmt')
    call add_rule(514, 'executable-construct = action-stmt')
    call add_rule(514, 'executable-construct = associate-construct')
    call add_rule(514, 'executable-construct = block-construct')
    call add_rule(514, 'executable-construct = case-construct')
    call add_rule(514, 'executable-construct = change-team-construct')
    call add_rule(514, 'executable-construct = critical-construct')
    call add_rule(514, 'executable-construct = do-construct')
    call add_rule(514, 'executable-construct = if-construct')
    call add_rule(514, 'executable-construct = select-rank-construct')
    call add_rule(514, 'executable-construct = select-type-construct')
    call add_rule(514, 'executable-construct = where-construct')
    call add_rule(514, 'executable-construct = forall-construct')
    call add_rule(515, 'action-stmt = allocate-stmt')
    call add_rule(515, 'action-stmt = assignment-stmt')
    call add_rule(515, 'action-stmt = backspace-stmt')
    call add_rule(515, 'action-stmt = call-stmt')
    call add_rule(515, 'action-stmt = close-stmt')
    call add_rule(515, 'action-stmt = continue-stmt')
    call add_rule(515, 'action-stmt = cycle-stmt')
    call add_rule(515, 'action-stmt = deallocate-stmt')
    call add_rule(515, 'action-stmt = endfile-stmt')
    call add_rule(515, 'action-stmt = error-stop-stmt')
    call add_rule(515, 'action-stmt = event-post-stmt')
    call add_rule(515, 'action-stmt = event-wait-stmt')
    call add_rule(515, 'action-stmt = exit-stmt')
    call add_rule(515, 'action-stmt = fail-image-stmt')
    call add_rule(515, 'action-stmt = flush-stmt')
    call add_rule(515, 'action-stmt = form-team-stmt')
    call add_rule(515, 'action-stmt = goto-stmt')
    call add_rule(515, 'action-stmt = if-stmt')
    call add_rule(515, 'action-stmt = inquire-stmt')
    call add_rule(515, 'action-stmt = lock-stmt')
    call add_rule(515, 'action-stmt = notify-wait-stmt')
    call add_rule(515, 'action-stmt = nullify-stmt')
    call add_rule(515, 'action-stmt = open-stmt')
    call add_rule(515, 'action-stmt = pointer-assignment-stmt')
    call add_rule(515, 'action-stmt = print-stmt')
    call add_rule(515, 'action-stmt = read-stmt')
    call add_rule(515, 'action-stmt = return-stmt')
    call add_rule(515, 'action-stmt = rewind-stmt')
    call add_rule(515, 'action-stmt = stop-stmt')
    call add_rule(515, 'action-stmt = sync-all-stmt')
    call add_rule(515, 'action-stmt = sync-images-stmt')
    call add_rule(515, 'action-stmt = sync-memory-stmt')
    call add_rule(515, 'action-stmt = sync-team-stmt')
    call add_rule(515, 'action-stmt = unlock-stmt')
    call add_rule(515, 'action-stmt = wait-stmt')
    call add_rule(515, 'action-stmt = where-stmt')
    call add_rule(515, 'action-stmt = write-stmt')
    call add_rule(515, 'action-stmt = computed-goto-stmt')
    call add_rule(515, 'action-stmt = forall-stmt')
    call add_rule(515, 'action-stmt = include-stmt')
    call add_rule(516, 'keyword = name')
    call add_rule(701, 'type-param-value = scalar-int-expr')
    call add_rule(701, 'type-param-value = *')
    call add_rule(701, 'type-param-value = :')
    call add_rule(702, 'type-spec = intrinsic-type-spec')
    call add_rule(702, 'type-spec = derived-type-spec')
    call add_rule(702, 'type-spec = enum-type-spec')
    call add_rule(702, 'type-spec = enumeration-type-spec')
    call add_rule(703, 'declaration-type-spec = intrinsic-type-spec')
    call add_rule(703, 'declaration-type-spec = TYPE ( intrinsic-type-spec )')
    call add_rule(703, 'declaration-type-spec = TYPE ( derived-type-spec )')
    call add_rule(703, 'declaration-type-spec = TYPE ( enum-type-spec )')
    call add_rule(703, 'declaration-type-spec = TYPE ( enumeration-type-spec )')
    call add_rule(703, 'declaration-type-spec = CLASS ( derived-type-spec )')
    call add_rule(703, 'declaration-type-spec = CLASS ( * )')
    call add_rule(703, 'declaration-type-spec = TYPE ( * )')
    call add_rule(703, 'declaration-type-spec = TYPEOF ( data-ref )')
    call add_rule(703, 'declaration-type-spec = CLASSOF ( data-ref )')
    call add_rule(704, 'intrinsic-type-spec = integer-type-spec')
    call add_rule(704, 'intrinsic-type-spec = REAL [ kind-selector ]')
    call add_rule(704, 'intrinsic-type-spec = DOUBLE PRECISION')
    call add_rule(704, 'intrinsic-type-spec = COMPLEX [ kind-selector ]')
    call add_rule(704, 'intrinsic-type-spec = CHARACTER [ char-selector ]')
    call add_rule(704, 'intrinsic-type-spec = LOGICAL [ kind-selector ]')
    call add_rule(705, 'integer-type-spec = INTEGER [ kind-selector ]')
    call add_rule(706, 'kind-selector = ( [ KIND = ] scalar-int-constant-expr )')
    call add_rule(721, 'char-selector = length-selector')
    call add_rule(721, 'char-selector = ( LEN = type-param-value , KIND = scalar-int-constant-expr )')
    call add_rule(721, 'char-selector = ( type-param-value , [ KIND = ] scalar-int-constant-expr )')
    call add_rule(721, 'char-selector = ( KIND = scalar-int-constant-expr [ , LEN = type-param-value ] )')
    call add_rule(722, 'length-selector = ( [ LEN = ] type-param-value )')
    call add_rule(722, 'length-selector = * char-length')
    call add_rule(723, 'char-length = ( type-param-value )')
    call add_rule(723, 'char-length = int-literal-constant')
    call add_part('derived-type-def = derived-type-stmt [ type-param-def-stmt ] ... [ private-or-sequence ] ... [ ')
    call add_rule(726, 'component-part ] [ type-bound-procedure-part ] end-type-stmt')
    call add_part('derived-type-stmt = TYPE [ [ , type-attr-spec-list ] :: ] type-name [ ( type-param-name-list ) ')
    call add_rule(727, ']')
    call add_rule(728, 'type-attr-spec = ABSTRACT')
    call add_rule(728, 'type-attr-spec = access-spec')
    call add_rule(728, 'type-attr-spec = BIND ( C )')
    call add_rule(728, 'type-attr-spec = EXTENDS ( parent-type-name )')
    call add_rule(729, 'private-or-sequence = private-components-stmt')
    call add_rule(729, 'private-or-sequence = sequence-stmt')
    call add_rule(730, 'end-type-stmt = END TYPE [ type-name ]')
    call add_rule(731, 'sequence-stmt = SEQUENCE')
    call add_rule(732, 'type-param-def-stmt = integer-type-spec , type-param-attr-spec :: type-param-decl-list')
    call add_rule(733, 'type-param-decl = type-param-name [ = scalar-int-constant-expr ]')
    call add_rule(734, 'type-param-attr-spec = KIND')
    call add_rule(734, 'type-param-attr-spec = LEN')
    call add_rule(735, 'component-part = [ component-def-stmt ] ...')
    call add_rule(736, 'component-def-stmt = data-component-def-stmt')
    call add_rule(736, 'component-def-stmt = proc-component-def-stmt')
    call add_part('data-component-def-stmt = declaration-type-spec [ [ , component-attr-spec-list ] :: ] ')
    call add_rule(737, 'component-decl-list')
    call add_rule(738, 'component-attr-spec = access-spec')
    call add_rule(738, 'component-attr-spec = ALLOCATABLE')
    call add_rule(738, 'component-attr-spec = CODIMENSION { coarray-spec }')
    call add_rule(738, 'component-attr-spec = CONTIGUOUS')
    call add_rule(738, 'component-attr-spec = DIMENSION ( component-array-spec )')
    call add_rule(738, 'component-attr-spec = POINTER')
    call add_part('component-decl = component-name [ ( component-array-spec ) ] [ { coarray-spec } ] [ * ')
    call add_rule(739, 'char-length ] [ component-initialization ]')
    call add_rule(740, 'component-array-spec = explicit-shape-spec-list')
    call add_rule(740, 'component-array-spec = deferred-shape-spec-list')
    call add_part('proc-component-def-stmt = PROCEDURE ( [ proc-interface ] ) , proc-component-attr-spec-list :: ')
    call add_rule(741, 'proc-decl-list')
    call add_rule(742, 'proc-component-attr-spec = access-spec')
    call add_rule(742, 'proc-component-attr-spec = NOPASS')
    call add_rule(742, 'proc-component-attr-spec = PASS [ ( arg-name ) ]')
    call add_rule(742, 'proc-component-attr-spec = POINTER')
    call add_rule(743, 'component-initialization = = expr')
    call add_rule(743, 'component-initialization = => expr')
    call add_rule(745, 'private-components-stmt = PRIVATE')
    call add_part('type-bound-procedure-part = contains-stmt [ binding-private-stmt ] [ type-bound-proc-binding ] ')
    call add_rule(746, '...')
    call add_rule(747, 'binding-private-stmt = PRIVATE')
    call add_rule(748, 'type-bound-proc-binding = type-bound-procedure-stmt')
    call add_rule(748, 'type-bound-proc-binding = type-bound-generic-stmt')
    call add_rule(748, 'type-bound-proc-binding = final-procedure-stmt')
    call add_rule(749, 'type-bound-procedure-stmt = PROCEDURE [ [ , binding-attr-list ] :: ] type-bound-proc-decl-list')
    call add_part('type-bound-procedure-stmt = PROCEDURE ( interface-name ) , binding-attr-list :: ')
    call add_rule(749, 'binding-name-list')
    call add_rule(750, 'type-bound-proc-decl = binding-name [ => procedure-name ]')
    call add_rule(751, 'type-bound-generic-stmt = GENERIC [ , access-spec ] :: generic-spec => binding-name-list')
    call add_rule(752, 'binding-attr = access-spec')
    call add_rule(752, 'binding-attr = DEFERRED')
    call add_rule(752, 'binding-attr = NON_OVERRIDABLE')
    call add_rule(752, 'binding-attr = NOPASS')
    call add_rule(752, 'binding-attr = PASS [ ( arg-name ) ]')
    call add_rule(753, 'final-procedure-stmt = FINAL [ :: ] final-subroutine-name-list')
    call add_rule(754, 'derived-type-spec = type-name [ ( type-param-spec-list ) ]')
    call add_rule(755, 'type-param-spec = [ keyword = ] type-param-value')
    call add_rule(759, 'enum-def = enum-def-stmt enumerator-def-stmt [ enumerator-def-stmt ] ... end-enum-stmt')
    call add_rule(760, 'enum-def-stmt = ENUM , BIND ( C ) [ :: enum-type-name ]')
    call add_rule(761, 'enumerator-def-stmt = ENUMERATOR [ :: ] enumerator-list')
    call add_rule(762, 'enumerator = named-constant [ = scalar-int-constant-expr ]')
    call add_rule(763, 'end-enum-stmt = END ENUM')
    call add_rule(764, 'enum-type-spec = enum-type-name')
    call add_part('enumeration-type-def = enumeration-type-stmt enumeration-enumerator-stmt [ ')
    call add_rule(766, 'enumeration-enumerator-stmt ] ... end-enumeration-type-stmt')
    call add_rule(767, 'enumeration-type-stmt = ENUMERATION TYPE [ [ , access-spec ] :: ] enumeration-type-name')
    call add_rule(768, 'enumeration-enumerator-stmt = ENUMERATOR [ :: ] enumerator-name-list')
    call add_rule(769, 'end-enumeration-type-stmt = END ENUMERATION TYPE [ enumeration-type-name ]')
    call add_rule(770, 'enumeration-type-spec = enumeration-type-name')
    call add_rule(801, 'type-declaration-stmt = declaration-type-spec [ [ , attr-spec ] ... :: ] entity-decl-list')
    call add_rule(801, 'type-declaration-stmt = CHARACTER * char-length , entity-decl-list')
    call add_rule(802, 'attr-spec = access-spec')
    call add_rule(802, 'attr-spec = ALLOCATABLE')
    call add_rule(802, 'attr-spec = ASYNCHRONOUS')
    call add_rule(802, 'attr-spec = CODIMENSION { coarray-spec }')
    call add_rule(802, 'attr-spec = CONTIGUOUS')
    call add_rule(802, 'attr-spec = DIMENSION ( array-spec )')
    call add_rule(802, 'attr-spec = EXTERNAL')
    call add_rule(802, 'attr-spec = INTENT ( intent-spec )')
    call add_rule(802, 'attr-spec = INTRINSIC')
    call add_rule(802, 'attr-spec = language-binding-spec')
    call add_rule(802, 'attr-spec = OPTIONAL')
    call add_rule(802, 'attr-spec = PARAMETER')
    call add_rule(802, 'attr-spec = POINTER')
    call add_rule(802, 'attr-spec = PROTECTED')
    call add_rule(802, 'attr-spec = rank-clause')
    call add_rule(802, 'attr-spec = SAVE')
    call add_rule(802, 'attr-spec = TARGET')
    call add_rule(802, 'attr-spec = VALUE')
    call add_rule(802, 'attr-spec = VOLATILE')
    call add_part('entity-decl = object-name [ ( array-spec ) ] [ { coarray-spec } ] [ * char-length ] [ ')
    call add_rule(803, 'initialization ]')
    call add_rule(803, 'entity-decl = function-name [ * char-length ]')
    call add_rule(805, 'initialization = = expr')
    call add_rule(805, 'initialization = => expr')
    call add_rule(807, 'access-spec = PUBLIC')
    call add_rule(807, 'access-spec = PRIVATE')
    call add_rule(808, 'language-binding-spec = BIND ( C [ , NAME = scalar-default-char-constant-expr ] )')
    call add_rule(809, 'coarray-spec = deferred-coshape-spec-list')
    call add_rule(809, 'coarray-spec = explicit-coshape-spec')
    call add_rule(810, 'deferred-coshape-spec = :')
    call add_rule(811, 'explicit-coshape-spec = [ [ lower-cobound : ] upper-cobound , ] ... [ lower-cobound : ] *')
    call add_rule(812, 'lower-cobound = specification-expr')
    call add_rule(813, 'upper-cobound = specification-expr')
    call add_rule(814, 'array-spec = explicit-shape-spec-list')
    call add_rule(814, 'array-spec = explicit-shape-bounds-spec')
    call add_rule(814, 'array-spec = assumed-shape-spec-list')
    call add_rule(814, 'array-spec = assumed-shape-bounds-spec')
    call add_rule(814, 'array-spec = deferred-shape-spec-list')
    call add_rule(814, 'array-spec = assumed-size-spec')
    call add_rule(814, 'array-spec = implied-shape-spec')
    call add_rule(814, 'array-spec = implied-shape-or-assumed-size-spec')
    call add_rule(814, 'array-spec = assumed-rank-spec')
    call add_rule(815, 'explicit-shape-spec = [ lower-bound : ] upper-bound')
    call add_rule(816, 'lower-bound = specification-expr')
    call add_rule(817, 'upper-bound = specification-expr')
    call add_rule(818, 'explicit-shape-bounds-spec = [ explicit-bounds-expr : ] explicit-bounds-expr')
    call add_rule(818, 'explicit-shape-bounds-spec = lower-bound : explicit-bounds-expr')
    call add_rule(818, 'explicit-shape-bounds-spec = explicit-bounds-expr : upper-bound')
    call add_rule(820, 'assumed-shape-spec = [ lower-bound ] :')
    call add_rule(821, 'assumed-shape-bounds-spec = explicit-bounds-expr :')
    call add_rule(822, 'deferred-shape-spec = :')
    call add_rule(823, 'assumed-implied-spec = [ lower-bound : ] *')
    call add_rule(824, 'assumed-size-spec = explicit-shape-spec-list , assumed-implied-spec')
    call add_rule(825, 'implied-shape-or-assumed-size-spec = assumed-implied-spec')
    call add_rule(826, 'implied-shape-spec = assumed-implied-spec , assumed-implied-spec-list')
    call add_rule(827, 'assumed-rank-spec = ..')
    call add_rule(828, 'intent-spec = IN')
    call add_rule(828, 'intent-spec = OUT')
    call add_rule(828, 'intent-spec = INOUT')
    call add_rule(828, 'intent-spec = IN OUT')
    call add_rule(829, 'rank-clause = RANK ( scalar-int-constant-expr )')
    call add_rule(830, 'access-stmt = access-spec [ [ :: ] access-id-list ]')
    call add_rule(831, 'access-id = access-name')
    call add_rule(831, 'access-id = generic-spec')
    call add_rule(832, 'allocatable-stmt = ALLOCATABLE [ :: ] allocatable-decl-list')
    call add_rule(833, 'allocatable-decl = object-name [ ( array-spec ) ] [ { coarray-spec } ]')
    call add_rule(834, 'asynchronous-stmt = ASYNCHRONOUS [ :: ] object-name-list')
    call add_rule(835, 'bind-stmt = language-binding-spec [ :: ] bind-entity-list')
    call add_rule(836, 'bind-entity = entity-name')
    call add_rule(836, 'bind-entity = / common-block-name /')
    call add_rule(837, 'codimension-stmt = CODIMENSION [ :: ] codimension-decl-list')
    call add_rule(838, 'codimension-decl = coarray-name { coarray-spec }')
    call add_rule(839, 'contiguous-stmt = CONTIGUOUS [ :: ] object-name-list')
    call add_rule(840, 'data-stmt = DATA data-stmt-set [ [ , ] data-stmt-set ] ...')
    call add_rule(841, 'data-stmt-set = data-stmt-object-list / data-stmt-value-list /')
    call add_rule(842, 'data-stmt-object = variable')
    call add_rule(842, 'data-stmt-object = data-implied-do')
    call add_part('data-implied-do = ( data-i-do-object-list , [ integer-type-spec :: ] data-i-do-variable = ')
    call add_rule(843, 'scalar-int-constant-expr , scalar-int-constant-expr [ , scalar-int-constant-expr ] )')
    call add_rule(844, 'data-i-do-object = variable')
    call add_rule(844, 'data-i-do-object = data-implied-do')
    call add_rule(846, 'data-stmt-value = data-value [ * data-value ]')
    call add_rule(851, 'dimension-stmt = DIMENSION [ :: ] array-name ( array-spec ) [ , array-name ( array-spec ) ] ...')
    call add_rule(852, 'intent-stmt = INTENT ( intent-spec ) [ :: ] dummy-arg-name-list')
    call add_rule(853, 'optional-stmt = OPTIONAL [ :: ] dummy-arg-name-list')
    call add_rule(854, 'parameter-stmt = PARAMETER ( named-constant-def-list )')
    call add_rule(855, 'named-constant-def = named-constant = constant-expr')
    call add_rule(856, 'pointer-stmt = POINTER [ :: ] pointer-decl-list')
    call add_rule(857, 'pointer-decl = object-name [ ( deferred-shape-spec-list ) ]')
    call add_rule(857, 'pointer-decl = procptr-entity-name')
    call add_rule(858, 'protected-stmt = PROTECTED [ :: ] entity-name-list')
    call add_rule(859, 'save-stmt = SAVE [ [ :: ] saved-entity-list ]')
    call add_rule(860, 'saved-entity = object-name')
    call add_rule(860, 'saved-entity = proc-pointer-name')
    call add_rule(860, 'saved-entity = / common-block-name /')
    call add_rule(862, 'target-stmt = TARGET [ :: ] target-decl-list')
    call add_rule(863, 'target-decl = object-name [ ( array-spec ) ] [ { coarray-spec } ]')
    call add_rule(864, 'value-stmt = VALUE [ :: ] dummy-arg-name-list')
    call add_rule(865, 'volatile-stmt = VOLATILE [ :: ] object-name-list')
    call add_rule(866, 'implicit-stmt = IMPLICIT implicit-spec-list')
    call add_rule(866, 'implicit-stmt = IMPLICIT NONE [ ( [ implicit-none-spec-list ] ) ]')
    call add_rule(867, 'implicit-spec = declaration-type-spec ( letter-spec-list )')
    call add_rule(867, 'implicit-spec = INTEGER ( letter-spec-list )')
    call add_rule(867, 'implicit-spec = REAL ( letter-spec-list )')
    call add_rule(867, 'implicit-spec = COMPLEX ( letter-spec-list )')
    call add_rule(867, 'implicit-spec = LOGICAL ( letter-spec-list )')
    call add_rule(867, 'implicit-spec = CHARACTER ( letter-spec-list )')
    call add_rule(867, 'implicit-spec = TYPE ( type-name ) ( letter-spec-list )')
    call add_rule(868, 'letter-spec = letter-name [ - letter-name ]')
    call add_rule(869, 'implicit-none-spec = EXTERNAL')
    call add_rule(869, 'implicit-none-spec = TYPE')
    call add_rule(870, 'import-stmt = IMPORT [ [ :: ] import-name-list ]')
    call add_rule(870, 'import-stmt = IMPORT , ONLY : import-name-list')
    call add_rule(870, 'import-stmt = IMPORT , NONE')
    call add_rule(870, 'import-stmt = IMPORT , ALL')
    call add_part('namelist-stmt = NAMELIST / namelist-group-name / namelist-group-object-list [ [ , ] / ')
    call add_rule(871, 'namelist-group-name / namelist-group-object-list ] ...')
    call add_rule(872, 'namelist-group-object = variable-name')
    call add_rule(873, 'equivalence-stmt = EQUIVALENCE equivalence-set-list')
    call add_rule(874, 'equivalence-set = ( equivalence-object , equivalence-object-list )')
    call add_rule(875, 'equivalence-object = object-variable')
    call add_part('common-stmt = COMMON [ / [ common-block-name ] / ] common-block-object-list [ [ , ] / [ ')
    call add_rule(876, 'common-block-name ] / common-block-object-list ] ...')
    call add_rule(877, 'common-block-object = variable-name [ ( array-spec ) ]')
    call add_rule(911, 'data-ref = part-ref [ % part-ref ] ...')
    call add_rule(912, 'part-ref = part-name [ ( section-subscript-list ) ] [ image-selector ]')
    call add_rule(913, 'structure-component = data-ref')
    call add_rule(919, 'subscript = scalar-int-expr')
    call add_rule(920, 'multiple-subscript = @ int-expr')
    call add_rule(921, 'section-subscript = subscript')
    call add_rule(921, 'section-subscript = multiple-subscript')
    call add_rule(921, 'section-subscript = subscript-triplet')
    call add_rule(921, 'section-subscript = multiple-subscript-triplet')
    call add_rule(921, 'section-subscript = vector-subscript')
    call add_rule(922, 'subscript-triplet = [ subscript ] : [ subscript ] [ : stride ]')
    call add_rule(923, 'multiple-subscript-triplet = @ [ int-expr ] : [ int-expr ] [ : int-expr ]')
    call add_rule(924, 'stride = scalar-int-expr')
    call add_rule(925, 'vector-subscript = int-expr')
    call add_rule(926, 'image-selector = { cosubscript-list [ , image-selector-spec-list ] }')
    call add_rule(927, 'cosubscript = scalar-int-expr')
    call add_rule(928, 'image-selector-spec = NOTIFY = notify-variable')
    call add_rule(928, 'image-selector-spec = STAT = stat-variable')
    call add_rule(928, 'image-selector-spec = TEAM = team-value')
    call add_rule(928, 'image-selector-spec = TEAM_NUMBER = scalar-int-expr')
    call add_rule(929, 'allocate-stmt = ALLOCATE ( [ type-spec :: ] allocation-list [ , alloc-opt-list ] )')
    call add_rule(930, 'alloc-opt = ERRMSG = errmsg-variable')
    call add_rule(930, 'alloc-opt = MOLD = source-expr')
    call add_rule(930, 'alloc-opt = SOURCE = source-expr')
    call add_rule(930, 'alloc-opt = STAT = stat-variable')
    call add_rule(933, 'allocation = allocate-object-variable')
    call add_rule(934, 'allocate-object = allocate-object-variable')
    call add_rule(942, 'nullify-stmt = NULLIFY ( pointer-object-list )')
    call add_rule(943, 'pointer-object = variable-name')
    call add_rule(943, 'pointer-object = structure-component')
    call add_rule(943, 'pointer-object = proc-pointer-name')
    call add_rule(944, 'deallocate-stmt = DEALLOCATE ( allocate-object-list [ , dealloc-opt-list ] )')
    call add_rule(945, 'dealloc-opt = STAT = stat-variable')
    call add_rule(945, 'dealloc-opt = ERRMSG = errmsg-variable')
    call add_rule(1033, 'assignment-stmt = variable = expr')
    call add_rule(1034, 'pointer-assignment-stmt = data-pointer-object-variable => data-target-expr')
    call add_rule(1042, 'where-stmt = WHERE ( mask-expr ) where-assignment-stmt')
    call add_part('where-construct = where-construct-stmt [ where-body-construct ] ... [ masked-elsewhere-stmt [ ')
    call add_rule(1043, 'where-body-construct ] ... ] ... [ elsewhere-stmt [ where-body-construct ] ... ] end-where-stmt')
    call add_rule(1044, 'where-construct-stmt = [ where-construct-name : ] WHERE ( mask-expr )')
    call add_rule(1045, 'where-body-construct = where-assignment-stmt')
    call add_rule(1045, 'where-body-construct = where-stmt')
    call add_rule(1045, 'where-body-construct = where-construct')
    call add_rule(1046, 'where-assignment-stmt = assignment-stmt')
    call add_rule(1048, 'masked-elsewhere-stmt = ELSEWHERE ( mask-expr ) [ where-construct-name ]')
    call add_rule(1048, 'masked-elsewhere-stmt = ELSE WHERE ( mask-expr ) [ where-construct-name ]')
    call add_rule(1049, 'elsewhere-stmt = ELSEWHERE [ where-construct-name ]')
    call add_rule(1049, 'elsewhere-stmt = ELSE WHERE [ where-construct-name ]')
    call add_rule(1050, 'end-where-stmt = END WHERE [ where-construct-name ]')
    call add_rule(1051, 'forall-construct = forall-construct-stmt [ forall-body-construct ] ... end-forall-stmt')
    call add_rule(1052, 'forall-construct-stmt = [ forall-construct-name : ] FORALL concurrent-header')
    call add_rule(1053, 'forall-body-construct = forall-assignment-stmt')
    call add_rule(1053, 'forall-body-construct = where-stmt')
    call add_rule(1053, 'forall-body-construct = where-construct')
    call add_rule(1053, 'forall-body-construct = forall-construct')
    call add_rule(1053, 'forall-body-construct = forall-stmt')
    call add_rule(1054, 'forall-assignment-stmt = assignment-stmt')
    call add_rule(1054, 'forall-assignment-stmt = pointer-assignment-stmt')
    call add_rule(1055, 'end-forall-stmt = END FORALL [ forall-construct-name ]')
    call add_rule(1056, 'forall-stmt = FORALL concurrent-header forall-assignment-stmt')
    call add_rule(1101, 'block = [ execution-part-construct ] ...')
    call add_rule(1102, 'associate-construct = associate-stmt block end-associate-stmt')
    call add_rule(1103, 'associate-stmt = [ associate-construct-name : ] ASSOCIATE ( association-list )')
    call add_rule(1104, 'association = associate-name => selector')
    call add_rule(1105, 'selector = expr')
    call add_rule(1106, 'end-associate-stmt = END ASSOCIATE [ associate-construct-name ]')
    call add_rule(1107, 'block-construct = block-stmt [ block-specification-part ] block end-block-stmt')
    call add_rule(1108, 'block-stmt = [ block-construct-name : ] BLOCK')
    call add_rule(1109, 'block-specification-part = [ use-stmt ] ... [ import-stmt ] ... [ declaration-construct ] ...')
    call add_rule(1110, 'end-block-stmt = END BLOCK [ block-construct-name ]')
    call add_rule(1111, 'change-team-construct = change-team-stmt block end-change-team-stmt')
    call add_part('change-team-stmt = [ team-construct-name : ] CHANGE TEAM ( team-value [ , ')
    call add_rule(1112, 'coarray-association-list ] [ , sync-stat-list ] )')
    call add_rule(1113, 'coarray-association = codimension-decl => selector')
    call add_rule(1114, 'end-change-team-stmt = END TEAM [ ( [ sync-stat-list ] ) ] [ team-construct-name ]')
    call add_rule(1115, 'team-value = expr')
    call add_rule(1116, 'critical-construct = critical-stmt block end-critical-stmt')
    call add_rule(1117, 'critical-stmt = [ critical-construct-name : ] CRITICAL [ ( [ sync-stat-list ] ) ]')
    call add_rule(1118, 'end-critical-stmt = END CRITICAL [ critical-construct-name ]')
    call add_rule(1119, 'do-construct = nonlabel-do-stmt block end-do-stmt')
    call add_rule(1119, 'do-construct = label-do-stmt labelled-block')
    call add_rule(1121, 'label-do-stmt = [ do-construct-name : ] DO label [ loop-control ]')
    call add_rule(1122, 'nonlabel-do-stmt = [ do-construct-name : ] DO [ loop-control ]')
    call add_rule(1123, 'loop-control = [ , ] do-variable = scalar-int-expr , scalar-int-expr [ , scalar-int-expr ]')
    call add_rule(1123, 'loop-control = [ , ] WHILE ( scalar-logical-expr )')
    call add_rule(1123, 'loop-control = [ , ] CONCURRENT concurrent-header concurrent-locality')
    call add_rule(1125, 'concurrent-header = ( [ integer-type-spec :: ] concurrent-control-list [ , scalar-mask-expr ] )')
    call add_rule(1126, 'concurrent-control = index-name = concurrent-limit : concurrent-limit [ : concurrent-step ]')
    call add_rule(1127, 'concurrent-limit = scalar-int-expr')
    call add_rule(1128, 'concurrent-step = scalar-int-expr')
    call add_rule(1129, 'concurrent-locality = [ locality-spec ] ...')
    call add_rule(1130, 'locality-spec = LOCAL ( variable-name-list )')
    call add_rule(1130, 'locality-spec = LOCAL_INIT ( variable-name-list )')
    call add_rule(1130, 'locality-spec = REDUCE ( reduce-operation : variable-name-list )')
    call add_rule(1130, 'locality-spec = SHARED ( variable-name-list )')
    call add_rule(1130, 'locality-spec = DEFAULT ( NONE )')
    call add_rule(1131, 'reduce-operation = operator-symbol')
    call add_rule(1131, 'reduce-operation = function-reduction-name')
    call add_rule(1134, 'end-do-stmt = END DO [ do-construct-name ]')
    call add_rule(1135, 'cycle-stmt = CYCLE [ do-construct-name ]')
    call add_rule(1136, 'if-construct = if-then-stmt block [ else-if-stmt block ] ... [ else-stmt block ] end-if-stmt')
    call add_rule(1137, 'if-then-stmt = [ if-construct-name : ] IF ( scalar-logical-expr ) THEN')
    call add_rule(1138, 'else-if-stmt = ELSE IF ( scalar-logical-expr ) THEN [ if-construct-name ]')
    call add_rule(1139, 'else-stmt = ELSE [ if-construct-name ]')
    call add_rule(1140, 'end-if-stmt = END IF [ if-construct-name ]')
    call add_rule(1141, 'if-stmt = IF ( scalar-logical-expr ) action-stmt')
    call add_rule(1142, 'case-construct = select-case-stmt [ case-stmt block ] ... end-select-stmt')
    call add_rule(1143, 'select-case-stmt = [ case-construct-name : ] SELECT CASE ( case-expr )')
    call add_rule(1144, 'case-stmt = CASE case-selector [ case-construct-name ]')
    call add_rule(1145, 'end-select-stmt = END SELECT [ case-construct-name ]')
    call add_rule(1147, 'case-selector = ( case-value-range-list )')
    call add_rule(1147, 'case-selector = DEFAULT')
    call add_rule(1148, 'case-value-range = case-value')
    call add_rule(1148, 'case-value-range = case-value :')
    call add_rule(1148, 'case-value-range = : case-value')
    call add_rule(1148, 'case-value-range = case-value : case-value')
    call add_rule(1149, 'case-value = scalar-constant-expr')
    call add_part('select-rank-construct = select-rank-stmt [ select-rank-case-stmt block ] ... ')
    call add_rule(1150, 'end-select-rank-stmt')
    call add_rule(1151, 'select-rank-stmt = [ select-construct-name : ] SELECT RANK ( [ associate-name => ] selector )')
    call add_rule(1152, 'select-rank-case-stmt = RANK ( scalar-int-constant-expr ) [ select-construct-name ]')
    call add_rule(1152, 'select-rank-case-stmt = RANK ( * ) [ select-construct-name ]')
    call add_rule(1152, 'select-rank-case-stmt = RANK DEFAULT [ select-construct-name ]')
    call add_rule(1153, 'end-select-rank-stmt = END SELECT [ select-construct-name ]')
    call add_rule(1154, 'select-type-construct = select-type-stmt [ type-guard-stmt block ] ... end-select-type-stmt')
    call add_rule(1155, 'select-type-stmt = [ select-construct-name : ] SELECT TYPE ( [ associate-name => ] selector )')
    call add_rule(1156, 'type-guard-stmt = TYPE IS ( type-spec ) [ select-construct-name ]')
    call add_rule(1156, 'type-guard-stmt = CLASS IS ( derived-type-spec ) [ select-construct-name ]')
    call add_rule(1156, 'type-guard-stmt = CLASS DEFAULT [ select-construct-name ]')
    call add_rule(1157, 'end-select-type-stmt = END SELECT [ select-construct-name ]')
    call add_rule(1158, 'exit-stmt = EXIT [ construct-name ]')
    call add_rule(1159, 'goto-stmt = GO TO label')
    call add_rule(1160, 'computed-goto-stmt = GO TO ( label-list ) [ , ] scalar-int-expr')
    call add_rule(1161, 'continue-stmt = CONTINUE')
    call add_rule(1162, 'stop-stmt = STOP [ stop-code ] [ , QUIET = scalar-logical-expr ]')
    call add_rule(1163, 'error-stop-stmt = ERROR STOP [ stop-code ] [ , QUIET = scalar-logical-expr ]')
    call add_rule(1164, 'stop-code = expr')
    call add_rule(1165, 'fail-image-stmt = FAIL IMAGE')
    call add_rule(1166, 'notify-wait-stmt = NOTIFY WAIT ( notify-variable [ , event-wait-spec-list ] )')
    call add_rule(1168, 'sync-all-stmt = SYNC ALL [ ( [ sync-stat-list ] ) ]')
    call add_rule(1169, 'sync-stat = STAT = stat-variable')
    call add_rule(1169, 'sync-stat = ERRMSG = errmsg-variable')
    call add_rule(1170, 'sync-images-stmt = SYNC IMAGES ( image-set [ , sync-stat-list ] )')
    call add_rule(1171, 'image-set = int-expr')
    call add_rule(1171, 'image-set = *')
    call add_rule(1172, 'sync-memory-stmt = SYNC MEMORY [ ( [ sync-stat-list ] ) ]')
    call add_rule(1173, 'sync-team-stmt = SYNC TEAM ( team-value [ , sync-stat-list ] )')
    call add_rule(1174, 'event-post-stmt = EVENT POST ( event-variable [ , sync-stat-list ] )')
    call add_rule(1176, 'event-wait-stmt = EVENT WAIT ( event-variable [ , event-wait-spec-list ] )')
    call add_rule(1177, 'event-wait-spec = until-spec')
    call add_rule(1177, 'event-wait-spec = sync-stat')
    call add_rule(1178, 'until-spec = UNTIL_COUNT = scalar-int-expr')
    call add_rule(1179, 'form-team-stmt = FORM TEAM ( team-number , team-variable [ , form-team-spec-list ] )')
    call add_rule(1180, 'team-number = scalar-int-expr')
    call add_rule(1182, 'form-team-spec = NEW_INDEX = scalar-int-expr')
    call add_rule(1182, 'form-team-spec = sync-stat')
    call add_rule(1183, 'lock-stmt = LOCK ( lock-variable [ , lock-stat-list ] )')
    call add_rule(1184, 'lock-stat = ACQUIRED_LOCK = scalar-logical-variable')
    call add_rule(1184, 'lock-stat = sync-stat')
    call add_rule(1185, 'unlock-stmt = UNLOCK ( lock-variable [ , sync-stat-list ] )')
    call add_rule(1201, 'io-unit = expr')
    call add_rule(1201, 'io-unit = *')
    call add_rule(1202, 'file-unit-number = scalar-int-expr')
    call add_rule(1204, 'open-stmt = OPEN ( connect-spec-list )')
    call add_rule(1205, 'connect-spec = [ UNIT = ] file-unit-number')
    call add_rule(1205, 'connect-spec = ACCESS = scalar-default-char-expr')
    call add_rule(1205, 'connect-spec = ACTION = scalar-default-char-expr')
    call add_rule(1205, 'connect-spec = ASYNCHRONOUS = scalar-default-char-expr')
    call add_rule(1205, 'connect-spec = BLANK = scalar-default-char-expr')
    call add_rule(1205, 'connect-spec = DECIMAL = scalar-default-char-expr')
    call add_rule(1205, 'connect-spec = DELIM = scalar-default-char-expr')
    call add_rule(1205, 'connect-spec = ENCODING = scalar-default-char-expr')
    call add_rule(1205, 'connect-spec = ERR = label')
    call add_rule(1205, 'connect-spec = FILE = file-name-expr')
    call add_rule(1205, 'connect-spec = FORM = scalar-default-char-expr')
    call add_rule(1205, 'connect-spec = IOMSG = iomsg-variable')
    call add_rule(1205, 'connect-spec = IOSTAT = stat-variable')
    call add_rule(1205, 'connect-spec = LEADING_ZERO = scalar-default-char-expr')
    call add_rule(1205, 'connect-spec = NEWUNIT = scalar-int-variable')
    call add_rule(1205, 'connect-spec = PAD = scalar-default-char-expr')
    call add_rule(1205, 'connect-spec = POSITION = scalar-default-char-expr')
    call add_rule(1205, 'connect-spec = RECL = scalar-int-expr')
    call add_rule(1205, 'connect-spec = ROUND = scalar-default-char-expr')
    call add_rule(1205, 'connect-spec = SIGN = scalar-default-char-expr')
    call add_rule(1205, 'connect-spec = STATUS = scalar-default-char-expr')
    call add_rule(1208, 'close-stmt = CLOSE ( close-spec-list )')
    call add_rule(1209, 'close-spec = [ UNIT = ] file-unit-number')
    call add_rule(1209, 'close-spec = IOSTAT = stat-variable')
    call add_rule(1209, 'close-spec = IOMSG = iomsg-variable')
    call add_rule(1209, 'close-spec = ERR = label')
    call add_rule(1209, 'close-spec = STATUS = scalar-default-char-expr')
    call add_rule(1210, 'read-stmt = READ ( io-control-spec-list ) [ input-item-list ]')
    call add_rule(1210, 'read-stmt = READ format [ , input-item-list ]')
    call add_rule(1211, 'write-stmt = WRITE ( io-control-spec-list ) [ output-item-list ]')
    call add_rule(1212, 'print-stmt = PRINT format [ , output-item-list ]')
    call add_rule(1213, 'io-control-spec = [ UNIT = ] io-unit')
    call add_rule(1213, 'io-control-spec = [ FMT = ] format')
    call add_rule(1213, 'io-control-spec = [ NML = ] namelist-group-name')
    call add_rule(1213, 'io-control-spec = ADVANCE = scalar-default-char-expr')
    call add_rule(1213, 'io-control-spec = ASYNCHRONOUS = scalar-default-char-constant-expr')
    call add_rule(1213, 'io-control-spec = BLANK = scalar-default-char-expr')
    call add_rule(1213, 'io-control-spec = DECIMAL = scalar-default-char-expr')
    call add_rule(1213, 'io-control-spec = DELIM = scalar-default-char-expr')
    call add_rule(1213, 'io-control-spec = END = label')
    call add_rule(1213, 'io-control-spec = EOR = label')
    call add_rule(1213, 'io-control-spec = ERR = label')
    call add_rule(1213, 'io-control-spec = ID = id-variable')
    call add_rule(1213, 'io-control-spec = IOMSG = iomsg-variable')
    call add_rule(1213, 'io-control-spec = IOSTAT = stat-variable')
    call add_rule(1213, 'io-control-spec = LEADING_ZERO = scalar-default-char-expr')
    call add_rule(1213, 'io-control-spec = PAD = scalar-default-char-expr')
    call add_rule(1213, 'io-control-spec = POS = scalar-int-expr')
    call add_rule(1213, 'io-control-spec = REC = scalar-int-expr')
    call add_rule(1213, 'io-control-spec = ROUND = scalar-default-char-expr')
    call add_rule(1213, 'io-control-spec = SIGN = scalar-default-char-expr')
    call add_rule(1213, 'io-control-spec = SIZE = scalar-int-variable')
    call add_rule(1215, 'format = expr')
    call add_rule(1215, 'format = *')
    call add_rule(1216, 'input-item = expr')
    call add_rule(1217, 'output-item = expr')
    call add_rule(1222, 'wait-stmt = WAIT ( wait-spec-list )')
    call add_rule(1223, 'wait-spec = [ UNIT = ] file-unit-number')
    call add_rule(1223, 'wait-spec = END = label')
    call add_rule(1223, 'wait-spec = EOR = label')
    call add_rule(1223, 'wait-spec = ERR = label')
    call add_rule(1223, 'wait-spec = ID = scalar-int-expr')
    call add_rule(1223, 'wait-spec = IOMSG = iomsg-variable')
    call add_rule(1223, 'wait-spec = IOSTAT = stat-variable')
    call add_rule(1224, 'backspace-stmt = BACKSPACE file-unit-number')
    call add_rule(1224, 'backspace-stmt = BACKSPACE ( position-spec-list )')
    call add_rule(1225, 'endfile-stmt = ENDFILE file-unit-number')
    call add_rule(1225, 'endfile-stmt = ENDFILE ( position-spec-list )')
    call add_rule(1225, 'endfile-stmt = END FILE file-unit-expr')
    call add_rule(1225, 'endfile-stmt = END FILE ( position-spec-list )')
    call add_rule(1226, 'rewind-stmt = REWIND file-unit-number')
    call add_rule(1226, 'rewind-stmt = REWIND ( position-spec-list )')
    call add_rule(1227, 'position-spec = [ UNIT = ] file-unit-number')
    call add_rule(1227, 'position-spec = IOMSG = iomsg-variable')
    call add_rule(1227, 'position-spec = IOSTAT = stat-variable')
    call add_rule(1227, 'position-spec = ERR = label')
    call add_rule(1228, 'flush-stmt = FLUSH file-unit-number')
    call add_rule(1228, 'flush-stmt = FLUSH ( flush-spec-list )')
    call add_rule(1229, 'flush-spec = [ UNIT = ] file-unit-number')
    call add_rule(1229, 'flush-spec = IOSTAT = stat-variable')
    call add_rule(1229, 'flush-spec = IOMSG = iomsg-variable')
    call add_rule(1229, 'flush-spec = ERR = label')
    call add_rule(1230, 'inquire-stmt = INQUIRE ( inquire-spec-list )')
    call add_rule(1230, 'inquire-stmt = INQUIRE ( IOLENGTH = scalar-int-variable ) output-item-list')
    call add_rule(1231, 'inquire-spec = [ UNIT = ] file-unit-number')
    call add_rule(1231, 'inquire-spec = FILE = file-name-expr')
    call add_rule(1231, 'inquire-spec = ACCESS = scalar-default-char-variable')
    call add_rule(1231, 'inquire-spec = ACTION = scalar-default-char-variable')
    call add_rule(1231, 'inquire-spec = ASYNCHRONOUS = scalar-default-char-variable')
    call add_rule(1231, 'inquire-spec = BLANK = scalar-default-char-variable')
    call add_rule(1231, 'inquire-spec = DECIMAL = scalar-default-char-variable')
    call add_rule(1231, 'inquire-spec = DELIM = scalar-default-char-variable')
    call add_rule(1231, 'inquire-spec = DIRECT = scalar-default-char-variable')
    call add_rule(1231, 'inquire-spec = ENCODING = scalar-default-char-variable')
    call add_rule(1231, 'inquire-spec = ERR = label')
    call add_rule(1231, 'inquire-spec = EXIST = scalar-logical-variable')
    call add_rule(1231, 'inquire-spec = FORM = scalar-default-char-variable')
    call add_rule(1231, 'inquire-spec = FORMATTED = scalar-default-char-variable')
    call add_rule(1231, 'inquire-spec = ID = scalar-int-expr')
    call add_rule(1231, 'inquire-spec = IOMSG = iomsg-variable')
    call add_rule(1231, 'inquire-spec = IOSTAT = stat-variable')
    call add_rule(1231, 'inquire-spec = LEADING_ZERO = scalar-default-char-variable')
    call add_rule(1231, 'inquire-spec = NAME = scalar-default-char-variable')
    call add_rule(1231, 'inquire-spec = NAMED = scalar-logical-variable')
    call add_rule(1231, 'inquire-spec = NEXTREC = scalar-int-variable')
    call add_rule(1231, 'inquire-spec = NUMBER = scalar-int-variable')
    call add_rule(1231, 'inquire-spec = OPENED = scalar-logical-variable')
    call add_rule(1231, 'inquire-spec = PAD = scalar-default-char-variable')
    call add_rule(1231, 'inquire-spec = PENDING = scalar-logical-variable')
    call add_rule(1231, 'inquire-spec = POS = scalar-int-variable')
    call add_rule(1231, 'inquire-spec = POSITION = scalar-default-char-variable')
    call add_rule(1231, 'inquire-spec = READ = scalar-default-char-variable')
    call add_rule(1231, 'inquire-spec = READWRITE = scalar-default-char-variable')
    call add_rule(1231, 'inquire-spec = RECL = scalar-int-variable')
    call add_rule(1231, 'inquire-spec = ROUND = scalar-default-char-variable')
    call add_rule(1231, 'inquire-spec = SEQUENTIAL = scalar-default-char-variable')
    call add_rule(1231, 'inquire-spec = SIGN = scalar-default-char-variable')
    call add_rule(1231, 'inquire-spec = SIZE = scalar-int-variable')
    call add_rule(1231, 'inquire-spec = STREAM = scalar-default-char-variable')
    call add_rule(1231, 'inquire-spec = UNFORMATTED = scalar-default-char-variable')
    call add_rule(1231, 'inquire-spec = WRITE = scalar-default-char-variable')
    call add_rule(1301, 'format-stmt = FORMAT format-specification')
    call add_part('main-program = [ program-stmt ] [ specification-part ] [ execution-part ] [ ')
    call add_rule(1401, 'internal-subprogram-part ] end-program-stmt')
    call add_rule(1402, 'program-stmt = PROGRAM program-name')
    call add_rule(1403, 'end-program-stmt = END [ PROGRAM [ program-name ] ]')
    call add_rule(1404, 'module = module-stmt [ specification-part ] [ module-subprogram-part ] end-module-stmt')
    call add_rule(1405, 'module-stmt = MODULE module-name')
    call add_rule(1406, 'end-module-stmt = END [ MODULE [ module-name ] ]')
    call add_rule(1407, 'module-subprogram-part = contains-stmt [ module-subprogram ] ...')
    call add_rule(1408, 'module-subprogram = function-subprogram')
    call add_rule(1408, 'module-subprogram = subroutine-subprogram')
    call add_rule(1408, 'module-subprogram = separate-module-subprogram')
    call add_rule(1409, 'use-stmt = USE [ [ , module-nature ] :: ] module-name [ , rename-list ]')
    call add_rule(1409, 'use-stmt = USE [ [ , module-nature ] :: ] module-name , ONLY : [ only-list ]')
    call add_rule(1410, 'module-nature = INTRINSIC')
    call add_rule(1410, 'module-nature = NON_INTRINSIC')
    call add_rule(1411, 'rename = local-name => use-name')
    call add_rule(1411, 'rename = OPERATOR ( operator-symbol ) => OPERATOR ( operator-symbol )')
    call add_rule(1412, 'only = generic-spec')
    call add_rule(1412, 'only = only-use-name')
    call add_rule(1412, 'only = rename')
    call add_rule(1416, 'submodule = submodule-stmt [ specification-part ] [ module-subprogram-part ] end-submodule-stmt')
    call add_rule(1417, 'submodule-stmt = SUBMODULE ( parent-identifier ) submodule-name')
    call add_rule(1418, 'parent-identifier = ancestor-module-name [ : parent-submodule-name ]')
    call add_rule(1419, 'end-submodule-stmt = END [ SUBMODULE [ submodule-name ] ]')
    call add_rule(1420, 'block-data = block-data-stmt [ specification-part ] end-block-data-stmt')
    call add_rule(1421, 'block-data-stmt = BLOCK DATA [ block-data-name ]')
    call add_rule(1422, 'end-block-data-stmt = END [ BLOCK DATA [ block-data-name ] ]')
    call add_rule(1501, 'interface-block = interface-stmt [ interface-specification ] ... end-interface-stmt')
    call add_rule(1502, 'interface-specification = interface-body')
    call add_rule(1502, 'interface-specification = procedure-stmt')
    call add_rule(1503, 'interface-stmt = INTERFACE [ generic-spec ]')
    call add_rule(1503, 'interface-stmt = ABSTRACT INTERFACE')
    call add_rule(1504, 'end-interface-stmt = END INTERFACE [ generic-spec ]')
    call add_rule(1505, 'interface-body = function-stmt [ specification-part ] end-function-stmt')
    call add_rule(1505, 'interface-body = subroutine-stmt [ specification-part ] end-subroutine-stmt')
    call add_rule(1506, 'procedure-stmt = [ MODULE ] PROCEDURE [ :: ] specific-procedure-list')
    call add_rule(1507, 'specific-procedure = procedure-name')
    call add_rule(1508, 'generic-spec = generic-name')
    call add_rule(1508, 'generic-spec = OPERATOR ( operator-symbol )')
    call add_rule(1508, 'generic-spec = ASSIGNMENT ( = )')
    call add_rule(1508, 'generic-spec = defined-io-generic-spec')
    call add_rule(1509, 'defined-io-generic-spec = READ ( FORMATTED )')
    call add_rule(1509, 'defined-io-generic-spec = READ ( UNFORMATTED )')
    call add_rule(1509, 'defined-io-generic-spec = WRITE ( FORMATTED )')
    call add_rule(1509, 'defined-io-generic-spec = WRITE ( UNFORMATTED )')
    call add_rule(1510, 'generic-stmt = GENERIC [ , access-spec ] :: generic-spec => specific-procedure-list')
    call add_rule(1511, 'external-stmt = EXTERNAL [ :: ] external-name-list')
    call add_part('procedure-declaration-stmt = PROCEDURE ( [ proc-interface ] ) [ [ , proc-attr-spec ] ... :: ] ')
    call add_rule(1512, 'proc-decl-list')
    call add_rule(1513, 'proc-interface = interface-name')
    call add_rule(1513, 'proc-interface = declaration-type-spec')
    call add_rule(1514, 'proc-attr-spec = access-spec')
    call add_rule(1514, 'proc-attr-spec = proc-language-binding-spec')
    call add_rule(1514, 'proc-attr-spec = INTENT ( intent-spec )')
    call add_rule(1514, 'proc-attr-spec = OPTIONAL')
    call add_rule(1514, 'proc-attr-spec = POINTER')
    call add_rule(1514, 'proc-attr-spec = PROTECTED')
    call add_rule(1514, 'proc-attr-spec = SAVE')
    call add_rule(1515, 'proc-decl = procedure-entity-name [ => proc-pointer-init ]')
    call add_rule(1517, 'proc-pointer-init = expr')
    call add_rule(1519, 'intrinsic-stmt = INTRINSIC [ :: ] intrinsic-procedure-name-list')
    call add_rule(1521, 'call-stmt = CALL procedure-designator-variable')
    call add_rule(1529, 'prefix = prefix-spec [ prefix-spec ] ...')
    call add_rule(1530, 'prefix-spec = declaration-type-spec')
    call add_rule(1530, 'prefix-spec = ELEMENTAL')
    call add_rule(1530, 'prefix-spec = IMPURE')
    call add_rule(1530, 'prefix-spec = MODULE')
    call add_rule(1530, 'prefix-spec = NON_RECURSIVE')
    call add_rule(1530, 'prefix-spec = PURE')
    call add_rule(1530, 'prefix-spec = RECURSIVE')
    call add_rule(1530, 'prefix-spec = SIMPLE')
    call add_rule(1531, 'proc-language-binding-spec = language-binding-spec')
    call add_part('function-subprogram = function-stmt [ specification-part ] [ execution-part ] [ ')
    call add_rule(1532, 'internal-subprogram-part ] end-function-stmt')
    call add_rule(1533, 'function-stmt = [ prefix ] FUNCTION function-name ( [ dummy-arg-name-list ] ) [ suffix ]')
    call add_rule(1535, 'suffix = proc-language-binding-spec [ RESULT ( result-name ) ]')
    call add_rule(1535, 'suffix = RESULT ( result-name ) [ proc-language-binding-spec ]')
    call add_rule(1536, 'end-function-stmt = END [ FUNCTION [ function-name ] ]')
    call add_part('subroutine-subprogram = subroutine-stmt [ specification-part ] [ execution-part ] [ ')
    call add_rule(1537, 'internal-subprogram-part ] end-subroutine-stmt')
    call add_part('subroutine-stmt = [ prefix ] SUBROUTINE subroutine-name [ ( [ dummy-arg-list ] ) [ ')
    call add_rule(1538, 'proc-language-binding-spec ] ]')
    call add_rule(1539, 'dummy-arg = dummy-arg-name')
    call add_rule(1539, 'dummy-arg = *')
    call add_rule(1540, 'end-subroutine-stmt = END [ SUBROUTINE [ subroutine-name ] ]')
    call add_part('separate-module-subprogram = mp-subprogram-stmt [ specification-part ] [ execution-part ] [ ')
    call add_rule(1541, 'internal-subprogram-part ] end-mp-subprogram-stmt')
    call add_rule(1542, 'mp-subprogram-stmt = MODULE PROCEDURE procedure-name')
    call add_rule(1543, 'end-mp-subprogram-stmt = END [ PROCEDURE [ procedure-name ] ]')
    call add_rule(1544, 'entry-stmt = ENTRY entry-name [ ( [ dummy-arg-list ] ) [ suffix ] ]')
    call add_rule(1545, 'return-stmt = RETURN [ scalar-int-expr ]')
    call add_rule(1546, 'contains-stmt = CONTAINS')
    call add_rule(1547, 'stmt-function-stmt = function-name ( [ dummy-arg-name-list ] ) = scalar-expr')
    call add_rule(1600, 'data-value = constant')
    call add_rule(1600, 'data-value = - constant')
    call add_rule(1600, 'data-value = + constant')
    call add_rule(1601, 'include-stmt = INCLUDE file-constant')
  end subroutine add_all_rules

end module syntax_rules
