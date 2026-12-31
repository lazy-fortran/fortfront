! Made by rules/app/write_syntax_rules.f90 from the rules of the standard. Do not change it.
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
  integer, parameter :: r_declaration_type_spec = 704
  integer, parameter :: r_intrinsic_type_spec = 715
  integer, parameter :: r_integer_type_spec = 716
  integer, parameter :: r_kind_selector = 717
  integer, parameter :: r_char_selector = 732
  integer, parameter :: r_length_selector = 733
  integer, parameter :: r_char_length = 734
  integer, parameter :: r_derived_type_def = 737
  integer, parameter :: r_derived_type_stmt = 738
  integer, parameter :: r_type_attr_spec = 739
  integer, parameter :: r_private_or_sequence = 740
  integer, parameter :: r_end_type_stmt = 741
  integer, parameter :: r_sequence_stmt = 742
  integer, parameter :: r_type_param_def_stmt = 743
  integer, parameter :: r_type_param_decl = 744
  integer, parameter :: r_type_param_attr_spec = 745
  integer, parameter :: r_component_part = 746
  integer, parameter :: r_component_def_stmt = 747
  integer, parameter :: r_data_component_def_stmt = 748
  integer, parameter :: r_component_attr_spec = 749
  integer, parameter :: r_component_decl = 750
  integer, parameter :: r_component_array_spec = 751
  integer, parameter :: r_proc_component_def_stmt = 752
  integer, parameter :: r_proc_component_attr_spec = 753
  integer, parameter :: r_component_initialization = 754
  integer, parameter :: r_private_components_stmt = 756
  integer, parameter :: r_type_bound_procedure_part = 757
  integer, parameter :: r_binding_private_stmt = 758
  integer, parameter :: r_type_bound_proc_binding = 759
  integer, parameter :: r_type_bound_procedure_stmt = 760
  integer, parameter :: r_type_bound_proc_decl = 761
  integer, parameter :: r_type_bound_generic_stmt = 762
  integer, parameter :: r_binding_attr = 763
  integer, parameter :: r_final_procedure_stmt = 764
  integer, parameter :: r_derived_type_spec = 765
  integer, parameter :: r_type_param_spec = 766
  integer, parameter :: r_enum_def = 770
  integer, parameter :: r_enum_def_stmt = 771
  integer, parameter :: r_enumerator_def_stmt = 772
  integer, parameter :: r_enumerator = 773
  integer, parameter :: r_end_enum_stmt = 774
  integer, parameter :: r_enum_type_spec = 775
  integer, parameter :: r_enumeration_type_def = 777
  integer, parameter :: r_enumeration_type_stmt = 778
  integer, parameter :: r_enumeration_enumerator_stmt = 780
  integer, parameter :: r_end_enumeration_type_stmt = 781
  integer, parameter :: r_enumeration_type_spec = 782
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
  integer, parameter :: r_implied_shape_or_assumed_size_spec = 826
  integer, parameter :: r_implied_shape_spec = 827
  integer, parameter :: r_assumed_rank_spec = 828
  integer, parameter :: r_intent_spec = 830
  integer, parameter :: r_rank_clause = 831
  integer, parameter :: r_access_stmt = 834
  integer, parameter :: r_access_id = 835
  integer, parameter :: r_allocatable_stmt = 836
  integer, parameter :: r_allocatable_decl = 837
  integer, parameter :: r_asynchronous_stmt = 838
  integer, parameter :: r_bind_stmt = 839
  integer, parameter :: r_bind_entity = 840
  integer, parameter :: r_codimension_stmt = 841
  integer, parameter :: r_codimension_decl = 842
  integer, parameter :: r_contiguous_stmt = 843
  integer, parameter :: r_data_stmt = 844
  integer, parameter :: r_data_stmt_set = 845
  integer, parameter :: r_data_stmt_object = 846
  integer, parameter :: r_data_implied_do = 847
  integer, parameter :: r_data_i_do_object = 848
  integer, parameter :: r_data_stmt_value = 850
  integer, parameter :: r_dimension_stmt = 855
  integer, parameter :: r_intent_stmt = 856
  integer, parameter :: r_optional_stmt = 857
  integer, parameter :: r_parameter_stmt = 858
  integer, parameter :: r_named_constant_def = 859
  integer, parameter :: r_pointer_stmt = 860
  integer, parameter :: r_pointer_decl = 861
  integer, parameter :: r_protected_stmt = 862
  integer, parameter :: r_save_stmt = 864
  integer, parameter :: r_saved_entity = 865
  integer, parameter :: r_target_stmt = 867
  integer, parameter :: r_target_decl = 868
  integer, parameter :: r_value_stmt = 869
  integer, parameter :: r_volatile_stmt = 870
  integer, parameter :: r_implicit_stmt = 874
  integer, parameter :: r_implicit_spec = 875
  integer, parameter :: r_letter_spec = 876
  integer, parameter :: r_implicit_none_spec = 877
  integer, parameter :: r_import_stmt = 878
  integer, parameter :: r_namelist_stmt = 879
  integer, parameter :: r_namelist_group_object = 880
  integer, parameter :: r_equivalence_stmt = 881
  integer, parameter :: r_equivalence_set = 882
  integer, parameter :: r_equivalence_object = 883
  integer, parameter :: r_common_stmt = 884
  integer, parameter :: r_common_block_object = 885
  integer, parameter :: r_data_ref = 911
  integer, parameter :: r_part_ref = 912
  integer, parameter :: r_structure_component = 913
  integer, parameter :: r_subscript = 920
  integer, parameter :: r_multiple_subscript = 921
  integer, parameter :: r_section_subscript = 922
  integer, parameter :: r_subscript_triplet = 923
  integer, parameter :: r_multiple_subscript_triplet = 924
  integer, parameter :: r_stride = 925
  integer, parameter :: r_vector_subscript = 926
  integer, parameter :: r_image_selector = 927
  integer, parameter :: r_cosubscript = 928
  integer, parameter :: r_image_selector_spec = 929
  integer, parameter :: r_allocate_stmt = 930
  integer, parameter :: r_alloc_opt = 931
  integer, parameter :: r_allocation = 934
  integer, parameter :: r_allocate_object = 935
  integer, parameter :: r_nullify_stmt = 943
  integer, parameter :: r_pointer_object = 944
  integer, parameter :: r_deallocate_stmt = 945
  integer, parameter :: r_dealloc_opt = 946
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
  integer, parameter :: r_select_rank_construct = 1160
  integer, parameter :: r_select_rank_stmt = 1161
  integer, parameter :: r_select_rank_case_stmt = 1162
  integer, parameter :: r_end_select_rank_stmt = 1163
  integer, parameter :: r_select_type_construct = 1164
  integer, parameter :: r_select_type_stmt = 1165
  integer, parameter :: r_type_guard_stmt = 1166
  integer, parameter :: r_end_select_type_stmt = 1167
  integer, parameter :: r_exit_stmt = 1168
  integer, parameter :: r_goto_stmt = 1169
  integer, parameter :: r_computed_goto_stmt = 1170
  integer, parameter :: r_continue_stmt = 1171
  integer, parameter :: r_stop_stmt = 1172
  integer, parameter :: r_error_stop_stmt = 1173
  integer, parameter :: r_stop_code = 1174
  integer, parameter :: r_fail_image_stmt = 1175
  integer, parameter :: r_notify_wait_stmt = 1176
  integer, parameter :: r_sync_all_stmt = 1178
  integer, parameter :: r_sync_stat = 1179
  integer, parameter :: r_sync_images_stmt = 1180
  integer, parameter :: r_image_set = 1181
  integer, parameter :: r_sync_memory_stmt = 1182
  integer, parameter :: r_sync_team_stmt = 1183
  integer, parameter :: r_event_post_stmt = 1184
  integer, parameter :: r_event_wait_stmt = 1186
  integer, parameter :: r_event_wait_spec = 1187
  integer, parameter :: r_until_spec = 1188
  integer, parameter :: r_form_team_stmt = 1189
  integer, parameter :: r_team_number = 1190
  integer, parameter :: r_form_team_spec = 1192
  integer, parameter :: r_lock_stmt = 1193
  integer, parameter :: r_lock_stat = 1194
  integer, parameter :: r_unlock_stmt = 1195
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
  integer, parameter :: r_module_nature = 1411
  integer, parameter :: r_rename = 1412
  integer, parameter :: r_only = 1413
  integer, parameter :: r_submodule = 1417
  integer, parameter :: r_submodule_stmt = 1418
  integer, parameter :: r_parent_identifier = 1419
  integer, parameter :: r_end_submodule_stmt = 1420
  integer, parameter :: r_block_data = 1421
  integer, parameter :: r_block_data_stmt = 1422
  integer, parameter :: r_end_block_data_stmt = 1423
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
  integer, parameter :: r_include_stmt = 1650
  integer, parameter :: r_data_value = 1651
  integer, parameter :: r_generic_type_spec = 1652
  integer, parameter :: r_generic_type_specifier = 1653
  integer, parameter :: r_kind_generic_type_spec = 1654
  integer, parameter :: r_generic_intrinsic_type_spec = 1655
  integer, parameter :: r_nonchar_intrinsic_type = 1656
  integer, parameter :: r_gen_char_type_params = 1657
  integer, parameter :: r_gen_char_len = 1658
  integer, parameter :: r_generic_derived_type_spec = 1659
  integer, parameter :: r_gen_tp_spec = 1660
  integer, parameter :: r_gen_tp_value = 1661
  integer, parameter :: r_implied_rank_spec = 1662
  integer, parameter :: r_rank_spec = 1663
  integer, parameter :: r_rank_range_spec = 1664
  integer, parameter :: r_protected_target_stmt = 1665
  integer, parameter :: r_default_kind_stmt = 1666
  integer, parameter :: r_default_kind_spec = 1667
  integer, parameter :: r_select_generic_rank_construct = 1668
  integer, parameter :: r_select_generic_rank_stmt = 1669
  integer, parameter :: r_generic_rank_case_stmt = 1670
  integer, parameter :: r_end_select_generic_rank_stmt = 1671
  integer, parameter :: r_select_generic_type_construct = 1672
  integer, parameter :: r_select_generic_type_stmt = 1673
  integer, parameter :: r_generic_type_guard_stmt = 1674
  integer, parameter :: r_end_select_generic_type_stmt = 1675
  integer, parameter :: r_module_options = 1676
  integer, parameter :: r_template_construct = 1677
  integer, parameter :: r_template_stmt = 1678
  integer, parameter :: r_end_template_stmt = 1679
  integer, parameter :: r_template_specification_part = 1680
  integer, parameter :: r_template_declaration = 1681
  integer, parameter :: r_template_specification = 1682
  integer, parameter :: r_template_subprogram_part = 1683
  integer, parameter :: r_template_subprogram = 1684
  integer, parameter :: r_templated_func_subprogram = 1685
  integer, parameter :: r_templated_subr_subprogram = 1686
  integer, parameter :: r_templated_function_stmt = 1687
  integer, parameter :: r_templated_subroutine_stmt = 1688
  integer, parameter :: r_templated_subp_specification_part = 1689
  integer, parameter :: r_templated_subprogram_declaration = 1690
  integer, parameter :: r_deferred_arg_decl_stmt = 1691
  integer, parameter :: r_deferred_type_declaration_stmt = 1692
  integer, parameter :: r_deferred_type_attr = 1693
  integer, parameter :: r_deferred_const_decl_stmt = 1694
  integer, parameter :: r_deferred_const_attr_spec = 1695
  integer, parameter :: r_deferred_const_entity_decl = 1696
  integer, parameter :: r_deferred_proc_decl_stmt = 1697
  integer, parameter :: r_instantiate_stmt = 1698
  integer, parameter :: r_template_instantiate_stmt = 1699
  integer, parameter :: r_templated_subp_instantiate_stmt = 1700
  integer, parameter :: r_instantiation_arg_spec = 1701
  integer, parameter :: r_instantiation_arg = 1702
  integer, parameter :: r_requirement_construct = 1703
  integer, parameter :: r_requirement_stmt = 1704
  integer, parameter :: r_requirement_specification = 1705
  integer, parameter :: r_end_requirement_stmt = 1706
  integer, parameter :: r_require_stmt = 1707
  integer, parameter :: r_forall_header = 1708
  integer, parameter :: r_forall_triplet_spec = 1709
  integer, parameter :: r_forall_limit = 1710
  integer, parameter :: r_forall_step = 1711
  integer, parameter :: r_arithmetic_if_stmt = 1712
  integer, parameter :: r_specification_stmt = 1713
  integer, parameter :: r_proc_binding_stmt = 1714
  integer, parameter :: r_specific_binding = 1715
  integer, parameter :: r_generic_binding = 1716
  integer, parameter :: r_final_binding = 1717
  integer, parameter :: r_null_init = 1718
  integer, parameter :: r_dtio_generic_spec = 1719
  integer, parameter :: r_char_len_param_value = 1720
  integer, parameter :: r_private_sequence_stmt = 1721
  integer, parameter :: r_external_file_unit = 1722
  integer, parameter :: r_only_rename = 1723
  integer, parameter :: r_module_procedure_stmt = 1724
  integer, parameter :: r_assign_stmt = 1725
  integer, parameter :: r_assigned_goto_stmt = 1726
  integer, parameter :: r_pause_stmt = 1727
  integer, parameter :: r_executable_program = 1728
  integer, parameter :: r_script = 1729
  integer, parameter :: r_script_part = 1730
  integer, parameter :: r_inferred_declaration_stmt = 1731
  integer, parameter :: r_do_limit = 1732
  integer, parameter :: r_punch_stmt = 1733
  integer, parameter :: r_sense_light_stmt = 1734
  integer, parameter :: r_sense_stmt = 1735
  integer, parameter :: r_frequency_stmt = 1736
  integer, parameter :: r_frequency = 1737
  integer, parameter :: r_bounds_remapping = 1738
  integer, parameter :: r_automatic_stmt = 1739
  integer, parameter :: r_static_stmt = 1740
  integer, parameter :: r_old_initialization = 1741
  integer, parameter :: r_cray_pointer_stmt = 1742
  integer, parameter :: r_cray_pointer = 1743
  integer, parameter :: r_directive_stmt = 1901
  integer, parameter :: r_directive_declaration_stmt = 1902
  integer, parameter :: r_directive_construct = 1903
  integer, parameter :: r_directive_clause = 1904
  integer, parameter :: r_directive_private = 1905
end module rule_numbers

module syntax_rules
  use syntax, only: add_part, add_rule
  implicit none
  private
  public :: add_all_rules

contains

  subroutine add_all_rules()
    call add_rule(501, 4287, 'program = program-unit [ program-unit ] ...')
    call add_rule(501, 1856, 'program = executable-program')
    call add_rule(501, 2048, 'program = main-program')
    call add_rule(502, 6143, 'program-unit = main-program')
    call add_rule(502, 6143, 'program-unit = external-subprogram')
    call add_rule(502, 4351, 'program-unit = module')
    call add_rule(502, 4239, 'program-unit = submodule')
    call add_rule(502, 5119, 'program-unit = block-data')
    call add_rule(502, 6143, 'program-unit = include-stmt')
    call add_rule(502, 128, 'program-unit = script')
    call add_rule(503, 6143, 'external-subprogram = function-subprogram')
    call add_rule(503, 6143, 'external-subprogram = subroutine-subprogram')
    call add_part('specification-part = [ directive-declaration-stmt ] ... [ use-stmt ] ... [ ')
    call add_part('directive-declaration-stmt ] ... [ import-stmt ] ... [ directive-declaration-stmt ] ... [ ')
    call add_rule(504, 4125, 'implicit-part ] [ declaration-construct ] ...')
    call add_part('specification-part = [ use-stmt ] ... [ import-stmt ] ... [ default-kind-stmt ] ... [ ')
    call add_rule(504, 130, 'implicit-part ] [ declaration-construct ] ...')
    call add_rule(504, 96, 'specification-part = [ use-stmt ] ... [ implicit-part ] [ declaration-construct ] ...')
    call add_rule(504, 256, 'specification-part = [ implicit-part ] [ declaration-construct ] ...')
    call add_rule(504, 3584, 'specification-part = [ declaration-construct ] ...')
    call add_rule(505, 4607, 'implicit-part = implicit-part-stmt [ implicit-part-stmt ] ...')
    call add_rule(506, 4607, 'implicit-part-stmt = implicit-stmt')
    call add_rule(506, 4607, 'implicit-part-stmt = parameter-stmt')
    call add_rule(506, 4607, 'implicit-part-stmt = format-stmt')
    call add_rule(506, 4607, 'implicit-part-stmt = entry-stmt')
    call add_rule(507, 4231, 'declaration-construct = specification-construct')
    call add_rule(507, 4231, 'declaration-construct = data-stmt')
    call add_rule(507, 8191, 'declaration-construct = format-stmt')
    call add_rule(507, 4607, 'declaration-construct = entry-stmt')
    call add_rule(507, 6143, 'declaration-construct = stmt-function-stmt')
    call add_rule(507, 120, 'declaration-construct = derived-type-def')
    call add_rule(507, 24, 'declaration-construct = enum-def')
    call add_rule(507, 120, 'declaration-construct = interface-block')
    call add_rule(507, 376, 'declaration-construct = parameter-stmt')
    call add_rule(507, 24, 'declaration-construct = procedure-declaration-stmt')
    call add_rule(507, 8, 'declaration-construct = other-specification-stmt')
    call add_rule(507, 888, 'declaration-construct = type-declaration-stmt')
    call add_rule(507, 3952, 'declaration-construct = specification-stmt')
    call add_rule(508, 4231, 'specification-construct = derived-type-def')
    call add_rule(508, 4231, 'specification-construct = enum-def')
    call add_rule(508, 4227, 'specification-construct = enumeration-type-def')
    call add_rule(508, 4231, 'specification-construct = generic-stmt')
    call add_rule(508, 4231, 'specification-construct = interface-block')
    call add_rule(508, 4231, 'specification-construct = parameter-stmt')
    call add_rule(508, 4231, 'specification-construct = procedure-declaration-stmt')
    call add_rule(508, 4231, 'specification-construct = other-specification-stmt')
    call add_rule(508, 4231, 'specification-construct = type-declaration-stmt')
    call add_rule(508, 130, 'specification-construct = instantiate-stmt')
    call add_rule(508, 130, 'specification-construct = require-stmt')
    call add_rule(508, 130, 'specification-construct = requirement-construct')
    call add_rule(508, 130, 'specification-construct = template-construct')
    call add_rule(509, 8191, 'execution-part = executable-construct [ execution-part-construct ] ...')
    call add_rule(510, 8191, 'execution-part-construct = executable-construct')
    call add_rule(510, 8191, 'execution-part-construct = format-stmt')
    call add_rule(510, 4607, 'execution-part-construct = entry-stmt')
    call add_rule(510, 5119, 'execution-part-construct = data-stmt')
    call add_rule(510, 128, 'execution-part-construct = type-declaration-stmt')
    call add_rule(510, 128, 'execution-part-construct = instantiate-stmt')
    call add_rule(510, 3072, 'execution-part-construct = specification-stmt')
    call add_rule(511, 4239, 'internal-subprogram-part = contains-stmt [ internal-subprogram ] ...')
    call add_rule(511, 112, 'internal-subprogram-part = contains-stmt internal-subprogram [ internal-subprogram ] ...')
    call add_rule(512, 4351, 'internal-subprogram = function-subprogram')
    call add_rule(512, 4351, 'internal-subprogram = subroutine-subprogram')
    call add_rule(512, 130, 'internal-subprogram = templated-func-subprogram')
    call add_rule(512, 130, 'internal-subprogram = templated-subr-subprogram')
    call add_rule(513, 4239, 'other-specification-stmt = access-stmt')
    call add_rule(513, 4239, 'other-specification-stmt = allocatable-stmt')
    call add_rule(513, 4239, 'other-specification-stmt = asynchronous-stmt')
    call add_rule(513, 4239, 'other-specification-stmt = bind-stmt')
    call add_rule(513, 4239, 'other-specification-stmt = codimension-stmt')
    call add_rule(513, 4239, 'other-specification-stmt = contiguous-stmt')
    call add_rule(513, 4239, 'other-specification-stmt = dimension-stmt')
    call add_rule(513, 4239, 'other-specification-stmt = external-stmt')
    call add_rule(513, 4239, 'other-specification-stmt = intent-stmt')
    call add_rule(513, 4239, 'other-specification-stmt = intrinsic-stmt')
    call add_rule(513, 4239, 'other-specification-stmt = namelist-stmt')
    call add_rule(513, 4239, 'other-specification-stmt = optional-stmt')
    call add_rule(513, 4239, 'other-specification-stmt = pointer-stmt')
    call add_rule(513, 4239, 'other-specification-stmt = protected-stmt')
    call add_rule(513, 4239, 'other-specification-stmt = save-stmt')
    call add_rule(513, 4239, 'other-specification-stmt = target-stmt')
    call add_rule(513, 4239, 'other-specification-stmt = volatile-stmt')
    call add_rule(513, 4239, 'other-specification-stmt = value-stmt')
    call add_rule(513, 4239, 'other-specification-stmt = common-stmt')
    call add_rule(513, 4239, 'other-specification-stmt = equivalence-stmt')
    call add_rule(513, 4239, 'other-specification-stmt = include-stmt')
    call add_rule(513, 130, 'other-specification-stmt = protected-target-stmt')
    call add_rule(513, 8, 'other-specification-stmt = data-stmt')
    call add_rule(513, 4096, 'other-specification-stmt = automatic-stmt')
    call add_rule(513, 4096, 'other-specification-stmt = static-stmt')
    call add_rule(513, 4096, 'other-specification-stmt = cray-pointer-stmt')
    call add_rule(514, 8191, 'executable-construct = action-stmt')
    call add_rule(514, 4255, 'executable-construct = associate-construct')
    call add_rule(514, 4239, 'executable-construct = block-construct')
    call add_rule(514, 4351, 'executable-construct = case-construct')
    call add_rule(514, 4231, 'executable-construct = change-team-construct')
    call add_rule(514, 4239, 'executable-construct = critical-construct')
    call add_rule(514, 8191, 'executable-construct = do-construct')
    call add_rule(514, 4607, 'executable-construct = if-construct')
    call add_rule(514, 4231, 'executable-construct = select-rank-construct')
    call add_rule(514, 4255, 'executable-construct = select-type-construct')
    call add_rule(514, 4351, 'executable-construct = where-construct')
    call add_rule(514, 4287, 'executable-construct = forall-construct')
    call add_rule(514, 130, 'executable-construct = select-generic-rank-construct')
    call add_rule(514, 130, 'executable-construct = select-generic-type-construct')
    call add_rule(515, 4351, 'action-stmt = allocate-stmt')
    call add_rule(515, 8191, 'action-stmt = assignment-stmt')
    call add_rule(515, 8191, 'action-stmt = backspace-stmt')
    call add_rule(515, 6143, 'action-stmt = call-stmt')
    call add_rule(515, 4607, 'action-stmt = close-stmt')
    call add_rule(515, 8191, 'action-stmt = continue-stmt')
    call add_rule(515, 4351, 'action-stmt = cycle-stmt')
    call add_rule(515, 4351, 'action-stmt = deallocate-stmt')
    call add_rule(515, 8191, 'action-stmt = endfile-stmt')
    call add_rule(515, 4239, 'action-stmt = error-stop-stmt')
    call add_rule(515, 4231, 'action-stmt = event-post-stmt')
    call add_rule(515, 4231, 'action-stmt = event-wait-stmt')
    call add_rule(515, 4351, 'action-stmt = exit-stmt')
    call add_rule(515, 4231, 'action-stmt = fail-image-stmt')
    call add_rule(515, 4255, 'action-stmt = flush-stmt')
    call add_rule(515, 4231, 'action-stmt = form-team-stmt')
    call add_rule(515, 8191, 'action-stmt = goto-stmt')
    call add_rule(515, 5119, 'action-stmt = if-stmt')
    call add_rule(515, 4607, 'action-stmt = inquire-stmt')
    call add_rule(515, 4239, 'action-stmt = lock-stmt')
    call add_rule(515, 4227, 'action-stmt = notify-wait-stmt')
    call add_rule(515, 4351, 'action-stmt = nullify-stmt')
    call add_rule(515, 4607, 'action-stmt = open-stmt')
    call add_rule(515, 4351, 'action-stmt = pointer-assignment-stmt')
    call add_rule(515, 7679, 'action-stmt = print-stmt')
    call add_rule(515, 8191, 'action-stmt = read-stmt')
    call add_rule(515, 6143, 'action-stmt = return-stmt')
    call add_rule(515, 8191, 'action-stmt = rewind-stmt')
    call add_rule(515, 8191, 'action-stmt = stop-stmt')
    call add_rule(515, 4239, 'action-stmt = sync-all-stmt')
    call add_rule(515, 4239, 'action-stmt = sync-images-stmt')
    call add_rule(515, 4239, 'action-stmt = sync-memory-stmt')
    call add_rule(515, 4231, 'action-stmt = sync-team-stmt')
    call add_rule(515, 4239, 'action-stmt = unlock-stmt')
    call add_rule(515, 4255, 'action-stmt = wait-stmt')
    call add_rule(515, 4351, 'action-stmt = where-stmt')
    call add_rule(515, 8191, 'action-stmt = write-stmt')
    call add_rule(515, 8191, 'action-stmt = computed-goto-stmt')
    call add_rule(515, 4287, 'action-stmt = forall-stmt')
    call add_rule(515, 8191, 'action-stmt = include-stmt')
    call add_rule(515, 8056, 'action-stmt = arithmetic-if-stmt')
    call add_rule(515, 8000, 'action-stmt = assign-stmt')
    call add_rule(515, 8000, 'action-stmt = assigned-goto-stmt')
    call add_rule(515, 8000, 'action-stmt = pause-stmt')
    call add_rule(515, 128, 'action-stmt = inferred-declaration-stmt')
    call add_rule(515, 3072, 'action-stmt = punch-stmt')
    call add_rule(515, 3072, 'action-stmt = sense-light-stmt')
    call add_rule(515, 3072, 'action-stmt = sense-stmt')
    call add_rule(516, 4255, 'keyword = name')
    call add_rule(701, 4255, 'type-param-value = scalar-int-expr')
    call add_rule(701, 5087, 'type-param-value = *')
    call add_rule(701, 4255, 'type-param-value = :')
    call add_rule(701, 832, 'type-param-value = specification-expr')
    call add_rule(702, 4255, 'type-spec = intrinsic-type-spec')
    call add_rule(702, 4255, 'type-spec = derived-type-spec')
    call add_rule(702, 4227, 'type-spec = enum-type-spec')
    call add_rule(702, 4227, 'type-spec = enumeration-type-spec')
    call add_rule(702, 130, 'type-spec = deferred-type-name')
    call add_rule(702, 96, 'type-spec = INTEGER [ kind-selector ]')
    call add_rule(702, 96, 'type-spec = REAL [ kind-selector ]')
    call add_rule(702, 864, 'type-spec = DOUBLE PRECISION')
    call add_rule(702, 96, 'type-spec = COMPLEX [ kind-selector ]')
    call add_rule(702, 352, 'type-spec = CHARACTER [ char-selector ]')
    call add_rule(702, 96, 'type-spec = LOGICAL [ kind-selector ]')
    call add_rule(702, 96, 'type-spec = TYPE ( type-name )')
    call add_rule(702, 768, 'type-spec = INTEGER')
    call add_rule(702, 768, 'type-spec = REAL')
    call add_rule(702, 768, 'type-spec = COMPLEX')
    call add_rule(702, 768, 'type-spec = LOGICAL')
    call add_rule(704, 4255, 'declaration-type-spec = intrinsic-type-spec')
    call add_rule(704, 4239, 'declaration-type-spec = TYPE ( intrinsic-type-spec )')
    call add_rule(704, 4255, 'declaration-type-spec = TYPE ( derived-type-spec )')
    call add_rule(704, 4227, 'declaration-type-spec = TYPE ( enum-type-spec )')
    call add_rule(704, 4227, 'declaration-type-spec = TYPE ( enumeration-type-spec )')
    call add_rule(704, 4255, 'declaration-type-spec = CLASS ( derived-type-spec )')
    call add_rule(704, 4255, 'declaration-type-spec = CLASS ( * )')
    call add_rule(704, 4231, 'declaration-type-spec = TYPE ( * )')
    call add_rule(704, 4227, 'declaration-type-spec = TYPEOF ( data-ref )')
    call add_rule(704, 4227, 'declaration-type-spec = CLASSOF ( data-ref )')
    call add_rule(704, 130, 'declaration-type-spec = TYPE ( deferred-type-name )')
    call add_rule(704, 130, 'declaration-type-spec = CLASS ( deferred-type-name )')
    call add_rule(715, 4255, 'intrinsic-type-spec = integer-type-spec')
    call add_rule(715, 4255, 'intrinsic-type-spec = REAL [ kind-selector ]')
    call add_rule(715, 4255, 'intrinsic-type-spec = DOUBLE PRECISION')
    call add_rule(715, 4255, 'intrinsic-type-spec = COMPLEX [ kind-selector ]')
    call add_rule(715, 4255, 'intrinsic-type-spec = CHARACTER [ char-selector ]')
    call add_rule(715, 4255, 'intrinsic-type-spec = LOGICAL [ kind-selector ]')
    call add_rule(715, 4096, 'intrinsic-type-spec = REAL * int-literal-constant')
    call add_rule(715, 4096, 'intrinsic-type-spec = COMPLEX * int-literal-constant')
    call add_rule(715, 4096, 'intrinsic-type-spec = LOGICAL * int-literal-constant')
    call add_rule(715, 4096, 'intrinsic-type-spec = DOUBLE COMPLEX')
    call add_rule(715, 4096, 'intrinsic-type-spec = BYTE')
    call add_rule(715, 4096, 'intrinsic-type-spec = UNSIGNED [ kind-selector ]')
    call add_rule(716, 4255, 'integer-type-spec = INTEGER [ kind-selector ]')
    call add_rule(716, 4096, 'integer-type-spec = INTEGER * int-literal-constant')
    call add_rule(717, 4239, 'kind-selector = ( [ KIND = ] scalar-int-constant-expr )')
    call add_rule(717, 112, 'kind-selector = ( [ KIND = ] scalar-int-initialization-expr )')
    call add_rule(732, 4351, 'char-selector = length-selector')
    call add_rule(732, 4239, 'char-selector = ( LEN = type-param-value , KIND = scalar-int-constant-expr )')
    call add_rule(732, 4239, 'char-selector = ( type-param-value , [ KIND = ] scalar-int-constant-expr )')
    call add_rule(732, 4239, 'char-selector = ( KIND = scalar-int-constant-expr [ , LEN = type-param-value ] )')
    call add_rule(732, 80, 'char-selector = ( LEN = type-param-value , KIND = scalar-int-initialization-expr )')
    call add_rule(732, 80, 'char-selector = ( type-param-value , [ KIND = ] scalar-int-initialization-expr )')
    call add_rule(732, 80, 'char-selector = ( KIND = scalar-int-initialization-expr [ , LEN = type-param-value ] )')
    call add_rule(732, 32, 'char-selector = ( LEN = char-len-param-value , KIND = scalar-int-initialization-expr )')
    call add_rule(732, 32, 'char-selector = ( char-len-param-value , [ KIND = ] scalar-int-initialization-expr )')
    call add_rule(732, 32, 'char-selector = ( KIND = scalar-int-initialization-expr [ , LEN = char-len-param-value ] )')
    call add_rule(732, 256, 'char-selector = * char-length [ , ]')
    call add_rule(733, 4319, 'length-selector = ( [ LEN = ] type-param-value )')
    call add_rule(733, 4351, 'length-selector = * char-length')
    call add_rule(733, 32, 'length-selector = ( [ LEN = ] char-len-param-value )')
    call add_rule(734, 5087, 'char-length = ( type-param-value )')
    call add_rule(734, 4239, 'char-length = int-literal-constant')
    call add_rule(734, 880, 'char-length = scalar-int-literal-constant')
    call add_rule(734, 32, 'char-length = ( char-len-param-value )')
    call add_part('derived-type-def = derived-type-stmt [ type-param-def-stmt ] ... [ private-or-sequence ] ... [ ')
    call add_rule(737, 4255, 'component-part ] [ type-bound-procedure-part ] end-type-stmt')
    call add_part('derived-type-def = derived-type-stmt [ private-sequence-stmt ] ... component-def-stmt [ ')
    call add_rule(737, 96, 'component-def-stmt ] ... end-type-stmt')
    call add_part('derived-type-stmt = TYPE [ [ , type-attr-spec-list ] :: ] type-name [ ( type-param-name-list ) ')
    call add_rule(738, 4255, ']')
    call add_rule(738, 96, 'derived-type-stmt = TYPE [ [ , access-spec ] :: ] type-name')
    call add_rule(739, 4255, 'type-attr-spec = ABSTRACT')
    call add_rule(739, 4255, 'type-attr-spec = access-spec')
    call add_rule(739, 4255, 'type-attr-spec = BIND ( C )')
    call add_rule(739, 4255, 'type-attr-spec = EXTENDS ( parent-type-name )')
    call add_rule(739, 130, 'type-attr-spec = PURE')
    call add_rule(739, 130, 'type-attr-spec = SIMPLE')
    call add_rule(740, 4255, 'private-or-sequence = private-components-stmt')
    call add_rule(740, 4255, 'private-or-sequence = sequence-stmt')
    call add_rule(741, 4351, 'end-type-stmt = END TYPE [ type-name ]')
    call add_rule(742, 4255, 'sequence-stmt = SEQUENCE')
    call add_rule(743, 4231, 'type-param-def-stmt = integer-type-spec , type-param-attr-spec :: type-param-decl-list')
    call add_rule(743, 24, 'type-param-def-stmt = INTEGER [ kind-selector ] , type-param-attr-spec :: type-param-decl-list')
    call add_rule(744, 4239, 'type-param-decl = type-param-name [ = scalar-int-constant-expr ]')
    call add_rule(744, 16, 'type-param-decl = type-param-name [ = scalar-int-initialization-expr ]')
    call add_rule(745, 4255, 'type-param-attr-spec = KIND')
    call add_rule(745, 4255, 'type-param-attr-spec = LEN')
    call add_rule(746, 4255, 'component-part = [ component-def-stmt ] ...')
    call add_rule(747, 4255, 'component-def-stmt = data-component-def-stmt')
    call add_rule(747, 4255, 'component-def-stmt = proc-component-def-stmt')
    call add_rule(747, 96, 'component-def-stmt = type-spec [ [ , component-attr-spec-list ] :: ] component-decl-list')
    call add_part('data-component-def-stmt = declaration-type-spec [ [ , component-attr-spec-list ] :: ] ')
    call add_rule(748, 4255, 'component-decl-list')
    call add_rule(749, 4255, 'component-attr-spec = access-spec')
    call add_rule(749, 4255, 'component-attr-spec = ALLOCATABLE')
    call add_rule(749, 4239, 'component-attr-spec = CODIMENSION { coarray-spec }')
    call add_rule(749, 4239, 'component-attr-spec = CONTIGUOUS')
    call add_rule(749, 4351, 'component-attr-spec = DIMENSION ( component-array-spec )')
    call add_rule(749, 4351, 'component-attr-spec = POINTER')
    call add_rule(749, 130, 'component-attr-spec = PROTECTED_TARGET')
    call add_part('component-decl = component-name [ ( component-array-spec ) ] [ { coarray-spec } ] [ * ')
    call add_rule(750, 4239, 'char-length ] [ component-initialization ]')
    call add_part('component-decl = component-name [ ( component-array-spec ) ] [ * char-length ] [ ')
    call add_rule(750, 48, 'component-initialization ]')
    call add_rule(750, 64, 'component-decl = component-name [ ( component-array-spec ) ] [ * char-length ]')
    call add_rule(751, 4351, 'component-array-spec = explicit-shape-spec-list')
    call add_rule(751, 4351, 'component-array-spec = deferred-shape-spec-list')
    call add_part('proc-component-def-stmt = PROCEDURE ( [ proc-interface ] ) , proc-component-attr-spec-list :: ')
    call add_rule(752, 4255, 'proc-decl-list')
    call add_rule(753, 4255, 'proc-component-attr-spec = access-spec')
    call add_rule(753, 4255, 'proc-component-attr-spec = NOPASS')
    call add_rule(753, 4255, 'proc-component-attr-spec = PASS [ ( arg-name ) ]')
    call add_rule(753, 4255, 'proc-component-attr-spec = POINTER')
    call add_rule(754, 4287, 'component-initialization = = expr')
    call add_rule(754, 4287, 'component-initialization = => expr')
    call add_rule(756, 4255, 'private-components-stmt = PRIVATE')
    call add_part('type-bound-procedure-part = contains-stmt [ binding-private-stmt ] [ type-bound-proc-binding ] ')
    call add_rule(757, 4239, '...')
    call add_part('type-bound-procedure-part = contains-stmt [ binding-private-stmt ] proc-binding-stmt [ ')
    call add_rule(757, 16, 'proc-binding-stmt ] ...')
    call add_rule(758, 4255, 'binding-private-stmt = PRIVATE')
    call add_rule(759, 4239, 'type-bound-proc-binding = type-bound-procedure-stmt')
    call add_rule(759, 4239, 'type-bound-proc-binding = type-bound-generic-stmt')
    call add_rule(759, 4239, 'type-bound-proc-binding = final-procedure-stmt')
    call add_rule(760, 4239, 'type-bound-procedure-stmt = PROCEDURE [ [ , binding-attr-list ] :: ] type-bound-proc-decl-list')
    call add_part('type-bound-procedure-stmt = PROCEDURE ( interface-name ) , binding-attr-list :: ')
    call add_rule(760, 4239, 'binding-name-list')
    call add_rule(761, 4239, 'type-bound-proc-decl = binding-name [ => procedure-name ]')
    call add_rule(762, 4239, 'type-bound-generic-stmt = GENERIC [ , access-spec ] :: generic-spec => binding-name-list')
    call add_rule(763, 4255, 'binding-attr = access-spec')
    call add_rule(763, 4255, 'binding-attr = DEFERRED')
    call add_rule(763, 4255, 'binding-attr = NON_OVERRIDABLE')
    call add_rule(763, 4255, 'binding-attr = NOPASS')
    call add_rule(763, 4255, 'binding-attr = PASS [ ( arg-name ) ]')
    call add_rule(764, 4239, 'final-procedure-stmt = FINAL [ :: ] final-subroutine-name-list')
    call add_rule(765, 4255, 'derived-type-spec = type-name [ ( type-param-spec-list ) ]')
    call add_rule(766, 4255, 'type-param-spec = [ keyword = ] type-param-value')
    call add_rule(770, 4255, 'enum-def = enum-def-stmt enumerator-def-stmt [ enumerator-def-stmt ] ... end-enum-stmt')
    call add_rule(771, 4097, 'enum-def-stmt = ENUM , BIND ( C ) [ :: enum-type-name ]')
    call add_rule(771, 130, 'enum-def-stmt = ENUM [ kind-selector ] , BIND ( C ) [ :: enum-type-name ]')
    call add_rule(771, 130, 'enum-def-stmt = ENUM [ kind-selector ] , BIND ( C ) , access-spec :: enum-type-name')
    call add_rule(771, 130, 'enum-def-stmt = ENUM [ kind-selector ] , access-spec , BIND ( C ) :: enum-type-name')
    call add_rule(771, 28, 'enum-def-stmt = ENUM , BIND ( C )')
    call add_rule(772, 4125, 'enumerator-def-stmt = ENUMERATOR [ :: ] enumerator-list')
    call add_rule(772, 130, 'enumerator-def-stmt = ENUMERATOR [ [ , access-spec ] :: ] enumerator-list')
    call add_rule(773, 4239, 'enumerator = named-constant [ = scalar-int-constant-expr ]')
    call add_rule(773, 130, 'enumerator = named-constant [ = boz-literal-constant ]')
    call add_rule(773, 16, 'enumerator = named-constant [ = scalar-int-initialization-expr ]')
    call add_rule(774, 4255, 'end-enum-stmt = END ENUM')
    call add_rule(775, 4227, 'enum-type-spec = enum-type-name')
    call add_part('enumeration-type-def = enumeration-type-stmt enumeration-enumerator-stmt [ ')
    call add_rule(777, 4227, 'enumeration-enumerator-stmt ] ... end-enumeration-type-stmt')
    call add_rule(778, 4227, 'enumeration-type-stmt = ENUMERATION TYPE [ [ , access-spec ] :: ] enumeration-type-name')
    call add_rule(780, 4097, 'enumeration-enumerator-stmt = ENUMERATOR [ :: ] enumerator-name-list')
    call add_rule(780, 130, 'enumeration-enumerator-stmt = ENUMERATOR [ [ , access-spec ] :: ] enumerator-name-list')
    call add_rule(781, 4227, 'end-enumeration-type-stmt = END ENUMERATION TYPE [ enumeration-type-name ]')
    call add_rule(782, 4227, 'enumeration-type-spec = enumeration-type-name')
    call add_rule(801, 4255, 'type-declaration-stmt = declaration-type-spec [ [ , attr-spec ] ... :: ] entity-decl-list')
    call add_rule(801, 5119, 'type-declaration-stmt = CHARACTER * char-length , entity-decl-list')
    call add_rule(801, 130, 'type-declaration-stmt = generic-type-spec [ [ , attr-spec ] ... :: ] entity-decl-list')
    call add_rule(801, 96, 'type-declaration-stmt = type-spec [ [ , attr-spec ] ... :: ] entity-decl-list')
    call add_rule(801, 768, 'type-declaration-stmt = type-spec entity-decl-list')
    call add_rule(802, 4351, 'attr-spec = access-spec')
    call add_rule(802, 4351, 'attr-spec = ALLOCATABLE')
    call add_rule(802, 4255, 'attr-spec = ASYNCHRONOUS')
    call add_rule(802, 4239, 'attr-spec = CODIMENSION { coarray-spec }')
    call add_rule(802, 4239, 'attr-spec = CONTIGUOUS')
    call add_rule(802, 4351, 'attr-spec = DIMENSION ( array-spec )')
    call add_rule(802, 4351, 'attr-spec = EXTERNAL')
    call add_rule(802, 4351, 'attr-spec = INTENT ( intent-spec )')
    call add_rule(802, 4351, 'attr-spec = INTRINSIC')
    call add_rule(802, 4255, 'attr-spec = language-binding-spec')
    call add_rule(802, 4351, 'attr-spec = OPTIONAL')
    call add_rule(802, 4351, 'attr-spec = PARAMETER')
    call add_rule(802, 4351, 'attr-spec = POINTER')
    call add_rule(802, 4255, 'attr-spec = PROTECTED')
    call add_rule(802, 4227, 'attr-spec = rank-clause')
    call add_rule(802, 4351, 'attr-spec = SAVE')
    call add_rule(802, 4351, 'attr-spec = TARGET')
    call add_rule(802, 4255, 'attr-spec = VALUE')
    call add_rule(802, 4255, 'attr-spec = VOLATILE')
    call add_rule(802, 130, 'attr-spec = PROTECTED_TARGET')
    call add_rule(802, 4096, 'attr-spec = AUTOMATIC')
    call add_rule(802, 4096, 'attr-spec = STATIC')
    call add_part('entity-decl = object-name [ ( array-spec ) ] [ { coarray-spec } ] [ * char-length ] [ ')
    call add_rule(803, 4239, 'initialization ]')
    call add_rule(803, 4351, 'entity-decl = function-name [ * char-length ]')
    call add_rule(803, 48, 'entity-decl = object-name [ ( array-spec ) ] [ * char-length ] [ initialization ]')
    call add_rule(803, 64, 'entity-decl = object-name [ ( array-spec ) ] [ * char-length ] [ = initialization-expr ]')
    call add_rule(803, 768, 'entity-decl = object-name [ ( array-spec ) ] [ * char-length ]')
    call add_rule(803, 4096, 'entity-decl = object-name [ ( array-spec ) ] [ * char-length ] old-initialization')
    call add_rule(805, 4287, 'initialization = = expr')
    call add_rule(805, 4287, 'initialization = => expr')
    call add_rule(807, 4351, 'access-spec = PUBLIC')
    call add_rule(807, 4351, 'access-spec = PRIVATE')
    call add_rule(808, 4109, 'language-binding-spec = BIND ( C [ , NAME = scalar-default-char-constant-expr ] )')
    call add_rule(808, 130, 'language-binding-spec = BIND ( C [ , NAME = scalar-system-char-constant-expr ] )')
    call add_rule(808, 16, 'language-binding-spec = BIND ( C [ , NAME = scalar-char-initialization-expr ] )')
    call add_rule(809, 4239, 'coarray-spec = deferred-coshape-spec-list')
    call add_rule(809, 4239, 'coarray-spec = explicit-coshape-spec')
    call add_rule(810, 4239, 'deferred-coshape-spec = :')
    call add_rule(811, 4239, 'explicit-coshape-spec = [ [ lower-cobound : ] upper-cobound , ] ... [ lower-cobound : ] *')
    call add_rule(812, 4239, 'lower-cobound = specification-expr')
    call add_rule(813, 4239, 'upper-cobound = specification-expr')
    call add_rule(814, 5119, 'array-spec = explicit-shape-spec-list')
    call add_rule(814, 4227, 'array-spec = explicit-shape-bounds-spec')
    call add_rule(814, 4351, 'array-spec = assumed-shape-spec-list')
    call add_rule(814, 4227, 'array-spec = assumed-shape-bounds-spec')
    call add_rule(814, 4351, 'array-spec = deferred-shape-spec-list')
    call add_rule(814, 4607, 'array-spec = assumed-size-spec')
    call add_rule(814, 4231, 'array-spec = implied-shape-spec')
    call add_rule(814, 4231, 'array-spec = implied-shape-or-assumed-size-spec')
    call add_rule(814, 4231, 'array-spec = assumed-rank-spec')
    call add_rule(814, 130, 'array-spec = implied-rank-spec')
    call add_rule(814, 8, 'array-spec = implied-shape-spec-list')
    call add_rule(814, 3072, 'array-spec = int-literal-constant [ , int-literal-constant [ , int-literal-constant ] ]')
    call add_rule(815, 4607, 'explicit-shape-spec = [ lower-bound : ] upper-bound')
    call add_rule(815, 512, 'explicit-shape-spec = upper-bound')
    call add_rule(816, 4607, 'lower-bound = specification-expr')
    call add_rule(817, 4607, 'upper-bound = specification-expr')
    call add_rule(817, 512, 'upper-bound = do-limit')
    call add_rule(818, 4227, 'explicit-shape-bounds-spec = [ explicit-bounds-expr : ] explicit-bounds-expr')
    call add_rule(818, 4227, 'explicit-shape-bounds-spec = lower-bound : explicit-bounds-expr')
    call add_rule(818, 4227, 'explicit-shape-bounds-spec = explicit-bounds-expr : upper-bound')
    call add_rule(820, 4351, 'assumed-shape-spec = [ lower-bound ] :')
    call add_rule(821, 4227, 'assumed-shape-bounds-spec = explicit-bounds-expr :')
    call add_rule(822, 4351, 'deferred-shape-spec = :')
    call add_rule(823, 4231, 'assumed-implied-spec = [ lower-bound : ] *')
    call add_rule(824, 4231, 'assumed-size-spec = explicit-shape-spec-list , assumed-implied-spec')
    call add_rule(824, 8, 'assumed-size-spec = [ explicit-shape-spec , ] ... [ lower-bound : ] *')
    call add_rule(824, 368, 'assumed-size-spec = [ explicit-shape-spec-list , ] [ lower-bound : ] *')
    call add_rule(826, 4231, 'implied-shape-or-assumed-size-spec = assumed-implied-spec')
    call add_rule(827, 4231, 'implied-shape-spec = assumed-implied-spec , assumed-implied-spec-list')
    call add_rule(827, 8, 'implied-shape-spec = [ lower-bound : ] *')
    call add_rule(828, 4231, 'assumed-rank-spec = ..')
    call add_rule(830, 4351, 'intent-spec = IN')
    call add_rule(830, 4351, 'intent-spec = OUT')
    call add_rule(830, 4351, 'intent-spec = INOUT')
    call add_rule(830, 4351, 'intent-spec = IN OUT')
    call add_rule(831, 4097, 'rank-clause = RANK ( scalar-int-constant-expr )')
    call add_rule(831, 130, 'rank-clause = RANK ( rank-spec-list )')
    call add_rule(834, 4351, 'access-stmt = access-spec [ [ :: ] access-id-list ]')
    call add_rule(835, 4351, 'access-id = access-name')
    call add_rule(835, 4351, 'access-id = generic-spec')
    call add_rule(836, 4239, 'allocatable-stmt = ALLOCATABLE [ :: ] allocatable-decl-list')
    call add_part('allocatable-stmt = ALLOCATABLE [ :: ] object-name [ ( deferred-shape-spec-list ) ] [ , ')
    call add_rule(836, 16, 'object-name [ ( deferred-shape-spec-list ) ] ] ...')
    call add_part('allocatable-stmt = ALLOCATABLE [ :: ] array-name [ ( deferred-shape-spec-list ) ] [ , ')
    call add_rule(836, 96, 'array-name [ ( deferred-shape-spec-list ) ] ] ...')
    call add_rule(837, 4239, 'allocatable-decl = object-name [ ( array-spec ) ] [ { coarray-spec } ]')
    call add_rule(838, 4255, 'asynchronous-stmt = ASYNCHRONOUS [ :: ] object-name-list')
    call add_rule(839, 4255, 'bind-stmt = language-binding-spec [ :: ] bind-entity-list')
    call add_rule(840, 4255, 'bind-entity = entity-name')
    call add_rule(840, 4255, 'bind-entity = / common-block-name /')
    call add_rule(841, 4239, 'codimension-stmt = CODIMENSION [ :: ] codimension-decl-list')
    call add_rule(842, 4239, 'codimension-decl = coarray-name { coarray-spec }')
    call add_rule(843, 4239, 'contiguous-stmt = CONTIGUOUS [ :: ] object-name-list')
    call add_rule(844, 4607, 'data-stmt = DATA data-stmt-set [ [ , ] data-stmt-set ] ...')
    call add_rule(844, 512, 'data-stmt = DATA data-stmt-set [ , data-stmt-set ] ...')
    call add_rule(845, 5119, 'data-stmt-set = data-stmt-object-list / data-stmt-value-list /')
    call add_rule(846, 5119, 'data-stmt-object = variable')
    call add_rule(846, 4607, 'data-stmt-object = data-implied-do')
    call add_part('data-implied-do = ( data-i-do-object-list , [ integer-type-spec :: ] data-i-do-variable = ')
    call add_rule(847, 4231, 'scalar-int-constant-expr , scalar-int-constant-expr [ , scalar-int-constant-expr ] )')
    call add_part('data-implied-do = ( data-i-do-object-list , data-i-do-variable = scalar-int-constant-expr , ')
    call add_rule(847, 8, 'scalar-int-constant-expr [ , scalar-int-constant-expr ] )')
    call add_part('data-implied-do = ( data-i-do-object-list , data-i-do-variable = scalar-int-expr , ')
    call add_rule(847, 368, 'scalar-int-expr [ , scalar-int-expr ] )')
    call add_rule(848, 4607, 'data-i-do-object = variable')
    call add_rule(848, 4607, 'data-i-do-object = data-implied-do')
    call add_rule(850, 5119, 'data-stmt-value = data-value [ * data-value ]')
    call add_rule(855, 4351, 'dimension-stmt = DIMENSION [ :: ] array-name ( array-spec ) [ , array-name ( array-spec ) ] ...')
    call add_rule(855, 3840, 'dimension-stmt = DIMENSION array-name ( array-spec ) [ , array-name ( array-spec ) ] ...')
    call add_rule(856, 4351, 'intent-stmt = INTENT ( intent-spec ) [ :: ] dummy-arg-name-list')
    call add_rule(857, 4351, 'optional-stmt = OPTIONAL [ :: ] dummy-arg-name-list')
    call add_rule(858, 4607, 'parameter-stmt = PARAMETER ( named-constant-def-list )')
    call add_rule(858, 4096, 'parameter-stmt = PARAMETER named-constant-def-list')
    call add_rule(859, 4239, 'named-constant-def = named-constant = constant-expr')
    call add_rule(859, 368, 'named-constant-def = named-constant = initialization-expr')
    call add_rule(860, 4255, 'pointer-stmt = POINTER [ :: ] pointer-decl-list')
    call add_part('pointer-stmt = POINTER [ :: ] object-name [ ( deferred-shape-spec-list ) ] [ , object-name [ ( ')
    call add_rule(860, 96, 'deferred-shape-spec-list ) ] ] ...')
    call add_rule(861, 4255, 'pointer-decl = object-name [ ( deferred-shape-spec-list ) ]')
    call add_rule(861, 4227, 'pointer-decl = procptr-entity-name')
    call add_rule(861, 28, 'pointer-decl = proc-entity-name')
    call add_rule(862, 4255, 'protected-stmt = PROTECTED [ :: ] entity-name-list')
    call add_rule(864, 4351, 'save-stmt = SAVE [ [ :: ] saved-entity-list ]')
    call add_rule(864, 256, 'save-stmt = SAVE [ saved-entity-list ]')
    call add_rule(865, 4607, 'saved-entity = object-name')
    call add_rule(865, 4255, 'saved-entity = proc-pointer-name')
    call add_rule(865, 4607, 'saved-entity = / common-block-name /')
    call add_rule(867, 4239, 'target-stmt = TARGET [ :: ] target-decl-list')
    call add_part('target-stmt = TARGET [ :: ] object-name [ ( array-spec ) ] [ , object-name [ ( array-spec ) ] ')
    call add_rule(867, 112, '] ...')
    call add_rule(868, 4239, 'target-decl = object-name [ ( array-spec ) ] [ { coarray-spec } ]')
    call add_rule(869, 4255, 'value-stmt = VALUE [ :: ] dummy-arg-name-list')
    call add_rule(870, 4255, 'volatile-stmt = VOLATILE [ :: ] object-name-list')
    call add_rule(874, 4607, 'implicit-stmt = IMPLICIT implicit-spec-list')
    call add_rule(874, 4231, 'implicit-stmt = IMPLICIT NONE [ ( [ implicit-none-spec-list ] ) ]')
    call add_rule(874, 120, 'implicit-stmt = IMPLICIT NONE')
    call add_rule(875, 4255, 'implicit-spec = declaration-type-spec ( letter-spec-list )')
    call add_rule(875, 4607, 'implicit-spec = INTEGER ( letter-spec-list )')
    call add_rule(875, 4607, 'implicit-spec = REAL ( letter-spec-list )')
    call add_rule(875, 4607, 'implicit-spec = COMPLEX ( letter-spec-list )')
    call add_rule(875, 4607, 'implicit-spec = LOGICAL ( letter-spec-list )')
    call add_rule(875, 4607, 'implicit-spec = CHARACTER ( letter-spec-list )')
    call add_rule(875, 4607, 'implicit-spec = TYPE ( type-name ) ( letter-spec-list )')
    call add_rule(875, 352, 'implicit-spec = type-spec ( letter-spec-list )')
    call add_rule(876, 4607, 'letter-spec = letter-name [ - letter-name ]')
    call add_rule(877, 4231, 'implicit-none-spec = EXTERNAL')
    call add_rule(877, 4231, 'implicit-none-spec = TYPE')
    call add_rule(878, 4255, 'import-stmt = IMPORT [ [ :: ] import-name-list ]')
    call add_rule(878, 4231, 'import-stmt = IMPORT , ONLY : import-name-list')
    call add_rule(878, 4231, 'import-stmt = IMPORT , NONE')
    call add_rule(878, 4231, 'import-stmt = IMPORT , ALL')
    call add_part('namelist-stmt = NAMELIST / namelist-group-name / namelist-group-object-list [ [ , ] / ')
    call add_rule(879, 4221, 'namelist-group-name / namelist-group-object-list ] ...')
    call add_part('namelist-stmt = NAMELIST / namelist-group-name / namelist-group-object-list [ [ , ] / ')
    call add_rule(879, 130, 'namelist-group-name / namelist-group-object-list ]')
    call add_rule(880, 4351, 'namelist-group-object = variable-name')
    call add_rule(881, 8191, 'equivalence-stmt = EQUIVALENCE equivalence-set-list')
    call add_rule(882, 8191, 'equivalence-set = ( equivalence-object , equivalence-object-list )')
    call add_rule(883, 8191, 'equivalence-object = object-variable')
    call add_part('common-stmt = COMMON [ / [ common-block-name ] / ] common-block-object-list [ [ , ] / [ ')
    call add_rule(884, 4607, 'common-block-name ] / common-block-object-list ] ...')
    call add_part('common-stmt = COMMON [ / [ common-block-name ] / ] common-block-object-list [ / [ ')
    call add_rule(884, 512, 'common-block-name ] / common-block-object-list ] ...')
    call add_rule(884, 1024, 'common-stmt = COMMON common-block-object-list')
    call add_rule(885, 4239, 'common-block-object = variable-name [ ( array-spec ) ]')
    call add_rule(885, 880, 'common-block-object = variable-name [ ( explicit-shape-spec-list ) ]')
    call add_rule(885, 16, 'common-block-object = proc-pointer-name')
    call add_rule(885, 1024, 'common-block-object = variable-name')
    call add_rule(911, 4351, 'data-ref = part-ref [ % part-ref ] ...')
    call add_rule(912, 4239, 'part-ref = part-name [ ( section-subscript-list ) ] [ image-selector ]')
    call add_rule(912, 112, 'part-ref = part-name [ ( section-subscript-list ) ]')
    call add_rule(913, 4351, 'structure-component = data-ref')
    call add_rule(920, 4351, 'subscript = scalar-int-expr')
    call add_rule(921, 4227, 'multiple-subscript = @ int-expr')
    call add_rule(922, 4351, 'section-subscript = subscript')
    call add_rule(922, 4227, 'section-subscript = multiple-subscript')
    call add_rule(922, 4351, 'section-subscript = subscript-triplet')
    call add_rule(922, 4227, 'section-subscript = multiple-subscript-triplet')
    call add_rule(922, 4351, 'section-subscript = vector-subscript')
    call add_rule(923, 4351, 'subscript-triplet = [ subscript ] : [ subscript ] [ : stride ]')
    call add_rule(924, 4227, 'multiple-subscript-triplet = @ [ int-expr ] : [ int-expr ] [ : int-expr ]')
    call add_rule(925, 4351, 'stride = scalar-int-expr')
    call add_rule(926, 4351, 'vector-subscript = int-expr')
    call add_rule(927, 4231, 'image-selector = { cosubscript-list [ , image-selector-spec-list ] }')
    call add_rule(927, 8, 'image-selector = { cosubscript-list }')
    call add_rule(928, 4239, 'cosubscript = scalar-int-expr')
    call add_rule(929, 4227, 'image-selector-spec = NOTIFY = notify-variable')
    call add_rule(929, 4231, 'image-selector-spec = STAT = stat-variable')
    call add_rule(929, 4231, 'image-selector-spec = TEAM = team-value')
    call add_rule(929, 4231, 'image-selector-spec = TEAM_NUMBER = scalar-int-expr')
    call add_rule(930, 4255, 'allocate-stmt = ALLOCATE ( [ type-spec :: ] allocation-list [ , alloc-opt-list ] )')
    call add_rule(930, 96, 'allocate-stmt = ALLOCATE ( allocation-list [ , STAT = stat-variable ] )')
    call add_rule(931, 4255, 'alloc-opt = ERRMSG = errmsg-variable')
    call add_rule(931, 4239, 'alloc-opt = MOLD = source-expr')
    call add_rule(931, 4255, 'alloc-opt = SOURCE = source-expr')
    call add_rule(931, 4255, 'alloc-opt = STAT = stat-variable')
    call add_rule(934, 4351, 'allocation = allocate-object-variable')
    call add_rule(935, 4351, 'allocate-object = allocate-object-variable')
    call add_rule(943, 4351, 'nullify-stmt = NULLIFY ( pointer-object-list )')
    call add_rule(944, 4351, 'pointer-object = variable-name')
    call add_rule(944, 4351, 'pointer-object = structure-component')
    call add_rule(944, 4255, 'pointer-object = proc-pointer-name')
    call add_rule(945, 4255, 'deallocate-stmt = DEALLOCATE ( allocate-object-list [ , dealloc-opt-list ] )')
    call add_rule(945, 96, 'deallocate-stmt = DEALLOCATE ( allocate-object-list [ , STAT = stat-variable ] )')
    call add_rule(946, 4255, 'dealloc-opt = STAT = stat-variable')
    call add_rule(946, 4255, 'dealloc-opt = ERRMSG = errmsg-variable')
    call add_rule(1033, 8191, 'assignment-stmt = variable = expr')
    call add_rule(1034, 4351, 'pointer-assignment-stmt = data-pointer-object-variable => data-target-expr')
    call add_rule(1042, 4287, 'where-stmt = WHERE ( mask-expr ) where-assignment-stmt')
    call add_rule(1042, 64, 'where-stmt = WHERE ( mask-expr ) assignment-stmt')
    call add_part('where-construct = where-construct-stmt [ where-body-construct ] ... [ masked-elsewhere-stmt [ ')
    call add_rule(1043, 4287, 'where-body-construct ] ... ] ... [ elsewhere-stmt [ where-body-construct ] ... ] end-where-stmt')
    call add_part('where-construct = where-construct-stmt [ assignment-stmt ] ... [ elsewhere-stmt [ ')
    call add_rule(1043, 64, 'assignment-stmt ] ... ] end-where-stmt')
    call add_rule(1044, 4287, 'where-construct-stmt = [ where-construct-name : ] WHERE ( mask-expr )')
    call add_rule(1044, 64, 'where-construct-stmt = WHERE ( mask-expr )')
    call add_rule(1045, 4287, 'where-body-construct = where-assignment-stmt')
    call add_rule(1045, 4287, 'where-body-construct = where-stmt')
    call add_rule(1045, 4287, 'where-body-construct = where-construct')
    call add_rule(1046, 4287, 'where-assignment-stmt = assignment-stmt')
    call add_rule(1048, 4287, 'masked-elsewhere-stmt = ELSEWHERE ( mask-expr ) [ where-construct-name ]')
    call add_rule(1048, 4287, 'masked-elsewhere-stmt = ELSE WHERE ( mask-expr ) [ where-construct-name ]')
    call add_rule(1049, 4287, 'elsewhere-stmt = ELSEWHERE [ where-construct-name ]')
    call add_rule(1049, 4351, 'elsewhere-stmt = ELSE WHERE [ where-construct-name ]')
    call add_rule(1049, 64, 'elsewhere-stmt = ELSEWHERE')
    call add_rule(1050, 4287, 'end-where-stmt = END WHERE [ where-construct-name ]')
    call add_rule(1050, 64, 'end-where-stmt = END WHERE')
    call add_rule(1051, 4287, 'forall-construct = forall-construct-stmt [ forall-body-construct ] ... end-forall-stmt')
    call add_rule(1052, 4231, 'forall-construct-stmt = [ forall-construct-name : ] FORALL concurrent-header')
    call add_rule(1052, 56, 'forall-construct-stmt = [ forall-construct-name : ] FORALL forall-header')
    call add_rule(1053, 4287, 'forall-body-construct = forall-assignment-stmt')
    call add_rule(1053, 4287, 'forall-body-construct = where-stmt')
    call add_rule(1053, 4287, 'forall-body-construct = where-construct')
    call add_rule(1053, 4287, 'forall-body-construct = forall-construct')
    call add_rule(1053, 4287, 'forall-body-construct = forall-stmt')
    call add_rule(1054, 4287, 'forall-assignment-stmt = assignment-stmt')
    call add_rule(1054, 4287, 'forall-assignment-stmt = pointer-assignment-stmt')
    call add_rule(1055, 4287, 'end-forall-stmt = END FORALL [ forall-construct-name ]')
    call add_rule(1056, 4231, 'forall-stmt = FORALL concurrent-header forall-assignment-stmt')
    call add_rule(1056, 56, 'forall-stmt = FORALL forall-header forall-assignment-stmt')
    call add_rule(1101, 4607, 'block = [ execution-part-construct ] ...')
    call add_rule(1102, 4255, 'associate-construct = associate-stmt block end-associate-stmt')
    call add_rule(1103, 4255, 'associate-stmt = [ associate-construct-name : ] ASSOCIATE ( association-list )')
    call add_rule(1104, 4255, 'association = associate-name => selector')
    call add_rule(1104, 4096, 'association = associate-name ( bounds-remapping-list ) => selector')
    call add_rule(1105, 4255, 'selector = expr')
    call add_rule(1106, 4255, 'end-associate-stmt = END ASSOCIATE [ associate-construct-name ]')
    call add_rule(1107, 4231, 'block-construct = block-stmt [ block-specification-part ] block end-block-stmt')
    call add_rule(1107, 8, 'block-construct = block-stmt [ specification-part ] block end-block-stmt')
    call add_rule(1108, 4239, 'block-stmt = [ block-construct-name : ] BLOCK')
    call add_rule(1109, 4231, 'block-specification-part = [ use-stmt ] ... [ import-stmt ] ... [ declaration-construct ] ...')
    call add_rule(1110, 4239, 'end-block-stmt = END BLOCK [ block-construct-name ]')
    call add_rule(1111, 4231, 'change-team-construct = change-team-stmt block end-change-team-stmt')
    call add_part('change-team-stmt = [ team-construct-name : ] CHANGE TEAM ( team-value [ , ')
    call add_rule(1112, 4231, 'coarray-association-list ] [ , sync-stat-list ] )')
    call add_rule(1113, 4231, 'coarray-association = codimension-decl => selector')
    call add_rule(1114, 4231, 'end-change-team-stmt = END TEAM [ ( [ sync-stat-list ] ) ] [ team-construct-name ]')
    call add_rule(1115, 4231, 'team-value = expr')
    call add_rule(1116, 4239, 'critical-construct = critical-stmt block end-critical-stmt')
    call add_rule(1117, 4231, 'critical-stmt = [ critical-construct-name : ] CRITICAL [ ( [ sync-stat-list ] ) ]')
    call add_rule(1117, 8, 'critical-stmt = [ critical-construct-name : ] CRITICAL')
    call add_rule(1118, 4239, 'end-critical-stmt = END CRITICAL [ critical-construct-name ]')
    call add_rule(1119, 4351, 'do-construct = nonlabel-do-stmt block end-do-stmt')
    call add_rule(1119, 135, 'do-construct = label-do-stmt closed-block')
    call add_rule(1119, 8056, 'do-construct = label-do-stmt labelled-block')
    call add_rule(1121, 4351, 'label-do-stmt = [ do-construct-name : ] DO label [ loop-control ]')
    call add_rule(1121, 3840, 'label-do-stmt = DO label loop-control')
    call add_rule(1122, 4351, 'nonlabel-do-stmt = [ do-construct-name : ] DO [ loop-control ]')
    call add_rule(1123, 4287, 'loop-control = [ , ] do-variable = scalar-int-expr , scalar-int-expr [ , scalar-int-expr ]')
    call add_rule(1123, 4351, 'loop-control = [ , ] WHILE ( scalar-logical-expr )')
    call add_rule(1123, 4231, 'loop-control = [ , ] CONCURRENT concurrent-header concurrent-locality')
    call add_rule(1123, 8, 'loop-control = [ , ] CONCURRENT forall-header')
    call add_part('loop-control = [ , ] do-variable = scalar-numeric-expr , scalar-numeric-expr [ , ')
    call add_rule(1123, 320, 'scalar-numeric-expr ]')
    call add_rule(1123, 3584, 'loop-control = do-variable = do-limit , do-limit [ , do-limit ]')
    call add_rule(1125, 4231, 'concurrent-header = ( [ integer-type-spec :: ] concurrent-control-list [ , scalar-mask-expr ] )')
    call add_rule(1126, 4231, 'concurrent-control = index-name = concurrent-limit : concurrent-limit [ : concurrent-step ]')
    call add_rule(1127, 4231, 'concurrent-limit = scalar-int-expr')
    call add_rule(1128, 4231, 'concurrent-step = scalar-int-expr')
    call add_rule(1129, 4231, 'concurrent-locality = [ locality-spec ] ...')
    call add_rule(1130, 4231, 'locality-spec = LOCAL ( variable-name-list )')
    call add_rule(1130, 4231, 'locality-spec = LOCAL_INIT ( variable-name-list )')
    call add_rule(1130, 4227, 'locality-spec = REDUCE ( reduce-operation : variable-name-list )')
    call add_rule(1130, 4231, 'locality-spec = SHARED ( variable-name-list )')
    call add_rule(1130, 4231, 'locality-spec = DEFAULT ( NONE )')
    call add_rule(1131, 4227, 'reduce-operation = operator-symbol')
    call add_rule(1131, 4227, 'reduce-operation = function-reduction-name')
    call add_rule(1134, 4351, 'end-do-stmt = END DO [ do-construct-name ]')
    call add_rule(1135, 4351, 'cycle-stmt = CYCLE [ do-construct-name ]')
    call add_rule(1136, 4607, 'if-construct = if-then-stmt block [ else-if-stmt block ] ... [ else-stmt block ] end-if-stmt')
    call add_rule(1137, 4351, 'if-then-stmt = [ if-construct-name : ] IF ( scalar-logical-expr ) THEN')
    call add_rule(1137, 256, 'if-then-stmt = IF ( scalar-logical-expr ) THEN')
    call add_rule(1138, 4351, 'else-if-stmt = ELSE IF ( scalar-logical-expr ) THEN [ if-construct-name ]')
    call add_rule(1138, 256, 'else-if-stmt = ELSE IF ( scalar-logical-expr ) THEN')
    call add_rule(1139, 4351, 'else-stmt = ELSE [ if-construct-name ]')
    call add_rule(1139, 256, 'else-stmt = ELSE')
    call add_rule(1140, 4351, 'end-if-stmt = END IF [ if-construct-name ]')
    call add_rule(1140, 256, 'end-if-stmt = END IF')
    call add_rule(1141, 5119, 'if-stmt = IF ( scalar-logical-expr ) action-stmt')
    call add_rule(1142, 4351, 'case-construct = select-case-stmt [ case-stmt block ] ... end-select-stmt')
    call add_rule(1143, 4351, 'select-case-stmt = [ case-construct-name : ] SELECT CASE ( case-expr )')
    call add_rule(1144, 4351, 'case-stmt = CASE case-selector [ case-construct-name ]')
    call add_rule(1145, 4351, 'end-select-stmt = END SELECT [ case-construct-name ]')
    call add_rule(1147, 4351, 'case-selector = ( case-value-range-list )')
    call add_rule(1147, 4351, 'case-selector = DEFAULT')
    call add_rule(1148, 4351, 'case-value-range = case-value')
    call add_rule(1148, 4351, 'case-value-range = case-value :')
    call add_rule(1148, 4351, 'case-value-range = : case-value')
    call add_rule(1148, 4351, 'case-value-range = case-value : case-value')
    call add_rule(1149, 4239, 'case-value = scalar-constant-expr')
    call add_rule(1149, 112, 'case-value = scalar-int-initialization-expr')
    call add_rule(1149, 112, 'case-value = scalar-char-initialization-expr')
    call add_rule(1149, 112, 'case-value = scalar-logical-initialization-expr')
    call add_part('select-rank-construct = select-rank-stmt [ select-rank-case-stmt block ] ... ')
    call add_rule(1160, 4231, 'end-select-rank-stmt')
    call add_rule(1161, 4231, 'select-rank-stmt = [ select-construct-name : ] SELECT RANK ( [ associate-name => ] selector )')
    call add_rule(1162, 4231, 'select-rank-case-stmt = RANK ( scalar-int-constant-expr ) [ select-construct-name ]')
    call add_rule(1162, 4231, 'select-rank-case-stmt = RANK ( * ) [ select-construct-name ]')
    call add_rule(1162, 4231, 'select-rank-case-stmt = RANK DEFAULT [ select-construct-name ]')
    call add_rule(1163, 4231, 'end-select-rank-stmt = END SELECT [ select-construct-name ]')
    call add_rule(1164, 4255, 'select-type-construct = select-type-stmt [ type-guard-stmt block ] ... end-select-type-stmt')
    call add_rule(1165, 4255, 'select-type-stmt = [ select-construct-name : ] SELECT TYPE ( [ associate-name => ] selector )')
    call add_rule(1166, 4255, 'type-guard-stmt = TYPE IS ( type-spec ) [ select-construct-name ]')
    call add_rule(1166, 4239, 'type-guard-stmt = CLASS IS ( derived-type-spec ) [ select-construct-name ]')
    call add_rule(1166, 4255, 'type-guard-stmt = CLASS DEFAULT [ select-construct-name ]')
    call add_rule(1166, 130, 'type-guard-stmt = CLASS IS ( deferred-type-name ) [ select-construct-name ]')
    call add_rule(1166, 16, 'type-guard-stmt = CLASS IS ( type-spec ) [ select-construct-name ]')
    call add_rule(1167, 4255, 'end-select-type-stmt = END SELECT [ select-construct-name ]')
    call add_rule(1168, 4239, 'exit-stmt = EXIT [ construct-name ]')
    call add_rule(1168, 112, 'exit-stmt = EXIT [ do-construct-name ]')
    call add_rule(1169, 8191, 'goto-stmt = GO TO label')
    call add_rule(1170, 4607, 'computed-goto-stmt = GO TO ( label-list ) [ , ] scalar-int-expr')
    call add_rule(1170, 3584, 'computed-goto-stmt = GO TO ( label-list ) , scalar-int-variable')
    call add_rule(1171, 8191, 'continue-stmt = CONTINUE')
    call add_rule(1172, 4231, 'stop-stmt = STOP [ stop-code ] [ , QUIET = scalar-logical-expr ]')
    call add_rule(1172, 3960, 'stop-stmt = STOP [ stop-code ]')
    call add_rule(1173, 4231, 'error-stop-stmt = ERROR STOP [ stop-code ] [ , QUIET = scalar-logical-expr ]')
    call add_rule(1173, 8, 'error-stop-stmt = ERROR STOP [ stop-code ]')
    call add_rule(1174, 8191, 'stop-code = expr')
    call add_rule(1175, 4231, 'fail-image-stmt = FAIL IMAGE')
    call add_rule(1176, 4227, 'notify-wait-stmt = NOTIFY WAIT ( notify-variable [ , event-wait-spec-list ] )')
    call add_rule(1178, 4239, 'sync-all-stmt = SYNC ALL [ ( [ sync-stat-list ] ) ]')
    call add_rule(1179, 4239, 'sync-stat = STAT = stat-variable')
    call add_rule(1179, 4239, 'sync-stat = ERRMSG = errmsg-variable')
    call add_rule(1180, 4239, 'sync-images-stmt = SYNC IMAGES ( image-set [ , sync-stat-list ] )')
    call add_rule(1181, 4239, 'image-set = int-expr')
    call add_rule(1181, 4239, 'image-set = *')
    call add_rule(1182, 4239, 'sync-memory-stmt = SYNC MEMORY [ ( [ sync-stat-list ] ) ]')
    call add_rule(1183, 4231, 'sync-team-stmt = SYNC TEAM ( team-value [ , sync-stat-list ] )')
    call add_rule(1184, 4231, 'event-post-stmt = EVENT POST ( event-variable [ , sync-stat-list ] )')
    call add_rule(1186, 4231, 'event-wait-stmt = EVENT WAIT ( event-variable [ , event-wait-spec-list ] )')
    call add_rule(1187, 4231, 'event-wait-spec = until-spec')
    call add_rule(1187, 4231, 'event-wait-spec = sync-stat')
    call add_rule(1188, 4231, 'until-spec = UNTIL_COUNT = scalar-int-expr')
    call add_rule(1189, 4231, 'form-team-stmt = FORM TEAM ( team-number , team-variable [ , form-team-spec-list ] )')
    call add_rule(1190, 4231, 'team-number = scalar-int-expr')
    call add_rule(1192, 4231, 'form-team-spec = NEW_INDEX = scalar-int-expr')
    call add_rule(1192, 4231, 'form-team-spec = sync-stat')
    call add_rule(1193, 4239, 'lock-stmt = LOCK ( lock-variable [ , lock-stat-list ] )')
    call add_rule(1194, 4239, 'lock-stat = ACQUIRED_LOCK = scalar-logical-variable')
    call add_rule(1194, 4239, 'lock-stat = sync-stat')
    call add_rule(1195, 4239, 'unlock-stmt = UNLOCK ( lock-variable [ , sync-stat-list ] )')
    call add_rule(1201, 4607, 'io-unit = expr')
    call add_rule(1201, 4607, 'io-unit = *')
    call add_rule(1202, 4255, 'file-unit-number = scalar-int-expr')
    call add_rule(1204, 4607, 'open-stmt = OPEN ( connect-spec-list )')
    call add_rule(1205, 4255, 'connect-spec = [ UNIT = ] file-unit-number')
    call add_rule(1205, 4607, 'connect-spec = ERR = label')
    call add_rule(1205, 4607, 'connect-spec = FILE = file-name-expr')
    call add_rule(1205, 4255, 'connect-spec = IOMSG = iomsg-variable')
    call add_rule(1205, 4231, 'connect-spec = IOSTAT = stat-variable')
    call add_rule(1205, 4239, 'connect-spec = NEWUNIT = scalar-int-variable')
    call add_rule(1205, 4607, 'connect-spec = RECL = scalar-int-expr')
    call add_rule(1205, 4477, 'connect-spec = ACCESS = scalar-default-char-expr')
    call add_rule(1205, 4221, 'connect-spec = ACTION = scalar-default-char-expr')
    call add_rule(1205, 4125, 'connect-spec = ASYNCHRONOUS = scalar-default-char-expr')
    call add_rule(1205, 4477, 'connect-spec = BLANK = scalar-default-char-expr')
    call add_rule(1205, 4125, 'connect-spec = DECIMAL = scalar-default-char-expr')
    call add_rule(1205, 4221, 'connect-spec = DELIM = scalar-default-char-expr')
    call add_rule(1205, 4125, 'connect-spec = ENCODING = scalar-default-char-expr')
    call add_rule(1205, 4477, 'connect-spec = FORM = scalar-default-char-expr')
    call add_rule(1205, 4097, 'connect-spec = LEADING_ZERO = scalar-default-char-expr')
    call add_rule(1205, 4221, 'connect-spec = PAD = scalar-default-char-expr')
    call add_rule(1205, 4221, 'connect-spec = POSITION = scalar-default-char-expr')
    call add_rule(1205, 4125, 'connect-spec = ROUND = scalar-default-char-expr')
    call add_rule(1205, 4125, 'connect-spec = SIGN = scalar-default-char-expr')
    call add_rule(1205, 4477, 'connect-spec = STATUS = scalar-default-char-expr')
    call add_rule(1205, 130, 'connect-spec = ACCESS = scalar-system-char-expr')
    call add_rule(1205, 130, 'connect-spec = ACTION = scalar-system-char-expr')
    call add_rule(1205, 130, 'connect-spec = ASYNCHRONOUS = scalar-system-char-expr')
    call add_rule(1205, 130, 'connect-spec = BLANK = scalar-system-char-expr')
    call add_rule(1205, 130, 'connect-spec = DECIMAL = scalar-system-char-expr')
    call add_rule(1205, 130, 'connect-spec = DELIM = scalar-system-char-expr')
    call add_rule(1205, 130, 'connect-spec = ENCODING = scalar-system-char-expr')
    call add_rule(1205, 130, 'connect-spec = FORM = scalar-system-char-expr')
    call add_rule(1205, 130, 'connect-spec = LEADING_ZERO = scalar-system-char-expr')
    call add_rule(1205, 130, 'connect-spec = PAD = scalar-system-char-expr')
    call add_rule(1205, 130, 'connect-spec = POSITION = scalar-system-char-expr')
    call add_rule(1205, 130, 'connect-spec = ROUND = scalar-system-char-expr')
    call add_rule(1205, 130, 'connect-spec = SIGN = scalar-system-char-expr')
    call add_rule(1205, 130, 'connect-spec = STATUS = scalar-system-char-expr')
    call add_rule(1205, 24, 'connect-spec = IOSTAT = scalar-int-variable')
    call add_rule(1205, 352, 'connect-spec = [ UNIT = ] external-file-unit')
    call add_rule(1205, 352, 'connect-spec = IOSTAT = scalar-default-int-variable')
    call add_rule(1205, 4096, 'connect-spec = CONVERT = scalar-default-char-expr')
    call add_rule(1205, 4096, 'connect-spec = CARRIAGECONTROL = scalar-default-char-expr')
    call add_rule(1205, 4096, 'connect-spec = SHARE = scalar-default-char-expr')
    call add_rule(1208, 4607, 'close-stmt = CLOSE ( close-spec-list )')
    call add_rule(1209, 4255, 'close-spec = [ UNIT = ] file-unit-number')
    call add_rule(1209, 4231, 'close-spec = IOSTAT = stat-variable')
    call add_rule(1209, 4255, 'close-spec = IOMSG = iomsg-variable')
    call add_rule(1209, 4607, 'close-spec = ERR = label')
    call add_rule(1209, 4477, 'close-spec = STATUS = scalar-default-char-expr')
    call add_rule(1209, 130, 'close-spec = STATUS = scalar-system-char-expr')
    call add_rule(1209, 24, 'close-spec = IOSTAT = scalar-int-variable')
    call add_rule(1209, 352, 'close-spec = [ UNIT = ] external-file-unit')
    call add_rule(1209, 352, 'close-spec = IOSTAT = scalar-default-int-variable')
    call add_rule(1210, 4607, 'read-stmt = READ ( io-control-spec-list ) [ input-item-list ]')
    call add_rule(1210, 4607, 'read-stmt = READ format [ , input-item-list ]')
    call add_rule(1210, 512, 'read-stmt = READ ( external-file-unit [ , format ] ) [ input-item-list ]')
    call add_rule(1210, 3072, 'read-stmt = READ label [ , input-item-list ]')
    call add_rule(1210, 3072, 'read-stmt = READ INPUT TAPE do-limit , label [ , input-item-list ]')
    call add_rule(1210, 3072, 'read-stmt = READ TAPE do-limit , input-item-list')
    call add_rule(1210, 3072, 'read-stmt = READ DRUM do-limit , do-limit , input-item-list')
    call add_rule(1210, 4096, 'read-stmt = READ ( io-control-spec-list ) , input-item-list')
    call add_rule(1211, 4607, 'write-stmt = WRITE ( io-control-spec-list ) [ output-item-list ]')
    call add_rule(1211, 512, 'write-stmt = WRITE ( external-file-unit , format ) [ output-item-list ]')
    call add_rule(1211, 512, 'write-stmt = WRITE ( external-file-unit ) output-item-list')
    call add_rule(1211, 3072, 'write-stmt = WRITE OUTPUT TAPE do-limit , label [ , output-item-list ]')
    call add_rule(1211, 3072, 'write-stmt = WRITE TAPE do-limit , output-item-list')
    call add_rule(1211, 3072, 'write-stmt = WRITE DRUM do-limit , do-limit , output-item-list')
    call add_rule(1211, 4096, 'write-stmt = WRITE ( io-control-spec-list ) , output-item-list')
    call add_rule(1212, 4607, 'print-stmt = PRINT format [ , output-item-list ]')
    call add_rule(1212, 3072, 'print-stmt = PRINT label [ , output-item-list ]')
    call add_rule(1212, 4096, 'print-stmt = TYPE * [ , output-item-list ]')
    call add_rule(1212, 4096, 'print-stmt = TYPE label [ , output-item-list ]')
    call add_rule(1213, 4607, 'io-control-spec = [ UNIT = ] io-unit')
    call add_rule(1213, 4607, 'io-control-spec = [ FMT = ] format')
    call add_rule(1213, 4351, 'io-control-spec = [ NML = ] namelist-group-name')
    call add_rule(1213, 4607, 'io-control-spec = END = label')
    call add_rule(1213, 4351, 'io-control-spec = EOR = label')
    call add_rule(1213, 4607, 'io-control-spec = ERR = label')
    call add_rule(1213, 4239, 'io-control-spec = ID = id-variable')
    call add_rule(1213, 4255, 'io-control-spec = IOMSG = iomsg-variable')
    call add_rule(1213, 4231, 'io-control-spec = IOSTAT = stat-variable')
    call add_rule(1213, 4255, 'io-control-spec = POS = scalar-int-expr')
    call add_rule(1213, 4607, 'io-control-spec = REC = scalar-int-expr')
    call add_rule(1213, 4255, 'io-control-spec = SIZE = scalar-int-variable')
    call add_rule(1213, 4221, 'io-control-spec = ADVANCE = scalar-default-char-expr')
    call add_rule(1213, 4109, 'io-control-spec = ASYNCHRONOUS = scalar-default-char-constant-expr')
    call add_rule(1213, 4125, 'io-control-spec = BLANK = scalar-default-char-expr')
    call add_rule(1213, 4125, 'io-control-spec = DECIMAL = scalar-default-char-expr')
    call add_rule(1213, 4125, 'io-control-spec = DELIM = scalar-default-char-expr')
    call add_rule(1213, 4097, 'io-control-spec = LEADING_ZERO = scalar-default-char-expr')
    call add_rule(1213, 4125, 'io-control-spec = PAD = scalar-default-char-expr')
    call add_rule(1213, 4125, 'io-control-spec = ROUND = scalar-default-char-expr')
    call add_rule(1213, 4125, 'io-control-spec = SIGN = scalar-default-char-expr')
    call add_rule(1213, 130, 'io-control-spec = ADVANCE = scalar-system-char-expr')
    call add_rule(1213, 130, 'io-control-spec = ASYNCHRONOUS = scalar-system-char-constant-expr')
    call add_rule(1213, 130, 'io-control-spec = BLANK = scalar-system-char-expr')
    call add_rule(1213, 130, 'io-control-spec = DECIMAL = scalar-system-char-expr')
    call add_rule(1213, 130, 'io-control-spec = DELIM = scalar-system-char-expr')
    call add_rule(1213, 130, 'io-control-spec = LEADING_ZERO = scalar-system-char-expr')
    call add_rule(1213, 130, 'io-control-spec = PAD = scalar-system-char-expr')
    call add_rule(1213, 130, 'io-control-spec = ROUND = scalar-system-char-expr')
    call add_rule(1213, 130, 'io-control-spec = SIGN = scalar-system-char-expr')
    call add_rule(1213, 24, 'io-control-spec = IOSTAT = scalar-int-variable')
    call add_rule(1213, 16, 'io-control-spec = ASYNCHRONOUS = scalar-char-initialization-expr')
    call add_rule(1213, 16, 'io-control-spec = ID = scalar-int-variable')
    call add_rule(1213, 352, 'io-control-spec = IOSTAT = scalar-default-int-variable')
    call add_rule(1213, 96, 'io-control-spec = SIZE = scalar-default-int-variable')
    call add_rule(1215, 5119, 'format = expr')
    call add_rule(1215, 4607, 'format = *')
    call add_rule(1216, 8191, 'input-item = expr')
    call add_rule(1217, 8191, 'output-item = expr')
    call add_rule(1222, 4255, 'wait-stmt = WAIT ( wait-spec-list )')
    call add_rule(1223, 4255, 'wait-spec = [ UNIT = ] file-unit-number')
    call add_rule(1223, 4255, 'wait-spec = END = label')
    call add_rule(1223, 4255, 'wait-spec = EOR = label')
    call add_rule(1223, 4255, 'wait-spec = ERR = label')
    call add_rule(1223, 4255, 'wait-spec = ID = scalar-int-expr')
    call add_rule(1223, 4255, 'wait-spec = IOMSG = iomsg-variable')
    call add_rule(1223, 4231, 'wait-spec = IOSTAT = stat-variable')
    call add_rule(1223, 24, 'wait-spec = IOSTAT = scalar-int-variable')
    call add_rule(1224, 4255, 'backspace-stmt = BACKSPACE file-unit-number')
    call add_rule(1224, 4607, 'backspace-stmt = BACKSPACE ( position-spec-list )')
    call add_rule(1224, 864, 'backspace-stmt = BACKSPACE external-file-unit')
    call add_rule(1224, 3072, 'backspace-stmt = BACKSPACE do-limit')
    call add_rule(1225, 4255, 'endfile-stmt = ENDFILE file-unit-number')
    call add_rule(1225, 4607, 'endfile-stmt = ENDFILE ( position-spec-list )')
    call add_rule(1225, 8191, 'endfile-stmt = END FILE file-unit-expr')
    call add_rule(1225, 4607, 'endfile-stmt = END FILE ( position-spec-list )')
    call add_rule(1225, 864, 'endfile-stmt = ENDFILE external-file-unit')
    call add_rule(1225, 3072, 'endfile-stmt = END FILE do-limit')
    call add_rule(1226, 4255, 'rewind-stmt = REWIND file-unit-number')
    call add_rule(1226, 4607, 'rewind-stmt = REWIND ( position-spec-list )')
    call add_rule(1226, 864, 'rewind-stmt = REWIND external-file-unit')
    call add_rule(1226, 3072, 'rewind-stmt = REWIND do-limit')
    call add_rule(1227, 4255, 'position-spec = [ UNIT = ] file-unit-number')
    call add_rule(1227, 4255, 'position-spec = IOMSG = iomsg-variable')
    call add_rule(1227, 4231, 'position-spec = IOSTAT = stat-variable')
    call add_rule(1227, 4607, 'position-spec = ERR = label')
    call add_rule(1227, 24, 'position-spec = IOSTAT = scalar-int-variable')
    call add_rule(1227, 352, 'position-spec = [ UNIT = ] external-file-unit')
    call add_rule(1227, 352, 'position-spec = IOSTAT = scalar-default-int-variable')
    call add_rule(1228, 4255, 'flush-stmt = FLUSH file-unit-number')
    call add_rule(1228, 4255, 'flush-stmt = FLUSH ( flush-spec-list )')
    call add_rule(1229, 4255, 'flush-spec = [ UNIT = ] file-unit-number')
    call add_rule(1229, 4231, 'flush-spec = IOSTAT = stat-variable')
    call add_rule(1229, 4255, 'flush-spec = IOMSG = iomsg-variable')
    call add_rule(1229, 4255, 'flush-spec = ERR = label')
    call add_rule(1229, 24, 'flush-spec = IOSTAT = scalar-int-variable')
    call add_rule(1230, 4607, 'inquire-stmt = INQUIRE ( inquire-spec-list )')
    call add_rule(1230, 4255, 'inquire-stmt = INQUIRE ( IOLENGTH = scalar-int-variable ) output-item-list')
    call add_rule(1230, 96, 'inquire-stmt = INQUIRE ( IOLENGTH = scalar-default-int-variable ) output-item-list')
    call add_rule(1231, 4255, 'inquire-spec = [ UNIT = ] file-unit-number')
    call add_rule(1231, 4607, 'inquire-spec = FILE = file-name-expr')
    call add_rule(1231, 4607, 'inquire-spec = ERR = label')
    call add_rule(1231, 4239, 'inquire-spec = EXIST = scalar-logical-variable')
    call add_rule(1231, 4255, 'inquire-spec = ID = scalar-int-expr')
    call add_rule(1231, 4255, 'inquire-spec = IOMSG = iomsg-variable')
    call add_rule(1231, 4231, 'inquire-spec = IOSTAT = stat-variable')
    call add_rule(1231, 4239, 'inquire-spec = NAMED = scalar-logical-variable')
    call add_rule(1231, 4255, 'inquire-spec = NEXTREC = scalar-int-variable')
    call add_rule(1231, 4255, 'inquire-spec = NUMBER = scalar-int-variable')
    call add_rule(1231, 4239, 'inquire-spec = OPENED = scalar-logical-variable')
    call add_rule(1231, 4239, 'inquire-spec = PENDING = scalar-logical-variable')
    call add_rule(1231, 4255, 'inquire-spec = POS = scalar-int-variable')
    call add_rule(1231, 4255, 'inquire-spec = RECL = scalar-int-variable')
    call add_rule(1231, 4255, 'inquire-spec = SIZE = scalar-int-variable')
    call add_rule(1231, 4477, 'inquire-spec = ACCESS = scalar-default-char-variable')
    call add_rule(1231, 4221, 'inquire-spec = ACTION = scalar-default-char-variable')
    call add_rule(1231, 4125, 'inquire-spec = ASYNCHRONOUS = scalar-default-char-variable')
    call add_rule(1231, 4477, 'inquire-spec = BLANK = scalar-default-char-variable')
    call add_rule(1231, 4125, 'inquire-spec = DECIMAL = scalar-default-char-variable')
    call add_rule(1231, 4221, 'inquire-spec = DELIM = scalar-default-char-variable')
    call add_rule(1231, 4477, 'inquire-spec = DIRECT = scalar-default-char-variable')
    call add_rule(1231, 4125, 'inquire-spec = ENCODING = scalar-default-char-variable')
    call add_rule(1231, 4477, 'inquire-spec = FORM = scalar-default-char-variable')
    call add_rule(1231, 4477, 'inquire-spec = FORMATTED = scalar-default-char-variable')
    call add_rule(1231, 4097, 'inquire-spec = LEADING_ZERO = scalar-default-char-variable')
    call add_rule(1231, 4477, 'inquire-spec = NAME = scalar-default-char-variable')
    call add_rule(1231, 4221, 'inquire-spec = PAD = scalar-default-char-variable')
    call add_rule(1231, 4221, 'inquire-spec = POSITION = scalar-default-char-variable')
    call add_rule(1231, 4221, 'inquire-spec = READ = scalar-default-char-variable')
    call add_rule(1231, 4221, 'inquire-spec = READWRITE = scalar-default-char-variable')
    call add_rule(1231, 4125, 'inquire-spec = ROUND = scalar-default-char-variable')
    call add_rule(1231, 4477, 'inquire-spec = SEQUENTIAL = scalar-default-char-variable')
    call add_rule(1231, 4125, 'inquire-spec = SIGN = scalar-default-char-variable')
    call add_rule(1231, 4125, 'inquire-spec = STREAM = scalar-default-char-variable')
    call add_rule(1231, 4477, 'inquire-spec = UNFORMATTED = scalar-default-char-variable')
    call add_rule(1231, 4221, 'inquire-spec = WRITE = scalar-default-char-variable')
    call add_rule(1231, 130, 'inquire-spec = ACCESS = scalar-system-char-variable')
    call add_rule(1231, 130, 'inquire-spec = ACTION = scalar-system-char-variable')
    call add_rule(1231, 130, 'inquire-spec = ASYNCHRONOUS = scalar-system-char-variable')
    call add_rule(1231, 130, 'inquire-spec = BLANK = scalar-system-char-variable')
    call add_rule(1231, 130, 'inquire-spec = DECIMAL = scalar-system-char-variable')
    call add_rule(1231, 130, 'inquire-spec = DELIM = scalar-system-char-variable')
    call add_rule(1231, 130, 'inquire-spec = DIRECT = scalar-system-char-variable')
    call add_rule(1231, 130, 'inquire-spec = ENCODING = scalar-system-char-variable')
    call add_rule(1231, 130, 'inquire-spec = FORM = scalar-system-char-variable')
    call add_rule(1231, 130, 'inquire-spec = FORMATTED = scalar-system-char-variable')
    call add_rule(1231, 130, 'inquire-spec = LEADING_ZERO = scalar-system-char-variable')
    call add_rule(1231, 130, 'inquire-spec = NAME = scalar-system-char-variable')
    call add_rule(1231, 130, 'inquire-spec = PAD = scalar-system-char-variable')
    call add_rule(1231, 130, 'inquire-spec = POSITION = scalar-system-char-variable')
    call add_rule(1231, 130, 'inquire-spec = READ = scalar-system-char-variable')
    call add_rule(1231, 130, 'inquire-spec = READWRITE = scalar-system-char-variable')
    call add_rule(1231, 130, 'inquire-spec = ROUND = scalar-system-char-variable')
    call add_rule(1231, 130, 'inquire-spec = SEQUENTIAL = scalar-system-char-variable')
    call add_rule(1231, 130, 'inquire-spec = SIGN = scalar-system-char-variable')
    call add_rule(1231, 130, 'inquire-spec = STREAM = scalar-system-char-variable')
    call add_rule(1231, 130, 'inquire-spec = UNFORMATTED = scalar-system-char-variable')
    call add_rule(1231, 130, 'inquire-spec = WRITE = scalar-system-char-variable')
    call add_rule(1231, 24, 'inquire-spec = IOSTAT = scalar-int-variable')
    call add_rule(1231, 368, 'inquire-spec = EXIST = scalar-default-logical-variable')
    call add_rule(1231, 368, 'inquire-spec = NAMED = scalar-default-logical-variable')
    call add_rule(1231, 368, 'inquire-spec = OPENED = scalar-default-logical-variable')
    call add_rule(1231, 16, 'inquire-spec = PENDING = scalar-default-logical-variable')
    call add_rule(1231, 352, 'inquire-spec = [ UNIT = ] external-file-unit')
    call add_rule(1231, 352, 'inquire-spec = IOSTAT = scalar-default-int-variable')
    call add_rule(1231, 352, 'inquire-spec = NUMBER = scalar-default-int-variable')
    call add_rule(1231, 352, 'inquire-spec = RECL = scalar-default-int-variable')
    call add_rule(1231, 352, 'inquire-spec = NEXTREC = scalar-default-int-variable')
    call add_rule(1231, 4096, 'inquire-spec = CONVERT = scalar-default-char-variable')
    call add_rule(1231, 4096, 'inquire-spec = CARRIAGECONTROL = scalar-default-char-variable')
    call add_rule(1231, 4096, 'inquire-spec = SHARE = scalar-default-char-variable')
    call add_rule(1301, 8191, 'format-stmt = FORMAT format-specification')
    call add_part('main-program = [ program-stmt ] [ specification-part ] [ execution-part ] [ ')
    call add_rule(1401, 4351, 'internal-subprogram-part ] end-program-stmt')
    call add_rule(1401, 256, 'main-program = [ program-stmt ] [ specification-part ] [ execution-part ] end-program-stmt')
    call add_rule(1401, 1536, 'main-program = [ specification-part ] execution-part end-program-stmt')
    call add_rule(1401, 2048, 'main-program = [ specification-part ] execution-part')
    call add_rule(1402, 4607, 'program-stmt = PROGRAM program-name')
    call add_rule(1403, 4351, 'end-program-stmt = END [ PROGRAM [ program-name ] ]')
    call add_rule(1403, 768, 'end-program-stmt = END')
    call add_rule(1403, 1024, 'end-program-stmt = END [ ( int-literal-constant-list ) ]')
    call add_rule(1404, 4351, 'module = module-stmt [ specification-part ] [ module-subprogram-part ] end-module-stmt')
    call add_rule(1405, 4351, 'module-stmt = MODULE module-name')
    call add_rule(1406, 4351, 'end-module-stmt = END [ MODULE [ module-name ] ]')
    call add_rule(1407, 4239, 'module-subprogram-part = contains-stmt [ module-subprogram ] ...')
    call add_rule(1407, 112, 'module-subprogram-part = contains-stmt module-subprogram [ module-subprogram ] ...')
    call add_rule(1408, 4351, 'module-subprogram = function-subprogram')
    call add_rule(1408, 4351, 'module-subprogram = subroutine-subprogram')
    call add_rule(1408, 4239, 'module-subprogram = separate-module-subprogram')
    call add_rule(1408, 130, 'module-subprogram = templated-func-subprogram')
    call add_rule(1408, 130, 'module-subprogram = templated-subr-subprogram')
    call add_rule(1409, 4125, 'use-stmt = USE [ [ , module-nature ] :: ] module-name [ , rename-list ]')
    call add_rule(1409, 4125, 'use-stmt = USE [ [ , module-nature ] :: ] module-name , ONLY : [ only-list ]')
    call add_rule(1409, 130, 'use-stmt = USE [ module-options :: ] module-name [ , rename-list ]')
    call add_rule(1409, 130, 'use-stmt = USE [ module-options :: ] module-name , ONLY : [ only-list ]')
    call add_rule(1409, 96, 'use-stmt = USE module-name [ , rename-list ]')
    call add_rule(1409, 96, 'use-stmt = USE module-name , ONLY : [ only-list ]')
    call add_rule(1411, 4255, 'module-nature = INTRINSIC')
    call add_rule(1411, 4255, 'module-nature = NON_INTRINSIC')
    call add_rule(1412, 4351, 'rename = local-name => use-name')
    call add_rule(1412, 4255, 'rename = OPERATOR ( operator-symbol ) => OPERATOR ( operator-symbol )')
    call add_rule(1413, 4287, 'only = generic-spec')
    call add_rule(1413, 4287, 'only = only-use-name')
    call add_rule(1413, 4255, 'only = rename')
    call add_rule(1413, 32, 'only = only-rename')
    call add_rule(1413, 64, 'only = access-id')
    call add_rule(1413, 64, 'only = [ local-name => ] use-name')
    call add_rule(1417, 4239, 'submodule = submodule-stmt [ specification-part ] [ module-subprogram-part ] end-submodule-stmt')
    call add_rule(1418, 4239, 'submodule-stmt = SUBMODULE ( parent-identifier ) submodule-name')
    call add_rule(1419, 4239, 'parent-identifier = ancestor-module-name [ : parent-submodule-name ]')
    call add_rule(1420, 4239, 'end-submodule-stmt = END [ SUBMODULE [ submodule-name ] ]')
    call add_rule(1421, 5119, 'block-data = block-data-stmt [ specification-part ] end-block-data-stmt')
    call add_rule(1422, 4607, 'block-data-stmt = BLOCK DATA [ block-data-name ]')
    call add_rule(1422, 512, 'block-data-stmt = BLOCK DATA')
    call add_rule(1423, 4351, 'end-block-data-stmt = END [ BLOCK DATA [ block-data-name ] ]')
    call add_rule(1423, 768, 'end-block-data-stmt = END')
    call add_rule(1501, 4287, 'interface-block = interface-stmt [ interface-specification ] ... end-interface-stmt')
    call add_part('interface-block = interface-stmt [ interface-body ] ... [ module-procedure-stmt ] ... ')
    call add_rule(1501, 64, 'end-interface-stmt')
    call add_rule(1502, 4287, 'interface-specification = interface-body')
    call add_rule(1502, 4255, 'interface-specification = procedure-stmt')
    call add_rule(1502, 32, 'interface-specification = module-procedure-stmt')
    call add_rule(1503, 4351, 'interface-stmt = INTERFACE [ generic-spec ]')
    call add_rule(1503, 4255, 'interface-stmt = ABSTRACT INTERFACE')
    call add_rule(1503, 130, 'interface-stmt = DEFERRED INTERFACE')
    call add_rule(1504, 4287, 'end-interface-stmt = END INTERFACE [ generic-spec ]')
    call add_rule(1504, 64, 'end-interface-stmt = END INTERFACE')
    call add_rule(1505, 4351, 'interface-body = function-stmt [ specification-part ] end-function-stmt')
    call add_rule(1505, 4351, 'interface-body = subroutine-stmt [ specification-part ] end-subroutine-stmt')
    call add_rule(1506, 4231, 'procedure-stmt = [ MODULE ] PROCEDURE [ :: ] specific-procedure-list')
    call add_rule(1506, 8, 'procedure-stmt = [ MODULE ] PROCEDURE [ :: ] procedure-name-list')
    call add_rule(1506, 16, 'procedure-stmt = [ MODULE ] PROCEDURE procedure-name-list')
    call add_rule(1507, 4231, 'specific-procedure = procedure-name')
    call add_rule(1507, 130, 'specific-procedure = generic-name')
    call add_rule(1508, 4351, 'generic-spec = generic-name')
    call add_rule(1508, 4351, 'generic-spec = OPERATOR ( operator-symbol )')
    call add_rule(1508, 4351, 'generic-spec = ASSIGNMENT ( = )')
    call add_rule(1508, 4239, 'generic-spec = defined-io-generic-spec')
    call add_rule(1508, 16, 'generic-spec = dtio-generic-spec')
    call add_rule(1509, 4239, 'defined-io-generic-spec = READ ( FORMATTED )')
    call add_rule(1509, 4239, 'defined-io-generic-spec = READ ( UNFORMATTED )')
    call add_rule(1509, 4239, 'defined-io-generic-spec = WRITE ( FORMATTED )')
    call add_rule(1509, 4239, 'defined-io-generic-spec = WRITE ( UNFORMATTED )')
    call add_rule(1510, 4231, 'generic-stmt = GENERIC [ , access-spec ] :: generic-spec => specific-procedure-list')
    call add_rule(1511, 4287, 'external-stmt = EXTERNAL [ :: ] external-name-list')
    call add_rule(1511, 832, 'external-stmt = EXTERNAL external-name-list')
    call add_part('procedure-declaration-stmt = PROCEDURE ( [ proc-interface ] ) [ [ , proc-attr-spec ] ... :: ] ')
    call add_rule(1512, 4255, 'proc-decl-list')
    call add_rule(1513, 4255, 'proc-interface = interface-name')
    call add_rule(1513, 4255, 'proc-interface = declaration-type-spec')
    call add_rule(1514, 4255, 'proc-attr-spec = access-spec')
    call add_rule(1514, 4255, 'proc-attr-spec = proc-language-binding-spec')
    call add_rule(1514, 4255, 'proc-attr-spec = INTENT ( intent-spec )')
    call add_rule(1514, 4255, 'proc-attr-spec = OPTIONAL')
    call add_rule(1514, 4255, 'proc-attr-spec = POINTER')
    call add_rule(1514, 4231, 'proc-attr-spec = PROTECTED')
    call add_rule(1514, 4255, 'proc-attr-spec = SAVE')
    call add_rule(1515, 4239, 'proc-decl = procedure-entity-name [ => proc-pointer-init ]')
    call add_rule(1515, 16, 'proc-decl = procedure-entity-name [ => null-init ]')
    call add_rule(1517, 4239, 'proc-pointer-init = expr')
    call add_rule(1519, 4287, 'intrinsic-stmt = INTRINSIC [ :: ] intrinsic-procedure-name-list')
    call add_rule(1519, 320, 'intrinsic-stmt = INTRINSIC intrinsic-procedure-name-list')
    call add_rule(1521, 6143, 'call-stmt = CALL procedure-designator-variable')
    call add_rule(1529, 4287, 'prefix = prefix-spec [ prefix-spec ] ...')
    call add_rule(1529, 64, 'prefix = type-spec [ RECURSIVE ]')
    call add_rule(1529, 64, 'prefix = RECURSIVE [ type-spec ]')
    call add_rule(1529, 768, 'prefix = type-spec')
    call add_rule(1530, 4255, 'prefix-spec = declaration-type-spec')
    call add_rule(1530, 4287, 'prefix-spec = ELEMENTAL')
    call add_rule(1530, 4239, 'prefix-spec = IMPURE')
    call add_rule(1530, 4239, 'prefix-spec = MODULE')
    call add_rule(1530, 4231, 'prefix-spec = NON_RECURSIVE')
    call add_rule(1530, 4287, 'prefix-spec = PURE')
    call add_rule(1530, 4287, 'prefix-spec = RECURSIVE')
    call add_rule(1530, 4227, 'prefix-spec = SIMPLE')
    call add_rule(1530, 130, 'prefix-spec = GENERIC')
    call add_rule(1530, 130, 'prefix-spec = TEMPLATE')
    call add_rule(1530, 32, 'prefix-spec = type-spec')
    call add_rule(1531, 4255, 'proc-language-binding-spec = language-binding-spec')
    call add_part('function-subprogram = function-stmt [ specification-part ] [ execution-part ] [ ')
    call add_rule(1532, 4351, 'internal-subprogram-part ] end-function-stmt')
    call add_rule(1532, 1792, 'function-subprogram = function-stmt [ specification-part ] [ execution-part ] end-function-stmt')
    call add_rule(1533, 4255, 'function-stmt = [ prefix ] FUNCTION function-name ( [ dummy-arg-name-list ] ) [ suffix ]')
    call add_part('function-stmt = [ prefix ] FUNCTION function-name ( [ dummy-arg-name-list ] ) [ RESULT ( ')
    call add_rule(1533, 96, 'result-name ) ]')
    call add_rule(1533, 256, 'function-stmt = [ prefix ] FUNCTION function-name ( [ dummy-arg-name-list ] )')
    call add_rule(1533, 512, 'function-stmt = [ prefix ] FUNCTION function-name ( dummy-arg-name-list )')
    call add_rule(1533, 1024, 'function-stmt = FUNCTION function-name ( dummy-arg-name-list )')
    call add_rule(1535, 4255, 'suffix = proc-language-binding-spec [ RESULT ( result-name ) ]')
    call add_rule(1535, 4255, 'suffix = RESULT ( result-name ) [ proc-language-binding-spec ]')
    call add_rule(1536, 4351, 'end-function-stmt = END [ FUNCTION [ function-name ] ]')
    call add_rule(1536, 768, 'end-function-stmt = END')
    call add_rule(1536, 1024, 'end-function-stmt = END [ ( int-literal-constant-list ) ]')
    call add_part('subroutine-subprogram = subroutine-stmt [ specification-part ] [ execution-part ] [ ')
    call add_rule(1537, 4351, 'internal-subprogram-part ] end-subroutine-stmt')
    call add_part('subroutine-subprogram = subroutine-stmt [ specification-part ] [ execution-part ] ')
    call add_rule(1537, 1792, 'end-subroutine-stmt')
    call add_part('subroutine-stmt = [ prefix ] SUBROUTINE subroutine-name [ ( [ dummy-arg-list ] ) [ ')
    call add_rule(1538, 4255, 'proc-language-binding-spec ] ]')
    call add_rule(1538, 32, 'subroutine-stmt = [ prefix ] SUBROUTINE subroutine-name [ ( [ dummy-arg-list ] ) ]')
    call add_rule(1538, 64, 'subroutine-stmt = [ RECURSIVE ] SUBROUTINE subroutine-name [ ( [ dummy-arg-list ] ) ]')
    call add_rule(1538, 256, 'subroutine-stmt = SUBROUTINE subroutine-name [ ( [ dummy-arg-list ] ) ]')
    call add_rule(1538, 1536, 'subroutine-stmt = SUBROUTINE subroutine-name [ ( dummy-arg-name-list ) ]')
    call add_rule(1539, 4607, 'dummy-arg = dummy-arg-name')
    call add_rule(1539, 4607, 'dummy-arg = *')
    call add_rule(1540, 4351, 'end-subroutine-stmt = END [ SUBROUTINE [ subroutine-name ] ]')
    call add_rule(1540, 768, 'end-subroutine-stmt = END')
    call add_rule(1540, 1024, 'end-subroutine-stmt = END [ ( int-literal-constant-list ) ]')
    call add_part('separate-module-subprogram = mp-subprogram-stmt [ specification-part ] [ execution-part ] [ ')
    call add_rule(1541, 4239, 'internal-subprogram-part ] end-mp-subprogram-stmt')
    call add_rule(1542, 4239, 'mp-subprogram-stmt = MODULE PROCEDURE procedure-name')
    call add_rule(1543, 4239, 'end-mp-subprogram-stmt = END [ PROCEDURE [ procedure-name ] ]')
    call add_rule(1544, 4255, 'entry-stmt = ENTRY entry-name [ ( [ dummy-arg-list ] ) [ suffix ] ]')
    call add_rule(1544, 96, 'entry-stmt = ENTRY entry-name [ ( [ dummy-arg-list ] ) [ RESULT ( result-name ) ] ]')
    call add_rule(1544, 256, 'entry-stmt = ENTRY entry-name [ ( [ dummy-arg-list ] ) ]')
    call add_rule(1545, 4607, 'return-stmt = RETURN [ scalar-int-expr ]')
    call add_rule(1545, 1536, 'return-stmt = RETURN')
    call add_rule(1546, 4351, 'contains-stmt = CONTAINS')
    call add_rule(1547, 4607, 'stmt-function-stmt = function-name ( [ dummy-arg-name-list ] ) = scalar-expr')
    call add_rule(1547, 1536, 'stmt-function-stmt = function-name ( dummy-arg-name-list ) = scalar-expr')
    call add_rule(1650, 8191, 'include-stmt = INCLUDE file-constant')
    call add_rule(1651, 5119, 'data-value = constant')
    call add_rule(1651, 5119, 'data-value = - constant')
    call add_rule(1651, 5119, 'data-value = + constant')
    call add_rule(1652, 130, 'generic-type-spec = TYPE ( generic-type-specifier-list )')
    call add_rule(1652, 130, 'generic-type-spec = CLASS ( generic-type-specifier-list )')
    call add_rule(1652, 130, 'generic-type-spec = generic-intrinsic-type-spec')
    call add_rule(1653, 130, 'generic-type-specifier = intrinsic-type-spec')
    call add_rule(1653, 130, 'generic-type-specifier = derived-type-spec')
    call add_rule(1653, 130, 'generic-type-specifier = enum-type-spec')
    call add_rule(1653, 130, 'generic-type-specifier = enumeration-type-spec')
    call add_rule(1653, 130, 'generic-type-specifier = kind-generic-type-spec')
    call add_rule(1654, 130, 'kind-generic-type-spec = generic-intrinsic-type-spec')
    call add_rule(1654, 130, 'kind-generic-type-spec = generic-derived-type-spec')
    call add_rule(1655, 130, 'generic-intrinsic-type-spec = nonchar-intrinsic-type ( [ KIND = ] int-constant-expr )')
    call add_rule(1655, 130, 'generic-intrinsic-type-spec = CHARACTER ( gen-char-type-params )')
    call add_rule(1656, 130, 'nonchar-intrinsic-type = REAL')
    call add_rule(1656, 130, 'nonchar-intrinsic-type = INTEGER')
    call add_rule(1656, 130, 'nonchar-intrinsic-type = LOGICAL')
    call add_rule(1656, 130, 'nonchar-intrinsic-type = COMPLEX')
    call add_rule(1657, 130, 'gen-char-type-params = gen-char-len [ , [ KIND = ] int-constant-expr ]')
    call add_rule(1657, 130, 'gen-char-type-params = LEN = gen-char-len [ , KIND = int-constant-expr ]')
    call add_rule(1657, 130, 'gen-char-type-params = KIND = int-constant-expr , LEN = gen-char-len')
    call add_rule(1658, 130, 'gen-char-len = *')
    call add_rule(1658, 130, 'gen-char-len = :')
    call add_rule(1659, 130, 'generic-derived-type-spec = type-name ( gen-tp-spec-list )')
    call add_rule(1660, 130, 'gen-tp-spec = [ keyword = ] gen-tp-value')
    call add_rule(1661, 130, 'gen-tp-value = int-constant-expr')
    call add_rule(1661, 130, 'gen-tp-value = *')
    call add_rule(1661, 130, 'gen-tp-value = :')
    call add_rule(1662, 130, 'implied-rank-spec = ..')
    call add_rule(1663, 130, 'rank-spec = scalar-int-constant-expr')
    call add_rule(1663, 130, 'rank-spec = rank-range-spec')
    call add_rule(1664, 130, 'rank-range-spec = scalar-int-constant-expr : scalar-int-constant-expr')
    call add_rule(1665, 130, 'protected-target-stmt = PROTECTED_TARGET [ :: ] variable-name-list')
    call add_rule(1666, 130, 'default-kind-stmt = DEFAULT KIND ( default-kind-spec-list )')
    call add_rule(1667, 130, 'default-kind-spec = basic-intrinsic-type-name = int-constant-expr')
    call add_part('select-generic-rank-construct = select-generic-rank-stmt [ generic-rank-case-stmt block ] ... ')
    call add_rule(1668, 130, 'end-select-generic-rank-stmt')
    call add_rule(1669, 130, 'select-generic-rank-stmt = [ select-construct-name : ] SELECT GENERIC RANK ( selector )')
    call add_rule(1670, 130, 'generic-rank-case-stmt = RANK ( rank-spec-list ) [ select-construct-name ]')
    call add_rule(1670, 130, 'generic-rank-case-stmt = RANK DEFAULT [ select-construct-name ]')
    call add_rule(1671, 130, 'end-select-generic-rank-stmt = END SELECT [ select-construct-name ]')
    call add_part('select-generic-type-construct = select-generic-type-stmt [ generic-type-guard-stmt block ] ... ')
    call add_rule(1672, 130, 'end-select-generic-type-stmt')
    call add_rule(1673, 130, 'select-generic-type-stmt = [ select-construct-name : ] SELECT GENERIC TYPE ( selector )')
    call add_rule(1674, 130, 'generic-type-guard-stmt = DECLARED TYPE IS ( type-spec ) [ select-construct-name ]')
    call add_rule(1674, 130, 'generic-type-guard-stmt = DECLARED TYPE DEFAULT [ select-construct-name ]')
    call add_rule(1675, 130, 'end-select-generic-type-stmt = END SELECT [ select-construct-name ]')
    call add_rule(1676, 130, 'module-options = [ , module-nature ] [ , DEFAULT_KINDS ]')
    call add_part('template-construct = template-stmt [ template-specification-part ] [ template-subprogram-part ')
    call add_rule(1677, 130, '] end-template-stmt')
    call add_rule(1678, 130, 'template-stmt = TEMPLATE template-name ( [ deferred-arg-name-list ] )')
    call add_rule(1678, 128, 'template-stmt = TEMPLATE template-name {{ [ deferred-arg-name-list ] }}')
    call add_rule(1679, 130, 'end-template-stmt = END TEMPLATE [ template-name ]')
    call add_rule(1680, 130, 'template-specification-part = [ use-stmt ] ... [ import-stmt ] ... [ template-declaration ] ...')
    call add_rule(1681, 130, 'template-declaration = template-specification')
    call add_rule(1681, 130, 'template-declaration = deferred-arg-decl-stmt')
    call add_rule(1681, 130, 'template-declaration = requirement-construct')
    call add_rule(1681, 130, 'template-declaration = template-construct')
    call add_rule(1682, 130, 'template-specification = access-stmt')
    call add_rule(1682, 130, 'template-specification = derived-type-def')
    call add_rule(1682, 130, 'template-specification = enum-def')
    call add_rule(1682, 130, 'template-specification = enumeration-type-def')
    call add_rule(1682, 130, 'template-specification = generic-stmt')
    call add_rule(1682, 130, 'template-specification = instantiate-stmt')
    call add_rule(1682, 130, 'template-specification = interface-block')
    call add_rule(1682, 130, 'template-specification = intrinsic-stmt')
    call add_rule(1682, 130, 'template-specification = procedure-declaration-stmt')
    call add_rule(1682, 130, 'template-specification = type-declaration-stmt')
    call add_rule(1683, 130, 'template-subprogram-part = contains-stmt [ template-subprogram ] ...')
    call add_rule(1684, 130, 'template-subprogram = function-subprogram')
    call add_rule(1684, 130, 'template-subprogram = subroutine-subprogram')
    call add_rule(1684, 130, 'template-subprogram = templated-func-subprogram')
    call add_rule(1684, 130, 'template-subprogram = templated-subr-subprogram')
    call add_part('templated-func-subprogram = templated-function-stmt templated-subp-specification-part [ ')
    call add_rule(1685, 130, 'execution-part ] [ internal-subprogram-part ] end-function-stmt')
    call add_part('templated-subr-subprogram = templated-subroutine-stmt templated-subp-specification-part [ ')
    call add_rule(1686, 130, 'execution-part ] [ internal-subprogram-part ] end-subroutine-stmt')
    call add_part('templated-function-stmt = prefix FUNCTION template-name ( deferred-arg-name-list ) ( [ ')
    call add_rule(1687, 130, 'dummy-arg-name-list ] ) [ suffix ]')
    call add_part('templated-function-stmt = prefix FUNCTION template-name {{ deferred-arg-name-list }} ( [ ')
    call add_rule(1687, 128, 'dummy-arg-name-list ] ) [ suffix ]')
    call add_part('templated-subroutine-stmt = prefix SUBROUTINE template-name ( deferred-arg-name-list ) ( [ ')
    call add_rule(1688, 130, 'dummy-arg-list ] ) [ proc-language-binding-spec ]')
    call add_part('templated-subroutine-stmt = prefix SUBROUTINE template-name {{ deferred-arg-name-list }} [ ( [ ')
    call add_rule(1688, 128, 'dummy-arg-list ] ) [ proc-language-binding-spec ] ]')
    call add_part('templated-subp-specification-part = [ use-stmt ] ... [ import-stmt ] ... [ ')
    call add_rule(1689, 130, 'templated-subprogram-declaration ] ...')
    call add_rule(1690, 130, 'templated-subprogram-declaration = deferred-arg-decl-stmt')
    call add_rule(1690, 130, 'templated-subprogram-declaration = format-stmt')
    call add_rule(1690, 130, 'templated-subprogram-declaration = specification-construct')
    call add_rule(1691, 130, 'deferred-arg-decl-stmt = deferred-type-declaration-stmt')
    call add_rule(1691, 130, 'deferred-arg-decl-stmt = deferred-const-decl-stmt')
    call add_rule(1691, 130, 'deferred-arg-decl-stmt = deferred-proc-decl-stmt')
    call add_rule(1691, 130, 'deferred-arg-decl-stmt = require-stmt')
    call add_part('deferred-type-declaration-stmt = DEFERRED TYPE [ , deferred-type-attr-list ] :: ')
    call add_rule(1692, 130, 'deferred-arg-name-list')
    call add_rule(1693, 130, 'deferred-type-attr = ABSTRACT')
    call add_rule(1693, 130, 'deferred-type-attr = EXTENSIBLE')
    call add_part('deferred-const-decl-stmt = DEFERRED declaration-type-spec , deferred-const-attr-spec-list :: ')
    call add_rule(1694, 130, 'deferred-const-entity-decl-list')
    call add_rule(1695, 130, 'deferred-const-attr-spec = DIMENSION ( array-spec )')
    call add_rule(1695, 130, 'deferred-const-attr-spec = PARAMETER')
    call add_rule(1695, 130, 'deferred-const-attr-spec = rank-clause')
    call add_rule(1696, 130, 'deferred-const-entity-decl = deferred-const-name [ ( array-spec ) ]')
    call add_rule(1697, 130, 'deferred-proc-decl-stmt = DEFERRED PROCEDURE ( interface-name ) [ :: ] deferred-proc-name-list')
    call add_rule(1698, 130, 'instantiate-stmt = template-instantiate-stmt')
    call add_rule(1698, 130, 'instantiate-stmt = templated-subp-instantiate-stmt')
    call add_part('template-instantiate-stmt = INSTANTIATE [ :: ] template-construct-name {{ [ ')
    call add_rule(1699, 130, 'instantiation-arg-spec-list ] }} [ , rename-list ]')
    call add_part('template-instantiate-stmt = INSTANTIATE [ :: ] template-construct-name {{ [ ')
    call add_rule(1699, 130, 'instantiation-arg-spec-list ] }} , ONLY : [ only-list ]')
    call add_part('templated-subp-instantiate-stmt = INSTANTIATE :: local-name => templated-subp-name {{ [ ')
    call add_rule(1700, 130, 'instantiation-arg-spec-list ] }}')
    call add_rule(1701, 130, 'instantiation-arg-spec = [ keyword = ] instantiation-arg')
    call add_rule(1702, 130, 'instantiation-arg = constant-expr')
    call add_rule(1702, 130, 'instantiation-arg = type-spec')
    call add_rule(1702, 130, 'instantiation-arg = generic-spec')
    call add_rule(1702, 130, 'instantiation-arg = procedure-name')
    call add_part('requirement-construct = requirement-stmt [ use-stmt ] ... [ requirement-specification ] ... ')
    call add_rule(1703, 130, 'end-requirement-stmt')
    call add_rule(1704, 130, 'requirement-stmt = REQUIREMENT requirement-name {{ [ deferred-arg-name-list ] }}')
    call add_rule(1705, 130, 'requirement-specification = deferred-arg-decl-stmt')
    call add_rule(1705, 130, 'requirement-specification = interface-block')
    call add_rule(1706, 130, 'end-requirement-stmt = END REQUIREMENT [ requirement-name ]')
    call add_rule(1707, 130, 'require-stmt = REQUIRE [ :: ] requirement-name {{ [ instantiation-arg-spec-list ] }}')
    call add_rule(1708, 8, 'forall-header = ( [ type-spec :: ] forall-triplet-spec-list [ , scalar-mask-expr ] )')
    call add_rule(1708, 48, 'forall-header = ( forall-triplet-spec-list [ , scalar-mask-expr ] )')
    call add_rule(1709, 8, 'forall-triplet-spec = index-name = forall-limit : forall-limit [ : forall-step ]')
    call add_rule(1709, 48, 'forall-triplet-spec = index-name = subscript : subscript [ : stride ]')
    call add_rule(1710, 8, 'forall-limit = scalar-int-expr')
    call add_rule(1711, 8, 'forall-step = scalar-int-expr')
    call add_rule(1712, 8056, 'arithmetic-if-stmt = IF ( scalar-numeric-expr ) label , label , label')
    call add_rule(1713, 112, 'specification-stmt = access-stmt')
    call add_rule(1713, 112, 'specification-stmt = allocatable-stmt')
    call add_rule(1713, 16, 'specification-stmt = asynchronous-stmt')
    call add_rule(1713, 16, 'specification-stmt = bind-stmt')
    call add_rule(1713, 1904, 'specification-stmt = common-stmt')
    call add_rule(1713, 880, 'specification-stmt = data-stmt')
    call add_rule(1713, 3952, 'specification-stmt = dimension-stmt')
    call add_rule(1713, 3952, 'specification-stmt = equivalence-stmt')
    call add_rule(1713, 880, 'specification-stmt = external-stmt')
    call add_rule(1713, 112, 'specification-stmt = intent-stmt')
    call add_rule(1713, 368, 'specification-stmt = intrinsic-stmt')
    call add_rule(1713, 112, 'specification-stmt = namelist-stmt')
    call add_rule(1713, 112, 'specification-stmt = optional-stmt')
    call add_rule(1713, 112, 'specification-stmt = pointer-stmt')
    call add_rule(1713, 16, 'specification-stmt = protected-stmt')
    call add_rule(1713, 368, 'specification-stmt = save-stmt')
    call add_rule(1713, 112, 'specification-stmt = target-stmt')
    call add_rule(1713, 16, 'specification-stmt = volatile-stmt')
    call add_rule(1713, 16, 'specification-stmt = value-stmt')
    call add_rule(1713, 3952, 'specification-stmt = include-stmt')
    call add_rule(1713, 3072, 'specification-stmt = frequency-stmt')
    call add_rule(1714, 16, 'proc-binding-stmt = specific-binding')
    call add_rule(1714, 16, 'proc-binding-stmt = generic-binding')
    call add_rule(1714, 16, 'proc-binding-stmt = final-binding')
    call add_part('specific-binding = PROCEDURE [ ( interface-name ) ] [ [ , binding-attr-list ] :: ] ')
    call add_rule(1715, 16, 'binding-name [ => procedure-name ]')
    call add_rule(1716, 16, 'generic-binding = GENERIC [ , access-spec ] :: generic-spec => binding-name-list')
    call add_rule(1717, 16, 'final-binding = FINAL [ :: ] final-subroutine-name-list')
    call add_rule(1718, 16, 'null-init = expr')
    call add_rule(1719, 16, 'dtio-generic-spec = READ ( FORMATTED )')
    call add_rule(1719, 16, 'dtio-generic-spec = READ ( UNFORMATTED )')
    call add_rule(1719, 16, 'dtio-generic-spec = WRITE ( FORMATTED )')
    call add_rule(1719, 16, 'dtio-generic-spec = WRITE ( UNFORMATTED )')
    call add_rule(1720, 32, 'char-len-param-value = specification-expr')
    call add_rule(1720, 32, 'char-len-param-value = *')
    call add_rule(1721, 96, 'private-sequence-stmt = PRIVATE')
    call add_rule(1721, 96, 'private-sequence-stmt = SEQUENCE')
    call add_rule(1722, 352, 'external-file-unit = scalar-int-expr')
    call add_rule(1722, 512, 'external-file-unit = do-limit')
    call add_rule(1723, 32, 'only-rename = local-name => use-name')
    call add_rule(1724, 96, 'module-procedure-stmt = MODULE PROCEDURE procedure-name-list')
    call add_rule(1725, 8000, 'assign-stmt = ASSIGN label TO scalar-int-variable')
    call add_rule(1726, 4416, 'assigned-goto-stmt = GO TO scalar-int-variable [ [ , ] ( label-list ) ]')
    call add_rule(1726, 3584, 'assigned-goto-stmt = GO TO scalar-int-variable , ( label-list )')
    call add_rule(1727, 8000, 'pause-stmt = PAUSE [ stop-code ]')
    call add_rule(1728, 1856, 'executable-program = program-unit [ program-unit ] ...')
    call add_rule(1729, 128, 'script = script-part [ script-part ] ...')
    call add_rule(1730, 128, 'script-part = use-stmt')
    call add_rule(1730, 128, 'script-part = declaration-construct')
    call add_rule(1730, 128, 'script-part = execution-part-construct')
    call add_rule(1731, 128, 'inferred-declaration-stmt = variable-name := expr')
    call add_rule(1732, 3584, 'do-limit = int-literal-constant')
    call add_rule(1732, 3584, 'do-limit = scalar-int-variable-name')
    call add_rule(1733, 3072, 'punch-stmt = PUNCH label [ , output-item-list ]')
    call add_rule(1734, 3072, 'sense-light-stmt = SENSE LIGHT do-limit')
    call add_rule(1735, 3072, 'sense-stmt = IF ( SENSE LIGHT do-limit ) label , label')
    call add_rule(1735, 3072, 'sense-stmt = IF ( SENSE SWITCH do-limit ) label , label')
    call add_rule(1735, 3072, 'sense-stmt = IF ACCUMULATOR OVERFLOW label , label')
    call add_rule(1735, 3072, 'sense-stmt = IF QUOTIENT OVERFLOW label , label')
    call add_rule(1735, 3072, 'sense-stmt = IF DIVIDE CHECK label , label')
    call add_rule(1736, 3072, 'frequency-stmt = FREQUENCY frequency-list')
    call add_rule(1737, 3072, 'frequency = label ( int-literal-constant-list )')
    call add_rule(1738, 4096, 'bounds-remapping = lower-bound-expr : upper-bound-expr')
    call add_rule(1739, 4096, 'automatic-stmt = AUTOMATIC [ :: ] object-name-list')
    call add_rule(1740, 4096, 'static-stmt = STATIC [ :: ] object-name-list')
    call add_rule(1741, 4096, 'old-initialization = / data-stmt-value-list /')
    call add_rule(1742, 4096, 'cray-pointer-stmt = POINTER cray-pointer-list')
    call add_rule(1743, 4096, 'cray-pointer = ( scalar-int-variable-name , object-name [ ( array-spec ) ] )')
    call add_rule(1901, 8191, 'directive-stmt = OMP$DIRECTIVE rest-of-statement')
    call add_rule(1901, 8191, 'directive-stmt = ACC$DIRECTIVE rest-of-statement')
    call add_rule(1902, 8191, 'directive-declaration-stmt = OMP$DECLARATION rest-of-statement')
    call add_rule(1902, 8191, 'directive-declaration-stmt = ACC$DECLARATION rest-of-statement')
    call add_rule(1903, 8191, 'directive-construct = block')
    call add_rule(1904, 8191, 'directive-clause = name')
    call add_rule(1905, 8191, 'directive-private = name')
    call add_rule(507, 8191, 'declaration-construct = directive-declaration-stmt')
    call add_rule(510, 8191, 'execution-part-construct = directive-declaration-stmt')
    call add_rule(514, 8191, 'executable-construct = directive-stmt')
  end subroutine add_all_rules

end module syntax_rules
