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
end module rule_numbers

module syntax_rules
  use syntax, only: add_part, add_rule
  implicit none
  private
  public :: add_all_rules

contains

  subroutine add_all_rules()
    call add_rule(501, 447, 'program = program-unit [ program-unit ] ...')
    call add_rule(501, 3648, 'program = executable-program')
    call add_rule(501, 4096, 'program = main-program')
    call add_rule(502, 4095, 'program-unit = main-program')
    call add_rule(502, 3967, 'program-unit = external-subprogram')
    call add_rule(502, 511, 'program-unit = module')
    call add_rule(502, 271, 'program-unit = submodule')
    call add_rule(502, 1919, 'program-unit = block-data')
    call add_rule(502, 3967, 'program-unit = include-stmt')
    call add_rule(502, 256, 'program-unit = script')
    call add_rule(503, 3967, 'external-subprogram = function-subprogram')
    call add_rule(503, 3967, 'external-subprogram = subroutine-subprogram')
    call add_part('specification-part = [ use-stmt ] ... [ import-stmt ] ... [ implicit-part ] [ ')
    call add_rule(504, 285, 'declaration-construct ] ...')
    call add_part('specification-part = [ use-stmt ] ... [ import-stmt ] ... [ default-kind-stmt ] ... [ ')
    call add_rule(504, 2, 'implicit-part ] [ declaration-construct ] ...')
    call add_rule(504, 224, 'specification-part = [ use-stmt ] ... [ implicit-part ] [ declaration-construct ] ...')
    call add_rule(504, 512, 'specification-part = [ implicit-part ] [ declaration-construct ] ...')
    call add_rule(504, 7168, 'specification-part = [ declaration-construct ] ...')
    call add_rule(505, 1023, 'implicit-part = implicit-part-stmt [ implicit-part-stmt ] ...')
    call add_rule(506, 1023, 'implicit-part-stmt = implicit-stmt')
    call add_rule(506, 895, 'implicit-part-stmt = parameter-stmt')
    call add_rule(506, 895, 'implicit-part-stmt = format-stmt')
    call add_rule(506, 895, 'implicit-part-stmt = entry-stmt')
    call add_rule(507, 263, 'declaration-construct = specification-construct')
    call add_rule(507, 263, 'declaration-construct = data-stmt')
    call add_rule(507, 8063, 'declaration-construct = format-stmt')
    call add_rule(507, 895, 'declaration-construct = entry-stmt')
    call add_rule(507, 3967, 'declaration-construct = stmt-function-stmt')
    call add_rule(507, 248, 'declaration-construct = derived-type-def')
    call add_rule(507, 24, 'declaration-construct = enum-def')
    call add_rule(507, 248, 'declaration-construct = interface-block')
    call add_rule(507, 632, 'declaration-construct = parameter-stmt')
    call add_rule(507, 24, 'declaration-construct = procedure-declaration-stmt')
    call add_rule(507, 136, 'declaration-construct = other-specification-stmt')
    call add_rule(507, 1784, 'declaration-construct = type-declaration-stmt')
    call add_rule(507, 7792, 'declaration-construct = specification-stmt')
    call add_rule(508, 263, 'specification-construct = derived-type-def')
    call add_rule(508, 263, 'specification-construct = enum-def')
    call add_rule(508, 259, 'specification-construct = enumeration-type-def')
    call add_rule(508, 263, 'specification-construct = generic-stmt')
    call add_rule(508, 263, 'specification-construct = interface-block')
    call add_rule(508, 263, 'specification-construct = parameter-stmt')
    call add_rule(508, 263, 'specification-construct = procedure-declaration-stmt')
    call add_rule(508, 263, 'specification-construct = other-specification-stmt')
    call add_rule(508, 263, 'specification-construct = type-declaration-stmt')
    call add_rule(508, 2, 'specification-construct = instantiate-stmt')
    call add_rule(508, 2, 'specification-construct = require-stmt')
    call add_rule(508, 2, 'specification-construct = requirement-construct')
    call add_rule(508, 2, 'specification-construct = template-construct')
    call add_rule(509, 8191, 'execution-part = executable-construct [ execution-part-construct ] ...')
    call add_rule(510, 8191, 'execution-part-construct = executable-construct')
    call add_rule(510, 8063, 'execution-part-construct = format-stmt')
    call add_rule(510, 895, 'execution-part-construct = entry-stmt')
    call add_rule(510, 1919, 'execution-part-construct = data-stmt')
    call add_rule(510, 6144, 'execution-part-construct = specification-stmt')
    call add_rule(511, 399, 'internal-subprogram-part = contains-stmt [ internal-subprogram ] ...')
    call add_rule(511, 112, 'internal-subprogram-part = contains-stmt internal-subprogram [ internal-subprogram ] ...')
    call add_rule(512, 511, 'internal-subprogram = function-subprogram')
    call add_rule(512, 511, 'internal-subprogram = subroutine-subprogram')
    call add_rule(512, 2, 'internal-subprogram = templated-func-subprogram')
    call add_rule(512, 2, 'internal-subprogram = templated-subr-subprogram')
    call add_rule(513, 399, 'other-specification-stmt = access-stmt')
    call add_rule(513, 271, 'other-specification-stmt = allocatable-stmt')
    call add_rule(513, 271, 'other-specification-stmt = asynchronous-stmt')
    call add_rule(513, 271, 'other-specification-stmt = bind-stmt')
    call add_rule(513, 271, 'other-specification-stmt = codimension-stmt')
    call add_rule(513, 271, 'other-specification-stmt = contiguous-stmt')
    call add_rule(513, 271, 'other-specification-stmt = dimension-stmt')
    call add_rule(513, 399, 'other-specification-stmt = external-stmt')
    call add_rule(513, 271, 'other-specification-stmt = intent-stmt')
    call add_rule(513, 271, 'other-specification-stmt = intrinsic-stmt')
    call add_rule(513, 271, 'other-specification-stmt = namelist-stmt')
    call add_rule(513, 271, 'other-specification-stmt = optional-stmt')
    call add_rule(513, 271, 'other-specification-stmt = pointer-stmt')
    call add_rule(513, 271, 'other-specification-stmt = protected-stmt')
    call add_rule(513, 271, 'other-specification-stmt = save-stmt')
    call add_rule(513, 271, 'other-specification-stmt = target-stmt')
    call add_rule(513, 271, 'other-specification-stmt = volatile-stmt')
    call add_rule(513, 271, 'other-specification-stmt = value-stmt')
    call add_rule(513, 271, 'other-specification-stmt = common-stmt')
    call add_rule(513, 271, 'other-specification-stmt = equivalence-stmt')
    call add_rule(513, 271, 'other-specification-stmt = include-stmt')
    call add_rule(513, 2, 'other-specification-stmt = protected-target-stmt')
    call add_rule(513, 8, 'other-specification-stmt = data-stmt')
    call add_rule(514, 8191, 'executable-construct = action-stmt')
    call add_rule(514, 287, 'executable-construct = associate-construct')
    call add_rule(514, 271, 'executable-construct = block-construct')
    call add_rule(514, 511, 'executable-construct = case-construct')
    call add_rule(514, 263, 'executable-construct = change-team-construct')
    call add_rule(514, 271, 'executable-construct = critical-construct')
    call add_rule(514, 8191, 'executable-construct = do-construct')
    call add_rule(514, 1023, 'executable-construct = if-construct')
    call add_rule(514, 263, 'executable-construct = select-rank-construct')
    call add_rule(514, 287, 'executable-construct = select-type-construct')
    call add_rule(514, 383, 'executable-construct = where-construct')
    call add_rule(514, 319, 'executable-construct = forall-construct')
    call add_rule(514, 2, 'executable-construct = select-generic-rank-construct')
    call add_rule(514, 2, 'executable-construct = select-generic-type-construct')
    call add_rule(515, 511, 'action-stmt = allocate-stmt')
    call add_rule(515, 8191, 'action-stmt = assignment-stmt')
    call add_rule(515, 8063, 'action-stmt = backspace-stmt')
    call add_rule(515, 4095, 'action-stmt = call-stmt')
    call add_rule(515, 895, 'action-stmt = close-stmt')
    call add_rule(515, 8063, 'action-stmt = continue-stmt')
    call add_rule(515, 511, 'action-stmt = cycle-stmt')
    call add_rule(515, 511, 'action-stmt = deallocate-stmt')
    call add_rule(515, 8063, 'action-stmt = endfile-stmt')
    call add_rule(515, 271, 'action-stmt = error-stop-stmt')
    call add_rule(515, 263, 'action-stmt = event-post-stmt')
    call add_rule(515, 263, 'action-stmt = event-wait-stmt')
    call add_rule(515, 511, 'action-stmt = exit-stmt')
    call add_rule(515, 263, 'action-stmt = fail-image-stmt')
    call add_rule(515, 287, 'action-stmt = flush-stmt')
    call add_rule(515, 263, 'action-stmt = form-team-stmt')
    call add_rule(515, 8063, 'action-stmt = goto-stmt')
    call add_rule(515, 2047, 'action-stmt = if-stmt')
    call add_rule(515, 895, 'action-stmt = inquire-stmt')
    call add_rule(515, 271, 'action-stmt = lock-stmt')
    call add_rule(515, 259, 'action-stmt = notify-wait-stmt')
    call add_rule(515, 383, 'action-stmt = nullify-stmt')
    call add_rule(515, 895, 'action-stmt = open-stmt')
    call add_rule(515, 383, 'action-stmt = pointer-assignment-stmt')
    call add_rule(515, 7039, 'action-stmt = print-stmt')
    call add_rule(515, 8063, 'action-stmt = read-stmt')
    call add_rule(515, 4095, 'action-stmt = return-stmt')
    call add_rule(515, 8063, 'action-stmt = rewind-stmt')
    call add_rule(515, 8191, 'action-stmt = stop-stmt')
    call add_rule(515, 271, 'action-stmt = sync-all-stmt')
    call add_rule(515, 271, 'action-stmt = sync-images-stmt')
    call add_rule(515, 271, 'action-stmt = sync-memory-stmt')
    call add_rule(515, 263, 'action-stmt = sync-team-stmt')
    call add_rule(515, 271, 'action-stmt = unlock-stmt')
    call add_rule(515, 287, 'action-stmt = wait-stmt')
    call add_rule(515, 383, 'action-stmt = where-stmt')
    call add_rule(515, 8063, 'action-stmt = write-stmt')
    call add_rule(515, 8063, 'action-stmt = computed-goto-stmt')
    call add_rule(515, 319, 'action-stmt = forall-stmt')
    call add_rule(515, 8063, 'action-stmt = include-stmt')
    call add_rule(515, 7800, 'action-stmt = arithmetic-if-stmt')
    call add_rule(515, 7744, 'action-stmt = assign-stmt')
    call add_rule(515, 7744, 'action-stmt = assigned-goto-stmt')
    call add_rule(515, 7744, 'action-stmt = pause-stmt')
    call add_rule(515, 256, 'action-stmt = inferred-declaration-stmt')
    call add_rule(515, 6144, 'action-stmt = punch-stmt')
    call add_rule(515, 6144, 'action-stmt = sense-light-stmt')
    call add_rule(515, 6144, 'action-stmt = sense-stmt')
    call add_rule(516, 287, 'keyword = name')
    call add_rule(701, 415, 'type-param-value = scalar-int-expr')
    call add_rule(701, 2015, 'type-param-value = *')
    call add_rule(701, 415, 'type-param-value = :')
    call add_rule(701, 1600, 'type-param-value = specification-expr')
    call add_rule(702, 287, 'type-spec = intrinsic-type-spec')
    call add_rule(702, 287, 'type-spec = derived-type-spec')
    call add_rule(702, 259, 'type-spec = enum-type-spec')
    call add_rule(702, 259, 'type-spec = enumeration-type-spec')
    call add_rule(702, 2, 'type-spec = deferred-type-name')
    call add_rule(702, 96, 'type-spec = INTEGER [ kind-selector ]')
    call add_rule(702, 96, 'type-spec = REAL [ kind-selector ]')
    call add_rule(702, 1632, 'type-spec = DOUBLE PRECISION')
    call add_rule(702, 96, 'type-spec = COMPLEX [ kind-selector ]')
    call add_rule(702, 608, 'type-spec = CHARACTER [ char-selector ]')
    call add_rule(702, 96, 'type-spec = LOGICAL [ kind-selector ]')
    call add_rule(702, 96, 'type-spec = TYPE ( type-name )')
    call add_rule(702, 1536, 'type-spec = INTEGER')
    call add_rule(702, 1536, 'type-spec = REAL')
    call add_rule(702, 1536, 'type-spec = COMPLEX')
    call add_rule(702, 1536, 'type-spec = LOGICAL')
    call add_rule(704, 415, 'declaration-type-spec = intrinsic-type-spec')
    call add_rule(704, 271, 'declaration-type-spec = TYPE ( intrinsic-type-spec )')
    call add_rule(704, 415, 'declaration-type-spec = TYPE ( derived-type-spec )')
    call add_rule(704, 259, 'declaration-type-spec = TYPE ( enum-type-spec )')
    call add_rule(704, 259, 'declaration-type-spec = TYPE ( enumeration-type-spec )')
    call add_rule(704, 287, 'declaration-type-spec = CLASS ( derived-type-spec )')
    call add_rule(704, 287, 'declaration-type-spec = CLASS ( * )')
    call add_rule(704, 263, 'declaration-type-spec = TYPE ( * )')
    call add_rule(704, 259, 'declaration-type-spec = TYPEOF ( data-ref )')
    call add_rule(704, 259, 'declaration-type-spec = CLASSOF ( data-ref )')
    call add_rule(704, 2, 'declaration-type-spec = TYPE ( deferred-type-name )')
    call add_rule(704, 2, 'declaration-type-spec = CLASS ( deferred-type-name )')
    call add_rule(715, 415, 'intrinsic-type-spec = integer-type-spec')
    call add_rule(715, 287, 'intrinsic-type-spec = REAL [ kind-selector ]')
    call add_rule(715, 287, 'intrinsic-type-spec = DOUBLE PRECISION')
    call add_rule(715, 287, 'intrinsic-type-spec = COMPLEX [ kind-selector ]')
    call add_rule(715, 287, 'intrinsic-type-spec = CHARACTER [ char-selector ]')
    call add_rule(715, 287, 'intrinsic-type-spec = LOGICAL [ kind-selector ]')
    call add_rule(715, 128, 'intrinsic-type-spec = LOGICAL')
    call add_rule(715, 128, 'intrinsic-type-spec = CHARACTER char-selector')
    call add_rule(716, 415, 'integer-type-spec = INTEGER [ kind-selector ]')
    call add_rule(717, 399, 'kind-selector = ( [ KIND = ] scalar-int-constant-expr )')
    call add_rule(717, 112, 'kind-selector = ( [ KIND = ] scalar-int-initialization-expr )')
    call add_rule(732, 511, 'char-selector = length-selector')
    call add_rule(732, 271, 'char-selector = ( LEN = type-param-value , KIND = scalar-int-constant-expr )')
    call add_rule(732, 271, 'char-selector = ( type-param-value , [ KIND = ] scalar-int-constant-expr )')
    call add_rule(732, 271, 'char-selector = ( KIND = scalar-int-constant-expr [ , LEN = type-param-value ] )')
    call add_rule(732, 80, 'char-selector = ( LEN = type-param-value , KIND = scalar-int-initialization-expr )')
    call add_rule(732, 80, 'char-selector = ( type-param-value , [ KIND = ] scalar-int-initialization-expr )')
    call add_rule(732, 80, 'char-selector = ( KIND = scalar-int-initialization-expr [ , LEN = type-param-value ] )')
    call add_rule(732, 32, 'char-selector = ( LEN = char-len-param-value , KIND = scalar-int-initialization-expr )')
    call add_rule(732, 32, 'char-selector = ( char-len-param-value , [ KIND = ] scalar-int-initialization-expr )')
    call add_rule(732, 32, 'char-selector = ( KIND = scalar-int-initialization-expr [ , LEN = char-len-param-value ] )')
    call add_rule(732, 512, 'char-selector = * char-length [ , ]')
    call add_rule(733, 351, 'length-selector = ( [ LEN = ] type-param-value )')
    call add_rule(733, 383, 'length-selector = * char-length')
    call add_rule(733, 32, 'length-selector = ( [ LEN = ] char-len-param-value )')
    call add_rule(733, 128, 'length-selector = ( LEN = type-param-value )')
    call add_rule(734, 1887, 'char-length = ( type-param-value )')
    call add_rule(734, 271, 'char-length = int-literal-constant')
    call add_rule(734, 1648, 'char-length = scalar-int-literal-constant')
    call add_rule(734, 32, 'char-length = ( char-len-param-value )')
    call add_part('derived-type-def = derived-type-stmt [ type-param-def-stmt ] ... [ private-or-sequence ] ... [ ')
    call add_rule(737, 287, 'component-part ] [ type-bound-procedure-part ] end-type-stmt')
    call add_part('derived-type-def = derived-type-stmt [ private-sequence-stmt ] ... component-def-stmt [ ')
    call add_rule(737, 96, 'component-def-stmt ] ... end-type-stmt')
    call add_rule(737, 128, 'derived-type-def = derived-type-stmt [ component-part ] end-type-stmt')
    call add_part('derived-type-stmt = TYPE [ [ , type-attr-spec-list ] :: ] type-name [ ( type-param-name-list ) ')
    call add_rule(738, 287, ']')
    call add_rule(738, 96, 'derived-type-stmt = TYPE [ [ , access-spec ] :: ] type-name')
    call add_rule(738, 128, 'derived-type-stmt = TYPE [ , access-spec ] :: type-name')
    call add_rule(739, 287, 'type-attr-spec = ABSTRACT')
    call add_rule(739, 287, 'type-attr-spec = access-spec')
    call add_rule(739, 287, 'type-attr-spec = BIND ( C )')
    call add_rule(739, 287, 'type-attr-spec = EXTENDS ( parent-type-name )')
    call add_rule(739, 2, 'type-attr-spec = PURE')
    call add_rule(739, 2, 'type-attr-spec = SIMPLE')
    call add_rule(740, 287, 'private-or-sequence = private-components-stmt')
    call add_rule(740, 287, 'private-or-sequence = sequence-stmt')
    call add_rule(741, 511, 'end-type-stmt = END TYPE [ type-name ]')
    call add_rule(742, 287, 'sequence-stmt = SEQUENCE')
    call add_rule(743, 263, 'type-param-def-stmt = integer-type-spec , type-param-attr-spec :: type-param-decl-list')
    call add_rule(743, 24, 'type-param-def-stmt = INTEGER [ kind-selector ] , type-param-attr-spec :: type-param-decl-list')
    call add_rule(744, 271, 'type-param-decl = type-param-name [ = scalar-int-constant-expr ]')
    call add_rule(744, 16, 'type-param-decl = type-param-name [ = scalar-int-initialization-expr ]')
    call add_rule(745, 287, 'type-param-attr-spec = KIND')
    call add_rule(745, 287, 'type-param-attr-spec = LEN')
    call add_rule(746, 415, 'component-part = [ component-def-stmt ] ...')
    call add_rule(747, 415, 'component-def-stmt = data-component-def-stmt')
    call add_rule(747, 287, 'component-def-stmt = proc-component-def-stmt')
    call add_rule(747, 96, 'component-def-stmt = type-spec [ [ , component-attr-spec-list ] :: ] component-decl-list')
    call add_part('data-component-def-stmt = declaration-type-spec [ [ , component-attr-spec-list ] :: ] ')
    call add_rule(748, 415, 'component-decl-list')
    call add_rule(749, 287, 'component-attr-spec = access-spec')
    call add_rule(749, 415, 'component-attr-spec = ALLOCATABLE')
    call add_rule(749, 271, 'component-attr-spec = CODIMENSION { coarray-spec }')
    call add_rule(749, 271, 'component-attr-spec = CONTIGUOUS')
    call add_rule(749, 383, 'component-attr-spec = DIMENSION ( component-array-spec )')
    call add_rule(749, 383, 'component-attr-spec = POINTER')
    call add_rule(749, 2, 'component-attr-spec = PROTECTED_TARGET')
    call add_part('component-decl = component-name [ ( component-array-spec ) ] [ { coarray-spec } ] [ * ')
    call add_rule(750, 271, 'char-length ] [ component-initialization ]')
    call add_part('component-decl = component-name [ ( component-array-spec ) ] [ * char-length ] [ ')
    call add_rule(750, 48, 'component-initialization ]')
    call add_rule(750, 64, 'component-decl = component-name [ ( component-array-spec ) ] [ * char-length ]')
    call add_rule(750, 128, 'component-decl = component-name [ ( component-array-spec ) ] [ component-initialization ]')
    call add_rule(751, 511, 'component-array-spec = explicit-shape-spec-list')
    call add_rule(751, 511, 'component-array-spec = deferred-shape-spec-list')
    call add_part('proc-component-def-stmt = PROCEDURE ( [ proc-interface ] ) , proc-component-attr-spec-list :: ')
    call add_rule(752, 287, 'proc-decl-list')
    call add_rule(753, 287, 'proc-component-attr-spec = access-spec')
    call add_rule(753, 287, 'proc-component-attr-spec = NOPASS')
    call add_rule(753, 287, 'proc-component-attr-spec = PASS [ ( arg-name ) ]')
    call add_rule(753, 287, 'proc-component-attr-spec = POINTER')
    call add_rule(754, 447, 'component-initialization = = expr')
    call add_rule(754, 319, 'component-initialization = => expr')
    call add_rule(756, 287, 'private-components-stmt = PRIVATE')
    call add_part('type-bound-procedure-part = contains-stmt [ binding-private-stmt ] [ type-bound-proc-binding ] ')
    call add_rule(757, 271, '...')
    call add_part('type-bound-procedure-part = contains-stmt [ binding-private-stmt ] proc-binding-stmt [ ')
    call add_rule(757, 16, 'proc-binding-stmt ] ...')
    call add_rule(758, 287, 'binding-private-stmt = PRIVATE')
    call add_rule(759, 271, 'type-bound-proc-binding = type-bound-procedure-stmt')
    call add_rule(759, 271, 'type-bound-proc-binding = type-bound-generic-stmt')
    call add_rule(759, 271, 'type-bound-proc-binding = final-procedure-stmt')
    call add_rule(760, 271, 'type-bound-procedure-stmt = PROCEDURE [ [ , binding-attr-list ] :: ] type-bound-proc-decl-list')
    call add_part('type-bound-procedure-stmt = PROCEDURE ( interface-name ) , binding-attr-list :: ')
    call add_rule(760, 271, 'binding-name-list')
    call add_rule(761, 271, 'type-bound-proc-decl = binding-name [ => procedure-name ]')
    call add_rule(762, 271, 'type-bound-generic-stmt = GENERIC [ , access-spec ] :: generic-spec => binding-name-list')
    call add_rule(763, 287, 'binding-attr = access-spec')
    call add_rule(763, 287, 'binding-attr = DEFERRED')
    call add_rule(763, 287, 'binding-attr = NON_OVERRIDABLE')
    call add_rule(763, 287, 'binding-attr = NOPASS')
    call add_rule(763, 287, 'binding-attr = PASS [ ( arg-name ) ]')
    call add_rule(764, 271, 'final-procedure-stmt = FINAL [ :: ] final-subroutine-name-list')
    call add_rule(765, 287, 'derived-type-spec = type-name [ ( type-param-spec-list ) ]')
    call add_rule(765, 128, 'derived-type-spec = type-name')
    call add_rule(766, 287, 'type-param-spec = [ keyword = ] type-param-value')
    call add_rule(770, 287, 'enum-def = enum-def-stmt enumerator-def-stmt [ enumerator-def-stmt ] ... end-enum-stmt')
    call add_rule(771, 257, 'enum-def-stmt = ENUM , BIND ( C ) [ :: enum-type-name ]')
    call add_rule(771, 2, 'enum-def-stmt = ENUM [ kind-selector ] , BIND ( C ) [ :: enum-type-name ]')
    call add_rule(771, 2, 'enum-def-stmt = ENUM [ kind-selector ] , BIND ( C ) , access-spec :: enum-type-name')
    call add_rule(771, 2, 'enum-def-stmt = ENUM [ kind-selector ] , access-spec , BIND ( C ) :: enum-type-name')
    call add_rule(771, 28, 'enum-def-stmt = ENUM , BIND ( C )')
    call add_rule(772, 285, 'enumerator-def-stmt = ENUMERATOR [ :: ] enumerator-list')
    call add_rule(772, 2, 'enumerator-def-stmt = ENUMERATOR [ [ , access-spec ] :: ] enumerator-list')
    call add_rule(773, 271, 'enumerator = named-constant [ = scalar-int-constant-expr ]')
    call add_rule(773, 2, 'enumerator = named-constant [ = boz-literal-constant ]')
    call add_rule(773, 16, 'enumerator = named-constant [ = scalar-int-initialization-expr ]')
    call add_rule(774, 287, 'end-enum-stmt = END ENUM')
    call add_rule(775, 259, 'enum-type-spec = enum-type-name')
    call add_part('enumeration-type-def = enumeration-type-stmt enumeration-enumerator-stmt [ ')
    call add_rule(777, 259, 'enumeration-enumerator-stmt ] ... end-enumeration-type-stmt')
    call add_rule(778, 259, 'enumeration-type-stmt = ENUMERATION TYPE [ [ , access-spec ] :: ] enumeration-type-name')
    call add_rule(780, 257, 'enumeration-enumerator-stmt = ENUMERATOR [ :: ] enumerator-name-list')
    call add_rule(780, 2, 'enumeration-enumerator-stmt = ENUMERATOR [ [ , access-spec ] :: ] enumerator-name-list')
    call add_rule(781, 259, 'end-enumeration-type-stmt = END ENUMERATION TYPE [ enumeration-type-name ]')
    call add_rule(782, 259, 'enumeration-type-spec = enumeration-type-name')
    call add_rule(801, 415, 'type-declaration-stmt = declaration-type-spec [ [ , attr-spec ] ... :: ] entity-decl-list')
    call add_rule(801, 1919, 'type-declaration-stmt = CHARACTER * char-length , entity-decl-list')
    call add_rule(801, 2, 'type-declaration-stmt = generic-type-spec [ [ , attr-spec ] ... :: ] entity-decl-list')
    call add_rule(801, 96, 'type-declaration-stmt = type-spec [ [ , attr-spec ] ... :: ] entity-decl-list')
    call add_rule(801, 1536, 'type-declaration-stmt = type-spec entity-decl-list')
    call add_rule(802, 511, 'attr-spec = access-spec')
    call add_rule(802, 511, 'attr-spec = ALLOCATABLE')
    call add_rule(802, 287, 'attr-spec = ASYNCHRONOUS')
    call add_rule(802, 271, 'attr-spec = CODIMENSION { coarray-spec }')
    call add_rule(802, 271, 'attr-spec = CONTIGUOUS')
    call add_rule(802, 383, 'attr-spec = DIMENSION ( array-spec )')
    call add_rule(802, 511, 'attr-spec = EXTERNAL')
    call add_rule(802, 511, 'attr-spec = INTENT ( intent-spec )')
    call add_rule(802, 383, 'attr-spec = INTRINSIC')
    call add_rule(802, 287, 'attr-spec = language-binding-spec')
    call add_rule(802, 383, 'attr-spec = OPTIONAL')
    call add_rule(802, 511, 'attr-spec = PARAMETER')
    call add_rule(802, 383, 'attr-spec = POINTER')
    call add_rule(802, 287, 'attr-spec = PROTECTED')
    call add_rule(802, 259, 'attr-spec = rank-clause')
    call add_rule(802, 383, 'attr-spec = SAVE')
    call add_rule(802, 383, 'attr-spec = TARGET')
    call add_rule(802, 287, 'attr-spec = VALUE')
    call add_rule(802, 287, 'attr-spec = VOLATILE')
    call add_rule(802, 2, 'attr-spec = PROTECTED_TARGET')
    call add_part('entity-decl = object-name [ ( array-spec ) ] [ { coarray-spec } ] [ * char-length ] [ ')
    call add_rule(803, 271, 'initialization ]')
    call add_rule(803, 383, 'entity-decl = function-name [ * char-length ]')
    call add_rule(803, 48, 'entity-decl = object-name [ ( array-spec ) ] [ * char-length ] [ initialization ]')
    call add_rule(803, 64, 'entity-decl = object-name [ ( array-spec ) ] [ * char-length ] [ = initialization-expr ]')
    call add_rule(803, 128, 'entity-decl = object-name [ ( array-spec ) ] [ initialization ]')
    call add_rule(803, 1536, 'entity-decl = object-name [ ( array-spec ) ] [ * char-length ]')
    call add_rule(805, 447, 'initialization = = expr')
    call add_rule(805, 319, 'initialization = => expr')
    call add_rule(807, 511, 'access-spec = PUBLIC')
    call add_rule(807, 511, 'access-spec = PRIVATE')
    call add_rule(808, 269, 'language-binding-spec = BIND ( C [ , NAME = scalar-default-char-constant-expr ] )')
    call add_rule(808, 2, 'language-binding-spec = BIND ( C [ , NAME = scalar-system-char-constant-expr ] )')
    call add_rule(808, 16, 'language-binding-spec = BIND ( C [ , NAME = scalar-char-initialization-expr ] )')
    call add_rule(809, 271, 'coarray-spec = deferred-coshape-spec-list')
    call add_rule(809, 271, 'coarray-spec = explicit-coshape-spec')
    call add_rule(810, 271, 'deferred-coshape-spec = :')
    call add_rule(811, 271, 'explicit-coshape-spec = [ [ lower-cobound : ] upper-cobound , ] ... [ lower-cobound : ] *')
    call add_rule(812, 271, 'lower-cobound = specification-expr')
    call add_rule(813, 271, 'upper-cobound = specification-expr')
    call add_rule(814, 2047, 'array-spec = explicit-shape-spec-list')
    call add_rule(814, 259, 'array-spec = explicit-shape-bounds-spec')
    call add_rule(814, 511, 'array-spec = assumed-shape-spec-list')
    call add_rule(814, 259, 'array-spec = assumed-shape-bounds-spec')
    call add_rule(814, 511, 'array-spec = deferred-shape-spec-list')
    call add_rule(814, 895, 'array-spec = assumed-size-spec')
    call add_rule(814, 263, 'array-spec = implied-shape-spec')
    call add_rule(814, 263, 'array-spec = implied-shape-or-assumed-size-spec')
    call add_rule(814, 263, 'array-spec = assumed-rank-spec')
    call add_rule(814, 2, 'array-spec = implied-rank-spec')
    call add_rule(814, 136, 'array-spec = implied-shape-spec-list')
    call add_rule(814, 6144, 'array-spec = int-literal-constant [ , int-literal-constant [ , int-literal-constant ] ]')
    call add_rule(815, 1023, 'explicit-shape-spec = [ lower-bound : ] upper-bound')
    call add_rule(815, 1024, 'explicit-shape-spec = upper-bound')
    call add_rule(816, 1023, 'lower-bound = specification-expr')
    call add_rule(817, 1023, 'upper-bound = specification-expr')
    call add_rule(817, 1024, 'upper-bound = do-limit')
    call add_rule(818, 259, 'explicit-shape-bounds-spec = [ explicit-bounds-expr : ] explicit-bounds-expr')
    call add_rule(818, 259, 'explicit-shape-bounds-spec = lower-bound : explicit-bounds-expr')
    call add_rule(818, 259, 'explicit-shape-bounds-spec = explicit-bounds-expr : upper-bound')
    call add_rule(820, 511, 'assumed-shape-spec = [ lower-bound ] :')
    call add_rule(821, 259, 'assumed-shape-bounds-spec = explicit-bounds-expr :')
    call add_rule(822, 511, 'deferred-shape-spec = :')
    call add_rule(823, 263, 'assumed-implied-spec = [ lower-bound : ] *')
    call add_rule(824, 263, 'assumed-size-spec = explicit-shape-spec-list , assumed-implied-spec')
    call add_rule(824, 8, 'assumed-size-spec = [ explicit-shape-spec , ] ... [ lower-bound : ] *')
    call add_rule(824, 624, 'assumed-size-spec = [ explicit-shape-spec-list , ] [ lower-bound : ] *')
    call add_rule(826, 263, 'implied-shape-or-assumed-size-spec = assumed-implied-spec')
    call add_rule(827, 263, 'implied-shape-spec = assumed-implied-spec , assumed-implied-spec-list')
    call add_rule(827, 8, 'implied-shape-spec = [ lower-bound : ] *')
    call add_rule(827, 128, 'implied-shape-spec = *')
    call add_rule(828, 263, 'assumed-rank-spec = ..')
    call add_rule(830, 511, 'intent-spec = IN')
    call add_rule(830, 511, 'intent-spec = OUT')
    call add_rule(830, 511, 'intent-spec = INOUT')
    call add_rule(830, 511, 'intent-spec = IN OUT')
    call add_rule(831, 257, 'rank-clause = RANK ( scalar-int-constant-expr )')
    call add_rule(831, 2, 'rank-clause = RANK ( rank-spec-list )')
    call add_rule(834, 511, 'access-stmt = access-spec [ [ :: ] access-id-list ]')
    call add_rule(835, 511, 'access-id = access-name')
    call add_rule(835, 511, 'access-id = generic-spec')
    call add_rule(836, 271, 'allocatable-stmt = ALLOCATABLE [ :: ] allocatable-decl-list')
    call add_part('allocatable-stmt = ALLOCATABLE [ :: ] object-name [ ( deferred-shape-spec-list ) ] [ , ')
    call add_rule(836, 16, 'object-name [ ( deferred-shape-spec-list ) ] ] ...')
    call add_part('allocatable-stmt = ALLOCATABLE [ :: ] array-name [ ( deferred-shape-spec-list ) ] [ , ')
    call add_rule(836, 96, 'array-name [ ( deferred-shape-spec-list ) ] ] ...')
    call add_rule(837, 271, 'allocatable-decl = object-name [ ( array-spec ) ] [ { coarray-spec } ]')
    call add_rule(838, 287, 'asynchronous-stmt = ASYNCHRONOUS [ :: ] object-name-list')
    call add_rule(839, 287, 'bind-stmt = language-binding-spec [ :: ] bind-entity-list')
    call add_rule(840, 287, 'bind-entity = entity-name')
    call add_rule(840, 287, 'bind-entity = / common-block-name /')
    call add_rule(841, 271, 'codimension-stmt = CODIMENSION [ :: ] codimension-decl-list')
    call add_rule(842, 271, 'codimension-decl = coarray-name { coarray-spec }')
    call add_rule(843, 271, 'contiguous-stmt = CONTIGUOUS [ :: ] object-name-list')
    call add_rule(844, 895, 'data-stmt = DATA data-stmt-set [ [ , ] data-stmt-set ] ...')
    call add_rule(844, 1024, 'data-stmt = DATA data-stmt-set [ , data-stmt-set ] ...')
    call add_rule(845, 1919, 'data-stmt-set = data-stmt-object-list / data-stmt-value-list /')
    call add_rule(846, 1919, 'data-stmt-object = variable')
    call add_rule(846, 895, 'data-stmt-object = data-implied-do')
    call add_part('data-implied-do = ( data-i-do-object-list , [ integer-type-spec :: ] data-i-do-variable = ')
    call add_rule(847, 263, 'scalar-int-constant-expr , scalar-int-constant-expr [ , scalar-int-constant-expr ] )')
    call add_part('data-implied-do = ( data-i-do-object-list , data-i-do-variable = scalar-int-constant-expr , ')
    call add_rule(847, 8, 'scalar-int-constant-expr [ , scalar-int-constant-expr ] )')
    call add_part('data-implied-do = ( data-i-do-object-list , data-i-do-variable = scalar-int-expr , ')
    call add_rule(847, 624, 'scalar-int-expr [ , scalar-int-expr ] )')
    call add_rule(848, 895, 'data-i-do-object = variable')
    call add_rule(848, 895, 'data-i-do-object = data-implied-do')
    call add_rule(850, 1919, 'data-stmt-value = data-value [ * data-value ]')
    call add_rule(855, 383, 'dimension-stmt = DIMENSION [ :: ] array-name ( array-spec ) [ , array-name ( array-spec ) ] ...')
    call add_rule(855, 7680, 'dimension-stmt = DIMENSION array-name ( array-spec ) [ , array-name ( array-spec ) ] ...')
    call add_rule(856, 383, 'intent-stmt = INTENT ( intent-spec ) [ :: ] dummy-arg-name-list')
    call add_rule(857, 383, 'optional-stmt = OPTIONAL [ :: ] dummy-arg-name-list')
    call add_rule(858, 895, 'parameter-stmt = PARAMETER ( named-constant-def-list )')
    call add_rule(859, 271, 'named-constant-def = named-constant = constant-expr')
    call add_rule(859, 624, 'named-constant-def = named-constant = initialization-expr')
    call add_rule(860, 287, 'pointer-stmt = POINTER [ :: ] pointer-decl-list')
    call add_part('pointer-stmt = POINTER [ :: ] object-name [ ( deferred-shape-spec-list ) ] [ , object-name [ ( ')
    call add_rule(860, 96, 'deferred-shape-spec-list ) ] ] ...')
    call add_rule(861, 287, 'pointer-decl = object-name [ ( deferred-shape-spec-list ) ]')
    call add_rule(861, 259, 'pointer-decl = procptr-entity-name')
    call add_rule(861, 28, 'pointer-decl = proc-entity-name')
    call add_rule(862, 287, 'protected-stmt = PROTECTED [ :: ] entity-name-list')
    call add_rule(864, 383, 'save-stmt = SAVE [ [ :: ] saved-entity-list ]')
    call add_rule(864, 512, 'save-stmt = SAVE [ saved-entity-list ]')
    call add_rule(865, 895, 'saved-entity = object-name')
    call add_rule(865, 287, 'saved-entity = proc-pointer-name')
    call add_rule(865, 895, 'saved-entity = / common-block-name /')
    call add_rule(867, 271, 'target-stmt = TARGET [ :: ] target-decl-list')
    call add_part('target-stmt = TARGET [ :: ] object-name [ ( array-spec ) ] [ , object-name [ ( array-spec ) ] ')
    call add_rule(867, 112, '] ...')
    call add_rule(868, 271, 'target-decl = object-name [ ( array-spec ) ] [ { coarray-spec } ]')
    call add_rule(869, 287, 'value-stmt = VALUE [ :: ] dummy-arg-name-list')
    call add_rule(870, 287, 'volatile-stmt = VOLATILE [ :: ] object-name-list')
    call add_rule(874, 895, 'implicit-stmt = IMPLICIT implicit-spec-list')
    call add_rule(874, 263, 'implicit-stmt = IMPLICIT NONE [ ( [ implicit-none-spec-list ] ) ]')
    call add_rule(874, 248, 'implicit-stmt = IMPLICIT NONE')
    call add_rule(875, 287, 'implicit-spec = declaration-type-spec ( letter-spec-list )')
    call add_rule(875, 895, 'implicit-spec = INTEGER ( letter-spec-list )')
    call add_rule(875, 895, 'implicit-spec = REAL ( letter-spec-list )')
    call add_rule(875, 895, 'implicit-spec = COMPLEX ( letter-spec-list )')
    call add_rule(875, 895, 'implicit-spec = LOGICAL ( letter-spec-list )')
    call add_rule(875, 895, 'implicit-spec = CHARACTER ( letter-spec-list )')
    call add_rule(875, 895, 'implicit-spec = TYPE ( type-name ) ( letter-spec-list )')
    call add_rule(875, 608, 'implicit-spec = type-spec ( letter-spec-list )')
    call add_rule(876, 895, 'letter-spec = letter-name [ - letter-name ]')
    call add_rule(877, 263, 'implicit-none-spec = EXTERNAL')
    call add_rule(877, 263, 'implicit-none-spec = TYPE')
    call add_rule(878, 287, 'import-stmt = IMPORT [ [ :: ] import-name-list ]')
    call add_rule(878, 263, 'import-stmt = IMPORT , ONLY : import-name-list')
    call add_rule(878, 263, 'import-stmt = IMPORT , NONE')
    call add_rule(878, 263, 'import-stmt = IMPORT , ALL')
    call add_part('namelist-stmt = NAMELIST / namelist-group-name / namelist-group-object-list [ [ , ] / ')
    call add_rule(879, 381, 'namelist-group-name / namelist-group-object-list ] ...')
    call add_part('namelist-stmt = NAMELIST / namelist-group-name / namelist-group-object-list [ [ , ] / ')
    call add_rule(879, 2, 'namelist-group-name / namelist-group-object-list ]')
    call add_rule(880, 383, 'namelist-group-object = variable-name')
    call add_rule(881, 8063, 'equivalence-stmt = EQUIVALENCE equivalence-set-list')
    call add_rule(882, 8063, 'equivalence-set = ( equivalence-object , equivalence-object-list )')
    call add_rule(883, 8063, 'equivalence-object = object-variable')
    call add_part('common-stmt = COMMON [ / [ common-block-name ] / ] common-block-object-list [ [ , ] / [ ')
    call add_rule(884, 895, 'common-block-name ] / common-block-object-list ] ...')
    call add_part('common-stmt = COMMON [ / [ common-block-name ] / ] common-block-object-list [ / [ ')
    call add_rule(884, 1024, 'common-block-name ] / common-block-object-list ]')
    call add_rule(884, 2048, 'common-stmt = COMMON common-block-object-list')
    call add_rule(885, 271, 'common-block-object = variable-name [ ( array-spec ) ]')
    call add_rule(885, 1648, 'common-block-object = variable-name [ ( explicit-shape-spec-list ) ]')
    call add_rule(885, 16, 'common-block-object = proc-pointer-name')
    call add_rule(885, 2048, 'common-block-object = variable-name')
    call add_rule(911, 383, 'data-ref = part-ref [ % part-ref ] ...')
    call add_rule(912, 271, 'part-ref = part-name [ ( section-subscript-list ) ] [ image-selector ]')
    call add_rule(912, 112, 'part-ref = part-name [ ( section-subscript-list ) ]')
    call add_rule(913, 383, 'structure-component = data-ref')
    call add_rule(920, 383, 'subscript = scalar-int-expr')
    call add_rule(921, 259, 'multiple-subscript = @ int-expr')
    call add_rule(922, 383, 'section-subscript = subscript')
    call add_rule(922, 259, 'section-subscript = multiple-subscript')
    call add_rule(922, 383, 'section-subscript = subscript-triplet')
    call add_rule(922, 259, 'section-subscript = multiple-subscript-triplet')
    call add_rule(922, 383, 'section-subscript = vector-subscript')
    call add_rule(923, 383, 'subscript-triplet = [ subscript ] : [ subscript ] [ : stride ]')
    call add_rule(924, 259, 'multiple-subscript-triplet = @ [ int-expr ] : [ int-expr ] [ : int-expr ]')
    call add_rule(925, 383, 'stride = scalar-int-expr')
    call add_rule(926, 383, 'vector-subscript = int-expr')
    call add_rule(927, 263, 'image-selector = { cosubscript-list [ , image-selector-spec-list ] }')
    call add_rule(927, 8, 'image-selector = { cosubscript-list }')
    call add_rule(928, 271, 'cosubscript = scalar-int-expr')
    call add_rule(929, 259, 'image-selector-spec = NOTIFY = notify-variable')
    call add_rule(929, 263, 'image-selector-spec = STAT = stat-variable')
    call add_rule(929, 263, 'image-selector-spec = TEAM = team-value')
    call add_rule(929, 263, 'image-selector-spec = TEAM_NUMBER = scalar-int-expr')
    call add_rule(930, 287, 'allocate-stmt = ALLOCATE ( [ type-spec :: ] allocation-list [ , alloc-opt-list ] )')
    call add_rule(930, 96, 'allocate-stmt = ALLOCATE ( allocation-list [ , STAT = stat-variable ] )')
    call add_rule(930, 128, 'allocate-stmt = ALLOCATE ( allocation-list )')
    call add_rule(931, 287, 'alloc-opt = ERRMSG = errmsg-variable')
    call add_rule(931, 271, 'alloc-opt = MOLD = source-expr')
    call add_rule(931, 287, 'alloc-opt = SOURCE = source-expr')
    call add_rule(931, 287, 'alloc-opt = STAT = stat-variable')
    call add_rule(934, 511, 'allocation = allocate-object-variable')
    call add_rule(935, 511, 'allocate-object = allocate-object-variable')
    call add_rule(943, 383, 'nullify-stmt = NULLIFY ( pointer-object-list )')
    call add_rule(944, 383, 'pointer-object = variable-name')
    call add_rule(944, 383, 'pointer-object = structure-component')
    call add_rule(944, 287, 'pointer-object = proc-pointer-name')
    call add_rule(945, 287, 'deallocate-stmt = DEALLOCATE ( allocate-object-list [ , dealloc-opt-list ] )')
    call add_rule(945, 96, 'deallocate-stmt = DEALLOCATE ( allocate-object-list [ , STAT = stat-variable ] )')
    call add_rule(945, 128, 'deallocate-stmt = DEALLOCATE ( allocate-object-list )')
    call add_rule(946, 287, 'dealloc-opt = STAT = stat-variable')
    call add_rule(946, 287, 'dealloc-opt = ERRMSG = errmsg-variable')
    call add_rule(1033, 8191, 'assignment-stmt = variable = expr')
    call add_rule(1034, 383, 'pointer-assignment-stmt = data-pointer-object-variable => data-target-expr')
    call add_rule(1042, 319, 'where-stmt = WHERE ( mask-expr ) where-assignment-stmt')
    call add_rule(1042, 64, 'where-stmt = WHERE ( mask-expr ) assignment-stmt')
    call add_part('where-construct = where-construct-stmt [ where-body-construct ] ... [ masked-elsewhere-stmt [ ')
    call add_rule(1043, 319, 'where-body-construct ] ... ] ... [ elsewhere-stmt [ where-body-construct ] ... ] end-where-stmt')
    call add_part('where-construct = where-construct-stmt [ assignment-stmt ] ... [ elsewhere-stmt [ ')
    call add_rule(1043, 64, 'assignment-stmt ] ... ] end-where-stmt')
    call add_rule(1044, 319, 'where-construct-stmt = [ where-construct-name : ] WHERE ( mask-expr )')
    call add_rule(1044, 64, 'where-construct-stmt = WHERE ( mask-expr )')
    call add_rule(1045, 319, 'where-body-construct = where-assignment-stmt')
    call add_rule(1045, 319, 'where-body-construct = where-stmt')
    call add_rule(1045, 319, 'where-body-construct = where-construct')
    call add_rule(1046, 319, 'where-assignment-stmt = assignment-stmt')
    call add_rule(1048, 319, 'masked-elsewhere-stmt = ELSEWHERE ( mask-expr ) [ where-construct-name ]')
    call add_rule(1048, 319, 'masked-elsewhere-stmt = ELSE WHERE ( mask-expr ) [ where-construct-name ]')
    call add_rule(1049, 319, 'elsewhere-stmt = ELSEWHERE [ where-construct-name ]')
    call add_rule(1049, 383, 'elsewhere-stmt = ELSE WHERE [ where-construct-name ]')
    call add_rule(1049, 64, 'elsewhere-stmt = ELSEWHERE')
    call add_rule(1050, 319, 'end-where-stmt = END WHERE [ where-construct-name ]')
    call add_rule(1050, 64, 'end-where-stmt = END WHERE')
    call add_rule(1051, 319, 'forall-construct = forall-construct-stmt [ forall-body-construct ] ... end-forall-stmt')
    call add_rule(1052, 263, 'forall-construct-stmt = [ forall-construct-name : ] FORALL concurrent-header')
    call add_rule(1052, 56, 'forall-construct-stmt = [ forall-construct-name : ] FORALL forall-header')
    call add_rule(1053, 319, 'forall-body-construct = forall-assignment-stmt')
    call add_rule(1053, 319, 'forall-body-construct = where-stmt')
    call add_rule(1053, 319, 'forall-body-construct = where-construct')
    call add_rule(1053, 319, 'forall-body-construct = forall-construct')
    call add_rule(1053, 319, 'forall-body-construct = forall-stmt')
    call add_rule(1054, 319, 'forall-assignment-stmt = assignment-stmt')
    call add_rule(1054, 319, 'forall-assignment-stmt = pointer-assignment-stmt')
    call add_rule(1055, 319, 'end-forall-stmt = END FORALL [ forall-construct-name ]')
    call add_rule(1056, 263, 'forall-stmt = FORALL concurrent-header forall-assignment-stmt')
    call add_rule(1056, 56, 'forall-stmt = FORALL forall-header forall-assignment-stmt')
    call add_rule(1101, 1023, 'block = [ execution-part-construct ] ...')
    call add_rule(1102, 287, 'associate-construct = associate-stmt block end-associate-stmt')
    call add_rule(1103, 287, 'associate-stmt = [ associate-construct-name : ] ASSOCIATE ( association-list )')
    call add_rule(1104, 287, 'association = associate-name => selector')
    call add_rule(1105, 287, 'selector = expr')
    call add_rule(1106, 287, 'end-associate-stmt = END ASSOCIATE [ associate-construct-name ]')
    call add_rule(1107, 263, 'block-construct = block-stmt [ block-specification-part ] block end-block-stmt')
    call add_rule(1107, 8, 'block-construct = block-stmt [ specification-part ] block end-block-stmt')
    call add_rule(1108, 271, 'block-stmt = [ block-construct-name : ] BLOCK')
    call add_rule(1109, 263, 'block-specification-part = [ use-stmt ] ... [ import-stmt ] ... [ declaration-construct ] ...')
    call add_rule(1110, 271, 'end-block-stmt = END BLOCK [ block-construct-name ]')
    call add_rule(1111, 263, 'change-team-construct = change-team-stmt block end-change-team-stmt')
    call add_part('change-team-stmt = [ team-construct-name : ] CHANGE TEAM ( team-value [ , ')
    call add_rule(1112, 263, 'coarray-association-list ] [ , sync-stat-list ] )')
    call add_rule(1113, 263, 'coarray-association = codimension-decl => selector')
    call add_rule(1114, 263, 'end-change-team-stmt = END TEAM [ ( [ sync-stat-list ] ) ] [ team-construct-name ]')
    call add_rule(1115, 263, 'team-value = expr')
    call add_rule(1116, 271, 'critical-construct = critical-stmt block end-critical-stmt')
    call add_rule(1117, 263, 'critical-stmt = [ critical-construct-name : ] CRITICAL [ ( [ sync-stat-list ] ) ]')
    call add_rule(1117, 8, 'critical-stmt = [ critical-construct-name : ] CRITICAL')
    call add_rule(1118, 271, 'end-critical-stmt = END CRITICAL [ critical-construct-name ]')
    call add_rule(1119, 511, 'do-construct = nonlabel-do-stmt block end-do-stmt')
    call add_rule(1119, 263, 'do-construct = label-do-stmt closed-block')
    call add_rule(1119, 7800, 'do-construct = label-do-stmt labelled-block')
    call add_rule(1121, 383, 'label-do-stmt = [ do-construct-name : ] DO label [ loop-control ]')
    call add_rule(1121, 7680, 'label-do-stmt = DO label loop-control')
    call add_rule(1122, 511, 'nonlabel-do-stmt = [ do-construct-name : ] DO [ loop-control ]')
    call add_rule(1123, 319, 'loop-control = [ , ] do-variable = scalar-int-expr , scalar-int-expr [ , scalar-int-expr ]')
    call add_rule(1123, 383, 'loop-control = [ , ] WHILE ( scalar-logical-expr )')
    call add_rule(1123, 263, 'loop-control = [ , ] CONCURRENT concurrent-header concurrent-locality')
    call add_rule(1123, 8, 'loop-control = [ , ] CONCURRENT forall-header')
    call add_part('loop-control = [ , ] do-variable = scalar-numeric-expr , scalar-numeric-expr [ , ')
    call add_rule(1123, 576, 'scalar-numeric-expr ]')
    call add_rule(1123, 128, 'loop-control = do-variable = scalar-int-expr , scalar-int-expr [ , scalar-int-expr ]')
    call add_rule(1123, 128, 'loop-control = WHILE ( scalar-logical-expr )')
    call add_rule(1123, 7168, 'loop-control = do-variable = do-limit , do-limit [ , do-limit ]')
    call add_rule(1125, 263, 'concurrent-header = ( [ integer-type-spec :: ] concurrent-control-list [ , scalar-mask-expr ] )')
    call add_rule(1126, 263, 'concurrent-control = index-name = concurrent-limit : concurrent-limit [ : concurrent-step ]')
    call add_rule(1127, 263, 'concurrent-limit = scalar-int-expr')
    call add_rule(1128, 263, 'concurrent-step = scalar-int-expr')
    call add_rule(1129, 263, 'concurrent-locality = [ locality-spec ] ...')
    call add_rule(1130, 263, 'locality-spec = LOCAL ( variable-name-list )')
    call add_rule(1130, 263, 'locality-spec = LOCAL_INIT ( variable-name-list )')
    call add_rule(1130, 259, 'locality-spec = REDUCE ( reduce-operation : variable-name-list )')
    call add_rule(1130, 263, 'locality-spec = SHARED ( variable-name-list )')
    call add_rule(1130, 263, 'locality-spec = DEFAULT ( NONE )')
    call add_rule(1131, 259, 'reduce-operation = operator-symbol')
    call add_rule(1131, 259, 'reduce-operation = function-reduction-name')
    call add_rule(1134, 511, 'end-do-stmt = END DO [ do-construct-name ]')
    call add_rule(1135, 511, 'cycle-stmt = CYCLE [ do-construct-name ]')
    call add_rule(1136, 1023, 'if-construct = if-then-stmt block [ else-if-stmt block ] ... [ else-stmt block ] end-if-stmt')
    call add_rule(1137, 511, 'if-then-stmt = [ if-construct-name : ] IF ( scalar-logical-expr ) THEN')
    call add_rule(1137, 512, 'if-then-stmt = IF ( scalar-logical-expr ) THEN')
    call add_rule(1138, 511, 'else-if-stmt = ELSE IF ( scalar-logical-expr ) THEN [ if-construct-name ]')
    call add_rule(1138, 512, 'else-if-stmt = ELSE IF ( scalar-logical-expr ) THEN')
    call add_rule(1139, 511, 'else-stmt = ELSE [ if-construct-name ]')
    call add_rule(1139, 512, 'else-stmt = ELSE')
    call add_rule(1140, 511, 'end-if-stmt = END IF [ if-construct-name ]')
    call add_rule(1140, 512, 'end-if-stmt = END IF')
    call add_rule(1141, 2047, 'if-stmt = IF ( scalar-logical-expr ) action-stmt')
    call add_rule(1142, 511, 'case-construct = select-case-stmt [ case-stmt block ] ... end-select-stmt')
    call add_rule(1143, 511, 'select-case-stmt = [ case-construct-name : ] SELECT CASE ( case-expr )')
    call add_rule(1144, 511, 'case-stmt = CASE case-selector [ case-construct-name ]')
    call add_rule(1145, 511, 'end-select-stmt = END SELECT [ case-construct-name ]')
    call add_rule(1147, 511, 'case-selector = ( case-value-range-list )')
    call add_rule(1147, 511, 'case-selector = DEFAULT')
    call add_rule(1148, 511, 'case-value-range = case-value')
    call add_rule(1148, 511, 'case-value-range = case-value :')
    call add_rule(1148, 511, 'case-value-range = : case-value')
    call add_rule(1148, 511, 'case-value-range = case-value : case-value')
    call add_rule(1149, 399, 'case-value = scalar-constant-expr')
    call add_rule(1149, 112, 'case-value = scalar-int-initialization-expr')
    call add_rule(1149, 112, 'case-value = scalar-char-initialization-expr')
    call add_rule(1149, 112, 'case-value = scalar-logical-initialization-expr')
    call add_part('select-rank-construct = select-rank-stmt [ select-rank-case-stmt block ] ... ')
    call add_rule(1160, 263, 'end-select-rank-stmt')
    call add_rule(1161, 263, 'select-rank-stmt = [ select-construct-name : ] SELECT RANK ( [ associate-name => ] selector )')
    call add_rule(1162, 263, 'select-rank-case-stmt = RANK ( scalar-int-constant-expr ) [ select-construct-name ]')
    call add_rule(1162, 263, 'select-rank-case-stmt = RANK ( * ) [ select-construct-name ]')
    call add_rule(1162, 263, 'select-rank-case-stmt = RANK DEFAULT [ select-construct-name ]')
    call add_rule(1163, 263, 'end-select-rank-stmt = END SELECT [ select-construct-name ]')
    call add_rule(1164, 287, 'select-type-construct = select-type-stmt [ type-guard-stmt block ] ... end-select-type-stmt')
    call add_rule(1165, 287, 'select-type-stmt = [ select-construct-name : ] SELECT TYPE ( [ associate-name => ] selector )')
    call add_rule(1166, 287, 'type-guard-stmt = TYPE IS ( type-spec ) [ select-construct-name ]')
    call add_rule(1166, 271, 'type-guard-stmt = CLASS IS ( derived-type-spec ) [ select-construct-name ]')
    call add_rule(1166, 287, 'type-guard-stmt = CLASS DEFAULT [ select-construct-name ]')
    call add_rule(1166, 2, 'type-guard-stmt = CLASS IS ( deferred-type-name ) [ select-construct-name ]')
    call add_rule(1166, 16, 'type-guard-stmt = CLASS IS ( type-spec ) [ select-construct-name ]')
    call add_rule(1167, 287, 'end-select-type-stmt = END SELECT [ select-construct-name ]')
    call add_rule(1168, 399, 'exit-stmt = EXIT [ construct-name ]')
    call add_rule(1168, 112, 'exit-stmt = EXIT [ do-construct-name ]')
    call add_rule(1169, 8063, 'goto-stmt = GO TO label')
    call add_rule(1170, 895, 'computed-goto-stmt = GO TO ( label-list ) [ , ] scalar-int-expr')
    call add_rule(1170, 7168, 'computed-goto-stmt = GO TO ( label-list ) , scalar-int-variable')
    call add_rule(1171, 8063, 'continue-stmt = CONTINUE')
    call add_rule(1172, 263, 'stop-stmt = STOP [ stop-code ] [ , QUIET = scalar-logical-expr ]')
    call add_rule(1172, 7928, 'stop-stmt = STOP [ stop-code ]')
    call add_rule(1173, 263, 'error-stop-stmt = ERROR STOP [ stop-code ] [ , QUIET = scalar-logical-expr ]')
    call add_rule(1173, 8, 'error-stop-stmt = ERROR STOP [ stop-code ]')
    call add_rule(1174, 8191, 'stop-code = expr')
    call add_rule(1175, 263, 'fail-image-stmt = FAIL IMAGE')
    call add_rule(1176, 259, 'notify-wait-stmt = NOTIFY WAIT ( notify-variable [ , event-wait-spec-list ] )')
    call add_rule(1178, 271, 'sync-all-stmt = SYNC ALL [ ( [ sync-stat-list ] ) ]')
    call add_rule(1179, 271, 'sync-stat = STAT = stat-variable')
    call add_rule(1179, 271, 'sync-stat = ERRMSG = errmsg-variable')
    call add_rule(1180, 271, 'sync-images-stmt = SYNC IMAGES ( image-set [ , sync-stat-list ] )')
    call add_rule(1181, 271, 'image-set = int-expr')
    call add_rule(1181, 271, 'image-set = *')
    call add_rule(1182, 271, 'sync-memory-stmt = SYNC MEMORY [ ( [ sync-stat-list ] ) ]')
    call add_rule(1183, 263, 'sync-team-stmt = SYNC TEAM ( team-value [ , sync-stat-list ] )')
    call add_rule(1184, 263, 'event-post-stmt = EVENT POST ( event-variable [ , sync-stat-list ] )')
    call add_rule(1186, 263, 'event-wait-stmt = EVENT WAIT ( event-variable [ , event-wait-spec-list ] )')
    call add_rule(1187, 263, 'event-wait-spec = until-spec')
    call add_rule(1187, 263, 'event-wait-spec = sync-stat')
    call add_rule(1188, 263, 'until-spec = UNTIL_COUNT = scalar-int-expr')
    call add_rule(1189, 263, 'form-team-stmt = FORM TEAM ( team-number , team-variable [ , form-team-spec-list ] )')
    call add_rule(1190, 263, 'team-number = scalar-int-expr')
    call add_rule(1192, 263, 'form-team-spec = NEW_INDEX = scalar-int-expr')
    call add_rule(1192, 263, 'form-team-spec = sync-stat')
    call add_rule(1193, 271, 'lock-stmt = LOCK ( lock-variable [ , lock-stat-list ] )')
    call add_rule(1194, 271, 'lock-stat = ACQUIRED_LOCK = scalar-logical-variable')
    call add_rule(1194, 271, 'lock-stat = sync-stat')
    call add_rule(1195, 271, 'unlock-stmt = UNLOCK ( lock-variable [ , sync-stat-list ] )')
    call add_rule(1201, 895, 'io-unit = expr')
    call add_rule(1201, 895, 'io-unit = *')
    call add_rule(1202, 287, 'file-unit-number = scalar-int-expr')
    call add_rule(1204, 895, 'open-stmt = OPEN ( connect-spec-list )')
    call add_rule(1205, 287, 'connect-spec = [ UNIT = ] file-unit-number')
    call add_rule(1205, 895, 'connect-spec = ERR = label')
    call add_rule(1205, 895, 'connect-spec = FILE = file-name-expr')
    call add_rule(1205, 287, 'connect-spec = IOMSG = iomsg-variable')
    call add_rule(1205, 263, 'connect-spec = IOSTAT = stat-variable')
    call add_rule(1205, 271, 'connect-spec = NEWUNIT = scalar-int-variable')
    call add_rule(1205, 895, 'connect-spec = RECL = scalar-int-expr')
    call add_rule(1205, 893, 'connect-spec = ACCESS = scalar-default-char-expr')
    call add_rule(1205, 381, 'connect-spec = ACTION = scalar-default-char-expr')
    call add_rule(1205, 285, 'connect-spec = ASYNCHRONOUS = scalar-default-char-expr')
    call add_rule(1205, 893, 'connect-spec = BLANK = scalar-default-char-expr')
    call add_rule(1205, 285, 'connect-spec = DECIMAL = scalar-default-char-expr')
    call add_rule(1205, 381, 'connect-spec = DELIM = scalar-default-char-expr')
    call add_rule(1205, 285, 'connect-spec = ENCODING = scalar-default-char-expr')
    call add_rule(1205, 893, 'connect-spec = FORM = scalar-default-char-expr')
    call add_rule(1205, 257, 'connect-spec = LEADING_ZERO = scalar-default-char-expr')
    call add_rule(1205, 381, 'connect-spec = PAD = scalar-default-char-expr')
    call add_rule(1205, 381, 'connect-spec = POSITION = scalar-default-char-expr')
    call add_rule(1205, 285, 'connect-spec = ROUND = scalar-default-char-expr')
    call add_rule(1205, 285, 'connect-spec = SIGN = scalar-default-char-expr')
    call add_rule(1205, 893, 'connect-spec = STATUS = scalar-default-char-expr')
    call add_rule(1205, 2, 'connect-spec = ACCESS = scalar-system-char-expr')
    call add_rule(1205, 2, 'connect-spec = ACTION = scalar-system-char-expr')
    call add_rule(1205, 2, 'connect-spec = ASYNCHRONOUS = scalar-system-char-expr')
    call add_rule(1205, 2, 'connect-spec = BLANK = scalar-system-char-expr')
    call add_rule(1205, 2, 'connect-spec = DECIMAL = scalar-system-char-expr')
    call add_rule(1205, 2, 'connect-spec = DELIM = scalar-system-char-expr')
    call add_rule(1205, 2, 'connect-spec = ENCODING = scalar-system-char-expr')
    call add_rule(1205, 2, 'connect-spec = FORM = scalar-system-char-expr')
    call add_rule(1205, 2, 'connect-spec = LEADING_ZERO = scalar-system-char-expr')
    call add_rule(1205, 2, 'connect-spec = PAD = scalar-system-char-expr')
    call add_rule(1205, 2, 'connect-spec = POSITION = scalar-system-char-expr')
    call add_rule(1205, 2, 'connect-spec = ROUND = scalar-system-char-expr')
    call add_rule(1205, 2, 'connect-spec = SIGN = scalar-system-char-expr')
    call add_rule(1205, 2, 'connect-spec = STATUS = scalar-system-char-expr')
    call add_rule(1205, 24, 'connect-spec = IOSTAT = scalar-int-variable')
    call add_rule(1205, 608, 'connect-spec = [ UNIT = ] external-file-unit')
    call add_rule(1205, 608, 'connect-spec = IOSTAT = scalar-default-int-variable')
    call add_rule(1208, 895, 'close-stmt = CLOSE ( close-spec-list )')
    call add_rule(1209, 287, 'close-spec = [ UNIT = ] file-unit-number')
    call add_rule(1209, 263, 'close-spec = IOSTAT = stat-variable')
    call add_rule(1209, 287, 'close-spec = IOMSG = iomsg-variable')
    call add_rule(1209, 895, 'close-spec = ERR = label')
    call add_rule(1209, 893, 'close-spec = STATUS = scalar-default-char-expr')
    call add_rule(1209, 2, 'close-spec = STATUS = scalar-system-char-expr')
    call add_rule(1209, 24, 'close-spec = IOSTAT = scalar-int-variable')
    call add_rule(1209, 608, 'close-spec = [ UNIT = ] external-file-unit')
    call add_rule(1209, 608, 'close-spec = IOSTAT = scalar-default-int-variable')
    call add_rule(1210, 895, 'read-stmt = READ ( io-control-spec-list ) [ input-item-list ]')
    call add_rule(1210, 895, 'read-stmt = READ format [ , input-item-list ]')
    call add_rule(1210, 1024, 'read-stmt = READ ( external-file-unit [ , format ] ) [ input-item-list ]')
    call add_rule(1210, 6144, 'read-stmt = READ label [ , input-item-list ]')
    call add_rule(1210, 6144, 'read-stmt = READ INPUT TAPE do-limit , label [ , input-item-list ]')
    call add_rule(1210, 6144, 'read-stmt = READ TAPE do-limit , input-item-list')
    call add_rule(1210, 6144, 'read-stmt = READ DRUM do-limit , do-limit , input-item-list')
    call add_rule(1211, 895, 'write-stmt = WRITE ( io-control-spec-list ) [ output-item-list ]')
    call add_rule(1211, 1024, 'write-stmt = WRITE ( external-file-unit , format ) [ output-item-list ]')
    call add_rule(1211, 1024, 'write-stmt = WRITE ( external-file-unit ) output-item-list')
    call add_rule(1211, 6144, 'write-stmt = WRITE OUTPUT TAPE do-limit , label [ , output-item-list ]')
    call add_rule(1211, 6144, 'write-stmt = WRITE TAPE do-limit , output-item-list')
    call add_rule(1211, 6144, 'write-stmt = WRITE DRUM do-limit , do-limit , output-item-list')
    call add_rule(1212, 895, 'print-stmt = PRINT format [ , output-item-list ]')
    call add_rule(1212, 6144, 'print-stmt = PRINT label [ , output-item-list ]')
    call add_rule(1213, 895, 'io-control-spec = [ UNIT = ] io-unit')
    call add_rule(1213, 895, 'io-control-spec = [ FMT = ] format')
    call add_rule(1213, 383, 'io-control-spec = [ NML = ] namelist-group-name')
    call add_rule(1213, 895, 'io-control-spec = END = label')
    call add_rule(1213, 383, 'io-control-spec = EOR = label')
    call add_rule(1213, 895, 'io-control-spec = ERR = label')
    call add_rule(1213, 271, 'io-control-spec = ID = id-variable')
    call add_rule(1213, 287, 'io-control-spec = IOMSG = iomsg-variable')
    call add_rule(1213, 263, 'io-control-spec = IOSTAT = stat-variable')
    call add_rule(1213, 287, 'io-control-spec = POS = scalar-int-expr')
    call add_rule(1213, 895, 'io-control-spec = REC = scalar-int-expr')
    call add_rule(1213, 287, 'io-control-spec = SIZE = scalar-int-variable')
    call add_rule(1213, 381, 'io-control-spec = ADVANCE = scalar-default-char-expr')
    call add_rule(1213, 269, 'io-control-spec = ASYNCHRONOUS = scalar-default-char-constant-expr')
    call add_rule(1213, 285, 'io-control-spec = BLANK = scalar-default-char-expr')
    call add_rule(1213, 285, 'io-control-spec = DECIMAL = scalar-default-char-expr')
    call add_rule(1213, 285, 'io-control-spec = DELIM = scalar-default-char-expr')
    call add_rule(1213, 257, 'io-control-spec = LEADING_ZERO = scalar-default-char-expr')
    call add_rule(1213, 285, 'io-control-spec = PAD = scalar-default-char-expr')
    call add_rule(1213, 285, 'io-control-spec = ROUND = scalar-default-char-expr')
    call add_rule(1213, 285, 'io-control-spec = SIGN = scalar-default-char-expr')
    call add_rule(1213, 2, 'io-control-spec = ADVANCE = scalar-system-char-expr')
    call add_rule(1213, 2, 'io-control-spec = ASYNCHRONOUS = scalar-system-char-constant-expr')
    call add_rule(1213, 2, 'io-control-spec = BLANK = scalar-system-char-expr')
    call add_rule(1213, 2, 'io-control-spec = DECIMAL = scalar-system-char-expr')
    call add_rule(1213, 2, 'io-control-spec = DELIM = scalar-system-char-expr')
    call add_rule(1213, 2, 'io-control-spec = LEADING_ZERO = scalar-system-char-expr')
    call add_rule(1213, 2, 'io-control-spec = PAD = scalar-system-char-expr')
    call add_rule(1213, 2, 'io-control-spec = ROUND = scalar-system-char-expr')
    call add_rule(1213, 2, 'io-control-spec = SIGN = scalar-system-char-expr')
    call add_rule(1213, 24, 'io-control-spec = IOSTAT = scalar-int-variable')
    call add_rule(1213, 16, 'io-control-spec = ASYNCHRONOUS = scalar-char-initialization-expr')
    call add_rule(1213, 16, 'io-control-spec = ID = scalar-int-variable')
    call add_rule(1213, 608, 'io-control-spec = IOSTAT = scalar-default-int-variable')
    call add_rule(1213, 96, 'io-control-spec = SIZE = scalar-default-int-variable')
    call add_rule(1215, 1919, 'format = expr')
    call add_rule(1215, 895, 'format = *')
    call add_rule(1216, 8063, 'input-item = expr')
    call add_rule(1217, 8063, 'output-item = expr')
    call add_rule(1222, 287, 'wait-stmt = WAIT ( wait-spec-list )')
    call add_rule(1223, 287, 'wait-spec = [ UNIT = ] file-unit-number')
    call add_rule(1223, 287, 'wait-spec = END = label')
    call add_rule(1223, 287, 'wait-spec = EOR = label')
    call add_rule(1223, 287, 'wait-spec = ERR = label')
    call add_rule(1223, 287, 'wait-spec = ID = scalar-int-expr')
    call add_rule(1223, 287, 'wait-spec = IOMSG = iomsg-variable')
    call add_rule(1223, 263, 'wait-spec = IOSTAT = stat-variable')
    call add_rule(1223, 24, 'wait-spec = IOSTAT = scalar-int-variable')
    call add_rule(1224, 287, 'backspace-stmt = BACKSPACE file-unit-number')
    call add_rule(1224, 895, 'backspace-stmt = BACKSPACE ( position-spec-list )')
    call add_rule(1224, 1632, 'backspace-stmt = BACKSPACE external-file-unit')
    call add_rule(1224, 6144, 'backspace-stmt = BACKSPACE do-limit')
    call add_rule(1225, 287, 'endfile-stmt = ENDFILE file-unit-number')
    call add_rule(1225, 895, 'endfile-stmt = ENDFILE ( position-spec-list )')
    call add_rule(1225, 8063, 'endfile-stmt = END FILE file-unit-expr')
    call add_rule(1225, 895, 'endfile-stmt = END FILE ( position-spec-list )')
    call add_rule(1225, 1632, 'endfile-stmt = ENDFILE external-file-unit')
    call add_rule(1225, 6144, 'endfile-stmt = END FILE do-limit')
    call add_rule(1226, 287, 'rewind-stmt = REWIND file-unit-number')
    call add_rule(1226, 895, 'rewind-stmt = REWIND ( position-spec-list )')
    call add_rule(1226, 1632, 'rewind-stmt = REWIND external-file-unit')
    call add_rule(1226, 6144, 'rewind-stmt = REWIND do-limit')
    call add_rule(1227, 287, 'position-spec = [ UNIT = ] file-unit-number')
    call add_rule(1227, 287, 'position-spec = IOMSG = iomsg-variable')
    call add_rule(1227, 263, 'position-spec = IOSTAT = stat-variable')
    call add_rule(1227, 895, 'position-spec = ERR = label')
    call add_rule(1227, 24, 'position-spec = IOSTAT = scalar-int-variable')
    call add_rule(1227, 608, 'position-spec = [ UNIT = ] external-file-unit')
    call add_rule(1227, 608, 'position-spec = IOSTAT = scalar-default-int-variable')
    call add_rule(1228, 287, 'flush-stmt = FLUSH file-unit-number')
    call add_rule(1228, 287, 'flush-stmt = FLUSH ( flush-spec-list )')
    call add_rule(1229, 287, 'flush-spec = [ UNIT = ] file-unit-number')
    call add_rule(1229, 263, 'flush-spec = IOSTAT = stat-variable')
    call add_rule(1229, 287, 'flush-spec = IOMSG = iomsg-variable')
    call add_rule(1229, 287, 'flush-spec = ERR = label')
    call add_rule(1229, 24, 'flush-spec = IOSTAT = scalar-int-variable')
    call add_rule(1230, 895, 'inquire-stmt = INQUIRE ( inquire-spec-list )')
    call add_rule(1230, 287, 'inquire-stmt = INQUIRE ( IOLENGTH = scalar-int-variable ) output-item-list')
    call add_rule(1230, 96, 'inquire-stmt = INQUIRE ( IOLENGTH = scalar-default-int-variable ) output-item-list')
    call add_rule(1231, 287, 'inquire-spec = [ UNIT = ] file-unit-number')
    call add_rule(1231, 895, 'inquire-spec = FILE = file-name-expr')
    call add_rule(1231, 895, 'inquire-spec = ERR = label')
    call add_rule(1231, 271, 'inquire-spec = EXIST = scalar-logical-variable')
    call add_rule(1231, 287, 'inquire-spec = ID = scalar-int-expr')
    call add_rule(1231, 287, 'inquire-spec = IOMSG = iomsg-variable')
    call add_rule(1231, 263, 'inquire-spec = IOSTAT = stat-variable')
    call add_rule(1231, 271, 'inquire-spec = NAMED = scalar-logical-variable')
    call add_rule(1231, 287, 'inquire-spec = NEXTREC = scalar-int-variable')
    call add_rule(1231, 287, 'inquire-spec = NUMBER = scalar-int-variable')
    call add_rule(1231, 271, 'inquire-spec = OPENED = scalar-logical-variable')
    call add_rule(1231, 271, 'inquire-spec = PENDING = scalar-logical-variable')
    call add_rule(1231, 287, 'inquire-spec = POS = scalar-int-variable')
    call add_rule(1231, 287, 'inquire-spec = RECL = scalar-int-variable')
    call add_rule(1231, 287, 'inquire-spec = SIZE = scalar-int-variable')
    call add_rule(1231, 893, 'inquire-spec = ACCESS = scalar-default-char-variable')
    call add_rule(1231, 381, 'inquire-spec = ACTION = scalar-default-char-variable')
    call add_rule(1231, 285, 'inquire-spec = ASYNCHRONOUS = scalar-default-char-variable')
    call add_rule(1231, 893, 'inquire-spec = BLANK = scalar-default-char-variable')
    call add_rule(1231, 285, 'inquire-spec = DECIMAL = scalar-default-char-variable')
    call add_rule(1231, 381, 'inquire-spec = DELIM = scalar-default-char-variable')
    call add_rule(1231, 893, 'inquire-spec = DIRECT = scalar-default-char-variable')
    call add_rule(1231, 285, 'inquire-spec = ENCODING = scalar-default-char-variable')
    call add_rule(1231, 893, 'inquire-spec = FORM = scalar-default-char-variable')
    call add_rule(1231, 893, 'inquire-spec = FORMATTED = scalar-default-char-variable')
    call add_rule(1231, 257, 'inquire-spec = LEADING_ZERO = scalar-default-char-variable')
    call add_rule(1231, 893, 'inquire-spec = NAME = scalar-default-char-variable')
    call add_rule(1231, 381, 'inquire-spec = PAD = scalar-default-char-variable')
    call add_rule(1231, 381, 'inquire-spec = POSITION = scalar-default-char-variable')
    call add_rule(1231, 381, 'inquire-spec = READ = scalar-default-char-variable')
    call add_rule(1231, 381, 'inquire-spec = READWRITE = scalar-default-char-variable')
    call add_rule(1231, 285, 'inquire-spec = ROUND = scalar-default-char-variable')
    call add_rule(1231, 893, 'inquire-spec = SEQUENTIAL = scalar-default-char-variable')
    call add_rule(1231, 285, 'inquire-spec = SIGN = scalar-default-char-variable')
    call add_rule(1231, 285, 'inquire-spec = STREAM = scalar-default-char-variable')
    call add_rule(1231, 893, 'inquire-spec = UNFORMATTED = scalar-default-char-variable')
    call add_rule(1231, 381, 'inquire-spec = WRITE = scalar-default-char-variable')
    call add_rule(1231, 2, 'inquire-spec = ACCESS = scalar-system-char-variable')
    call add_rule(1231, 2, 'inquire-spec = ACTION = scalar-system-char-variable')
    call add_rule(1231, 2, 'inquire-spec = ASYNCHRONOUS = scalar-system-char-variable')
    call add_rule(1231, 2, 'inquire-spec = BLANK = scalar-system-char-variable')
    call add_rule(1231, 2, 'inquire-spec = DECIMAL = scalar-system-char-variable')
    call add_rule(1231, 2, 'inquire-spec = DELIM = scalar-system-char-variable')
    call add_rule(1231, 2, 'inquire-spec = DIRECT = scalar-system-char-variable')
    call add_rule(1231, 2, 'inquire-spec = ENCODING = scalar-system-char-variable')
    call add_rule(1231, 2, 'inquire-spec = FORM = scalar-system-char-variable')
    call add_rule(1231, 2, 'inquire-spec = FORMATTED = scalar-system-char-variable')
    call add_rule(1231, 2, 'inquire-spec = LEADING_ZERO = scalar-system-char-variable')
    call add_rule(1231, 2, 'inquire-spec = NAME = scalar-system-char-variable')
    call add_rule(1231, 2, 'inquire-spec = PAD = scalar-system-char-variable')
    call add_rule(1231, 2, 'inquire-spec = POSITION = scalar-system-char-variable')
    call add_rule(1231, 2, 'inquire-spec = READ = scalar-system-char-variable')
    call add_rule(1231, 2, 'inquire-spec = READWRITE = scalar-system-char-variable')
    call add_rule(1231, 2, 'inquire-spec = ROUND = scalar-system-char-variable')
    call add_rule(1231, 2, 'inquire-spec = SEQUENTIAL = scalar-system-char-variable')
    call add_rule(1231, 2, 'inquire-spec = SIGN = scalar-system-char-variable')
    call add_rule(1231, 2, 'inquire-spec = STREAM = scalar-system-char-variable')
    call add_rule(1231, 2, 'inquire-spec = UNFORMATTED = scalar-system-char-variable')
    call add_rule(1231, 2, 'inquire-spec = WRITE = scalar-system-char-variable')
    call add_rule(1231, 24, 'inquire-spec = IOSTAT = scalar-int-variable')
    call add_rule(1231, 624, 'inquire-spec = EXIST = scalar-default-logical-variable')
    call add_rule(1231, 624, 'inquire-spec = NAMED = scalar-default-logical-variable')
    call add_rule(1231, 624, 'inquire-spec = OPENED = scalar-default-logical-variable')
    call add_rule(1231, 16, 'inquire-spec = PENDING = scalar-default-logical-variable')
    call add_rule(1231, 608, 'inquire-spec = [ UNIT = ] external-file-unit')
    call add_rule(1231, 608, 'inquire-spec = IOSTAT = scalar-default-int-variable')
    call add_rule(1231, 608, 'inquire-spec = NUMBER = scalar-default-int-variable')
    call add_rule(1231, 608, 'inquire-spec = RECL = scalar-default-int-variable')
    call add_rule(1231, 608, 'inquire-spec = NEXTREC = scalar-default-int-variable')
    call add_rule(1301, 8063, 'format-stmt = FORMAT format-specification')
    call add_part('main-program = [ program-stmt ] [ specification-part ] [ execution-part ] [ ')
    call add_rule(1401, 511, 'internal-subprogram-part ] end-program-stmt')
    call add_rule(1401, 512, 'main-program = [ program-stmt ] [ specification-part ] [ execution-part ] end-program-stmt')
    call add_rule(1401, 3072, 'main-program = [ specification-part ] execution-part end-program-stmt')
    call add_rule(1401, 4096, 'main-program = [ specification-part ] execution-part')
    call add_rule(1402, 1023, 'program-stmt = PROGRAM program-name')
    call add_rule(1403, 511, 'end-program-stmt = END [ PROGRAM [ program-name ] ]')
    call add_rule(1403, 1536, 'end-program-stmt = END')
    call add_rule(1403, 2048, 'end-program-stmt = END [ ( int-literal-constant-list ) ]')
    call add_rule(1404, 511, 'module = module-stmt [ specification-part ] [ module-subprogram-part ] end-module-stmt')
    call add_rule(1405, 511, 'module-stmt = MODULE module-name')
    call add_rule(1406, 511, 'end-module-stmt = END [ MODULE [ module-name ] ]')
    call add_rule(1407, 399, 'module-subprogram-part = contains-stmt [ module-subprogram ] ...')
    call add_rule(1407, 112, 'module-subprogram-part = contains-stmt module-subprogram [ module-subprogram ] ...')
    call add_rule(1408, 511, 'module-subprogram = function-subprogram')
    call add_rule(1408, 511, 'module-subprogram = subroutine-subprogram')
    call add_rule(1408, 271, 'module-subprogram = separate-module-subprogram')
    call add_rule(1409, 413, 'use-stmt = USE [ [ , module-nature ] :: ] module-name [ , rename-list ]')
    call add_rule(1409, 413, 'use-stmt = USE [ [ , module-nature ] :: ] module-name , ONLY : [ only-list ]')
    call add_rule(1409, 2, 'use-stmt = USE [ module-options :: ] module-name [ , rename-list ]')
    call add_rule(1409, 2, 'use-stmt = USE [ module-options :: ] module-name , ONLY : [ only-list ]')
    call add_rule(1409, 96, 'use-stmt = USE module-name [ , rename-list ]')
    call add_rule(1409, 96, 'use-stmt = USE module-name , ONLY : [ only-list ]')
    call add_rule(1411, 415, 'module-nature = INTRINSIC')
    call add_rule(1411, 415, 'module-nature = NON_INTRINSIC')
    call add_rule(1412, 511, 'rename = local-name => use-name')
    call add_rule(1412, 287, 'rename = OPERATOR ( operator-symbol ) => OPERATOR ( operator-symbol )')
    call add_rule(1413, 447, 'only = generic-spec')
    call add_rule(1413, 319, 'only = only-use-name')
    call add_rule(1413, 415, 'only = rename')
    call add_rule(1413, 32, 'only = only-rename')
    call add_rule(1413, 64, 'only = access-id')
    call add_rule(1413, 64, 'only = [ local-name => ] use-name')
    call add_rule(1417, 271, 'submodule = submodule-stmt [ specification-part ] [ module-subprogram-part ] end-submodule-stmt')
    call add_rule(1418, 271, 'submodule-stmt = SUBMODULE ( parent-identifier ) submodule-name')
    call add_rule(1419, 271, 'parent-identifier = ancestor-module-name [ : parent-submodule-name ]')
    call add_rule(1420, 271, 'end-submodule-stmt = END [ SUBMODULE [ submodule-name ] ]')
    call add_rule(1421, 1919, 'block-data = block-data-stmt [ specification-part ] end-block-data-stmt')
    call add_rule(1422, 895, 'block-data-stmt = BLOCK DATA [ block-data-name ]')
    call add_rule(1422, 1024, 'block-data-stmt = BLOCK DATA')
    call add_rule(1423, 383, 'end-block-data-stmt = END [ BLOCK DATA [ block-data-name ] ]')
    call add_rule(1423, 1536, 'end-block-data-stmt = END')
    call add_rule(1501, 447, 'interface-block = interface-stmt [ interface-specification ] ... end-interface-stmt')
    call add_part('interface-block = interface-stmt [ interface-body ] ... [ module-procedure-stmt ] ... ')
    call add_rule(1501, 64, 'end-interface-stmt')
    call add_rule(1502, 447, 'interface-specification = interface-body')
    call add_rule(1502, 287, 'interface-specification = procedure-stmt')
    call add_rule(1502, 32, 'interface-specification = module-procedure-stmt')
    call add_rule(1503, 383, 'interface-stmt = INTERFACE [ generic-spec ]')
    call add_rule(1503, 287, 'interface-stmt = ABSTRACT INTERFACE')
    call add_rule(1503, 2, 'interface-stmt = DEFERRED INTERFACE')
    call add_rule(1503, 128, 'interface-stmt = INTERFACE')
    call add_rule(1504, 319, 'end-interface-stmt = END INTERFACE [ generic-spec ]')
    call add_rule(1504, 192, 'end-interface-stmt = END INTERFACE')
    call add_rule(1505, 511, 'interface-body = function-stmt [ specification-part ] end-function-stmt')
    call add_rule(1505, 511, 'interface-body = subroutine-stmt [ specification-part ] end-subroutine-stmt')
    call add_rule(1506, 263, 'procedure-stmt = [ MODULE ] PROCEDURE [ :: ] specific-procedure-list')
    call add_rule(1506, 8, 'procedure-stmt = [ MODULE ] PROCEDURE [ :: ] procedure-name-list')
    call add_rule(1506, 16, 'procedure-stmt = [ MODULE ] PROCEDURE procedure-name-list')
    call add_rule(1507, 263, 'specific-procedure = procedure-name')
    call add_rule(1507, 2, 'specific-procedure = generic-name')
    call add_rule(1508, 511, 'generic-spec = generic-name')
    call add_rule(1508, 383, 'generic-spec = OPERATOR ( operator-symbol )')
    call add_rule(1508, 383, 'generic-spec = ASSIGNMENT ( = )')
    call add_rule(1508, 271, 'generic-spec = defined-io-generic-spec')
    call add_rule(1508, 16, 'generic-spec = dtio-generic-spec')
    call add_rule(1509, 271, 'defined-io-generic-spec = READ ( FORMATTED )')
    call add_rule(1509, 271, 'defined-io-generic-spec = READ ( UNFORMATTED )')
    call add_rule(1509, 271, 'defined-io-generic-spec = WRITE ( FORMATTED )')
    call add_rule(1509, 271, 'defined-io-generic-spec = WRITE ( UNFORMATTED )')
    call add_rule(1510, 263, 'generic-stmt = GENERIC [ , access-spec ] :: generic-spec => specific-procedure-list')
    call add_rule(1511, 447, 'external-stmt = EXTERNAL [ :: ] external-name-list')
    call add_rule(1511, 1600, 'external-stmt = EXTERNAL external-name-list')
    call add_part('procedure-declaration-stmt = PROCEDURE ( [ proc-interface ] ) [ [ , proc-attr-spec ] ... :: ] ')
    call add_rule(1512, 287, 'proc-decl-list')
    call add_rule(1513, 287, 'proc-interface = interface-name')
    call add_rule(1513, 287, 'proc-interface = declaration-type-spec')
    call add_rule(1514, 287, 'proc-attr-spec = access-spec')
    call add_rule(1514, 287, 'proc-attr-spec = proc-language-binding-spec')
    call add_rule(1514, 287, 'proc-attr-spec = INTENT ( intent-spec )')
    call add_rule(1514, 287, 'proc-attr-spec = OPTIONAL')
    call add_rule(1514, 287, 'proc-attr-spec = POINTER')
    call add_rule(1514, 263, 'proc-attr-spec = PROTECTED')
    call add_rule(1514, 287, 'proc-attr-spec = SAVE')
    call add_rule(1515, 271, 'proc-decl = procedure-entity-name [ => proc-pointer-init ]')
    call add_rule(1515, 16, 'proc-decl = procedure-entity-name [ => null-init ]')
    call add_rule(1517, 271, 'proc-pointer-init = expr')
    call add_rule(1519, 319, 'intrinsic-stmt = INTRINSIC [ :: ] intrinsic-procedure-name-list')
    call add_rule(1519, 576, 'intrinsic-stmt = INTRINSIC intrinsic-procedure-name-list')
    call add_rule(1521, 4095, 'call-stmt = CALL procedure-designator-variable')
    call add_rule(1529, 447, 'prefix = prefix-spec [ prefix-spec ] ...')
    call add_rule(1529, 64, 'prefix = type-spec [ RECURSIVE ]')
    call add_rule(1529, 64, 'prefix = RECURSIVE [ type-spec ]')
    call add_rule(1529, 1536, 'prefix = type-spec')
    call add_rule(1530, 287, 'prefix-spec = declaration-type-spec')
    call add_rule(1530, 319, 'prefix-spec = ELEMENTAL')
    call add_rule(1530, 271, 'prefix-spec = IMPURE')
    call add_rule(1530, 271, 'prefix-spec = MODULE')
    call add_rule(1530, 263, 'prefix-spec = NON_RECURSIVE')
    call add_rule(1530, 319, 'prefix-spec = PURE')
    call add_rule(1530, 447, 'prefix-spec = RECURSIVE')
    call add_rule(1530, 259, 'prefix-spec = SIMPLE')
    call add_rule(1530, 2, 'prefix-spec = GENERIC')
    call add_rule(1530, 2, 'prefix-spec = TEMPLATE')
    call add_rule(1530, 32, 'prefix-spec = type-spec')
    call add_rule(1531, 287, 'proc-language-binding-spec = language-binding-spec')
    call add_part('function-subprogram = function-stmt [ specification-part ] [ execution-part ] [ ')
    call add_rule(1532, 511, 'internal-subprogram-part ] end-function-stmt')
    call add_rule(1532, 3584, 'function-subprogram = function-stmt [ specification-part ] [ execution-part ] end-function-stmt')
    call add_rule(1533, 415, 'function-stmt = [ prefix ] FUNCTION function-name ( [ dummy-arg-name-list ] ) [ suffix ]')
    call add_part('function-stmt = [ prefix ] FUNCTION function-name ( [ dummy-arg-name-list ] ) [ RESULT ( ')
    call add_rule(1533, 96, 'result-name ) ]')
    call add_rule(1533, 512, 'function-stmt = [ prefix ] FUNCTION function-name ( [ dummy-arg-name-list ] )')
    call add_rule(1533, 1024, 'function-stmt = [ prefix ] FUNCTION function-name ( dummy-arg-name-list )')
    call add_rule(1533, 2048, 'function-stmt = FUNCTION function-name ( dummy-arg-name-list )')
    call add_rule(1535, 287, 'suffix = proc-language-binding-spec [ RESULT ( result-name ) ]')
    call add_rule(1535, 287, 'suffix = RESULT ( result-name ) [ proc-language-binding-spec ]')
    call add_rule(1535, 128, 'suffix = RESULT ( result-name )')
    call add_rule(1536, 511, 'end-function-stmt = END [ FUNCTION [ function-name ] ]')
    call add_rule(1536, 1536, 'end-function-stmt = END')
    call add_rule(1536, 2048, 'end-function-stmt = END [ ( int-literal-constant-list ) ]')
    call add_part('subroutine-subprogram = subroutine-stmt [ specification-part ] [ execution-part ] [ ')
    call add_rule(1537, 511, 'internal-subprogram-part ] end-subroutine-stmt')
    call add_part('subroutine-subprogram = subroutine-stmt [ specification-part ] [ execution-part ] ')
    call add_rule(1537, 3584, 'end-subroutine-stmt')
    call add_part('subroutine-stmt = [ prefix ] SUBROUTINE subroutine-name [ ( [ dummy-arg-list ] ) [ ')
    call add_rule(1538, 287, 'proc-language-binding-spec ] ]')
    call add_rule(1538, 160, 'subroutine-stmt = [ prefix ] SUBROUTINE subroutine-name [ ( [ dummy-arg-list ] ) ]')
    call add_rule(1538, 64, 'subroutine-stmt = [ RECURSIVE ] SUBROUTINE subroutine-name [ ( [ dummy-arg-list ] ) ]')
    call add_rule(1538, 512, 'subroutine-stmt = SUBROUTINE subroutine-name [ ( [ dummy-arg-list ] ) ]')
    call add_rule(1538, 3072, 'subroutine-stmt = SUBROUTINE subroutine-name [ ( dummy-arg-name-list ) ]')
    call add_rule(1539, 1023, 'dummy-arg = dummy-arg-name')
    call add_rule(1539, 895, 'dummy-arg = *')
    call add_rule(1540, 511, 'end-subroutine-stmt = END [ SUBROUTINE [ subroutine-name ] ]')
    call add_rule(1540, 1536, 'end-subroutine-stmt = END')
    call add_rule(1540, 2048, 'end-subroutine-stmt = END [ ( int-literal-constant-list ) ]')
    call add_part('separate-module-subprogram = mp-subprogram-stmt [ specification-part ] [ execution-part ] [ ')
    call add_rule(1541, 271, 'internal-subprogram-part ] end-mp-subprogram-stmt')
    call add_rule(1542, 271, 'mp-subprogram-stmt = MODULE PROCEDURE procedure-name')
    call add_rule(1543, 271, 'end-mp-subprogram-stmt = END [ PROCEDURE [ procedure-name ] ]')
    call add_rule(1544, 287, 'entry-stmt = ENTRY entry-name [ ( [ dummy-arg-list ] ) [ suffix ] ]')
    call add_rule(1544, 96, 'entry-stmt = ENTRY entry-name [ ( [ dummy-arg-list ] ) [ RESULT ( result-name ) ] ]')
    call add_rule(1544, 512, 'entry-stmt = ENTRY entry-name [ ( [ dummy-arg-list ] ) ]')
    call add_rule(1545, 895, 'return-stmt = RETURN [ scalar-int-expr ]')
    call add_rule(1545, 3200, 'return-stmt = RETURN')
    call add_rule(1546, 511, 'contains-stmt = CONTAINS')
    call add_rule(1547, 895, 'stmt-function-stmt = function-name ( [ dummy-arg-name-list ] ) = scalar-expr')
    call add_rule(1547, 3072, 'stmt-function-stmt = function-name ( dummy-arg-name-list ) = scalar-expr')
    call add_rule(1650, 8063, 'include-stmt = INCLUDE file-constant')
    call add_rule(1651, 1919, 'data-value = constant')
    call add_rule(1651, 1919, 'data-value = - constant')
    call add_rule(1651, 1919, 'data-value = + constant')
    call add_rule(1652, 2, 'generic-type-spec = TYPE ( generic-type-specifier-list )')
    call add_rule(1652, 2, 'generic-type-spec = CLASS ( generic-type-specifier-list )')
    call add_rule(1652, 2, 'generic-type-spec = generic-intrinsic-type-spec')
    call add_rule(1653, 2, 'generic-type-specifier = intrinsic-type-spec')
    call add_rule(1653, 2, 'generic-type-specifier = derived-type-spec')
    call add_rule(1653, 2, 'generic-type-specifier = enum-type-spec')
    call add_rule(1653, 2, 'generic-type-specifier = enumeration-type-spec')
    call add_rule(1653, 2, 'generic-type-specifier = kind-generic-type-spec')
    call add_rule(1654, 2, 'kind-generic-type-spec = generic-intrinsic-type-spec')
    call add_rule(1654, 2, 'kind-generic-type-spec = generic-derived-type-spec')
    call add_rule(1655, 2, 'generic-intrinsic-type-spec = nonchar-intrinsic-type ( [ KIND = ] int-constant-expr )')
    call add_rule(1655, 2, 'generic-intrinsic-type-spec = CHARACTER ( gen-char-type-params )')
    call add_rule(1656, 2, 'nonchar-intrinsic-type = REAL')
    call add_rule(1656, 2, 'nonchar-intrinsic-type = INTEGER')
    call add_rule(1656, 2, 'nonchar-intrinsic-type = LOGICAL')
    call add_rule(1656, 2, 'nonchar-intrinsic-type = COMPLEX')
    call add_rule(1657, 2, 'gen-char-type-params = gen-char-len [ , [ KIND = ] int-constant-expr ]')
    call add_rule(1657, 2, 'gen-char-type-params = LEN = gen-char-len [ , KIND = int-constant-expr ]')
    call add_rule(1657, 2, 'gen-char-type-params = KIND = int-constant-expr , LEN = gen-char-len')
    call add_rule(1658, 2, 'gen-char-len = *')
    call add_rule(1658, 2, 'gen-char-len = :')
    call add_rule(1659, 2, 'generic-derived-type-spec = type-name ( gen-tp-spec-list )')
    call add_rule(1660, 2, 'gen-tp-spec = [ keyword = ] gen-tp-value')
    call add_rule(1661, 2, 'gen-tp-value = int-constant-expr')
    call add_rule(1661, 2, 'gen-tp-value = *')
    call add_rule(1661, 2, 'gen-tp-value = :')
    call add_rule(1662, 2, 'implied-rank-spec = ..')
    call add_rule(1663, 2, 'rank-spec = scalar-int-constant-expr')
    call add_rule(1663, 2, 'rank-spec = rank-range-spec')
    call add_rule(1664, 2, 'rank-range-spec = scalar-int-constant-expr : scalar-int-constant-expr')
    call add_rule(1665, 2, 'protected-target-stmt = PROTECTED_TARGET [ :: ] variable-name-list')
    call add_rule(1666, 2, 'default-kind-stmt = DEFAULT KIND ( default-kind-spec-list )')
    call add_rule(1667, 2, 'default-kind-spec = basic-intrinsic-type-name = int-constant-expr')
    call add_part('select-generic-rank-construct = select-generic-rank-stmt [ generic-rank-case-stmt block ] ... ')
    call add_rule(1668, 2, 'end-select-generic-rank-stmt')
    call add_rule(1669, 2, 'select-generic-rank-stmt = [ select-construct-name : ] SELECT GENERIC RANK ( selector )')
    call add_rule(1670, 2, 'generic-rank-case-stmt = RANK ( rank-spec-list ) [ select-construct-name ]')
    call add_rule(1670, 2, 'generic-rank-case-stmt = RANK DEFAULT [ select-construct-name ]')
    call add_rule(1671, 2, 'end-select-generic-rank-stmt = END SELECT [ select-construct-name ]')
    call add_part('select-generic-type-construct = select-generic-type-stmt [ generic-type-guard-stmt block ] ... ')
    call add_rule(1672, 2, 'end-select-generic-type-stmt')
    call add_rule(1673, 2, 'select-generic-type-stmt = [ select-construct-name : ] SELECT GENERIC TYPE ( selector )')
    call add_rule(1674, 2, 'generic-type-guard-stmt = DECLARED TYPE IS ( type-spec ) [ select-construct-name ]')
    call add_rule(1674, 2, 'generic-type-guard-stmt = DECLARED TYPE DEFAULT [ select-construct-name ]')
    call add_rule(1675, 2, 'end-select-generic-type-stmt = END SELECT [ select-construct-name ]')
    call add_rule(1676, 2, 'module-options = [ , module-nature ] [ , DEFAULT_KINDS ]')
    call add_part('template-construct = template-stmt [ template-specification-part ] [ template-subprogram-part ')
    call add_rule(1677, 2, '] end-template-stmt')
    call add_rule(1678, 2, 'template-stmt = TEMPLATE template-name ( [ deferred-arg-name-list ] )')
    call add_rule(1679, 2, 'end-template-stmt = END TEMPLATE [ template-name ]')
    call add_rule(1680, 2, 'template-specification-part = [ use-stmt ] ... [ import-stmt ] ... [ template-declaration ] ...')
    call add_rule(1681, 2, 'template-declaration = template-specification')
    call add_rule(1681, 2, 'template-declaration = deferred-arg-decl-stmt')
    call add_rule(1681, 2, 'template-declaration = requirement-construct')
    call add_rule(1681, 2, 'template-declaration = template-construct')
    call add_rule(1682, 2, 'template-specification = access-stmt')
    call add_rule(1682, 2, 'template-specification = derived-type-def')
    call add_rule(1682, 2, 'template-specification = enum-def')
    call add_rule(1682, 2, 'template-specification = enumeration-type-def')
    call add_rule(1682, 2, 'template-specification = generic-stmt')
    call add_rule(1682, 2, 'template-specification = instantiate-stmt')
    call add_rule(1682, 2, 'template-specification = interface-block')
    call add_rule(1682, 2, 'template-specification = intrinsic-stmt')
    call add_rule(1682, 2, 'template-specification = procedure-declaration-stmt')
    call add_rule(1682, 2, 'template-specification = type-declaration-stmt')
    call add_rule(1683, 2, 'template-subprogram-part = contains-stmt [ template-subprogram ] ...')
    call add_rule(1684, 2, 'template-subprogram = function-subprogram')
    call add_rule(1684, 2, 'template-subprogram = subroutine-subprogram')
    call add_rule(1684, 2, 'template-subprogram = templated-func-subprogram')
    call add_rule(1684, 2, 'template-subprogram = templated-subr-subprogram')
    call add_part('templated-func-subprogram = templated-function-stmt templated-subp-specification-part [ ')
    call add_rule(1685, 2, 'execution-part ] [ internal-subprogram-part ] end-function-stmt')
    call add_part('templated-subr-subprogram = templated-subroutine-stmt templated-subp-specification-part [ ')
    call add_rule(1686, 2, 'execution-part ] [ internal-subprogram-part ] end-subroutine-stmt')
    call add_part('templated-function-stmt = prefix FUNCTION template-name ( deferred-arg-name-list ) ( [ ')
    call add_rule(1687, 2, 'dummy-arg-name-list ] ) [ suffix ]')
    call add_part('templated-subroutine-stmt = prefix SUBROUTINE template-name ( < deferred-arg-name-list ) ( [ ')
    call add_rule(1688, 2, 'dummy-arg-list ] ) [ proc-language-binding-spec ]')
    call add_part('templated-subp-specification-part = [ use-stmt ] ... [ import-stmt ] ... [ ')
    call add_rule(1689, 2, 'templated-subprogram-declaration ] ...')
    call add_rule(1690, 2, 'templated-subprogram-declaration = deferred-arg-decl-stmt')
    call add_rule(1690, 2, 'templated-subprogram-declaration = format-stmt')
    call add_rule(1690, 2, 'templated-subprogram-declaration = specification-construct')
    call add_rule(1691, 2, 'deferred-arg-decl-stmt = deferred-type-declaration-stmt')
    call add_rule(1691, 2, 'deferred-arg-decl-stmt = deferred-const-decl-stmt')
    call add_rule(1691, 2, 'deferred-arg-decl-stmt = deferred-proc-decl-stmt')
    call add_rule(1691, 2, 'deferred-arg-decl-stmt = require-stmt')
    call add_part('deferred-type-declaration-stmt = DEFERRED TYPE [ , deferred-type-attr-list ] :: ')
    call add_rule(1692, 2, 'deferred-arg-name-list')
    call add_rule(1693, 2, 'deferred-type-attr = ABSTRACT')
    call add_rule(1693, 2, 'deferred-type-attr = EXTENSIBLE')
    call add_part('deferred-const-decl-stmt = DEFERRED declaration-type-spec , deferred-const-attr-spec-list :: ')
    call add_rule(1694, 2, 'deferred-const-entity-decl-list')
    call add_rule(1695, 2, 'deferred-const-attr-spec = DIMENSION ( array-spec )')
    call add_rule(1695, 2, 'deferred-const-attr-spec = PARAMETER')
    call add_rule(1695, 2, 'deferred-const-attr-spec = rank-clause')
    call add_rule(1696, 2, 'deferred-const-entity-decl = deferred-const-name [ ( array-spec ) ]')
    call add_rule(1697, 2, 'deferred-proc-decl-stmt = DEFERRED PROCEDURE ( interface-name ) [ :: ] deferred-proc-name-list')
    call add_rule(1698, 2, 'instantiate-stmt = template-instantiate-stmt')
    call add_rule(1698, 2, 'instantiate-stmt = templated-subp-instantiate-stmt')
    call add_part('template-instantiate-stmt = INSTANTIATE [ :: ] template-construct-name {{ [ ')
    call add_rule(1699, 2, 'instantiation-arg-spec-list ] }} [ , rename-list ]')
    call add_part('template-instantiate-stmt = INSTANTIATE [ :: ] template-construct-name {{ [ ')
    call add_rule(1699, 2, 'instantiation-arg-spec-list ] }} , ONLY : [ only-list ]')
    call add_part('templated-subp-instantiate-stmt = INSTANTIATE :: local-name => templated-subp-name {{ [ ')
    call add_rule(1700, 2, 'instantiation-arg-spec-list ] }}')
    call add_rule(1701, 2, 'instantiation-arg-spec = [ keyword = ] instantiation-arg')
    call add_rule(1702, 2, 'instantiation-arg = constant-expr')
    call add_rule(1702, 2, 'instantiation-arg = type-spec')
    call add_rule(1702, 2, 'instantiation-arg = generic-spec')
    call add_rule(1702, 2, 'instantiation-arg = procedure-name')
    call add_part('requirement-construct = requirement-stmt [ use-stmt ] ... [ requirement-specification ] ... ')
    call add_rule(1703, 2, 'end-requirement-stmt')
    call add_rule(1704, 2, 'requirement-stmt = REQUIREMENT requirement-name {{ [ deferred-arg-name-list ] }}')
    call add_rule(1705, 2, 'requirement-specification = deferred-arg-decl-stmt')
    call add_rule(1705, 2, 'requirement-specification = interface-block')
    call add_rule(1706, 2, 'end-requirement-stmt = END REQUIREMENT [ requirement-name ]')
    call add_rule(1707, 2, 'require-stmt = REQUIRE [ :: ] requirement-name {{ [ instantiation-arg-spec-list ] }}')
    call add_rule(1708, 8, 'forall-header = ( [ type-spec :: ] forall-triplet-spec-list [ , scalar-mask-expr ] )')
    call add_rule(1708, 48, 'forall-header = ( forall-triplet-spec-list [ , scalar-mask-expr ] )')
    call add_rule(1709, 8, 'forall-triplet-spec = index-name = forall-limit : forall-limit [ : forall-step ]')
    call add_rule(1709, 48, 'forall-triplet-spec = index-name = subscript : subscript [ : stride ]')
    call add_rule(1710, 8, 'forall-limit = scalar-int-expr')
    call add_rule(1711, 8, 'forall-step = scalar-int-expr')
    call add_rule(1712, 7800, 'arithmetic-if-stmt = IF ( scalar-numeric-expr ) label , label , label')
    call add_rule(1713, 112, 'specification-stmt = access-stmt')
    call add_rule(1713, 112, 'specification-stmt = allocatable-stmt')
    call add_rule(1713, 16, 'specification-stmt = asynchronous-stmt')
    call add_rule(1713, 16, 'specification-stmt = bind-stmt')
    call add_rule(1713, 3696, 'specification-stmt = common-stmt')
    call add_rule(1713, 1648, 'specification-stmt = data-stmt')
    call add_rule(1713, 7792, 'specification-stmt = dimension-stmt')
    call add_rule(1713, 7792, 'specification-stmt = equivalence-stmt')
    call add_rule(1713, 1648, 'specification-stmt = external-stmt')
    call add_rule(1713, 112, 'specification-stmt = intent-stmt')
    call add_rule(1713, 624, 'specification-stmt = intrinsic-stmt')
    call add_rule(1713, 112, 'specification-stmt = namelist-stmt')
    call add_rule(1713, 112, 'specification-stmt = optional-stmt')
    call add_rule(1713, 112, 'specification-stmt = pointer-stmt')
    call add_rule(1713, 16, 'specification-stmt = protected-stmt')
    call add_rule(1713, 624, 'specification-stmt = save-stmt')
    call add_rule(1713, 112, 'specification-stmt = target-stmt')
    call add_rule(1713, 16, 'specification-stmt = volatile-stmt')
    call add_rule(1713, 16, 'specification-stmt = value-stmt')
    call add_rule(1713, 7792, 'specification-stmt = include-stmt')
    call add_rule(1713, 6144, 'specification-stmt = frequency-stmt')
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
    call add_rule(1722, 608, 'external-file-unit = scalar-int-expr')
    call add_rule(1722, 1024, 'external-file-unit = do-limit')
    call add_rule(1723, 32, 'only-rename = local-name => use-name')
    call add_rule(1724, 96, 'module-procedure-stmt = MODULE PROCEDURE procedure-name-list')
    call add_rule(1725, 7744, 'assign-stmt = ASSIGN label TO scalar-int-variable')
    call add_rule(1726, 576, 'assigned-goto-stmt = GO TO scalar-int-variable [ [ , ] ( label-list ) ]')
    call add_rule(1726, 7168, 'assigned-goto-stmt = GO TO scalar-int-variable , ( label-list )')
    call add_rule(1727, 7744, 'pause-stmt = PAUSE [ stop-code ]')
    call add_rule(1728, 3648, 'executable-program = program-unit [ program-unit ] ...')
    call add_rule(1729, 256, 'script = script-part [ script-part ] ...')
    call add_rule(1730, 256, 'script-part = use-stmt')
    call add_rule(1730, 256, 'script-part = declaration-construct')
    call add_rule(1730, 256, 'script-part = execution-part-construct')
    call add_rule(1731, 256, 'inferred-declaration-stmt = variable-name := expr')
    call add_rule(1732, 7168, 'do-limit = int-literal-constant')
    call add_rule(1732, 7168, 'do-limit = scalar-int-variable-name')
    call add_rule(1733, 6144, 'punch-stmt = PUNCH label [ , output-item-list ]')
    call add_rule(1734, 6144, 'sense-light-stmt = SENSE LIGHT do-limit')
    call add_rule(1735, 6144, 'sense-stmt = IF ( SENSE LIGHT do-limit ) label , label')
    call add_rule(1735, 6144, 'sense-stmt = IF ( SENSE SWITCH do-limit ) label , label')
    call add_rule(1735, 6144, 'sense-stmt = IF ACCUMULATOR OVERFLOW label , label')
    call add_rule(1735, 6144, 'sense-stmt = IF QUOTIENT OVERFLOW label , label')
    call add_rule(1735, 6144, 'sense-stmt = IF DIVIDE CHECK label , label')
    call add_rule(1736, 6144, 'frequency-stmt = FREQUENCY frequency-list')
    call add_rule(1737, 6144, 'frequency = label ( int-literal-constant-list )')
  end subroutine add_all_rules

end module syntax_rules
