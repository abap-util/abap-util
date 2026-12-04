"! Helper class used by various tests
CLASS ltcl_test_app DEFINITION FOR TESTING.

  PUBLIC SECTION.

    INTERFACES if_serializable_object.

    TYPES:
      BEGIN OF ty_row,
        title    TYPE string,
        value    TYPE string,
        descr    TYPE string,
        icon     TYPE string,
        info     TYPE string,
        selected TYPE abap_bool,
        checkbox TYPE abap_bool,
      END OF ty_row.

    CONSTANTS sv_status TYPE string VALUE `test` ##NEEDED.

    CLASS-DATA sv_var TYPE string.
    CLASS-DATA ss_tab TYPE ty_row.
    CLASS-DATA st_tab TYPE STANDARD TABLE OF ty_row WITH DEFAULT KEY.

    CLASS-METHODS class_constructor.

    DATA mv_val TYPE string ##NEEDED.
    DATA ms_tab TYPE ty_row ##NEEDED.
    TYPES temp1_f9908b1ee3 TYPE STANDARD TABLE OF ty_row WITH DEFAULT KEY.
DATA mt_tab TYPE temp1_f9908b1ee3 ##NEEDED.

  PROTECTED SECTION.

  PRIVATE SECTION.
ENDCLASS.

CLASS ltcl_test_app IMPLEMENTATION.

  METHOD class_constructor.
    DATA temp1 LIKE st_tab.
    DATA temp2 LIKE LINE OF temp1.
    sv_var = `test`.
    CLEAR ss_tab.
    ss_tab-title = `the_title`.
    ss_tab-value = `the_value`.
    CLEAR temp1.
    temp2-title = `test`.
    INSERT temp2 INTO TABLE temp1.
    temp2-title = `test2`.
    INSERT temp2 INTO TABLE temp1.
    st_tab = temp1.
  ENDMETHOD.

ENDCLASS.

"! ================================================================
"! STRING OPERATIONS - Detailed behavioral tests for JS transpilation
"! ================================================================
CLASS ltcl_string_ops DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.

    " c_trim
    METHODS trim_simple                    FOR TESTING.
    METHODS trim_leading_trailing          FOR TESTING.
    METHODS trim_horizontal_tab            FOR TESTING.
    METHODS trim_empty                     FOR TESTING.
    METHODS trim_no_trim_needed            FOR TESTING.
    METHODS trim_interleaved_blank_tab     FOR TESTING.
    METHODS trim_interleaved_deep          FOR TESTING.
    METHODS trim_only_blanks_and_tabs      FOR TESTING.
    METHODS trim_keeps_inner_whitespace    FOR TESTING.

    " c_trim_upper
    METHODS trim_upper_basic               FOR TESTING.
    METHODS trim_upper_mixed               FOR TESTING.

    " c_trim_lower
    METHODS trim_lower_basic               FOR TESTING.
    METHODS trim_lower_mixed               FOR TESTING.

    " c_contains
    METHODS contains_true                  FOR TESTING.
    METHODS contains_false                 FOR TESTING.
    METHODS contains_empty_sub             FOR TESTING.
    METHODS contains_case_sensitive        FOR TESTING.

    " c_starts_with
    METHODS starts_with_true               FOR TESTING.
    METHODS starts_with_false              FOR TESTING.
    METHODS starts_with_longer_prefix      FOR TESTING.
    METHODS starts_with_empty              FOR TESTING.

    " c_ends_with
    METHODS ends_with_true                 FOR TESTING.
    METHODS ends_with_false                FOR TESTING.
    METHODS ends_with_longer_suffix        FOR TESTING.
    METHODS ends_with_empty                FOR TESTING.

    " c_split
    METHODS split_basic                    FOR TESTING.
    METHODS split_no_sep                   FOR TESTING.
    METHODS split_multi                    FOR TESTING.
    METHODS split_empty_parts              FOR TESTING.

    " c_join
    METHODS join_basic                     FOR TESTING.
    METHODS join_empty_sep                 FOR TESTING.
    METHODS join_single                    FOR TESTING.
    METHODS join_empty_table               FOR TESTING.

    " c_pad_left
    METHODS pad_left_basic                 FOR TESTING.
    METHODS pad_left_no_pad_needed         FOR TESTING.
    METHODS pad_left_already_longer        FOR TESTING.

    " c_pad_right
    METHODS pad_right_basic                FOR TESTING.
    METHODS pad_right_no_pad_needed        FOR TESTING.

    " c_truncate
    METHODS truncate_short_string          FOR TESTING.
    METHODS truncate_exact_length          FOR TESTING.
    METHODS truncate_long_string           FOR TESTING.
    METHODS truncate_custom_ellipsis       FOR TESTING.

    " c_substring_safe
    METHODS substring_safe_normal          FOR TESTING.
    METHODS substring_safe_negative_off    FOR TESTING.
    METHODS substring_safe_beyond_end      FOR TESTING.
    METHODS substring_safe_no_len          FOR TESTING.
    METHODS substring_safe_off_past_len    FOR TESTING.

    " c_replace_all
    METHODS replace_all_basic              FOR TESTING.
    METHODS replace_all_multiple           FOR TESTING.
    METHODS replace_all_no_match           FOR TESTING.

    " c_is_blank
    METHODS is_blank_empty                 FOR TESTING.
    METHODS is_blank_spaces                FOR TESTING.
    METHODS is_blank_not_blank             FOR TESTING.
    METHODS is_blank_tabs                  FOR TESTING.

ENDCLASS.

CLASS ltcl_string_ops IMPLEMENTATION.

  METHOD trim_simple.
    cl_abap_unit_assert=>assert_equals( exp = `hello`
                                        act = zabaputil_cl_util_util_context=>c_trim( `  hello  ` ) ).
  ENDMETHOD.

  METHOD trim_leading_trailing.
    cl_abap_unit_assert=>assert_equals( exp = `test`
                                        act = zabaputil_cl_util_util_context=>c_trim( `   test   ` ) ).
  ENDMETHOD.

  METHOD trim_horizontal_tab.
    DATA lv_tab LIKE zabaputil_cl_util_util_context=>cv_char_util_horizontal_tab.
    DATA lv_val TYPE string.
    lv_tab = zabaputil_cl_util_util_context=>cv_char_util_horizontal_tab.
    lv_val = lv_tab && `hello` && lv_tab.
    cl_abap_unit_assert=>assert_equals( exp = `hello`
                                        act = zabaputil_cl_util_util_context=>c_trim( lv_val ) ).
  ENDMETHOD.

  METHOD trim_empty.
    cl_abap_unit_assert=>assert_equals( exp = ``
                                        act = zabaputil_cl_util_util_context=>c_trim( `   ` ) ).
  ENDMETHOD.

  METHOD trim_no_trim_needed.
    cl_abap_unit_assert=>assert_equals( exp = `abc`
                                        act = zabaputil_cl_util_util_context=>c_trim( `abc` ) ).
  ENDMETHOD.

  METHOD trim_interleaved_blank_tab.
    " `\t \thello\t \t` - two passes (one of each) leave the inner layer
    " standing, which is what the fixed-point loop is for
    DATA lv_tab LIKE zabaputil_cl_util_util_context=>cv_char_util_horizontal_tab.
    DATA lv_val TYPE string.
    lv_tab = zabaputil_cl_util_util_context=>cv_char_util_horizontal_tab.
    lv_val = lv_tab && ` ` && lv_tab && `hello` && lv_tab && ` ` && lv_tab.
    cl_abap_unit_assert=>assert_equals( exp = `hello`
                                        act = zabaputil_cl_util_util_context=>c_trim( lv_val ) ).
  ENDMETHOD.

  METHOD trim_interleaved_deep.
    DATA lv_tab LIKE zabaputil_cl_util_util_context=>cv_char_util_horizontal_tab.
    DATA lv_val TYPE string.
    lv_tab = zabaputil_cl_util_util_context=>cv_char_util_horizontal_tab.
    lv_val = ` ` && lv_tab && ` ` && lv_tab && ` ` && lv_tab && `x`
                && lv_tab && ` ` && lv_tab && ` ` && lv_tab && ` `.
    cl_abap_unit_assert=>assert_equals( exp = `x`
                                        act = zabaputil_cl_util_util_context=>c_trim( lv_val ) ).
  ENDMETHOD.

  METHOD trim_only_blanks_and_tabs.
    DATA lv_tab LIKE zabaputil_cl_util_util_context=>cv_char_util_horizontal_tab.
    DATA lv_val TYPE string.
    lv_tab = zabaputil_cl_util_util_context=>cv_char_util_horizontal_tab.
    lv_val = ` ` && lv_tab && ` ` && lv_tab && ` `.
    cl_abap_unit_assert=>assert_equals( exp = ``
                                        act = zabaputil_cl_util_util_context=>c_trim( lv_val ) ).
  ENDMETHOD.

  METHOD trim_keeps_inner_whitespace.
    " only the ends are stripped - a tab between two words stays
    DATA lv_tab LIKE zabaputil_cl_util_util_context=>cv_char_util_horizontal_tab.
    DATA lv_exp TYPE string.
    DATA lv_val TYPE string.
    lv_tab = zabaputil_cl_util_util_context=>cv_char_util_horizontal_tab.
    lv_exp = `a` && lv_tab && ` b`.
    lv_val = ` ` && lv_tab && lv_exp && lv_tab && ` `.
    cl_abap_unit_assert=>assert_equals( exp = lv_exp
                                        act = zabaputil_cl_util_util_context=>c_trim( lv_val ) ).
  ENDMETHOD.

  METHOD trim_upper_basic.
    cl_abap_unit_assert=>assert_equals( exp = `HELLO`
                                        act = zabaputil_cl_util_util_context=>c_trim_upper( `  hello  ` ) ).
  ENDMETHOD.

  METHOD trim_upper_mixed.
    cl_abap_unit_assert=>assert_equals( exp = `HELLO WORLD`
                                        act = zabaputil_cl_util_util_context=>c_trim_upper( `  Hello World  ` ) ).
  ENDMETHOD.

  METHOD trim_lower_basic.
    cl_abap_unit_assert=>assert_equals( exp = `hello`
                                        act = zabaputil_cl_util_util_context=>c_trim_lower( `  HELLO  ` ) ).
  ENDMETHOD.

  METHOD trim_lower_mixed.
    cl_abap_unit_assert=>assert_equals( exp = `hello world`
                                        act = zabaputil_cl_util_util_context=>c_trim_lower( `  Hello World  ` ) ).
  ENDMETHOD.

  METHOD contains_true.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>c_contains( val = `Hello World` sub = `World` ) ).
  ENDMETHOD.

  METHOD contains_false.
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>c_contains( val = `Hello World` sub = `xyz` ) ).
  ENDMETHOD.

  METHOD contains_empty_sub.
    " CS with empty string is always true in ABAP
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>c_contains( val = `Hello` sub = `` ) ).
  ENDMETHOD.

  METHOD contains_case_sensitive.
    " ABAP CS is case-insensitive
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>c_contains( val = `Hello World` sub = `hello` ) ).
  ENDMETHOD.

  METHOD starts_with_true.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>c_starts_with( val = `Hello World` prefix = `Hello` ) ).
  ENDMETHOD.

  METHOD starts_with_false.
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>c_starts_with( val = `Hello World` prefix = `World` ) ).
  ENDMETHOD.

  METHOD starts_with_longer_prefix.
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>c_starts_with( val = `Hi` prefix = `Hello` ) ).
  ENDMETHOD.

  METHOD starts_with_empty.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>c_starts_with( val = `Hello` prefix = `` ) ).
  ENDMETHOD.

  METHOD ends_with_true.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>c_ends_with( val = `Hello World` suffix = `World` ) ).
  ENDMETHOD.

  METHOD ends_with_false.
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>c_ends_with( val = `Hello World` suffix = `Hello` ) ).
  ENDMETHOD.

  METHOD ends_with_longer_suffix.
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>c_ends_with( val = `Hi` suffix = `Hello` ) ).
  ENDMETHOD.

  METHOD ends_with_empty.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>c_ends_with( val = `Hello` suffix = `` ) ).
  ENDMETHOD.

  METHOD split_basic.
    DATA lt_result TYPE string_table.
    FIELD-SYMBOLS <temp3> LIKE LINE OF lt_result.
    DATA temp4 LIKE sy-tabix.
    FIELD-SYMBOLS <temp5> LIKE LINE OF lt_result.
    DATA temp6 LIKE sy-tabix.
    FIELD-SYMBOLS <temp7> LIKE LINE OF lt_result.
    DATA temp8 LIKE sy-tabix.
    lt_result = zabaputil_cl_util_util_context=>c_split( val = `a,b,c` sep = `,` ).
    cl_abap_unit_assert=>assert_equals( exp = 3 act = lines( lt_result ) ).
    temp4 = sy-tabix.
    READ TABLE lt_result INDEX 1 ASSIGNING <temp3>.
    sy-tabix = temp4.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `a` act = <temp3> ).
    temp6 = sy-tabix.
    READ TABLE lt_result INDEX 2 ASSIGNING <temp5>.
    sy-tabix = temp6.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `b` act = <temp5> ).
    temp8 = sy-tabix.
    READ TABLE lt_result INDEX 3 ASSIGNING <temp7>.
    sy-tabix = temp8.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `c` act = <temp7> ).
  ENDMETHOD.

  METHOD split_no_sep.
    DATA lt_result TYPE string_table.
    FIELD-SYMBOLS <temp9> LIKE LINE OF lt_result.
    DATA temp10 LIKE sy-tabix.
    lt_result = zabaputil_cl_util_util_context=>c_split( val = `hello` sep = `,` ).
    cl_abap_unit_assert=>assert_equals( exp = 1 act = lines( lt_result ) ).
    temp10 = sy-tabix.
    READ TABLE lt_result INDEX 1 ASSIGNING <temp9>.
    sy-tabix = temp10.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `hello` act = <temp9> ).
  ENDMETHOD.

  METHOD split_multi.
    DATA lt_result TYPE string_table.
    FIELD-SYMBOLS <temp11> LIKE LINE OF lt_result.
    DATA temp12 LIKE sy-tabix.
    FIELD-SYMBOLS <temp13> LIKE LINE OF lt_result.
    DATA temp14 LIKE sy-tabix.
    FIELD-SYMBOLS <temp15> LIKE LINE OF lt_result.
    DATA temp16 LIKE sy-tabix.
    lt_result = zabaputil_cl_util_util_context=>c_split( val = `one::two::three` sep = `::` ).
    cl_abap_unit_assert=>assert_equals( exp = 3 act = lines( lt_result ) ).
    temp12 = sy-tabix.
    READ TABLE lt_result INDEX 1 ASSIGNING <temp11>.
    sy-tabix = temp12.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `one` act = <temp11> ).
    temp14 = sy-tabix.
    READ TABLE lt_result INDEX 2 ASSIGNING <temp13>.
    sy-tabix = temp14.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `two` act = <temp13> ).
    temp16 = sy-tabix.
    READ TABLE lt_result INDEX 3 ASSIGNING <temp15>.
    sy-tabix = temp16.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `three` act = <temp15> ).
  ENDMETHOD.

  METHOD split_empty_parts.
    DATA lt_result TYPE string_table.
    FIELD-SYMBOLS <temp17> LIKE LINE OF lt_result.
    DATA temp18 LIKE sy-tabix.
    FIELD-SYMBOLS <temp19> LIKE LINE OF lt_result.
    DATA temp20 LIKE sy-tabix.
    FIELD-SYMBOLS <temp21> LIKE LINE OF lt_result.
    DATA temp22 LIKE sy-tabix.
    lt_result = zabaputil_cl_util_util_context=>c_split( val = `a;;b` sep = `;` ).
    cl_abap_unit_assert=>assert_equals( exp = 3 act = lines( lt_result ) ).
    temp18 = sy-tabix.
    READ TABLE lt_result INDEX 1 ASSIGNING <temp17>.
    sy-tabix = temp18.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `a` act = <temp17> ).
    temp20 = sy-tabix.
    READ TABLE lt_result INDEX 2 ASSIGNING <temp19>.
    sy-tabix = temp20.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `` act = <temp19> ).
    temp22 = sy-tabix.
    READ TABLE lt_result INDEX 3 ASSIGNING <temp21>.
    sy-tabix = temp22.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `b` act = <temp21> ).
  ENDMETHOD.

  METHOD join_basic.
    DATA temp23 TYPE string_table.
    DATA lt_tab LIKE temp23.
    CLEAR temp23.
    INSERT `a` INTO TABLE temp23.
    INSERT `b` INTO TABLE temp23.
    INSERT `c` INTO TABLE temp23.
    lt_tab = temp23.
    cl_abap_unit_assert=>assert_equals( exp = `a,b,c`
                                        act = zabaputil_cl_util_util_context=>c_join( tab = lt_tab sep = `,` ) ).
  ENDMETHOD.

  METHOD join_empty_sep.
    DATA temp25 TYPE string_table.
    DATA lt_tab LIKE temp25.
    CLEAR temp25.
    INSERT `a` INTO TABLE temp25.
    INSERT `b` INTO TABLE temp25.
    INSERT `c` INTO TABLE temp25.
    lt_tab = temp25.
    cl_abap_unit_assert=>assert_equals( exp = `abc`
                                        act = zabaputil_cl_util_util_context=>c_join( tab = lt_tab ) ).
  ENDMETHOD.

  METHOD join_single.
    DATA temp27 TYPE string_table.
    DATA lt_tab LIKE temp27.
    CLEAR temp27.
    INSERT `hello` INTO TABLE temp27.
    lt_tab = temp27.
    cl_abap_unit_assert=>assert_equals( exp = `hello`
                                        act = zabaputil_cl_util_util_context=>c_join( tab = lt_tab sep = `,` ) ).
  ENDMETHOD.

  METHOD join_empty_table.
    DATA temp29 TYPE string_table.
    DATA lt_tab LIKE temp29.
    CLEAR temp29.
    lt_tab = temp29.
    cl_abap_unit_assert=>assert_equals( exp = ``
                                        act = zabaputil_cl_util_util_context=>c_join( tab = lt_tab sep = `,` ) ).
  ENDMETHOD.

  METHOD pad_left_basic.
    cl_abap_unit_assert=>assert_equals( exp = `005`
                                        act = zabaputil_cl_util_util_context=>c_pad_left( val = `5` len = 3 pad = '0' ) ).
  ENDMETHOD.

  METHOD pad_left_no_pad_needed.
    cl_abap_unit_assert=>assert_equals( exp = `123`
                                        act = zabaputil_cl_util_util_context=>c_pad_left( val = `123` len = 3 pad = '0' ) ).
  ENDMETHOD.

  METHOD pad_left_already_longer.
    cl_abap_unit_assert=>assert_equals( exp = `12345`
                                        act = zabaputil_cl_util_util_context=>c_pad_left( val = `12345` len = 3 pad = '0' ) ).
  ENDMETHOD.

  METHOD pad_right_basic.
    " After fix: pad is now converted to string internally, so space padding works
    cl_abap_unit_assert=>assert_equals( exp = `hi   `
                                        act = zabaputil_cl_util_util_context=>c_pad_right( val = `hi` len = 5 ) ).
  ENDMETHOD.

  METHOD pad_right_no_pad_needed.
    cl_abap_unit_assert=>assert_equals( exp = `hello`
                                        act = zabaputil_cl_util_util_context=>c_pad_right( val = `hello` len = 5 ) ).
  ENDMETHOD.

  METHOD truncate_short_string.
    cl_abap_unit_assert=>assert_equals( exp = `Hi`
                                        act = zabaputil_cl_util_util_context=>c_truncate( val = `Hi` max = 10 ) ).
  ENDMETHOD.

  METHOD truncate_exact_length.
    cl_abap_unit_assert=>assert_equals( exp = `Hello`
                                        act = zabaputil_cl_util_util_context=>c_truncate( val = `Hello` max = 5 ) ).
  ENDMETHOD.

  METHOD truncate_long_string.
    cl_abap_unit_assert=>assert_equals( exp = `Hell...`
                                        act = zabaputil_cl_util_util_context=>c_truncate( val = `Hello World` max = 7 ) ).
  ENDMETHOD.

  METHOD truncate_custom_ellipsis.
    cl_abap_unit_assert=>assert_equals( exp = `Hello~`
                                        act = zabaputil_cl_util_util_context=>c_truncate( val = `Hello World` max = 6 ellipsis = `~` ) ).
  ENDMETHOD.

  METHOD substring_safe_normal.
    cl_abap_unit_assert=>assert_equals( exp = `llo`
                                        act = zabaputil_cl_util_util_context=>c_substring_safe( val = `Hello` off = 2 len = 3 ) ).
  ENDMETHOD.

  METHOD substring_safe_negative_off.
    " Negative offset should be treated as 0
    cl_abap_unit_assert=>assert_equals( exp = `He`
                                        act = zabaputil_cl_util_util_context=>c_substring_safe( val = `Hello` off = -1 len = 2 ) ).
  ENDMETHOD.

  METHOD substring_safe_beyond_end.
    " len extends beyond string end - should return rest
    cl_abap_unit_assert=>assert_equals( exp = `lo`
                                        act = zabaputil_cl_util_util_context=>c_substring_safe( val = `Hello` off = 3 len = 99 ) ).
  ENDMETHOD.

  METHOD substring_safe_no_len.
    " len = -1 means rest of string
    cl_abap_unit_assert=>assert_equals( exp = `llo`
                                        act = zabaputil_cl_util_util_context=>c_substring_safe( val = `Hello` off = 2 ) ).
  ENDMETHOD.

  METHOD substring_safe_off_past_len.
    " offset beyond string length -> empty
    cl_abap_unit_assert=>assert_equals( exp = ``
                                        act = zabaputil_cl_util_util_context=>c_substring_safe( val = `Hi` off = 10 len = 5 ) ).
  ENDMETHOD.

  METHOD replace_all_basic.
    cl_abap_unit_assert=>assert_equals( exp = `hello world`
                                        act = zabaputil_cl_util_util_context=>c_replace_all( val = `hello_world` sub = `_` new_val = ` ` ) ).
  ENDMETHOD.

  METHOD replace_all_multiple.
    cl_abap_unit_assert=>assert_equals( exp = `a-b-c`
                                        act = zabaputil_cl_util_util_context=>c_replace_all( val = `a.b.c` sub = `.` new_val = `-` ) ).
  ENDMETHOD.

  METHOD replace_all_no_match.
    cl_abap_unit_assert=>assert_equals( exp = `hello`
                                        act = zabaputil_cl_util_util_context=>c_replace_all( val = `hello` sub = `x` new_val = `y` ) ).
  ENDMETHOD.

  METHOD is_blank_empty.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>c_is_blank( `` ) ).
  ENDMETHOD.

  METHOD is_blank_spaces.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>c_is_blank( `   ` ) ).
  ENDMETHOD.

  METHOD is_blank_not_blank.
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>c_is_blank( `hi` ) ).
  ENDMETHOD.

  METHOD is_blank_tabs.
    DATA lv_val LIKE zabaputil_cl_util_util_context=>cv_char_util_horizontal_tab.
    lv_val = zabaputil_cl_util_util_context=>cv_char_util_horizontal_tab.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>c_is_blank( lv_val ) ).
  ENDMETHOD.

ENDCLASS.


"! ================================================================
"! BOOLEAN OPERATIONS
"! ================================================================
CLASS ltcl_boolean_ops DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.

    METHODS check_by_name_abap_bool        FOR TESTING.
    METHODS check_by_name_xsdboolean       FOR TESTING.
    METHODS check_by_name_flag             FOR TESTING.
    METHODS check_by_name_xflag            FOR TESTING.
    METHODS check_by_name_xfeld            FOR TESTING.
    METHODS check_by_name_wdy_boolean      FOR TESTING.
    METHODS check_by_name_boole_d          FOR TESTING.
    METHODS check_by_name_os_boolean       FOR TESTING.
    METHODS check_by_name_not_bool         FOR TESTING.
    METHODS check_by_name_empty            FOR TESTING.

    METHODS abap2json_true                 FOR TESTING.
    METHODS abap2json_false                FOR TESTING.
    METHODS abap2json_non_boolean          FOR TESTING.

    METHODS check_by_data_abap_bool        FOR TESTING.
    METHODS check_by_data_string           FOR TESTING.

    METHODS ui5_msg_type_e                 FOR TESTING.
    METHODS ui5_msg_type_s                 FOR TESTING.
    METHODS ui5_msg_type_w                 FOR TESTING.
    METHODS ui5_msg_type_i                 FOR TESTING.
    METHODS ui5_msg_type_other             FOR TESTING.

ENDCLASS.

CLASS ltcl_boolean_ops IMPLEMENTATION.

  METHOD check_by_name_abap_bool.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>boolean_check_by_name( `ABAP_BOOL` ) ).
  ENDMETHOD.

  METHOD check_by_name_xsdboolean.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>boolean_check_by_name( `XSDBOOLEAN` ) ).
  ENDMETHOD.

  METHOD check_by_name_flag.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>boolean_check_by_name( `FLAG` ) ).
  ENDMETHOD.

  METHOD check_by_name_xflag.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>boolean_check_by_name( `XFLAG` ) ).
  ENDMETHOD.

  METHOD check_by_name_xfeld.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>boolean_check_by_name( `XFELD` ) ).
  ENDMETHOD.

  METHOD check_by_name_wdy_boolean.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>boolean_check_by_name( `WDY_BOOLEAN` ) ).
  ENDMETHOD.

  METHOD check_by_name_boole_d.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>boolean_check_by_name( `BOOLE_D` ) ).
  ENDMETHOD.

  METHOD check_by_name_os_boolean.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>boolean_check_by_name( `OS_BOOLEAN` ) ).
  ENDMETHOD.

  METHOD check_by_name_not_bool.
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>boolean_check_by_name( `STRING` ) ).
  ENDMETHOD.

  METHOD check_by_name_empty.
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>boolean_check_by_name( `` ) ).
  ENDMETHOD.

  METHOD abap2json_true.
    cl_abap_unit_assert=>assert_equals( exp = `true`
                                        act = zabaputil_cl_util_util_context=>boolean_abap_2_json( abap_true ) ).
  ENDMETHOD.

  METHOD abap2json_false.
    cl_abap_unit_assert=>assert_equals( exp = `false`
                                        act = zabaputil_cl_util_util_context=>boolean_abap_2_json( abap_false ) ).
  ENDMETHOD.

  METHOD abap2json_non_boolean.
    " Non-boolean value is passed through unchanged
    DATA lv_val TYPE string VALUE `something`.
    cl_abap_unit_assert=>assert_equals( exp = `something`
                                        act = zabaputil_cl_util_util_context=>boolean_abap_2_json( lv_val ) ).
  ENDMETHOD.

  METHOD check_by_data_abap_bool.
    DATA lv_bool TYPE abap_bool VALUE abap_true.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>boolean_check_by_data( lv_bool ) ).
  ENDMETHOD.

  METHOD check_by_data_string.
    DATA lv_str TYPE string VALUE `X`.
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>boolean_check_by_data( lv_str ) ).
  ENDMETHOD.

  METHOD ui5_msg_type_e.
    cl_abap_unit_assert=>assert_equals( exp = `Error` act = zabaputil_cl_util_util_context=>ui5_get_msg_type( `E` ) ).
  ENDMETHOD.

  METHOD ui5_msg_type_s.
    cl_abap_unit_assert=>assert_equals( exp = `Success` act = zabaputil_cl_util_util_context=>ui5_get_msg_type( `S` ) ).
  ENDMETHOD.

  METHOD ui5_msg_type_w.
    cl_abap_unit_assert=>assert_equals( exp = `Warning` act = zabaputil_cl_util_util_context=>ui5_get_msg_type( `W` ) ).
  ENDMETHOD.

  METHOD ui5_msg_type_i.
    cl_abap_unit_assert=>assert_equals( exp = `Information` act = zabaputil_cl_util_util_context=>ui5_get_msg_type( `I` ) ).
  ENDMETHOD.

  METHOD ui5_msg_type_other.
    " any other type maps to Information - A (abort) and X (exit) are the
    " two SAP message types above E, so they are errors, never information
    cl_abap_unit_assert=>assert_equals( exp = `Information` act = zabaputil_cl_util_util_context=>ui5_get_msg_type( `Z` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `Error` act = zabaputil_cl_util_util_context=>ui5_get_msg_type( `X` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `Error` act = zabaputil_cl_util_util_context=>ui5_get_msg_type( `A` ) ).
  ENDMETHOD.

ENDCLASS.


"! ================================================================
"! URL PARAMETER OPERATIONS
"! ================================================================
CLASS ltcl_url_ops DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.

    METHODS param_get_basic                FOR TESTING.
    METHODS param_get_case_insensitive     FOR TESTING.
    METHODS param_get_not_found            FOR TESTING.
    METHODS param_get_encoded              FOR TESTING.
    METHODS param_get_encoded_bare         FOR TESTING.

    METHODS param_get_tab_basic            FOR TESTING.
    METHODS param_get_tab_multiple         FOR TESTING.
    METHODS param_get_tab_with_question    FOR TESTING.

    METHODS param_create_url_basic         FOR TESTING.
    METHODS param_create_url_single        FOR TESTING.
    METHODS param_create_url_empty         FOR TESTING.

    METHODS param_set_new_param            FOR TESTING.
    METHODS param_set_existing_param       FOR TESTING.

    METHODS param_get_tab_normalizes_name  FOR TESTING.
    METHODS param_get_tab_no_phantom       FOR TESTING.

    METHODS app_url_drops_app_hash         FOR TESTING.
    METHODS app_url_keeps_shell_hash       FOR TESTING.

ENDCLASS.

CLASS ltcl_url_ops IMPLEMENTATION.

  METHOD param_get_basic.
    cl_abap_unit_assert=>assert_equals(
        exp = `world`
        act = zabaputil_cl_util_util_context=>url_param_get( val = `hello` url = `hello=world&foo=bar` ) ).
  ENDMETHOD.

  METHOD param_get_case_insensitive.
    cl_abap_unit_assert=>assert_equals(
        exp = `world`
        act = zabaputil_cl_util_util_context=>url_param_get( val = `HELLO` url = `hello=world&foo=bar` ) ).
  ENDMETHOD.

  METHOD param_get_not_found.
    cl_abap_unit_assert=>assert_equals(
        exp = ``
        act = zabaputil_cl_util_util_context=>url_param_get( val = `missing` url = `hello=world` ) ).
  ENDMETHOD.

  METHOD param_get_encoded.
    " a percent-encoded query is decoded where the launchpad puts one: in
    " the sap-startup-params value. It used to be decoded wherever it
    " appeared, which is what tore an encoded `&` inside an ordinary value
    " apart - see url_encoded_value_survives
    cl_abap_unit_assert=>assert_equals(
        exp = `world`
        act = zabaputil_cl_util_util_context=>url_param_get(
                  val = `hello`
                  url = `sap-startup-params=hello%3Dworld%26foo%3Dbar` ) ).
  ENDMETHOD.

  METHOD param_get_encoded_bare.
    " and NOT outside it: a bare `%3D` is a literal character of the value
    " it stands in, not a separator waiting to be decoded
    cl_abap_unit_assert=>assert_equals(
        exp = ``
        act = zabaputil_cl_util_util_context=>url_param_get( val = `hello`
                                                        url = `hello%3Dworld` ) ).
  ENDMETHOD.

  METHOD param_get_tab_basic.
    DATA lt_result TYPE zabaputil_cl_util_util_context=>ty_t_name_value.
    FIELD-SYMBOLS <temp30> LIKE LINE OF lt_result.
    DATA temp31 LIKE sy-tabix.
    FIELD-SYMBOLS <temp32> LIKE LINE OF lt_result.
    DATA temp33 LIKE sy-tabix.
    FIELD-SYMBOLS <temp34> LIKE LINE OF lt_result.
    DATA temp35 LIKE sy-tabix.
    FIELD-SYMBOLS <temp36> LIKE LINE OF lt_result.
    DATA temp37 LIKE sy-tabix.
    lt_result = zabaputil_cl_util_util_context=>url_param_get_tab( `name=john&age=30` ).
    cl_abap_unit_assert=>assert_equals( exp = 2 act = lines( lt_result ) ).
    temp31 = sy-tabix.
    READ TABLE lt_result INDEX 1 ASSIGNING <temp30>.
    sy-tabix = temp31.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `name` act = <temp30>-n ).
    temp33 = sy-tabix.
    READ TABLE lt_result INDEX 1 ASSIGNING <temp32>.
    sy-tabix = temp33.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `john` act = <temp32>-v ).
    temp35 = sy-tabix.
    READ TABLE lt_result INDEX 2 ASSIGNING <temp34>.
    sy-tabix = temp35.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `age` act = <temp34>-n ).
    temp37 = sy-tabix.
    READ TABLE lt_result INDEX 2 ASSIGNING <temp36>.
    sy-tabix = temp37.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `30` act = <temp36>-v ).
  ENDMETHOD.

  METHOD param_get_tab_multiple.
    DATA lt_result TYPE zabaputil_cl_util_util_context=>ty_t_name_value.
    lt_result = zabaputil_cl_util_util_context=>url_param_get_tab( `a=1&b=2&c=3` ).
    cl_abap_unit_assert=>assert_equals( exp = 3 act = lines( lt_result ) ).
  ENDMETHOD.

  METHOD param_get_tab_with_question.
    DATA lt_result TYPE zabaputil_cl_util_util_context=>ty_t_name_value.
    FIELD-SYMBOLS <temp38> LIKE LINE OF lt_result.
    DATA temp39 LIKE sy-tabix.
    lt_result = zabaputil_cl_util_util_context=>url_param_get_tab( `?name=john&age=30` ).
    cl_abap_unit_assert=>assert_equals( exp = 2 act = lines( lt_result ) ).
    temp39 = sy-tabix.
    READ TABLE lt_result INDEX 1 ASSIGNING <temp38>.
    sy-tabix = temp39.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `name` act = <temp38>-n ).
  ENDMETHOD.

  METHOD param_create_url_basic.
    DATA temp40 TYPE zabaputil_cl_util_util_context=>ty_t_name_value.
    DATA temp41 LIKE LINE OF temp40.
    DATA lt_params LIKE temp40.
    DATA lv_result TYPE string.
    CLEAR temp40.
    temp41-n = `name`.
    temp41-v = `john`.
    INSERT temp41 INTO TABLE temp40.
    temp41-n = `age`.
    temp41-v = `30`.
    INSERT temp41 INTO TABLE temp40.
    lt_params = temp40.
    lv_result = zabaputil_cl_util_util_context=>url_param_create_url( lt_params ).
    cl_abap_unit_assert=>assert_equals( exp = `name=john&age=30`
                                        act = lv_result ).
  ENDMETHOD.

  METHOD param_create_url_single.
    DATA temp42 TYPE zabaputil_cl_util_util_context=>ty_t_name_value.
    DATA temp43 LIKE LINE OF temp42.
    DATA lt_params LIKE temp42.
    CLEAR temp42.
    temp43-n = `key`.
    temp43-v = `val`.
    INSERT temp43 INTO TABLE temp42.
    lt_params = temp42.
    cl_abap_unit_assert=>assert_equals( exp = `key=val`
                                        act = zabaputil_cl_util_util_context=>url_param_create_url( lt_params ) ).
  ENDMETHOD.

  METHOD param_create_url_empty.
    DATA temp44 TYPE zabaputil_cl_util_util_context=>ty_t_name_value.
    DATA lt_params LIKE temp44.
    CLEAR temp44.
    lt_params = temp44.
    cl_abap_unit_assert=>assert_equals( exp = ``
                                        act = zabaputil_cl_util_util_context=>url_param_create_url( lt_params ) ).
  ENDMETHOD.

  METHOD param_set_new_param.
    DATA lv_result TYPE string.
    lv_result = zabaputil_cl_util_util_context=>url_param_set( url = `a=1&b=2`
                                                     name = `c`
                                                     value = `3` ).
    " Result should contain all three params
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>c_contains( val = lv_result sub = `c=3` ) ).
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>c_contains( val = lv_result sub = `a=1` ) ).
  ENDMETHOD.

  METHOD param_set_existing_param.
    DATA lv_result TYPE string.
    lv_result = zabaputil_cl_util_util_context=>url_param_set( url = `a=1&b=2`
                                                     name = `b`
                                                     value = `99` ).
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>c_contains( val = lv_result sub = `b=99` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>c_contains( val = lv_result sub = `b=2` ) ).
  ENDMETHOD.

  METHOD param_get_tab_normalizes_name.
    " url_param_get / url_param_set look up with c_trim_lower, so the stored
    " name has to be lower case for a mixed-case URL to resolve at all. The
    " value keeps its original case.
    DATA lt_result TYPE zabaputil_cl_util_util_context=>ty_t_name_value.
    FIELD-SYMBOLS <temp45> LIKE LINE OF lt_result.
    DATA temp46 LIKE sy-tabix.
    FIELD-SYMBOLS <temp47> LIKE LINE OF lt_result.
    DATA temp48 LIKE sy-tabix.
    lt_result = zabaputil_cl_util_util_context=>url_param_get_tab( `https://h/p?APP_START=MixedCase` ).
    temp46 = sy-tabix.
    READ TABLE lt_result INDEX 1 ASSIGNING <temp45>.
    sy-tabix = temp46.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `app_start` act = <temp45>-n ).
    temp48 = sy-tabix.
    READ TABLE lt_result INDEX 1 ASSIGNING <temp47>.
    sy-tabix = temp48.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `MixedCase` act = <temp47>-v ).

    cl_abap_unit_assert=>assert_equals(
        exp = `MixedCase`
        act = zabaputil_cl_util_util_context=>url_param_get( val = `app_start`
                                                        url = `?APP_START=MixedCase` ) ).
  ENDMETHOD.

  METHOD param_get_tab_no_phantom.
    " an empty segment (empty search string, trailing &) must not become a
    " nameless row - url_param_create_url would write it back out as `=&`
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>url_param_get_tab( `` ) ).

    cl_abap_unit_assert=>assert_equals(
        exp = 1
        act = lines( zabaputil_cl_util_util_context=>url_param_get_tab( `?a=1&` ) ) ).
  ENDMETHOD.

  METHOD app_url_drops_app_hash.
    " the app-owned hash (route or app-state, leading `/`) must be dropped -
    " a consumer backend prefers it over app_start, so keeping it would
    " re-open the current app instead of the requested one
    cl_abap_unit_assert=>assert_equals(
        exp = `https://h/p?app_start=zcl_new`
        act = zabaputil_cl_util_util_context=>app_get_url( classname = `ZCL_NEW`
                                                      origin    = `https://h`
                                                      pathname  = `/p`
                                                      search    = ``
                                                      hash      = `#/app/ZCL_OLD/DRAFT1` ) ).
  ENDMETHOD.

  METHOD app_url_keeps_shell_hash.
    " inside the launchpad the shell part of the hash survives, only the app
    " part after `&/` is cut
    cl_abap_unit_assert=>assert_equals(
        exp = `https://h/p?app_start=zcl_new#Shell-home`
        act = zabaputil_cl_util_util_context=>app_get_url( classname = `ZCL_NEW`
                                                      origin    = `https://h`
                                                      pathname  = `/p`
                                                      search    = ``
                                                      hash      = `#Shell-home&/app/ZCL_OLD/DRAFT1` ) ).
  ENDMETHOD.

ENDCLASS.


"! ================================================================
"! VALIDATION HELPERS
"! ================================================================
CLASS ltcl_validation DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.

    " check_is_email
    METHODS email_valid                    FOR TESTING.
    METHODS email_no_at                    FOR TESTING.
    METHODS email_no_dot_in_domain         FOR TESTING.
    METHODS email_multiple_at              FOR TESTING.
    METHODS email_empty                    FOR TESTING.
    METHODS email_no_local_part            FOR TESTING.

    " check_is_numeric_string
    METHODS numeric_integer                FOR TESTING.
    METHODS numeric_negative               FOR TESTING.
    METHODS numeric_decimal_dot            FOR TESTING.
    METHODS numeric_decimal_comma          FOR TESTING.
    METHODS numeric_plus_sign              FOR TESTING.
    METHODS numeric_letters                FOR TESTING.
    METHODS numeric_empty                  FOR TESTING.
    METHODS numeric_spaces_trimmed         FOR TESTING.

    " check_is_guid
    METHODS guid_valid_32                  FOR TESTING.
    METHODS guid_valid_with_dashes         FOR TESTING.
    METHODS guid_too_short                 FOR TESTING.
    METHODS guid_invalid_chars             FOR TESTING.
    METHODS guid_lowercase                 FOR TESTING.

    " check_max_length
    METHODS max_length_within              FOR TESTING.
    METHODS max_length_exact               FOR TESTING.
    METHODS max_length_exceeded            FOR TESTING.

    " check_is_date_valid
    METHODS date_valid_basic               FOR TESTING.
    METHODS date_invalid_format            FOR TESTING.

ENDCLASS.

CLASS ltcl_validation IMPLEMENTATION.

  METHOD email_valid.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_is_email( `user@example.com` ) ).
  ENDMETHOD.

  METHOD email_no_at.
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_is_email( `userexample.com` ) ).
  ENDMETHOD.

  METHOD email_no_dot_in_domain.
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_is_email( `user@localhost` ) ).
  ENDMETHOD.

  METHOD email_multiple_at.
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_is_email( `user@@example.com` ) ).
  ENDMETHOD.

  METHOD email_empty.
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_is_email( `` ) ).
  ENDMETHOD.

  METHOD email_no_local_part.
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_is_email( `@example.com` ) ).
  ENDMETHOD.

  METHOD numeric_integer.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_is_numeric_string( `12345` ) ).
  ENDMETHOD.

  METHOD numeric_negative.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_is_numeric_string( `-42` ) ).
  ENDMETHOD.

  METHOD numeric_decimal_dot.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_is_numeric_string( `3.14` ) ).
  ENDMETHOD.

  METHOD numeric_decimal_comma.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_is_numeric_string( `3,14` ) ).
  ENDMETHOD.

  METHOD numeric_plus_sign.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_is_numeric_string( `+99` ) ).
  ENDMETHOD.

  METHOD numeric_letters.
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_is_numeric_string( `12abc` ) ).
  ENDMETHOD.

  METHOD numeric_empty.
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_is_numeric_string( `` ) ).
  ENDMETHOD.

  METHOD numeric_spaces_trimmed.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_is_numeric_string( `  42  ` ) ).
  ENDMETHOD.

  METHOD guid_valid_32.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_is_guid( `A1B2C3D4E5F6A7B8C9D0E1F2A3B4C5D6` ) ).
  ENDMETHOD.

  METHOD guid_valid_with_dashes.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_is_guid( `A1B2C3D4-E5F6-A7B8-C9D0-E1F2A3B4C5D6` ) ).
  ENDMETHOD.

  METHOD guid_too_short.
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_is_guid( `A1B2C3D4` ) ).
  ENDMETHOD.

  METHOD guid_invalid_chars.
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_is_guid( `G1B2C3D4E5F6A7B8C9D0E1F2A3B4C5D6` ) ).
  ENDMETHOD.

  METHOD guid_lowercase.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_is_guid( `a1b2c3d4e5f6a7b8c9d0e1f2a3b4c5d6` ) ).
  ENDMETHOD.

  METHOD max_length_within.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_max_length( val = `hi` max = 10 ) ).
  ENDMETHOD.

  METHOD max_length_exact.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_max_length( val = `hello` max = 5 ) ).
  ENDMETHOD.

  METHOD max_length_exceeded.
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_max_length( val = `hello world` max = 5 ) ).
  ENDMETHOD.

  METHOD date_valid_basic.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_is_date_valid( `2024-03-15` ) ).
  ENDMETHOD.

  METHOD date_invalid_format.
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_is_date_valid( `not-a-date` ) ).
  ENDMETHOD.

ENDCLASS.


"! ================================================================
"! NUMBER CONVERSION
"! ================================================================
CLASS ltcl_number_conv DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.

    " conv_number_to_string
    METHODS num2str_integer                FOR TESTING.
    METHODS num2str_decimal_2              FOR TESTING.
    METHODS num2str_decimal_0              FOR TESTING.
    METHODS num2str_thousands              FOR TESTING.
    METHODS num2str_negative               FOR TESTING.
    METHODS num2str_pad_decimals           FOR TESTING.

    " conv_string_to_number
    METHODS str2num_integer                FOR TESTING.
    METHODS str2num_negative               FOR TESTING.
    METHODS str2num_decimal_dot            FOR TESTING.
    METHODS str2num_decimal_comma          FOR TESTING.
    METHODS str2num_thousands_comma        FOR TESTING.
    METHODS str2num_invalid                FOR TESTING.

ENDCLASS.

CLASS ltcl_number_conv IMPLEMENTATION.

  METHOD num2str_integer.
    cl_abap_unit_assert=>assert_equals( exp = `42`
                                        act = zabaputil_cl_util_util_context=>conv_number_to_string( val = 42 ) ).
  ENDMETHOD.

  METHOD num2str_decimal_2.
    DATA temp49 TYPE decfloat34.
    temp49 = '3.14'.
    cl_abap_unit_assert=>assert_equals( exp = `3.14`
                                        act = zabaputil_cl_util_util_context=>conv_number_to_string( val = temp49 decimals = 2 ) ).
  ENDMETHOD.

  METHOD num2str_decimal_0.
    DATA temp50 TYPE decfloat34.
    temp50 = '3.14'.
    cl_abap_unit_assert=>assert_equals( exp = `3`
                                        act = zabaputil_cl_util_util_context=>conv_number_to_string( val = temp50 decimals = 0 ) ).
  ENDMETHOD.

  METHOD num2str_thousands.
    cl_abap_unit_assert=>assert_equals( exp = `1,000,000`
                                        act = zabaputil_cl_util_util_context=>conv_number_to_string( val = 1000000 sep_thousands = ',' ) ).
  ENDMETHOD.

  METHOD num2str_negative.
    DATA lv_result TYPE string.
    lv_result = zabaputil_cl_util_util_context=>conv_number_to_string( val = -42 sep_thousands = ',' ).
    cl_abap_unit_assert=>assert_equals( exp = `-42` act = lv_result ).
  ENDMETHOD.

  METHOD num2str_pad_decimals.
    cl_abap_unit_assert=>assert_equals( exp = `5.00`
                                        act = zabaputil_cl_util_util_context=>conv_number_to_string( val = 5 decimals = 2 ) ).
  ENDMETHOD.

  METHOD str2num_integer.
    DATA temp51 TYPE decfloat34.
    temp51 = 42.
    cl_abap_unit_assert=>assert_equals( exp = temp51
                                        act = zabaputil_cl_util_util_context=>conv_string_to_number( `42` ) ).
  ENDMETHOD.

  METHOD str2num_negative.
    DATA temp52 TYPE decfloat34.
    temp52 = -7.
    cl_abap_unit_assert=>assert_equals( exp = temp52
                                        act = zabaputil_cl_util_util_context=>conv_string_to_number( `-7` ) ).
  ENDMETHOD.

  METHOD str2num_decimal_dot.
    DATA temp53 TYPE decfloat34.
    temp53 = '3.14'.
    cl_abap_unit_assert=>assert_equals( exp = temp53
                                        act = zabaputil_cl_util_util_context=>conv_string_to_number( `3.14` ) ).
  ENDMETHOD.

  METHOD str2num_decimal_comma.
    " Comma as last separator => decimal
    DATA temp54 TYPE decfloat34.
    temp54 = '3.14'.
    cl_abap_unit_assert=>assert_equals( exp = temp54
                                        act = zabaputil_cl_util_util_context=>conv_string_to_number( `3,14` ) ).
  ENDMETHOD.

  METHOD str2num_thousands_comma.
    " Comma followed by dot => thousands separator
    DATA temp55 TYPE decfloat34.
    temp55 = '1000.50'.
    cl_abap_unit_assert=>assert_equals( exp = temp55
                                        act = zabaputil_cl_util_util_context=>conv_string_to_number( `1,000.50` ) ).
  ENDMETHOD.

  METHOD str2num_invalid.
    DATA temp56 TYPE decfloat34.
    temp56 = 0.
    cl_abap_unit_assert=>assert_equals( exp = temp56
                                        act = zabaputil_cl_util_util_context=>conv_string_to_number( `abc` ) ).
  ENDMETHOD.

ENDCLASS.


"! ================================================================
"! DATE CONVERSION
"! ================================================================
CLASS ltcl_date_conv DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.

    METHODS str_to_date_default            FOR TESTING.
    METHODS str_to_date_dd_mm_yyyy         FOR TESTING.
    METHODS str_to_date_mm_dd_yyyy         FOR TESTING.
    METHODS str_to_date_no_separators      FOR TESTING.

    METHODS date_to_str_default            FOR TESTING.
    METHODS date_to_str_dd_mm_yyyy         FOR TESTING.
    METHODS date_to_str_custom_sep         FOR TESTING.

    METHODS roundtrip                      FOR TESTING.

ENDCLASS.

CLASS ltcl_date_conv IMPLEMENTATION.

  METHOD str_to_date_default.
    " Default format YYYY-MM-DD
    DATA temp57 TYPE d.
    temp57 = `20240315`.
    cl_abap_unit_assert=>assert_equals( exp = temp57
                                        act = zabaputil_cl_util_util_context=>conv_string_to_date( `2024-03-15` ) ).
  ENDMETHOD.

  METHOD str_to_date_dd_mm_yyyy.
    DATA temp58 TYPE d.
    temp58 = `20240315`.
    cl_abap_unit_assert=>assert_equals( exp = temp58
                                        act = zabaputil_cl_util_util_context=>conv_string_to_date( val = `15.03.2024`
                                                                                   format = `DD.MM.YYYY` ) ).
  ENDMETHOD.

  METHOD str_to_date_mm_dd_yyyy.
    DATA temp59 TYPE d.
    temp59 = `20240315`.
    cl_abap_unit_assert=>assert_equals( exp = temp59
                                        act = zabaputil_cl_util_util_context=>conv_string_to_date( val = `03/15/2024`
                                                                                   format = `MM/DD/YYYY` ) ).
  ENDMETHOD.

  METHOD str_to_date_no_separators.
    DATA temp60 TYPE d.
    temp60 = `20240315`.
    cl_abap_unit_assert=>assert_equals( exp = temp60
                                        act = zabaputil_cl_util_util_context=>conv_string_to_date( val = `20240315`
                                                                                   format = `YYYYMMDD` ) ).
  ENDMETHOD.

  METHOD date_to_str_default.
    DATA temp61 TYPE d.
    temp61 = `20240315`.
    cl_abap_unit_assert=>assert_equals( exp = `2024-03-15`
                                        act = zabaputil_cl_util_util_context=>conv_date_to_string( temp61 ) ).
  ENDMETHOD.

  METHOD date_to_str_dd_mm_yyyy.
    DATA temp62 TYPE d.
    temp62 = `20240315`.
    cl_abap_unit_assert=>assert_equals( exp = `15.03.2024`
                                        act = zabaputil_cl_util_util_context=>conv_date_to_string( val = temp62
                                                                                   format = `DD.MM.YYYY` ) ).
  ENDMETHOD.

  METHOD date_to_str_custom_sep.
    DATA temp63 TYPE d.
    temp63 = `20240315`.
    cl_abap_unit_assert=>assert_equals( exp = `03/15/2024`
                                        act = zabaputil_cl_util_util_context=>conv_date_to_string( val = temp63
                                                                                   format = `MM/DD/YYYY` ) ).
  ENDMETHOD.

  METHOD roundtrip.
    DATA temp64 TYPE d.
    DATA lv_date LIKE temp64.
    DATA lv_str TYPE string.
    DATA lv_back TYPE d.
    temp64 = `20241225`.
    lv_date = temp64.
    lv_str = zabaputil_cl_util_util_context=>conv_date_to_string( lv_date ).
    lv_back = zabaputil_cl_util_util_context=>conv_string_to_date( lv_str ).
    cl_abap_unit_assert=>assert_equals( exp = lv_date act = lv_back ).
  ENDMETHOD.

ENDCLASS.


"! ================================================================
"! FILTER / RANGE / TOKEN OPERATIONS
"! ================================================================
CLASS ltcl_filter_ops DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.

    " filter_get_range_by_token
    METHODS token_eq                       FOR TESTING.
    METHODS token_lt                       FOR TESTING.
    METHODS token_le                       FOR TESTING.
    METHODS token_gt                       FOR TESTING.
    METHODS token_ge                       FOR TESTING.
    METHODS token_cp                       FOR TESTING.
    METHODS token_bt                       FOR TESTING.
    METHODS token_plain_value              FOR TESTING.
    METHODS token_empty_value              FOR TESTING.

    " conv_get_bintab_by_xstring
    METHODS bintab_flat_lines              FOR TESTING.
    METHODS bintab_struct_lines            FOR TESTING.
    METHODS bintab_empty                   FOR TESTING.

    " conv_exit
    METHODS conv_exit_unknown_exit         FOR TESTING.
    METHODS conv_exit_alpha_from           FOR TESTING.

    " filter_get_range_by_value / filter_get_range_t_by_value_t
    METHODS value_eq                       FOR TESTING.
    METHODS value_cp                       FOR TESTING.
    METHODS value_initial                  FOR TESTING.
    METHODS value_t_sorted_distinct        FOR TESTING.
    METHODS value_t_keeps_blank            FOR TESTING.

    " filter_get_sql_where
    METHODS sql_where_eq                   FOR TESTING.
    METHODS sql_where_bt                   FOR TESTING.
    METHODS sql_where_cp                   FOR TESTING.
    METHODS sql_where_multiple_fields      FOR TESTING.
    METHODS sql_where_exclude              FOR TESTING.

    " filter_get_multi_by_sql_where roundtrip
    METHODS sql_roundtrip_eq               FOR TESTING.
    METHODS sql_roundtrip_bt               FOR TESTING.
    METHODS sql_roundtrip_like             FOR TESTING.

    " filter_get_token_range_mapping
    METHODS token_range_mapping            FOR TESTING.

    " filter_itab
    METHODS filter_itab_basic              FOR TESTING.

    " filter_get_sql_by_sql_string
    METHODS sql_by_string_basic            FOR TESTING.

ENDCLASS.

CLASS ltcl_filter_ops IMPLEMENTATION.

  METHOD bintab_flat_lines.
    TYPES ty_x4 TYPE x LENGTH 4.
    TYPES temp3 TYPE STANDARD TABLE OF ty_x4 WITH DEFAULT KEY.
DATA lt_bin TYPE temp3.
    DATA temp65 TYPE xstring.
    DATA temp66 TYPE ty_x4.
    FIELD-SYMBOLS <temp1> LIKE LINE OF lt_bin.
    DATA temp2 LIKE sy-tabix.
    DATA temp67 TYPE ty_x4.
    FIELD-SYMBOLS <temp3> LIKE LINE OF lt_bin.
    DATA temp4 LIKE sy-tabix.
    temp65 = `AABBCCDDEE`.
    zabaputil_cl_util_util_context=>conv_get_bintab_by_xstring( EXPORTING val    = temp65
                                                           IMPORTING result = lt_bin ).
    cl_abap_unit_assert=>assert_equals( exp = 2 act = lines( lt_bin ) ).
    temp66 = `AABBCCDD`.
    temp2 = sy-tabix.
    READ TABLE lt_bin INDEX 1 ASSIGNING <temp1>.
    sy-tabix = temp2.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = temp66 act = <temp1> ).
    " the last line is padded with zero bytes
    temp67 = `EE000000`.
    temp4 = sy-tabix.
    READ TABLE lt_bin INDEX 2 ASSIGNING <temp3>.
    sy-tabix = temp4.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = temp67 act = <temp3> ).
  ENDMETHOD.

  METHOD bintab_struct_lines.
    " the BAPICONTEN shape: a structure whose first component holds the bytes
    TYPES:
      BEGIN OF ty_s_line,
        line TYPE x LENGTH 3,
      END OF ty_s_line.
    TYPES temp4 TYPE STANDARD TABLE OF ty_s_line WITH DEFAULT KEY.
DATA lt_bin TYPE temp4.
    DATA temp68 TYPE xstring.
    DATA temp69 TYPE xstring.
    DATA temp5 TYPE xstring.
    FIELD-SYMBOLS <temp1> LIKE LINE OF lt_bin.
    DATA temp2 LIKE sy-tabix.
    temp68 = `010203040506`.
    zabaputil_cl_util_util_context=>conv_get_bintab_by_xstring( EXPORTING val    = temp68
                                                           IMPORTING result = lt_bin ).
    cl_abap_unit_assert=>assert_equals( exp = 2 act = lines( lt_bin ) ).
    temp69 = `040506`.
    temp2 = sy-tabix.
    READ TABLE lt_bin INDEX 2 ASSIGNING <temp1>.
    sy-tabix = temp2.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    temp5 = <temp1>-line.
    cl_abap_unit_assert=>assert_equals( exp = temp69 act = temp5 ).
  ENDMETHOD.

  METHOD bintab_empty.
    TYPES ty_x4 TYPE x LENGTH 4.
    TYPES temp5 TYPE STANDARD TABLE OF ty_x4 WITH DEFAULT KEY.
DATA lt_bin TYPE temp5.
    DATA temp70 LIKE lt_bin.
    DATA temp6 LIKE LINE OF temp70.
    DATA temp72 TYPE xstring.
    CLEAR temp70.
    temp6 = `FFFFFFFF`.
    INSERT temp6 INTO TABLE temp70.
    lt_bin = temp70.
    CLEAR temp72.
    zabaputil_cl_util_util_context=>conv_get_bintab_by_xstring( EXPORTING val    = temp72
                                                           IMPORTING result = lt_bin ).
    cl_abap_unit_assert=>assert_initial( lt_bin ).
  ENDMETHOD.

  METHOD conv_exit_unknown_exit.
    " an exit that does not exist raises, with a text - VALUE stays
    DATA lv_value TYPE string VALUE `ABC`.
        DATA lx_error TYPE REF TO zabaputil_cx_util_util_error.
    TRY.
        zabaputil_cl_util_util_context=>conv_exit( EXPORTING convexit = `ZZNONE`
                                              CHANGING  value    = lv_value ).
        cl_abap_unit_assert=>fail( `no exception` ).
      CATCH zabaputil_cx_util_util_error INTO lx_error.
        cl_abap_unit_assert=>assert_not_initial( lx_error->get_text( ) ).
    ENDTRY.
    cl_abap_unit_assert=>assert_equals( exp = `ABC` act = lv_value ).
  ENDMETHOD.

  METHOD conv_exit_alpha_from.
    " FROM into a longer target: ALPHA pads to the target's length
    DATA lv_target TYPE c LENGTH 10.
    DATA lo_descr  TYPE REF TO cl_abap_typedescr.
    " the JS runtime has no function modules - nothing to run there
    cl_abap_typedescr=>describe_by_name( EXPORTING  p_name         = `TFDIR`
                                         RECEIVING  p_descr_ref    = lo_descr
                                         EXCEPTIONS type_not_found = 1
                                                    OTHERS         = 2 ).
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.
    zabaputil_cl_util_util_context=>conv_exit( EXPORTING convexit = `ALPHA`
                                                    from     = `123`
                                          CHANGING  value    = lv_target ).
    cl_abap_unit_assert=>assert_equals( exp = `0000000123` act = lv_target ).
  ENDMETHOD.

  METHOD value_eq.
    " no `*` - EQ; a `+` is no wildcard here, it stays a character
    DATA lt_range TYPE zabaputil_cl_util_util_context=>ty_t_range.
    FIELD-SYMBOLS <temp73> LIKE LINE OF lt_range.
    DATA temp74 LIKE sy-tabix.
    FIELD-SYMBOLS <temp75> LIKE LINE OF lt_range.
    DATA temp76 LIKE sy-tabix.
    FIELD-SYMBOLS <temp77> LIKE LINE OF lt_range.
    DATA temp78 LIKE sy-tabix.
    lt_range = zabaputil_cl_util_util_context=>filter_get_range_by_value( `A+B` ).
    cl_abap_unit_assert=>assert_equals( exp = 1 act = lines( lt_range ) ).
    temp74 = sy-tabix.
    READ TABLE lt_range INDEX 1 ASSIGNING <temp73>.
    sy-tabix = temp74.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `I`   act = <temp73>-sign ).
    temp76 = sy-tabix.
    READ TABLE lt_range INDEX 1 ASSIGNING <temp75>.
    sy-tabix = temp76.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `EQ`  act = <temp75>-option ).
    temp78 = sy-tabix.
    READ TABLE lt_range INDEX 1 ASSIGNING <temp77>.
    sy-tabix = temp78.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `A+B` act = <temp77>-low ).
  ENDMETHOD.

  METHOD value_cp.
    DATA lt_range TYPE zabaputil_cl_util_util_context=>ty_t_range.
    FIELD-SYMBOLS <temp79> LIKE LINE OF lt_range.
    DATA temp80 LIKE sy-tabix.
    FIELD-SYMBOLS <temp81> LIKE LINE OF lt_range.
    DATA temp82 LIKE sy-tabix.
    lt_range = zabaputil_cl_util_util_context=>filter_get_range_by_value( `MAT*` ).
    temp80 = sy-tabix.
    READ TABLE lt_range INDEX 1 ASSIGNING <temp79>.
    sy-tabix = temp80.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `CP`   act = <temp79>-option ).
    temp82 = sy-tabix.
    READ TABLE lt_range INDEX 1 ASSIGNING <temp81>.
    sy-tabix = temp82.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `MAT*` act = <temp81>-low ).
  ENDMETHOD.

  METHOD value_initial.
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>filter_get_range_by_value( `` ) ).
  ENDMETHOD.

  METHOD value_t_sorted_distinct.
    DATA temp83 TYPE string_table.
    DATA lt_range TYPE zabaputil_cl_util_util_context=>ty_t_range.
    FIELD-SYMBOLS <temp85> LIKE LINE OF lt_range.
    DATA temp86 LIKE sy-tabix.
    FIELD-SYMBOLS <temp87> LIKE LINE OF lt_range.
    DATA temp88 LIKE sy-tabix.
    FIELD-SYMBOLS <temp89> LIKE LINE OF lt_range.
    DATA temp90 LIKE sy-tabix.
    FIELD-SYMBOLS <temp91> LIKE LINE OF lt_range.
    DATA temp92 LIKE sy-tabix.
    CLEAR temp83.
    INSERT `B` INTO TABLE temp83.
    INSERT `A*` INTO TABLE temp83.
    INSERT `B` INTO TABLE temp83.
    lt_range = zabaputil_cl_util_util_context=>filter_get_range_t_by_value_t(
        temp83 ).
    cl_abap_unit_assert=>assert_equals( exp = 2 act = lines( lt_range ) ).
    temp86 = sy-tabix.
    READ TABLE lt_range INDEX 1 ASSIGNING <temp85>.
    sy-tabix = temp86.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `A*` act = <temp85>-low ).
    temp88 = sy-tabix.
    READ TABLE lt_range INDEX 1 ASSIGNING <temp87>.
    sy-tabix = temp88.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `CP` act = <temp87>-option ).
    temp90 = sy-tabix.
    READ TABLE lt_range INDEX 2 ASSIGNING <temp89>.
    sy-tabix = temp90.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `B`  act = <temp89>-low ).
    temp92 = sy-tabix.
    READ TABLE lt_range INDEX 2 ASSIGNING <temp91>.
    sy-tabix = temp92.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `EQ` act = <temp91>-option ).
  ENDMETHOD.

  METHOD value_t_keeps_blank.
    " an empty value asks for "blank" on purpose - it is not dropped
    DATA temp93 TYPE string_table.
    DATA lt_range TYPE zabaputil_cl_util_util_context=>ty_t_range.
    FIELD-SYMBOLS <temp95> LIKE LINE OF lt_range.
    DATA temp96 LIKE sy-tabix.
    FIELD-SYMBOLS <temp97> LIKE LINE OF lt_range.
    DATA temp98 LIKE sy-tabix.
    CLEAR temp93.
    INSERT `` INTO TABLE temp93.
    INSERT `X` INTO TABLE temp93.
    lt_range = zabaputil_cl_util_util_context=>filter_get_range_t_by_value_t(
        temp93 ).
    cl_abap_unit_assert=>assert_equals( exp = 2 act = lines( lt_range ) ).
    temp96 = sy-tabix.
    READ TABLE lt_range INDEX 1 ASSIGNING <temp95>.
    sy-tabix = temp96.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = ``   act = <temp95>-low ).
    temp98 = sy-tabix.
    READ TABLE lt_range INDEX 1 ASSIGNING <temp97>.
    sy-tabix = temp98.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `EQ` act = <temp97>-option ).
  ENDMETHOD.

  METHOD token_eq.
    DATA ls_range TYPE zabaputil_cl_util_util_context=>ty_s_range.
    ls_range = zabaputil_cl_util_util_context=>filter_get_range_by_token( `=100` ).
    cl_abap_unit_assert=>assert_equals( exp = `I` act = ls_range-sign ).
    cl_abap_unit_assert=>assert_equals( exp = `EQ` act = ls_range-option ).
    cl_abap_unit_assert=>assert_equals( exp = `100` act = ls_range-low ).
  ENDMETHOD.

  METHOD token_lt.
    DATA ls_range TYPE zabaputil_cl_util_util_context=>ty_s_range.
    ls_range = zabaputil_cl_util_util_context=>filter_get_range_by_token( `<50` ).
    cl_abap_unit_assert=>assert_equals( exp = `I` act = ls_range-sign ).
    cl_abap_unit_assert=>assert_equals( exp = `LT` act = ls_range-option ).
    cl_abap_unit_assert=>assert_equals( exp = `50` act = ls_range-low ).
  ENDMETHOD.

  METHOD token_le.
    DATA ls_range TYPE zabaputil_cl_util_util_context=>ty_s_range.
    ls_range = zabaputil_cl_util_util_context=>filter_get_range_by_token( `<=50` ).
    cl_abap_unit_assert=>assert_equals( exp = `I` act = ls_range-sign ).
    cl_abap_unit_assert=>assert_equals( exp = `LE` act = ls_range-option ).
    cl_abap_unit_assert=>assert_equals( exp = `50` act = ls_range-low ).
  ENDMETHOD.

  METHOD token_gt.
    DATA ls_range TYPE zabaputil_cl_util_util_context=>ty_s_range.
    ls_range = zabaputil_cl_util_util_context=>filter_get_range_by_token( `>10` ).
    cl_abap_unit_assert=>assert_equals( exp = `I` act = ls_range-sign ).
    cl_abap_unit_assert=>assert_equals( exp = `GT` act = ls_range-option ).
    cl_abap_unit_assert=>assert_equals( exp = `10` act = ls_range-low ).
  ENDMETHOD.

  METHOD token_ge.
    DATA ls_range TYPE zabaputil_cl_util_util_context=>ty_s_range.
    ls_range = zabaputil_cl_util_util_context=>filter_get_range_by_token( `>=10` ).
    cl_abap_unit_assert=>assert_equals( exp = `I` act = ls_range-sign ).
    cl_abap_unit_assert=>assert_equals( exp = `GE` act = ls_range-option ).
    cl_abap_unit_assert=>assert_equals( exp = `10` act = ls_range-low ).
  ENDMETHOD.

  METHOD token_cp.
    DATA ls_range TYPE zabaputil_cl_util_util_context=>ty_s_range.
    ls_range = zabaputil_cl_util_util_context=>filter_get_range_by_token( `*test*` ).
    cl_abap_unit_assert=>assert_equals( exp = `I` act = ls_range-sign ).
    cl_abap_unit_assert=>assert_equals( exp = `CP` act = ls_range-option ).
    " the pattern keeps its asterisks - they make it a pattern for IN and LIKE
    cl_abap_unit_assert=>assert_equals( exp = `*test*` act = ls_range-low ).
  ENDMETHOD.

  METHOD token_bt.
    DATA ls_range TYPE zabaputil_cl_util_util_context=>ty_s_range.
    ls_range = zabaputil_cl_util_util_context=>filter_get_range_by_token( `10...20` ).
    cl_abap_unit_assert=>assert_equals( exp = `I` act = ls_range-sign ).
    cl_abap_unit_assert=>assert_equals( exp = `BT` act = ls_range-option ).
    cl_abap_unit_assert=>assert_equals( exp = `10` act = ls_range-low ).
    cl_abap_unit_assert=>assert_equals( exp = `20` act = ls_range-high ).
  ENDMETHOD.

  METHOD token_plain_value.
    " Plain value without operator means EQ
    DATA ls_range TYPE zabaputil_cl_util_util_context=>ty_s_range.
    ls_range = zabaputil_cl_util_util_context=>filter_get_range_by_token( `hello` ).
    cl_abap_unit_assert=>assert_equals( exp = `I` act = ls_range-sign ).
    cl_abap_unit_assert=>assert_equals( exp = `EQ` act = ls_range-option ).
    cl_abap_unit_assert=>assert_equals( exp = `hello` act = ls_range-low ).
  ENDMETHOD.

  METHOD token_empty_value.
    " the empty-value token of filter_get_token_range_mapping - it was read
    " as LT `leer>`
    DATA ls_range TYPE zabaputil_cl_util_util_context=>ty_s_range.
    ls_range = zabaputil_cl_util_util_context=>filter_get_range_by_token( `<leer>` ).
    cl_abap_unit_assert=>assert_equals( exp = `I` act = ls_range-sign ).
    cl_abap_unit_assert=>assert_equals( exp = `EQ` act = ls_range-option ).
    cl_abap_unit_assert=>assert_initial( ls_range-low ).

    ls_range = zabaputil_cl_util_util_context=>filter_get_range_by_token( `!(<leer>)` ).
    cl_abap_unit_assert=>assert_equals( exp = `E` act = ls_range-sign ).
    cl_abap_unit_assert=>assert_equals( exp = `EQ` act = ls_range-option ).
    cl_abap_unit_assert=>assert_initial( ls_range-low ).
  ENDMETHOD.

  METHOD sql_where_eq.
    DATA temp99 TYPE zabaputil_cl_util_util_context=>ty_t_filter_multi.
    DATA temp100 LIKE LINE OF temp99.
    DATA temp7 TYPE zabaputil_cl_util_util_context=>ty_t_range.
    DATA temp8 LIKE LINE OF temp7.
    DATA lt_filter LIKE temp99.
    DATA lv_result TYPE string.
    CLEAR temp99.
    temp100-name = `STATUS`.
    CLEAR temp7.
    temp8-sign = `I`.
    temp8-option = `EQ`.
    temp8-low = `A`.
    INSERT temp8 INTO TABLE temp7.
    temp100-t_range = temp7.
    INSERT temp100 INTO TABLE temp99.
    lt_filter = temp99.
    lv_result = zabaputil_cl_util_util_context=>filter_get_sql_where( lt_filter ).
    cl_abap_unit_assert=>assert_equals( exp = `( STATUS = 'A' )` act = lv_result ).
  ENDMETHOD.

  METHOD sql_where_bt.
    DATA temp101 TYPE zabaputil_cl_util_util_context=>ty_t_filter_multi.
    DATA temp102 LIKE LINE OF temp101.
    DATA temp9 TYPE zabaputil_cl_util_util_context=>ty_t_range.
    DATA temp10 LIKE LINE OF temp9.
    DATA lt_filter LIKE temp101.
    DATA lv_result TYPE string.
    CLEAR temp101.
    temp102-name = `AMOUNT`.
    CLEAR temp9.
    temp10-sign = `I`.
    temp10-option = `BT`.
    temp10-low = `10`.
    temp10-high = `20`.
    INSERT temp10 INTO TABLE temp9.
    temp102-t_range = temp9.
    INSERT temp102 INTO TABLE temp101.
    lt_filter = temp101.
    lv_result = zabaputil_cl_util_util_context=>filter_get_sql_where( lt_filter ).
    cl_abap_unit_assert=>assert_equals( exp = `( AMOUNT BETWEEN '10' AND '20' )` act = lv_result ).
  ENDMETHOD.

  METHOD sql_where_cp.
    DATA temp103 TYPE zabaputil_cl_util_util_context=>ty_t_filter_multi.
    DATA temp104 LIKE LINE OF temp103.
    DATA temp11 TYPE zabaputil_cl_util_util_context=>ty_t_range.
    DATA temp12 LIKE LINE OF temp11.
    DATA lt_filter LIKE temp103.
    DATA lv_result TYPE string.
    CLEAR temp103.
    temp104-name = `NAME`.
    CLEAR temp11.
    temp12-sign = `I`.
    temp12-option = `CP`.
    temp12-low = `*test*`.
    INSERT temp12 INTO TABLE temp11.
    temp104-t_range = temp11.
    INSERT temp104 INTO TABLE temp103.
    lt_filter = temp103.
    lv_result = zabaputil_cl_util_util_context=>filter_get_sql_where( lt_filter ).
    cl_abap_unit_assert=>assert_equals( exp = `( NAME LIKE '%test%' ESCAPE '#' )` act = lv_result ).
  ENDMETHOD.

  METHOD sql_where_multiple_fields.
    DATA temp105 TYPE zabaputil_cl_util_util_context=>ty_t_filter_multi.
    DATA temp106 LIKE LINE OF temp105.
    DATA temp13 TYPE zabaputil_cl_util_util_context=>ty_t_range.
    DATA temp14 LIKE LINE OF temp13.
    DATA temp15 TYPE zabaputil_cl_util_util_context=>ty_t_range.
    DATA temp16 LIKE LINE OF temp15.
    DATA lt_filter LIKE temp105.
    DATA lv_result TYPE string.
    CLEAR temp105.
    temp106-name = `A`.
    CLEAR temp13.
    temp14-sign = `I`.
    temp14-option = `EQ`.
    temp14-low = `1`.
    INSERT temp14 INTO TABLE temp13.
    temp106-t_range = temp13.
    INSERT temp106 INTO TABLE temp105.
    temp106-name = `B`.
    CLEAR temp15.
    temp16-sign = `I`.
    temp16-option = `EQ`.
    temp16-low = `2`.
    INSERT temp16 INTO TABLE temp15.
    temp106-t_range = temp15.
    INSERT temp106 INTO TABLE temp105.
    lt_filter = temp105.
    lv_result = zabaputil_cl_util_util_context=>filter_get_sql_where( lt_filter ).
    cl_abap_unit_assert=>assert_equals( exp = `( A = '1' ) AND ( B = '2' )` act = lv_result ).
  ENDMETHOD.

  METHOD sql_where_exclude.
    " Sign E with EQ should become NE
    DATA temp107 TYPE zabaputil_cl_util_util_context=>ty_t_filter_multi.
    DATA temp108 LIKE LINE OF temp107.
    DATA temp17 TYPE zabaputil_cl_util_util_context=>ty_t_range.
    DATA temp18 LIKE LINE OF temp17.
    DATA lt_filter LIKE temp107.
    DATA lv_result TYPE string.
    CLEAR temp107.
    temp108-name = `STATUS`.
    CLEAR temp17.
    temp18-sign = `E`.
    temp18-option = `EQ`.
    temp18-low = `X`.
    INSERT temp18 INTO TABLE temp17.
    temp108-t_range = temp17.
    INSERT temp108 INTO TABLE temp107.
    lt_filter = temp107.
    lv_result = zabaputil_cl_util_util_context=>filter_get_sql_where( lt_filter ).
    cl_abap_unit_assert=>assert_equals( exp = `( STATUS <> 'X' )` act = lv_result ).
  ENDMETHOD.

  METHOD sql_roundtrip_eq.
    DATA lt_filter TYPE zabaputil_cl_util_util_context=>ty_t_filter_multi.
    FIELD-SYMBOLS <temp109> LIKE LINE OF lt_filter.
    DATA temp110 LIKE sy-tabix.
    FIELD-SYMBOLS <temp111> LIKE LINE OF lt_filter.
    DATA temp112 LIKE sy-tabix.
    FIELD-SYMBOLS <temp19> LIKE LINE OF <temp111>-t_range.
    DATA temp20 LIKE sy-tabix.
    FIELD-SYMBOLS <temp113> LIKE LINE OF lt_filter.
    DATA temp114 LIKE sy-tabix.
    FIELD-SYMBOLS <temp21> LIKE LINE OF <temp113>-t_range.
    DATA temp22 LIKE sy-tabix.
    lt_filter = zabaputil_cl_util_util_context=>filter_get_multi_by_sql_where( `STATUS = 'A'` ).
    cl_abap_unit_assert=>assert_equals( exp = 1 act = lines( lt_filter ) ).
    temp110 = sy-tabix.
    READ TABLE lt_filter INDEX 1 ASSIGNING <temp109>.
    sy-tabix = temp110.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `STATUS` act = <temp109>-name ).
    temp112 = sy-tabix.
    READ TABLE lt_filter INDEX 1 ASSIGNING <temp111>.
    sy-tabix = temp112.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    temp20 = sy-tabix.
    READ TABLE <temp111>-t_range INDEX 1 ASSIGNING <temp19>.
    sy-tabix = temp20.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `EQ` act = <temp19>-option ).
    temp114 = sy-tabix.
    READ TABLE lt_filter INDEX 1 ASSIGNING <temp113>.
    sy-tabix = temp114.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    temp22 = sy-tabix.
    READ TABLE <temp113>-t_range INDEX 1 ASSIGNING <temp21>.
    sy-tabix = temp22.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `A` act = <temp21>-low ).
  ENDMETHOD.

  METHOD sql_roundtrip_bt.
    " After BETWEEN-fix: works without parentheses too
    DATA lt_filter TYPE zabaputil_cl_util_util_context=>ty_t_filter_multi.
    FIELD-SYMBOLS <temp115> LIKE LINE OF lt_filter.
    DATA temp116 LIKE sy-tabix.
    FIELD-SYMBOLS <temp23> LIKE LINE OF <temp115>-t_range.
    DATA temp24 LIKE sy-tabix.
    FIELD-SYMBOLS <temp117> LIKE LINE OF lt_filter.
    DATA temp118 LIKE sy-tabix.
    FIELD-SYMBOLS <temp25> LIKE LINE OF <temp117>-t_range.
    DATA temp26 LIKE sy-tabix.
    FIELD-SYMBOLS <temp119> LIKE LINE OF lt_filter.
    DATA temp120 LIKE sy-tabix.
    FIELD-SYMBOLS <temp27> LIKE LINE OF <temp119>-t_range.
    DATA temp28 LIKE sy-tabix.
    lt_filter = zabaputil_cl_util_util_context=>filter_get_multi_by_sql_where( `AMOUNT BETWEEN '10' AND '20'` ).
    cl_abap_unit_assert=>assert_equals( exp = 1 act = lines( lt_filter ) ).
    temp116 = sy-tabix.
    READ TABLE lt_filter INDEX 1 ASSIGNING <temp115>.
    sy-tabix = temp116.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    temp24 = sy-tabix.
    READ TABLE <temp115>-t_range INDEX 1 ASSIGNING <temp23>.
    sy-tabix = temp24.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `BT` act = <temp23>-option ).
    temp118 = sy-tabix.
    READ TABLE lt_filter INDEX 1 ASSIGNING <temp117>.
    sy-tabix = temp118.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    temp26 = sy-tabix.
    READ TABLE <temp117>-t_range INDEX 1 ASSIGNING <temp25>.
    sy-tabix = temp26.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `10` act = <temp25>-low ).
    temp120 = sy-tabix.
    READ TABLE lt_filter INDEX 1 ASSIGNING <temp119>.
    sy-tabix = temp120.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    temp28 = sy-tabix.
    READ TABLE <temp119>-t_range INDEX 1 ASSIGNING <temp27>.
    sy-tabix = temp28.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `20` act = <temp27>-high ).
  ENDMETHOD.

  METHOD sql_roundtrip_like.
    DATA lt_filter TYPE zabaputil_cl_util_util_context=>ty_t_filter_multi.
    FIELD-SYMBOLS <temp121> LIKE LINE OF lt_filter.
    DATA temp122 LIKE sy-tabix.
    FIELD-SYMBOLS <temp29> LIKE LINE OF <temp121>-t_range.
    DATA temp30 LIKE sy-tabix.
    FIELD-SYMBOLS <temp123> LIKE LINE OF lt_filter.
    DATA temp124 LIKE sy-tabix.
    FIELD-SYMBOLS <temp31> LIKE LINE OF <temp123>-t_range.
    DATA temp32 LIKE sy-tabix.
    lt_filter = zabaputil_cl_util_util_context=>filter_get_multi_by_sql_where( `NAME LIKE '%hello%'` ).
    cl_abap_unit_assert=>assert_equals( exp = 1 act = lines( lt_filter ) ).
    temp122 = sy-tabix.
    READ TABLE lt_filter INDEX 1 ASSIGNING <temp121>.
    sy-tabix = temp122.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    temp30 = sy-tabix.
    READ TABLE <temp121>-t_range INDEX 1 ASSIGNING <temp29>.
    sy-tabix = temp30.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `CP` act = <temp29>-option ).
    temp124 = sy-tabix.
    READ TABLE lt_filter INDEX 1 ASSIGNING <temp123>.
    sy-tabix = temp124.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    temp32 = sy-tabix.
    READ TABLE <temp123>-t_range INDEX 1 ASSIGNING <temp31>.
    sy-tabix = temp32.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `*hello*` act = <temp31>-low ).
  ENDMETHOD.

  METHOD token_range_mapping.
    DATA lt_result TYPE zabaputil_cl_util_util_context=>ty_t_name_value.
    FIELD-SYMBOLS <temp125> LIKE LINE OF lt_result.
    DATA temp126 LIKE sy-tabix.
    FIELD-SYMBOLS <temp127> LIKE LINE OF lt_result.
    DATA temp128 LIKE sy-tabix.
    FIELD-SYMBOLS <temp129> LIKE LINE OF lt_result.
    DATA temp130 LIKE sy-tabix.
    FIELD-SYMBOLS <temp131> LIKE LINE OF lt_result.
    DATA temp132 LIKE sy-tabix.
    lt_result = zabaputil_cl_util_util_context=>filter_get_token_range_mapping( ).
    cl_abap_unit_assert=>assert_not_initial( lt_result ).
    " Verify core mappings
    temp126 = sy-tabix.
    READ TABLE lt_result WITH KEY n = `EQ` ASSIGNING <temp125>.
    sy-tabix = temp126.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `={LOW}` act = <temp125>-v ).
    temp128 = sy-tabix.
    READ TABLE lt_result WITH KEY n = `LT` ASSIGNING <temp127>.
    sy-tabix = temp128.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `<{LOW}` act = <temp127>-v ).
    temp130 = sy-tabix.
    READ TABLE lt_result WITH KEY n = `GT` ASSIGNING <temp129>.
    sy-tabix = temp130.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `>{LOW}` act = <temp129>-v ).
    temp132 = sy-tabix.
    READ TABLE lt_result WITH KEY n = `BT` ASSIGNING <temp131>.
    sy-tabix = temp132.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `{LOW}...{HIGH}` act = <temp131>-v ).
  ENDMETHOD.

  METHOD filter_itab_basic.
    TYPES: BEGIN OF ty_row, name TYPE string, status TYPE string, END OF ty_row.
    TYPES temp6 TYPE STANDARD TABLE OF ty_row WITH DEFAULT KEY.
DATA lt_tab TYPE temp6.
    DATA temp133 LIKE lt_tab.
    DATA temp134 LIKE LINE OF temp133.
    DATA temp135 TYPE zabaputil_cl_util_util_context=>ty_t_filter_multi.
    DATA temp136 LIKE LINE OF temp135.
    DATA temp33 TYPE zabaputil_cl_util_util_context=>ty_t_range.
    DATA temp34 LIKE LINE OF temp33.
    DATA lt_filter LIKE temp135.
    FIELD-SYMBOLS <temp137> LIKE LINE OF lt_tab.
    DATA temp138 LIKE sy-tabix.
    FIELD-SYMBOLS <temp139> LIKE LINE OF lt_tab.
    DATA temp140 LIKE sy-tabix.
    CLEAR temp133.
    temp134-name = `A`.
    temp134-status = `open`.
    INSERT temp134 INTO TABLE temp133.
    temp134-name = `B`.
    temp134-status = `closed`.
    INSERT temp134 INTO TABLE temp133.
    temp134-name = `C`.
    temp134-status = `open`.
    INSERT temp134 INTO TABLE temp133.
    lt_tab = temp133.

    CLEAR temp135.
    temp136-name = `STATUS`.
    CLEAR temp33.
    temp34-sign = `I`.
    temp34-option = `EQ`.
    temp34-low = `open`.
    INSERT temp34 INTO TABLE temp33.
    temp136-t_range = temp33.
    INSERT temp136 INTO TABLE temp135.
    lt_filter = temp135.

    zabaputil_cl_util_util_context=>filter_itab( EXPORTING filter = lt_filter CHANGING val = lt_tab ).
    cl_abap_unit_assert=>assert_equals( exp = 2 act = lines( lt_tab ) ).
    temp138 = sy-tabix.
    READ TABLE lt_tab INDEX 1 ASSIGNING <temp137>.
    sy-tabix = temp138.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `A` act = <temp137>-name ).
    temp140 = sy-tabix.
    READ TABLE lt_tab INDEX 2 ASSIGNING <temp139>.
    sy-tabix = temp140.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `C` act = <temp139>-name ).
  ENDMETHOD.

  METHOD sql_by_string_basic.
    DATA ls_result TYPE zabaputil_cl_util_util_context=>ty_s_sql.
    ls_result = zabaputil_cl_util_util_context=>filter_get_sql_by_sql_string( `SELECT FROM MARA WHERE MTART = 'FERT'` ).
    cl_abap_unit_assert=>assert_equals( exp = `MARA` act = ls_result-tabname ).
    cl_abap_unit_assert=>assert_not_initial( ls_result-where ).
  ENDMETHOD.

ENDCLASS.


"! ================================================================
"! DEEP COMPARISON & FIELD ACCESS
"! ================================================================
CLASS ltcl_deep_ops DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.

    " data_equals
    METHODS equals_same_string             FOR TESTING.
    METHODS equals_different_string        FOR TESTING.
    METHODS equals_same_int                FOR TESTING.
    METHODS equals_same_structure          FOR TESTING.
    METHODS equals_different_structure     FOR TESTING.

    " data_diff
    METHODS diff_no_change                 FOR TESTING.
    METHODS diff_one_field                 FOR TESTING.
    METHODS diff_multiple_fields           FOR TESTING.

    " data_get_by_path
    METHODS get_by_path_simple             FOR TESTING.
    METHODS get_by_path_nested             FOR TESTING.
    METHODS get_by_path_invalid            FOR TESTING.

    " data_set_by_path
    METHODS set_by_path_simple             FOR TESTING.

ENDCLASS.

CLASS ltcl_deep_ops IMPLEMENTATION.

  METHOD equals_same_string.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>data_equals( a = `hello` b = `hello` ) ).
  ENDMETHOD.

  METHOD equals_different_string.
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>data_equals( a = `hello` b = `world` ) ).
  ENDMETHOD.

  METHOD equals_same_int.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>data_equals( a = 42 b = 42 ) ).
  ENDMETHOD.

  METHOD equals_same_structure.
    TYPES: BEGIN OF ty, a TYPE string, b TYPE i, END OF ty.
    DATA temp141 TYPE ty.
    DATA ls_a LIKE temp141.
    DATA temp142 TYPE ty.
    DATA ls_b LIKE temp142.
    CLEAR temp141.
    temp141-a = `x`.
    temp141-b = 1.
    ls_a = temp141.
    CLEAR temp142.
    temp142-a = `x`.
    temp142-b = 1.
    ls_b = temp142.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>data_equals( a = ls_a b = ls_b ) ).
  ENDMETHOD.

  METHOD equals_different_structure.
    TYPES: BEGIN OF ty, a TYPE string, b TYPE i, END OF ty.
    DATA temp143 TYPE ty.
    DATA ls_a LIKE temp143.
    DATA temp144 TYPE ty.
    DATA ls_b LIKE temp144.
    CLEAR temp143.
    temp143-a = `x`.
    temp143-b = 1.
    ls_a = temp143.
    CLEAR temp144.
    temp144-a = `x`.
    temp144-b = 2.
    ls_b = temp144.
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>data_equals( a = ls_a b = ls_b ) ).
  ENDMETHOD.

  METHOD diff_no_change.
    TYPES: BEGIN OF ty, name TYPE string, value TYPE string, END OF ty.
    DATA temp145 TYPE ty.
    DATA ls_old LIKE temp145.
    DATA temp146 TYPE ty.
    DATA ls_new LIKE temp146.
    DATA lt_diff TYPE zabaputil_cl_util_util_context=>ty_t_field_diff.
    CLEAR temp145.
    temp145-name = `A`.
    temp145-value = `1`.
    ls_old = temp145.
    CLEAR temp146.
    temp146-name = `A`.
    temp146-value = `1`.
    ls_new = temp146.
    lt_diff = zabaputil_cl_util_util_context=>data_diff( old = ls_old new = ls_new ).
    cl_abap_unit_assert=>assert_equals( exp = 0 act = lines( lt_diff ) ).
  ENDMETHOD.

  METHOD diff_one_field.
    TYPES: BEGIN OF ty, name TYPE string, value TYPE string, END OF ty.
    DATA temp147 TYPE ty.
    DATA ls_old LIKE temp147.
    DATA temp148 TYPE ty.
    DATA ls_new LIKE temp148.
    DATA lt_diff TYPE zabaputil_cl_util_util_context=>ty_t_field_diff.
    FIELD-SYMBOLS <temp149> LIKE LINE OF lt_diff.
    DATA temp150 LIKE sy-tabix.
    FIELD-SYMBOLS <temp151> LIKE LINE OF lt_diff.
    DATA temp152 LIKE sy-tabix.
    FIELD-SYMBOLS <temp153> LIKE LINE OF lt_diff.
    DATA temp154 LIKE sy-tabix.
    CLEAR temp147.
    temp147-name = `A`.
    temp147-value = `1`.
    ls_old = temp147.
    CLEAR temp148.
    temp148-name = `A`.
    temp148-value = `2`.
    ls_new = temp148.
    lt_diff = zabaputil_cl_util_util_context=>data_diff( old = ls_old new = ls_new ).
    cl_abap_unit_assert=>assert_equals( exp = 1 act = lines( lt_diff ) ).
    temp150 = sy-tabix.
    READ TABLE lt_diff INDEX 1 ASSIGNING <temp149>.
    sy-tabix = temp150.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `VALUE` act = <temp149>-fieldname ).
    temp152 = sy-tabix.
    READ TABLE lt_diff INDEX 1 ASSIGNING <temp151>.
    sy-tabix = temp152.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `1` act = <temp151>-old_value ).
    temp154 = sy-tabix.
    READ TABLE lt_diff INDEX 1 ASSIGNING <temp153>.
    sy-tabix = temp154.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `2` act = <temp153>-new_value ).
  ENDMETHOD.

  METHOD diff_multiple_fields.
    TYPES: BEGIN OF ty, name TYPE string, value TYPE string, END OF ty.
    DATA temp155 TYPE ty.
    DATA ls_old LIKE temp155.
    DATA temp156 TYPE ty.
    DATA ls_new LIKE temp156.
    DATA lt_diff TYPE zabaputil_cl_util_util_context=>ty_t_field_diff.
    CLEAR temp155.
    temp155-name = `A`.
    temp155-value = `1`.
    ls_old = temp155.
    CLEAR temp156.
    temp156-name = `B`.
    temp156-value = `2`.
    ls_new = temp156.
    lt_diff = zabaputil_cl_util_util_context=>data_diff( old = ls_old new = ls_new ).
    cl_abap_unit_assert=>assert_equals( exp = 2 act = lines( lt_diff ) ).
  ENDMETHOD.

  METHOD get_by_path_simple.
    TYPES: BEGIN OF ty, name TYPE string, value TYPE string, END OF ty.
    DATA temp157 TYPE ty.
    DATA ls_data LIKE temp157.
    CLEAR temp157.
    temp157-name = `hello`.
    temp157-value = `world`.
    ls_data = temp157.
    cl_abap_unit_assert=>assert_equals( exp = `hello`
                                        act = zabaputil_cl_util_util_context=>data_get_by_path( data = ls_data path = `name` ) ).
  ENDMETHOD.

  METHOD get_by_path_nested.
    TYPES: BEGIN OF ty_inner, city TYPE string, END OF ty_inner.
    TYPES: BEGIN OF ty, name TYPE string, address TYPE ty_inner, END OF ty.
    DATA temp158 TYPE ty.
    DATA ls_data LIKE temp158.
    CLEAR temp158.
    temp158-name = `John`.
    CLEAR temp158-address.
    temp158-address-city = `Berlin`.
    ls_data = temp158.
    cl_abap_unit_assert=>assert_equals( exp = `Berlin`
                                        act = zabaputil_cl_util_util_context=>data_get_by_path( data = ls_data path = `address-city` ) ).
  ENDMETHOD.

  METHOD get_by_path_invalid.
    TYPES: BEGIN OF ty, name TYPE string, END OF ty.
    DATA temp159 TYPE ty.
    DATA ls_data LIKE temp159.
    CLEAR temp159.
    temp159-name = `hello`.
    ls_data = temp159.
    cl_abap_unit_assert=>assert_equals( exp = ``
                                        act = zabaputil_cl_util_util_context=>data_get_by_path( data = ls_data path = `nonexistent` ) ).
  ENDMETHOD.

  METHOD set_by_path_simple.
    TYPES: BEGIN OF ty, name TYPE string, value TYPE string, END OF ty.
    DATA ls_data TYPE ty.
    ls_data-name = `old`.
    zabaputil_cl_util_util_context=>data_set_by_path( EXPORTING path = `name` value = `new` CHANGING data = ls_data ).
    cl_abap_unit_assert=>assert_equals( exp = `new` act = ls_data-name ).
  ENDMETHOD.

ENDCLASS.


"! ================================================================
"! ITAB OPERATIONS
"! ================================================================
CLASS ltcl_itab_ops DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.

    METHODS sort_by_ascending              FOR TESTING.
    METHODS sort_by_descending             FOR TESTING.
    METHODS sort_by_stable                 FOR TESTING.

    METHODS slice_basic                    FOR TESTING.
    METHODS slice_from_only                FOR TESTING.
    METHODS slice_to_exceeds               FOR TESTING.

    METHODS paginate_page_1                FOR TESTING.
    METHODS paginate_page_2                FOR TESTING.
    METHODS paginate_total_pages            FOR TESTING.

    METHODS count_by_basic                 FOR TESTING.

    METHODS filter_by_val_basic            FOR TESTING.
    METHODS filter_by_val_case_ignore      FOR TESTING.
    METHODS filter_by_val_keeps_rows       FOR TESTING.
    METHODS filter_by_val_fields_subset    FOR TESTING.

    METHODS corresponding_basic            FOR TESTING.

    METHODS get_by_struc_basic             FOR TESTING.

    METHODS csv_roundtrip                  FOR TESTING.

    METHODS csv_deep_column                FOR TESTING.
    METHODS csv_include_columns            FOR TESTING.

    METHODS json_roundtrip                 FOR TESTING.

ENDCLASS.

CLASS ltcl_itab_ops IMPLEMENTATION.

  METHOD sort_by_ascending.
    TYPES: BEGIN OF ty, name TYPE string, value TYPE i, END OF ty.
    TYPES temp7 TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA lt_tab TYPE temp7.
    DATA temp160 LIKE lt_tab.
    DATA temp161 LIKE LINE OF temp160.
    FIELD-SYMBOLS <temp162> LIKE LINE OF lt_tab.
    DATA temp163 LIKE sy-tabix.
    FIELD-SYMBOLS <temp164> LIKE LINE OF lt_tab.
    DATA temp165 LIKE sy-tabix.
    FIELD-SYMBOLS <temp166> LIKE LINE OF lt_tab.
    DATA temp167 LIKE sy-tabix.
    CLEAR temp160.
    temp161-name = `C`.
    temp161-value = 3.
    INSERT temp161 INTO TABLE temp160.
    temp161-name = `A`.
    temp161-value = 1.
    INSERT temp161 INTO TABLE temp160.
    temp161-name = `B`.
    temp161-value = 2.
    INSERT temp161 INTO TABLE temp160.
    lt_tab = temp160.
    zabaputil_cl_util_util_context=>itab_sort_by( EXPORTING fieldname = `NAME` CHANGING tab = lt_tab ).
    temp163 = sy-tabix.
    READ TABLE lt_tab INDEX 1 ASSIGNING <temp162>.
    sy-tabix = temp163.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `A` act = <temp162>-name ).
    temp165 = sy-tabix.
    READ TABLE lt_tab INDEX 2 ASSIGNING <temp164>.
    sy-tabix = temp165.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `B` act = <temp164>-name ).
    temp167 = sy-tabix.
    READ TABLE lt_tab INDEX 3 ASSIGNING <temp166>.
    sy-tabix = temp167.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `C` act = <temp166>-name ).
  ENDMETHOD.

  METHOD sort_by_stable.
    " rows with the same key keep their order, in both directions
    TYPES: BEGIN OF ty, name TYPE string, value TYPE i, END OF ty.
    TYPES temp8 TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA lt_tab TYPE temp8.
    DATA temp168 LIKE lt_tab.
    DATA temp169 LIKE LINE OF temp168.
    DATA temp35 TYPE string_table.
    DATA temp172 LIKE LINE OF lt_tab.
    DATA temp37 TYPE string_table.
    DATA r LIKE LINE OF lt_tab.
    CLEAR temp168.
    temp169-name = `b1`.
    temp169-value = 2.
    INSERT temp169 INTO TABLE temp168.
    temp169-name = `a1`.
    temp169-value = 1.
    INSERT temp169 INTO TABLE temp168.
    temp169-name = `b2`.
    temp169-value = 2.
    INSERT temp169 INTO TABLE temp168.
    temp169-name = `a2`.
    temp169-value = 1.
    INSERT temp169 INTO TABLE temp168.
    temp169-name = `b3`.
    temp169-value = 2.
    INSERT temp169 INTO TABLE temp168.
    lt_tab = temp168.

    zabaputil_cl_util_util_context=>itab_sort_by( EXPORTING fieldname = `VALUE` CHANGING tab = lt_tab ).
    CLEAR temp35.
    LOOP AT lt_tab INTO temp172.
      INSERT temp172-name INTO TABLE temp35.
    ENDLOOP.
    cl_abap_unit_assert=>assert_equals( exp = `a1 a2 b1 b2 b3`
                                        act = concat_lines_of( table = temp35
                                                               sep   = ` ` ) ).

    zabaputil_cl_util_util_context=>itab_sort_by( EXPORTING fieldname  = `VALUE`
                                                       descending = abap_true
                                             CHANGING  tab        = lt_tab ).
    CLEAR temp37.
    LOOP AT lt_tab INTO r.
      INSERT r-name INTO TABLE temp37.
    ENDLOOP.
    cl_abap_unit_assert=>assert_equals( exp = `b1 b2 b3 a1 a2`
                                        act = concat_lines_of( table = temp37
                                                               sep   = ` ` ) ).
  ENDMETHOD.

  METHOD sort_by_descending.
    TYPES: BEGIN OF ty, name TYPE string, value TYPE i, END OF ty.
    TYPES temp9 TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA lt_tab TYPE temp9.
    DATA temp39 LIKE lt_tab.
    DATA temp40 LIKE LINE OF temp39.
    FIELD-SYMBOLS <temp41> LIKE LINE OF lt_tab.
    DATA temp42 LIKE sy-tabix.
    FIELD-SYMBOLS <temp43> LIKE LINE OF lt_tab.
    DATA temp44 LIKE sy-tabix.
    FIELD-SYMBOLS <temp45> LIKE LINE OF lt_tab.
    DATA temp46 LIKE sy-tabix.
    CLEAR temp39.
    temp40-name = `A`.
    temp40-value = 1.
    INSERT temp40 INTO TABLE temp39.
    temp40-name = `C`.
    temp40-value = 3.
    INSERT temp40 INTO TABLE temp39.
    temp40-name = `B`.
    temp40-value = 2.
    INSERT temp40 INTO TABLE temp39.
    lt_tab = temp39.
    zabaputil_cl_util_util_context=>itab_sort_by( EXPORTING fieldname = `VALUE` descending = abap_true CHANGING tab = lt_tab ).
    temp42 = sy-tabix.
    READ TABLE lt_tab INDEX 1 ASSIGNING <temp41>.
    sy-tabix = temp42.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = 3 act = <temp41>-value ).
    temp44 = sy-tabix.
    READ TABLE lt_tab INDEX 2 ASSIGNING <temp43>.
    sy-tabix = temp44.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = 2 act = <temp43>-value ).
    temp46 = sy-tabix.
    READ TABLE lt_tab INDEX 3 ASSIGNING <temp45>.
    sy-tabix = temp46.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = 1 act = <temp45>-value ).
  ENDMETHOD.

  METHOD slice_basic.
    TYPES: BEGIN OF ty, id TYPE i, END OF ty.
    TYPES temp10 TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA lt_tab TYPE temp10.
    DATA temp47 LIKE lt_tab.
    DATA temp48 LIKE LINE OF temp47.
    DATA lr_result TYPE REF TO data.
    FIELD-SYMBOLS <tab> TYPE STANDARD TABLE.
    CLEAR temp47.
    temp48-id = 1.
    INSERT temp48 INTO TABLE temp47.
    temp48-id = 2.
    INSERT temp48 INTO TABLE temp47.
    temp48-id = 3.
    INSERT temp48 INTO TABLE temp47.
    temp48-id = 4.
    INSERT temp48 INTO TABLE temp47.
    temp48-id = 5.
    INSERT temp48 INTO TABLE temp47.
    lt_tab = temp47.
    lr_result = zabaputil_cl_util_util_context=>itab_slice( tab = lt_tab from = 2 to = 4 ).
    ASSIGN lr_result->* TO <tab>.
    cl_abap_unit_assert=>assert_equals( exp = 3 act = lines( <tab> ) ).
  ENDMETHOD.

  METHOD slice_from_only.
    TYPES: BEGIN OF ty, id TYPE i, END OF ty.
    TYPES temp11 TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA lt_tab TYPE temp11.
    DATA temp49 LIKE lt_tab.
    DATA temp50 LIKE LINE OF temp49.
    DATA lr_result TYPE REF TO data.
    FIELD-SYMBOLS <tab> TYPE STANDARD TABLE.
    CLEAR temp49.
    temp50-id = 1.
    INSERT temp50 INTO TABLE temp49.
    temp50-id = 2.
    INSERT temp50 INTO TABLE temp49.
    temp50-id = 3.
    INSERT temp50 INTO TABLE temp49.
    lt_tab = temp49.
    lr_result = zabaputil_cl_util_util_context=>itab_slice( tab = lt_tab from = 2 ).
    ASSIGN lr_result->* TO <tab>.
    cl_abap_unit_assert=>assert_equals( exp = 2 act = lines( <tab> ) ).
  ENDMETHOD.

  METHOD slice_to_exceeds.
    TYPES: BEGIN OF ty, id TYPE i, END OF ty.
    TYPES temp12 TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA lt_tab TYPE temp12.
    DATA temp51 LIKE lt_tab.
    DATA temp52 LIKE LINE OF temp51.
    DATA lr_result TYPE REF TO data.
    FIELD-SYMBOLS <tab> TYPE STANDARD TABLE.
    CLEAR temp51.
    temp52-id = 1.
    INSERT temp52 INTO TABLE temp51.
    temp52-id = 2.
    INSERT temp52 INTO TABLE temp51.
    lt_tab = temp51.
    lr_result = zabaputil_cl_util_util_context=>itab_slice( tab = lt_tab from = 1 to = 99 ).
    ASSIGN lr_result->* TO <tab>.
    cl_abap_unit_assert=>assert_equals( exp = 2 act = lines( <tab> ) ).
  ENDMETHOD.

  METHOD paginate_page_1.
    TYPES: BEGIN OF ty, id TYPE i, END OF ty.
    TYPES temp13 TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA lt_tab TYPE temp13.
    DATA temp53 LIKE lt_tab.
    DATA temp54 LIKE LINE OF temp53.
    DATA lr_result TYPE REF TO data.
    DATA lv_total_count TYPE i.
    DATA lv_total_pages TYPE i.
    FIELD-SYMBOLS <tab> TYPE STANDARD TABLE.
    CLEAR temp53.
    temp54-id = 1.
    INSERT temp54 INTO TABLE temp53.
    temp54-id = 2.
    INSERT temp54 INTO TABLE temp53.
    temp54-id = 3.
    INSERT temp54 INTO TABLE temp53.
    temp54-id = 4.
    INSERT temp54 INTO TABLE temp53.
    temp54-id = 5.
    INSERT temp54 INTO TABLE temp53.
    lt_tab = temp53.
    zabaputil_cl_util_util_context=>itab_paginate( EXPORTING tab = lt_tab page = 1 page_size = 2
                                   IMPORTING result = lr_result total_count = lv_total_count total_pages = lv_total_pages ).
    ASSIGN lr_result->* TO <tab>.
    cl_abap_unit_assert=>assert_equals( exp = 2 act = lines( <tab> ) ).
    cl_abap_unit_assert=>assert_equals( exp = 5 act = lv_total_count ).
    cl_abap_unit_assert=>assert_equals( exp = 3 act = lv_total_pages ).
  ENDMETHOD.

  METHOD paginate_page_2.
    TYPES: BEGIN OF ty, id TYPE i, END OF ty.
    TYPES temp14 TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA lt_tab TYPE temp14.
    DATA temp55 LIKE lt_tab.
    DATA temp56 LIKE LINE OF temp55.
    DATA lr_result TYPE REF TO data.
    DATA lv_total_count TYPE i.
    DATA lv_total_pages TYPE i.
    FIELD-SYMBOLS <tab> TYPE STANDARD TABLE.
    CLEAR temp55.
    temp56-id = 1.
    INSERT temp56 INTO TABLE temp55.
    temp56-id = 2.
    INSERT temp56 INTO TABLE temp55.
    temp56-id = 3.
    INSERT temp56 INTO TABLE temp55.
    temp56-id = 4.
    INSERT temp56 INTO TABLE temp55.
    temp56-id = 5.
    INSERT temp56 INTO TABLE temp55.
    lt_tab = temp55.
    zabaputil_cl_util_util_context=>itab_paginate( EXPORTING tab = lt_tab page = 2 page_size = 2
                                   IMPORTING result = lr_result total_count = lv_total_count total_pages = lv_total_pages ).
    ASSIGN lr_result->* TO <tab>.
    cl_abap_unit_assert=>assert_equals( exp = 2 act = lines( <tab> ) ).
  ENDMETHOD.

  METHOD paginate_total_pages.
    TYPES: BEGIN OF ty, id TYPE i, END OF ty.
    TYPES temp15 TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA lt_tab TYPE temp15.
    DATA temp57 LIKE lt_tab.
    DATA temp58 LIKE LINE OF temp57.
    DATA lr_result TYPE REF TO data.
    DATA lv_total_count TYPE i.
    DATA lv_total_pages TYPE i.
    CLEAR temp57.
    temp58-id = 1.
    INSERT temp58 INTO TABLE temp57.
    temp58-id = 2.
    INSERT temp58 INTO TABLE temp57.
    temp58-id = 3.
    INSERT temp58 INTO TABLE temp57.
    lt_tab = temp57.
    zabaputil_cl_util_util_context=>itab_paginate( EXPORTING tab = lt_tab page = 1 page_size = 2
                                   IMPORTING result = lr_result total_count = lv_total_count total_pages = lv_total_pages ).
    cl_abap_unit_assert=>assert_equals( exp = 2 act = lv_total_pages ).
  ENDMETHOD.

  METHOD count_by_basic.
    TYPES: BEGIN OF ty, category TYPE string, name TYPE string, END OF ty.
    TYPES temp16 TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA lt_tab TYPE temp16.
    DATA temp59 LIKE lt_tab.
    DATA temp60 LIKE LINE OF temp59.
    DATA lt_result TYPE zabaputil_cl_util_util_context=>ty_t_name_value.
    FIELD-SYMBOLS <temp61> LIKE LINE OF lt_result.
    DATA temp62 LIKE sy-tabix.
    FIELD-SYMBOLS <temp63> LIKE LINE OF lt_result.
    DATA temp64 LIKE sy-tabix.
    CLEAR temp59.
    temp60-category = `A`.
    temp60-name = `1`.
    INSERT temp60 INTO TABLE temp59.
    temp60-category = `B`.
    temp60-name = `2`.
    INSERT temp60 INTO TABLE temp59.
    temp60-category = `A`.
    temp60-name = `3`.
    INSERT temp60 INTO TABLE temp59.
    temp60-category = `A`.
    temp60-name = `4`.
    INSERT temp60 INTO TABLE temp59.
    lt_tab = temp59.
    lt_result = zabaputil_cl_util_util_context=>itab_count_by( tab = lt_tab fieldname = `CATEGORY` ).
    temp62 = sy-tabix.
    READ TABLE lt_result WITH KEY n = `A` ASSIGNING <temp61>.
    sy-tabix = temp62.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `3` act = <temp61>-v ).
    temp64 = sy-tabix.
    READ TABLE lt_result WITH KEY n = `B` ASSIGNING <temp63>.
    sy-tabix = temp64.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `1` act = <temp63>-v ).
  ENDMETHOD.

  METHOD filter_by_val_basic.
    TYPES: BEGIN OF ty, name TYPE string, city TYPE string, END OF ty.
    TYPES temp17 TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA lt_tab TYPE temp17.
    DATA temp65 LIKE lt_tab.
    DATA temp66 LIKE LINE OF temp65.
    CLEAR temp65.
    temp66-name = `Alice`.
    temp66-city = `Berlin`.
    INSERT temp66 INTO TABLE temp65.
    temp66-name = `Bob`.
    temp66-city = `Paris`.
    INSERT temp66 INTO TABLE temp65.
    temp66-name = `Charlie`.
    temp66-city = `Berlin`.
    INSERT temp66 INTO TABLE temp65.
    lt_tab = temp65.
    zabaputil_cl_util_util_context=>itab_filter_by_val( EXPORTING val = `Berlin` CHANGING tab = lt_tab ).
    cl_abap_unit_assert=>assert_equals( exp = 2 act = lines( lt_tab ) ).
  ENDMETHOD.

  METHOD filter_by_val_case_ignore.
    TYPES: BEGIN OF ty, name TYPE string, END OF ty.
    TYPES temp18 TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA lt_tab TYPE temp18.
    DATA temp67 LIKE lt_tab.
    DATA temp68 LIKE LINE OF temp67.
    CLEAR temp67.
    temp68-name = `HELLO`.
    INSERT temp68 INTO TABLE temp67.
    temp68-name = `world`.
    INSERT temp68 INTO TABLE temp67.
    temp68-name = `Hello`.
    INSERT temp68 INTO TABLE temp67.
    lt_tab = temp67.
    zabaputil_cl_util_util_context=>itab_filter_by_val( EXPORTING val = `hello` ignore_case = abap_true CHANGING tab = lt_tab ).
    cl_abap_unit_assert=>assert_equals( exp = 2 act = lines( lt_tab ) ).
  ENDMETHOD.

  METHOD filter_by_val_keeps_rows.
    " guards the DELETE ... INDEX in itab_filter_by_val: with a plain DELETE the
    " wrong rows are removed as soon as several non-matching rows are dropped
    TYPES: BEGIN OF ty, name TYPE string, city TYPE string, END OF ty.
    TYPES temp19 TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA lt_tab TYPE temp19.
    DATA temp69 LIKE lt_tab.
    DATA temp70 LIKE LINE OF temp69.
    FIELD-SYMBOLS <temp71> LIKE LINE OF lt_tab.
    DATA temp72 LIKE sy-tabix.
    FIELD-SYMBOLS <temp73> LIKE LINE OF lt_tab.
    DATA temp74 LIKE sy-tabix.
    CLEAR temp69.
    temp70-name = `Alice`.
    temp70-city = `Paris`.
    INSERT temp70 INTO TABLE temp69.
    temp70-name = `Bob`.
    temp70-city = `Berlin`.
    INSERT temp70 INTO TABLE temp69.
    temp70-name = `Charlie`.
    temp70-city = `Rome`.
    INSERT temp70 INTO TABLE temp69.
    temp70-name = `Dave`.
    temp70-city = `Berlin`.
    INSERT temp70 INTO TABLE temp69.
    temp70-name = `Eve`.
    temp70-city = `Madrid`.
    INSERT temp70 INTO TABLE temp69.
    lt_tab = temp69.
    zabaputil_cl_util_util_context=>itab_filter_by_val( EXPORTING val = `Berlin`
                                                   CHANGING  tab = lt_tab ).
    cl_abap_unit_assert=>assert_equals( exp = 2 act = lines( lt_tab ) ).
    temp72 = sy-tabix.
    READ TABLE lt_tab INDEX 1 ASSIGNING <temp71>.
    sy-tabix = temp72.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `Bob`  act = <temp71>-name ).
    temp74 = sy-tabix.
    READ TABLE lt_tab INDEX 2 ASSIGNING <temp73>.
    sy-tabix = temp74.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `Dave` act = <temp73>-name ).
  ENDMETHOD.

  METHOD filter_by_val_fields_subset.
    " only the listed field is searched, the match in the other column is ignored
    TYPES: BEGIN OF ty, name TYPE string, city TYPE string, END OF ty.
    TYPES temp20 TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA lt_tab TYPE temp20.
    DATA temp75 LIKE lt_tab.
    DATA temp76 LIKE LINE OF temp75.
    DATA temp77 TYPE string_table.
    FIELD-SYMBOLS <temp79> LIKE LINE OF lt_tab.
    DATA temp80 LIKE sy-tabix.
    CLEAR temp75.
    temp76-name = `Berlin`.
    temp76-city = `Paris`.
    INSERT temp76 INTO TABLE temp75.
    temp76-name = `Bob`.
    temp76-city = `Berlin`.
    INSERT temp76 INTO TABLE temp75.
    lt_tab = temp75.
    CLEAR temp77.
    INSERT `CITY` INTO TABLE temp77.
    zabaputil_cl_util_util_context=>itab_filter_by_val(
      EXPORTING val    = `Berlin`
                fields = temp77
      CHANGING  tab    = lt_tab ).
    cl_abap_unit_assert=>assert_equals( exp = 1 act = lines( lt_tab ) ).
    temp80 = sy-tabix.
    READ TABLE lt_tab INDEX 1 ASSIGNING <temp79>.
    sy-tabix = temp80.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `Bob` act = <temp79>-name ).
  ENDMETHOD.

  METHOD corresponding_basic.
    TYPES: BEGIN OF ty_src, a TYPE string, b TYPE string, c TYPE string, END OF ty_src.
    TYPES: BEGIN OF ty_dst, a TYPE string, b TYPE string, END OF ty_dst.
    TYPES temp21 TYPE STANDARD TABLE OF ty_src WITH DEFAULT KEY.
DATA lt_src TYPE temp21.
    TYPES temp22 TYPE STANDARD TABLE OF ty_dst WITH DEFAULT KEY.
DATA lt_dst TYPE temp22.
    DATA temp81 LIKE lt_src.
    DATA temp82 LIKE LINE OF temp81.
    FIELD-SYMBOLS <temp83> LIKE LINE OF lt_dst.
    DATA temp84 LIKE sy-tabix.
    FIELD-SYMBOLS <temp85> LIKE LINE OF lt_dst.
    DATA temp86 LIKE sy-tabix.
    CLEAR temp81.
    temp82-a = `1`.
    temp82-b = `2`.
    temp82-c = `3`.
    INSERT temp82 INTO TABLE temp81.
    lt_src = temp81.
    zabaputil_cl_util_util_context=>itab_corresponding( EXPORTING val = lt_src CHANGING tab = lt_dst ).
    cl_abap_unit_assert=>assert_equals( exp = 1 act = lines( lt_dst ) ).
    temp84 = sy-tabix.
    READ TABLE lt_dst INDEX 1 ASSIGNING <temp83>.
    sy-tabix = temp84.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `1` act = <temp83>-a ).
    temp86 = sy-tabix.
    READ TABLE lt_dst INDEX 1 ASSIGNING <temp85>.
    sy-tabix = temp86.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `2` act = <temp85>-b ).
  ENDMETHOD.

  METHOD get_by_struc_basic.
    TYPES: BEGIN OF ty, name TYPE string, value TYPE string, END OF ty.
    DATA temp87 TYPE ty.
    DATA ls_data LIKE temp87.
    DATA lt_result TYPE zabaputil_cl_util_util_context=>ty_t_name_value.
    FIELD-SYMBOLS <temp88> LIKE LINE OF lt_result.
    DATA temp89 LIKE sy-tabix.
    FIELD-SYMBOLS <temp90> LIKE LINE OF lt_result.
    DATA temp91 LIKE sy-tabix.
    FIELD-SYMBOLS <temp92> LIKE LINE OF lt_result.
    DATA temp93 LIKE sy-tabix.
    FIELD-SYMBOLS <temp94> LIKE LINE OF lt_result.
    DATA temp95 LIKE sy-tabix.
    CLEAR temp87.
    temp87-name = `hello`.
    temp87-value = `world`.
    ls_data = temp87.
    lt_result = zabaputil_cl_util_util_context=>itab_get_by_struc( ls_data ).
    cl_abap_unit_assert=>assert_equals( exp = 2 act = lines( lt_result ) ).
    temp89 = sy-tabix.
    READ TABLE lt_result INDEX 1 ASSIGNING <temp88>.
    sy-tabix = temp89.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `NAME` act = <temp88>-n ).
    temp91 = sy-tabix.
    READ TABLE lt_result INDEX 1 ASSIGNING <temp90>.
    sy-tabix = temp91.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `hello` act = <temp90>-v ).
    temp93 = sy-tabix.
    READ TABLE lt_result INDEX 2 ASSIGNING <temp92>.
    sy-tabix = temp93.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `VALUE` act = <temp92>-n ).
    temp95 = sy-tabix.
    READ TABLE lt_result INDEX 2 ASSIGNING <temp94>.
    sy-tabix = temp95.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `world` act = <temp94>-v ).
  ENDMETHOD.

  METHOD csv_roundtrip.
    TYPES: BEGIN OF ty, col1 TYPE string, col2 TYPE string, END OF ty.
    TYPES temp23 TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA lt_tab TYPE temp23.
    DATA temp96 LIKE lt_tab.
    DATA temp97 LIKE LINE OF temp96.
    DATA lv_csv TYPE string.
    CLEAR temp96.
    temp97-col1 = `A`.
    temp97-col2 = `B`.
    INSERT temp97 INTO TABLE temp96.
    temp97-col1 = `C`.
    temp97-col2 = `D`.
    INSERT temp97 INTO TABLE temp96.
    lt_tab = temp96.

    lv_csv = zabaputil_cl_util_util_context=>itab_get_csv_by_itab( lt_tab ).
    cl_abap_unit_assert=>assert_not_initial( lv_csv ).

    " CSV should contain header and data
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>c_contains( val = lv_csv sub = `COL1` ) ).
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>c_contains( val = lv_csv sub = `A` ) ).
  ENDMETHOD.

  METHOD csv_deep_column.
    " a table inside a row has no text - its cell stays empty instead of
    " ending the call
    TYPES: BEGIN OF ty, col1 TYPE string, sub TYPE string_table, col2 TYPE string, END OF ty.
    TYPES temp24 TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA lt_tab TYPE temp24.
    DATA temp98 LIKE lt_tab.
    DATA temp99 LIKE LINE OF temp98.
    DATA temp3 TYPE string_table.
    DATA lv_csv TYPE string.
    CLEAR temp98.
    temp99-col1 = `A`.
    CLEAR temp3.
    INSERT `x` INTO TABLE temp3.
    temp99-sub = temp3.
    temp99-col2 = `B`.
    INSERT temp99 INTO TABLE temp98.
    lt_tab = temp98.

    lv_csv = zabaputil_cl_util_util_context=>itab_get_csv_by_itab( lt_tab ).
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>c_contains( val = lv_csv sub = `A;;B` ) ).
  ENDMETHOD.

  METHOD csv_include_columns.
    " an include is one nameless component of get_components( ) - the header
    " lost its fields while the rows wrote them, so every column behind it
    " shifted, also on the way back in
    TYPES: BEGIN OF ty_inc, b TYPE string, c TYPE string, END OF ty_inc.
    TYPES BEGIN OF ty.
    TYPES a TYPE string.
    INCLUDE TYPE ty_inc.
    TYPES d TYPE string.
    TYPES END OF ty.
    TYPES temp25 TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA lt_tab TYPE temp25.
    FIELD-SYMBOLS <back> TYPE STANDARD TABLE.
    DATA temp100 LIKE lt_tab.
    DATA temp101 LIKE LINE OF temp100.
    DATA lv_csv TYPE string.
    DATA lr_back TYPE REF TO data.
    FIELD-SYMBOLS <row> TYPE data.
    FIELD-SYMBOLS <c> TYPE any.
    FIELD-SYMBOLS <d> TYPE any.
    CLEAR temp100.
    temp101-a = `1`.
    temp101-b = `2`.
    temp101-c = `3`.
    temp101-d = `4`.
    INSERT temp101 INTO TABLE temp100.
    lt_tab = temp100.

    lv_csv = zabaputil_cl_util_util_context=>itab_get_csv_by_itab( lt_tab ).
    cl_abap_unit_assert=>assert_equals( exp = |A;B;C;D\r\n1;2;3;4|
                                        act = lv_csv ).

    lr_back = zabaputil_cl_util_util_context=>itab_get_itab_by_csv( lv_csv ).
    ASSIGN lr_back->* TO <back>.
    READ TABLE <back> INDEX 1 ASSIGNING <row>.
    ASSIGN COMPONENT `C` OF STRUCTURE <row> TO <c>.
    cl_abap_unit_assert=>assert_equals( exp = `3`
                                        act = <c> ).
    ASSIGN COMPONENT `D` OF STRUCTURE <row> TO <d>.
    cl_abap_unit_assert=>assert_equals( exp = `4`
                                        act = <d> ).
  ENDMETHOD.

  METHOD json_roundtrip.
    TYPES: BEGIN OF ty, name TYPE string, value TYPE i, END OF ty.
    DATA ls_data TYPE ty.
    DATA lv_json TYPE string.
    DATA ls_back TYPE ty.
    CLEAR ls_data.
    ls_data-name = `test`.
    ls_data-value = 42.

    lv_json = zabaputil_cl_util_util_context=>json_stringify( ls_data ).
    cl_abap_unit_assert=>assert_not_initial( lv_json ).

    zabaputil_cl_util_util_context=>json_parse( EXPORTING val = lv_json CHANGING data = ls_back ).
    cl_abap_unit_assert=>assert_equals( exp = `test` act = ls_back-name ).
    cl_abap_unit_assert=>assert_equals( exp = 42 act = ls_back-value ).
  ENDMETHOD.

ENDCLASS.


"! ================================================================
"! RTTI / TYPE CHECKING
"! ================================================================
CLASS ltcl_rtti_ops DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.

    METHODS check_table_true               FOR TESTING.
    METHODS check_table_false              FOR TESTING.
    METHODS check_structure_true           FOR TESTING.
    METHODS check_structure_false          FOR TESTING.
    METHODS check_numeric_int              FOR TESTING.
    METHODS check_numeric_string           FOR TESTING.
    METHODS check_clike_string             FOR TESTING.
    METHODS check_clike_int                FOR TESTING.
    METHODS check_ref_data_true            FOR TESTING.
    METHODS check_ref_data_false           FOR TESTING.
    METHODS check_ref_data_oref            FOR TESTING.
    METHODS check_ref_data_iref            FOR TESTING.
    METHODS check_ref_data_bound           FOR TESTING.
    METHODS copy_ref_data_over_oref        FOR TESTING.
    METHODS get_classname                  FOR TESTING.
    METHODS get_type_name                  FOR TESTING.
    METHODS check_class_exists_true        FOR TESTING.
    METHODS check_class_exists_false       FOR TESTING.
    METHODS check_class_exists_cached      FOR TESTING.
    METHODS check_class_exists_case        FOR TESTING.
    METHODS check_class_exists_no_class    FOR TESTING.
    METHODS expand_components_plain        FOR TESTING.
    METHODS expand_components_empty        FOR TESTING.
    METHODS expand_components_depth_ok     FOR TESTING.
    METHODS expand_components_depth_stop   FOR TESTING.
    METHODS attri_by_include_depth_stop    FOR TESTING.
    METHODS attri_by_any_struct            FOR TESTING.
    METHODS attri_by_any_table             FOR TESTING.
    METHODS msg_get_empty_no_dump          FOR TESTING.

ENDCLASS.

CLASS ltcl_rtti_ops IMPLEMENTATION.

  METHOD expand_components_plain.
    " components that are not includes are passed through unchanged and in order
    DATA lo_str TYPE REF TO cl_abap_elemdescr.
    DATA temp102 TYPE abap_component_tab.
    DATA temp103 LIKE LINE OF temp102.
    DATA lt_comps LIKE temp102.
    DATA lt_result TYPE abap_component_tab.
    FIELD-SYMBOLS <temp104> LIKE LINE OF lt_result.
    DATA temp105 LIKE sy-tabix.
    FIELD-SYMBOLS <temp106> LIKE LINE OF lt_result.
    DATA temp107 LIKE sy-tabix.
    FIELD-SYMBOLS <temp108> LIKE LINE OF lt_result.
    DATA temp109 LIKE sy-tabix.
    lo_str = cl_abap_elemdescr=>get_string( ).
    CLEAR temp102.
    temp103-name = `A`.
    temp103-type = lo_str.
    INSERT temp103 INTO TABLE temp102.
    temp103-name = `B`.
    temp103-type = lo_str.
    INSERT temp103 INTO TABLE temp102.
    temp103-name = `C`.
    temp103-type = lo_str.
    INSERT temp103 INTO TABLE temp102.
    lt_comps = temp102.
    lt_result = zabaputil_cl_util_util_context=>expand_components( lt_comps ).
    cl_abap_unit_assert=>assert_equals( exp = 3 act = lines( lt_result ) ).
    temp105 = sy-tabix.
    READ TABLE lt_result INDEX 1 ASSIGNING <temp104>.
    sy-tabix = temp105.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `A` act = <temp104>-name ).
    temp107 = sy-tabix.
    READ TABLE lt_result INDEX 2 ASSIGNING <temp106>.
    sy-tabix = temp107.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `B` act = <temp106>-name ).
    temp109 = sy-tabix.
    READ TABLE lt_result INDEX 3 ASSIGNING <temp108>.
    sy-tabix = temp109.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `C` act = <temp108>-name ).
  ENDMETHOD.

  METHOD expand_components_empty.
    DATA temp110 TYPE abap_component_tab.
    DATA lt_result TYPE abap_component_tab.
    CLEAR temp110.
    lt_result = zabaputil_cl_util_util_context=>expand_components( temp110 ).
    cl_abap_unit_assert=>assert_initial( lt_result ).
  ENDMETHOD.

  METHOD expand_components_depth_ok.
    " the last level that is still inside the bound expands normally - the
    " guard must not cost a real DDIC structure its deepest include
    DATA lo_str TYPE REF TO cl_abap_elemdescr.
    DATA temp111 TYPE abap_component_tab.
    DATA temp112 LIKE LINE OF temp111.
    DATA lt_comps LIKE temp111.
    DATA lt_result TYPE abap_component_tab.
    lo_str = cl_abap_elemdescr=>get_string( ).
    CLEAR temp111.
    temp112-name = `A`.
    temp112-type = lo_str.
    INSERT temp112 INTO TABLE temp111.
    lt_comps = temp111.

    lt_result = zabaputil_cl_util_util_context=>expand_components( val   = lt_comps
                                                                    depth = 16 ).
    cl_abap_unit_assert=>assert_equals( exp = 1
                                        act = lines( lt_result ) ).
  ENDMETHOD.

  METHOD expand_components_depth_stop.
    " past the bound the mutual recursion stops with a readable error
    " instead of running the stack out - a cyclic include used to dump
    DATA lo_str TYPE REF TO cl_abap_elemdescr.
    DATA temp113 TYPE abap_component_tab.
    DATA temp114 LIKE LINE OF temp113.
    DATA lt_comps LIKE temp113.
        DATA lx TYPE REF TO zabaputil_cx_util_util_error.
    lo_str = cl_abap_elemdescr=>get_string( ).
    CLEAR temp113.
    temp114-name = `A`.
    temp114-type = lo_str.
    INSERT temp114 INTO TABLE temp113.
    lt_comps = temp113.

    TRY.
        zabaputil_cl_util_util_context=>expand_components( val   = lt_comps
                                                      depth = 17 ).
        cl_abap_unit_assert=>fail( `expected zabaputil_cx_util_util_error` ).
      CATCH zabaputil_cx_util_util_error INTO lx.
        cl_abap_unit_assert=>assert_char_cp( act = lx->get_text( )
                                             exp = `*RTTI_INCLUDE_RECURSION*` ).
    ENDTRY.
  ENDMETHOD.

  METHOD attri_by_include_depth_stop.
    " the other half of the pair carries the level into expand_components,
    " so entering the cycle from either side stops at the same bound
    TYPES: BEGIN OF ty_incl,
             alpha TYPE string,
           END OF ty_incl.
    DATA ls_incl TYPE ty_incl ##NEEDED.

    DATA temp115 TYPE REF TO cl_abap_datadescr.
    DATA lo_type LIKE temp115.
    temp115 ?= cl_abap_typedescr=>describe_by_data( ls_incl ).
    lo_type = temp115.

    TRY.
        zabaputil_cl_util_util_context=>rtti_get_t_attri_by_include( type  = lo_type
                                                                depth = 17 ).
        cl_abap_unit_assert=>fail( `expected zabaputil_cx_util_util_error` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
  ENDMETHOD.

  METHOD attri_by_any_struct.
    TYPES: BEGIN OF ty, alpha TYPE string, beta TYPE i, END OF ty.
    DATA ls_struc TYPE ty.
    DATA lt_attri TYPE abap_component_tab.
    FIELD-SYMBOLS <temp116> LIKE LINE OF lt_attri.
    DATA temp117 LIKE sy-tabix.
    FIELD-SYMBOLS <temp118> LIKE LINE OF lt_attri.
    DATA temp119 LIKE sy-tabix.
    lt_attri = zabaputil_cl_util_util_context=>rtti_get_t_attri_by_any( ls_struc ).
    cl_abap_unit_assert=>assert_equals( exp = 2 act = lines( lt_attri ) ).
    temp117 = sy-tabix.
    READ TABLE lt_attri INDEX 1 ASSIGNING <temp116>.
    sy-tabix = temp117.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `ALPHA` act = <temp116>-name ).
    temp119 = sy-tabix.
    READ TABLE lt_attri INDEX 2 ASSIGNING <temp118>.
    sy-tabix = temp119.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `BETA`  act = <temp118>-name ).
  ENDMETHOD.

  METHOD attri_by_any_table.
    " for a table the components of the line type are returned
    TYPES: BEGIN OF ty, alpha TYPE string, beta TYPE i, END OF ty.
    TYPES temp26 TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA lt_tab TYPE temp26.
    DATA lt_attri TYPE abap_component_tab.
    FIELD-SYMBOLS <temp120> LIKE LINE OF lt_attri.
    DATA temp121 LIKE sy-tabix.
    lt_attri = zabaputil_cl_util_util_context=>rtti_get_t_attri_by_any( lt_tab ).
    cl_abap_unit_assert=>assert_equals( exp = 2 act = lines( lt_attri ) ).
    temp121 = sy-tabix.
    READ TABLE lt_attri INDEX 1 ASSIGNING <temp120>.
    sy-tabix = temp121.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `ALPHA` act = <temp120>-name ).
  ENDMETHOD.

  METHOD msg_get_empty_no_dump.
    " input without any message must return an initial structure instead of
    " raising CX_SY_ITAB_LINE_NOT_FOUND on lt_msg[ 1 ]
    DATA ls_msg TYPE zabaputil_cl_util_util_context=>ty_s_msg.
    ls_msg = zabaputil_cl_util_util_context=>msg_get( 42 ).
    cl_abap_unit_assert=>assert_initial( ls_msg-text ).
  ENDMETHOD.

  METHOD check_table_true.
    DATA lt_tab TYPE string_table.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>rtti_check_table( lt_tab ) ).
  ENDMETHOD.

  METHOD check_table_false.
    DATA lv_str TYPE string.
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>rtti_check_table( lv_str ) ).
  ENDMETHOD.

  METHOD check_structure_true.
    TYPES: BEGIN OF ty, a TYPE string, END OF ty.
    DATA ls_struc TYPE ty.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>rtti_check_structure( ls_struc ) ).
  ENDMETHOD.

  METHOD check_structure_false.
    DATA lv_str TYPE string.
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>rtti_check_structure( lv_str ) ).
  ENDMETHOD.

  METHOD check_numeric_int.
    DATA lv_int TYPE i VALUE 5.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>rtti_check_numeric( lv_int ) ).
  ENDMETHOD.

  METHOD check_numeric_string.
    DATA lv_str TYPE string VALUE `123`.
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>rtti_check_numeric( lv_str ) ).
  ENDMETHOD.

  METHOD check_clike_string.
    DATA lv_str TYPE string VALUE `hello`.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>rtti_check_clike( lv_str ) ).
  ENDMETHOD.

  METHOD check_clike_int.
    DATA lv_int TYPE i VALUE 5.
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>rtti_check_clike( lv_int ) ).
  ENDMETHOD.

  METHOD check_ref_data_true.
    DATA lr_ref TYPE REF TO data.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>rtti_check_ref_data( lr_ref ) ).
  ENDMETHOD.

  METHOD check_ref_data_false.
    DATA lv_str TYPE string.
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>rtti_check_ref_data( lv_str ) ).
  ENDMETHOD.

  METHOD check_ref_data_oref.
    " an OBJECT reference is a reference, but not a reference to DATA -
    " the caller that dereferences on a true answer cannot do `->*` on it
    DATA lo_obj TYPE REF TO ltcl_test_app.
    CREATE OBJECT lo_obj.
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>rtti_check_ref_data( lo_obj ) ).
  ENDMETHOD.

  METHOD check_ref_data_iref.
    DATA li_ref TYPE REF TO if_serializable_object.
    CREATE OBJECT li_ref TYPE ltcl_test_app.
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>rtti_check_ref_data( li_ref ) ).
  ENDMETHOD.

  METHOD check_ref_data_bound.
    " the answer is about the TYPE, not about whether the reference points
    " anywhere - a bound data reference stays true
    DATA lr_ref TYPE REF TO data.
    DATA lv_str TYPE string VALUE `x`.
    GET REFERENCE OF lv_str INTO lr_ref.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>rtti_check_ref_data( lr_ref ) ).
  ENDMETHOD.

  METHOD copy_ref_data_over_oref.
    " the damage the wrong answer did: conv_copy_ref_data took the `from->*`
    " branch for an object reference and copied nothing. It must copy the
    " reference itself instead
    DATA lo_obj  TYPE REF TO ltcl_test_app.
    DATA lo_back TYPE REF TO ltcl_test_app.
    FIELD-SYMBOLS <copy> TYPE any.
    DATA lr_copy TYPE REF TO data.

    CREATE OBJECT lo_obj.
    lo_obj->mv_val = `payload`.

    lr_copy = zabaputil_cl_util_util_context=>conv_copy_ref_data( lo_obj ).
    cl_abap_unit_assert=>assert_bound( lr_copy ).

    ASSIGN lr_copy->* TO <copy>.
    cl_abap_unit_assert=>assert_subrc( ).

    lo_back ?= <copy>.
    cl_abap_unit_assert=>assert_equals( act = lo_back->mv_val
                                        exp = `payload` ).
  ENDMETHOD.

  METHOD get_classname.
    DATA lo_obj TYPE REF TO ltcl_test_app.
    DATA lv_name TYPE string.
    CREATE OBJECT lo_obj TYPE ltcl_test_app.
    lv_name = zabaputil_cl_util_util_context=>rtti_get_classname_by_ref( lo_obj ).
    cl_abap_unit_assert=>assert_equals( exp = `LTCL_TEST_APP` act = lv_name ).
  ENDMETHOD.

  METHOD get_type_name.
    DATA lv_bool TYPE abap_bool.
    cl_abap_unit_assert=>assert_equals( exp = `ABAP_BOOL`
                                        act = zabaputil_cl_util_util_context=>rtti_get_type_name( lv_bool ) ).
  ENDMETHOD.

  METHOD check_class_exists_true.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>rtti_check_class_exists( `CL_ABAP_TYPEDESCR` ) ).
  ENDMETHOD.

  METHOD check_class_exists_false.
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>rtti_check_class_exists( `ZCL_DOES_NOT_EXIST_99` ) ).
  ENDMETHOD.

  METHOD check_class_exists_cached.
    " the second answer comes from the cache and has to be the same one -
    " a negative answer is memoised too, so it must not flip to true
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>rtti_check_class_exists( `CL_ABAP_TYPEDESCR` ) ).
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>rtti_check_class_exists( `CL_ABAP_TYPEDESCR` ) ).

    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>rtti_check_class_exists( `ZCL_DOES_NOT_EXIST_98` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>rtti_check_class_exists( `ZCL_DOES_NOT_EXIST_98` ) ).
  ENDMETHOD.

  METHOD check_class_exists_case.
    " the cache key is upper case, so the two spellings of one name share
    " an entry instead of answering differently
    cl_abap_unit_assert=>assert_equals(
        act = zabaputil_cl_util_util_context=>rtti_check_class_exists( `cl_abap_typedescr` )
        exp = zabaputil_cl_util_util_context=>rtti_check_class_exists( `CL_ABAP_TYPEDESCR` ) ).
  ENDMETHOD.

  METHOD check_class_exists_no_class.
    " a table, a built-in type, an interface: types, but no class
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>rtti_check_class_exists( `T100` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>rtti_check_class_exists( `STRING` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>rtti_check_class_exists( `IF_MESSAGE` ) ).
  ENDMETHOD.

ENDCLASS.


"! ================================================================
"! EXCEPTION HANDLING
"! ================================================================
CLASS ltcl_exception_ops DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.

    METHODS x_raise_basic                  FOR TESTING.
    METHODS x_raise_custom_msg             FOR TESTING.
    METHODS x_check_raise_true             FOR TESTING.
    METHODS x_check_raise_false            FOR TESTING.
    METHODS x_get_last_t100_basic          FOR TESTING.

ENDCLASS.

CLASS ltcl_exception_ops IMPLEMENTATION.

  METHOD x_raise_basic.
        DATA lx TYPE REF TO zabaputil_cx_util_util_error.
    TRY.
        zabaputil_cl_util_util_context=>x_raise( ).
        cl_abap_unit_assert=>fail( `Exception expected` ).
      CATCH zabaputil_cx_util_util_error INTO lx.
        cl_abap_unit_assert=>assert_not_initial( lx ).
    ENDTRY.
  ENDMETHOD.

  METHOD x_raise_custom_msg.
        DATA lx TYPE REF TO zabaputil_cx_util_util_error.
    TRY.
        zabaputil_cl_util_util_context=>x_raise( `MY_ERROR` ).
        cl_abap_unit_assert=>fail( `Exception expected` ).
      CATCH zabaputil_cx_util_util_error INTO lx.
        cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>c_contains( val = lx->get_text( ) sub = `MY_ERROR` ) ).
    ENDTRY.
  ENDMETHOD.

  METHOD x_check_raise_true.
        DATA lx TYPE REF TO zabaputil_cx_util_util_error.
    TRY.
        zabaputil_cl_util_util_context=>x_check_raise( v = `OOPS` when = abap_true ).
        cl_abap_unit_assert=>fail( `Exception expected` ).
      CATCH zabaputil_cx_util_util_error INTO lx.
        cl_abap_unit_assert=>assert_not_initial( lx ).
    ENDTRY.
  ENDMETHOD.

  METHOD x_check_raise_false.
    TRY.
        zabaputil_cl_util_util_context=>x_check_raise( v = `OOPS` when = abap_false ).
        " No exception — test passes
      CATCH zabaputil_cx_util_util_error.
        cl_abap_unit_assert=>fail( `No exception expected` ).
    ENDTRY.
  ENDMETHOD.

  METHOD x_get_last_t100_basic.
        DATA lx TYPE REF TO zabaputil_cx_util_util_error.
        DATA lv_result TYPE string.
    TRY.
        RAISE EXCEPTION TYPE zabaputil_cx_util_util_error EXPORTING val = `INNER_ERROR`.
      CATCH zabaputil_cx_util_util_error INTO lx.
        lv_result = zabaputil_cl_util_util_context=>x_get_last_t100( lx ).
        cl_abap_unit_assert=>assert_not_initial( lv_result ).
    ENDTRY.
  ENDMETHOD.

ENDCLASS.


"! ================================================================
"! REFERENCE / BOUND / INITIAL CHECKS
"! ================================================================
CLASS ltcl_ref_ops DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.

    METHODS bound_not_initial_true         FOR TESTING.
    METHODS bound_not_initial_unbound      FOR TESTING.
    METHODS bound_not_initial_initial      FOR TESTING.
    METHODS unassign_initial_null          FOR TESTING.
    METHODS unassign_initial_empty         FOR TESTING.
    METHODS unassign_initial_filled        FOR TESTING.
    METHODS conv_get_as_data_ref           FOR TESTING.
    METHODS copy_ref_data_unbound          FOR TESTING.
    METHODS copy_ref_data_bound            FOR TESTING.
    METHODS copy_ref_data_plain_value      FOR TESTING.

ENDCLASS.

CLASS ltcl_ref_ops IMPLEMENTATION.

  METHOD bound_not_initial_true.
    DATA lv_val TYPE string VALUE `hello`.
    DATA lr_ref TYPE REF TO data.
    GET REFERENCE OF lv_val INTO lr_ref.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_bound_a_not_initial( lr_ref ) ).
  ENDMETHOD.

  METHOD bound_not_initial_unbound.
    DATA lr_ref TYPE REF TO data.
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_bound_a_not_initial( lr_ref ) ).
  ENDMETHOD.

  METHOD bound_not_initial_initial.
    DATA lv_val TYPE string.
    DATA lr_ref TYPE REF TO data.
    GET REFERENCE OF lv_val INTO lr_ref.
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_bound_a_not_initial( lr_ref ) ).
  ENDMETHOD.

  METHOD unassign_initial_null.
    DATA lr_ref TYPE REF TO data.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_unassign_initial( lr_ref ) ).
  ENDMETHOD.

  METHOD unassign_initial_empty.
    DATA lv_val TYPE string.
    DATA lr_ref TYPE REF TO data.
    GET REFERENCE OF lv_val INTO lr_ref.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_unassign_initial( lr_ref ) ).
  ENDMETHOD.

  METHOD unassign_initial_filled.
    DATA lv_val TYPE string VALUE `x`.
    DATA lr_ref TYPE REF TO data.
    GET REFERENCE OF lv_val INTO lr_ref.
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_unassign_initial( lr_ref ) ).
  ENDMETHOD.

  METHOD conv_get_as_data_ref.
    DATA lv_val TYPE string VALUE `test`.
    DATA lr_ref TYPE REF TO data.
    FIELD-SYMBOLS <val> TYPE string.
    lr_ref = zabaputil_cl_util_util_context=>conv_get_as_data_ref( lv_val ).
    cl_abap_unit_assert=>assert_bound( lr_ref ).
    ASSIGN lr_ref->* TO <val>.
    cl_abap_unit_assert=>assert_equals( exp = `test` act = <val> ).
  ENDMETHOD.

  METHOD copy_ref_data_unbound.
    " an unbound reference must return an initial result instead of dumping in
    " CREATE DATA ... LIKE <from> with an unassigned field symbol
    DATA lr_ref TYPE REF TO data.
    DATA lr_copy TYPE REF TO data.
    lr_copy = zabaputil_cl_util_util_context=>conv_copy_ref_data( lr_ref ).
    cl_abap_unit_assert=>assert_initial( lr_copy ).
  ENDMETHOD.

  METHOD copy_ref_data_bound.
    DATA lv_val TYPE string VALUE `hello`.
    DATA lr_ref TYPE REF TO data.
    DATA lr_copy TYPE REF TO data.
    FIELD-SYMBOLS <copy> TYPE string.
    GET REFERENCE OF lv_val INTO lr_ref.
    lr_copy = zabaputil_cl_util_util_context=>conv_copy_ref_data( lr_ref ).
    cl_abap_unit_assert=>assert_bound( lr_copy ).
    ASSIGN lr_copy->* TO <copy>.
    cl_abap_unit_assert=>assert_equals( exp = `hello` act = <copy> ).
    " a copy, not an alias
    lv_val = `changed`.
    cl_abap_unit_assert=>assert_equals( exp = `hello` act = <copy> ).
  ENDMETHOD.

  METHOD copy_ref_data_plain_value.
    DATA lr_copy TYPE REF TO data.
    FIELD-SYMBOLS <copy> TYPE data.
    lr_copy = zabaputil_cl_util_util_context=>conv_copy_ref_data( `plain` ).
    cl_abap_unit_assert=>assert_bound( lr_copy ).
    ASSIGN lr_copy->* TO <copy>.
    cl_abap_unit_assert=>assert_equals( exp = `plain` act = <copy> ).
  ENDMETHOD.

ENDCLASS.


"! ================================================================
"! TIME OPERATIONS
"! ================================================================
CLASS ltcl_time_ops DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.

    METHODS get_timestampl                 FOR TESTING.
    METHODS add_seconds                    FOR TESTING.
    METHODS subtract_seconds               FOR TESTING.
    METHODS diff_seconds                   FOR TESTING.
    METHODS measure_start_stop             FOR TESTING.
    METHODS stampl_by_date_time            FOR TESTING.
    METHODS text_by_stampl                 FOR TESTING.
    METHODS get_timestamp_short            FOR TESTING.
    METHODS text_by_stampl_fraction        FOR TESTING.
    METHODS text_by_stampl_utc_zone        FOR TESTING.
    METHODS stampl_tz_roundtrip            FOR TESTING.
    METHODS stampl_tz_no_sap_key           FOR TESTING.

ENDCLASS.

CLASS ltcl_time_ops IMPLEMENTATION.

  METHOD get_timestamp_short.
    " whole seconds, never ahead of the precise stamp taken right after
    DATA lv_short TYPE timestamp.
    DATA lv_long TYPE timestampl.
    DATA temp1 TYPE xsdboolean.
    lv_short = zabaputil_cl_util_util_context=>time_get_timestamp( ).
    lv_long = zabaputil_cl_util_util_context=>time_get_timestampl( ).
    cl_abap_unit_assert=>assert_not_initial( lv_short ).
    temp1 = boolc( lv_short <= lv_long ).
    cl_abap_unit_assert=>assert_true( temp1 ).
  ENDMETHOD.

  METHOD text_by_stampl.
    " a fraction of zero is left out - the shape a short TIMESTAMP gives
    DATA temp122 TYPE timestampl.
    temp122 = `20261123140509`.
    cl_abap_unit_assert=>assert_equals(
        exp = `2026-11-23 14:05:09`
        act = zabaputil_cl_util_util_context=>time_get_text_by_stampl( temp122 ) ).
  ENDMETHOD.

  METHOD text_by_stampl_fraction.
    DATA temp123 TYPE timestampl.
    temp123 = `20261123140509.1234567`.
    cl_abap_unit_assert=>assert_equals(
        exp = `2026-11-23 14:05:09,1234567`
        act = zabaputil_cl_util_util_context=>time_get_text_by_stampl( temp123 ) ).
  ENDMETHOD.

  METHOD text_by_stampl_utc_zone.
    " an explicit UTC changes nothing - the stamp is stored in UTC
    DATA temp124 TYPE timestampl.
    DATA temp5 TYPE timestampl.
    temp124 = `20261123140509`.
    temp5 = `20261123140509`.
    cl_abap_unit_assert=>assert_equals(
        exp = zabaputil_cl_util_util_context=>time_get_text_by_stampl( temp124 )
        act = zabaputil_cl_util_util_context=>time_get_text_by_stampl( val       = temp5
                                                                  time_zone = `UTC` ) ).
  ENDMETHOD.

  METHOD stampl_tz_roundtrip.
    DATA temp125 TYPE timestampl.
    DATA lv_date TYPE d.
    DATA lv_time TYPE t.
    DATA temp126 TYPE d.
    DATA temp127 TYPE t.
    DATA temp128 TYPE timestampl.
    temp125 = `20261123140509`.
    zabaputil_cl_util_util_context=>time_stampl_to_tz( EXPORTING val  = temp125
                                                  IMPORTING date = lv_date
                                                            time = lv_time ).
    temp126 = `20261123`.
    cl_abap_unit_assert=>assert_equals( exp = temp126 act = lv_date ).
    temp127 = `140509`.
    cl_abap_unit_assert=>assert_equals( exp = temp127 act = lv_time ).
    temp128 = `20261123140509`.
    cl_abap_unit_assert=>assert_equals(
        exp = temp128
        act = zabaputil_cl_util_util_context=>time_stampl_from_tz( date = lv_date
                                                              time = lv_time ) ).
  ENDMETHOD.

  METHOD stampl_tz_no_sap_key.
        DATA temp129 TYPE timestampl.
        DATA lv_date TYPE d.
    " an IANA name was cut to `Europe` and gave an empty date and time
    TRY.
        temp129 = `20261123140509`.
        zabaputil_cl_util_util_context=>time_stampl_to_tz( EXPORTING val  = temp129
                                                                tz   = `Europe/Berlin`
                                                      IMPORTING date = lv_date ).
        cl_abap_unit_assert=>fail( |no exception, date { lv_date }| ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
  ENDMETHOD.

  METHOD get_timestampl.
    DATA lv_ts TYPE timestampl.
    lv_ts = zabaputil_cl_util_util_context=>time_get_timestampl( ).
    cl_abap_unit_assert=>assert_not_initial( lv_ts ).
  ENDMETHOD.

  METHOD add_seconds.
    DATA lv_ts TYPE timestampl.
    DATA lv_result TYPE timestampl.
    DATA temp2 TYPE xsdboolean.
    DATA lv_diff TYPE i.
    lv_ts = zabaputil_cl_util_util_context=>time_get_timestampl( ).
    lv_result = zabaputil_cl_util_util_context=>time_add_seconds( time = lv_ts seconds = 60 ).
    temp2 = boolc( lv_result > lv_ts ).
    cl_abap_unit_assert=>assert_true( temp2 ).
    " Difference should be ~60 seconds
    lv_diff = zabaputil_cl_util_util_context=>time_diff_seconds( time_from = lv_ts time_to = lv_result ).
    cl_abap_unit_assert=>assert_equals( exp = 60 act = lv_diff ).
  ENDMETHOD.

  METHOD subtract_seconds.
    DATA lv_ts TYPE timestampl.
    DATA lv_result TYPE timestampl.
    DATA temp3 TYPE xsdboolean.
    lv_ts = zabaputil_cl_util_util_context=>time_get_timestampl( ).
    lv_result = zabaputil_cl_util_util_context=>time_subtract_seconds( time = lv_ts seconds = 30 ).
    temp3 = boolc( lv_result < lv_ts ).
    cl_abap_unit_assert=>assert_true( temp3 ).
  ENDMETHOD.

  METHOD diff_seconds.
    DATA lv_from TYPE timestampl.
    DATA lv_to TYPE timestampl.
    DATA lv_diff TYPE i.
    lv_from = zabaputil_cl_util_util_context=>time_get_timestampl( ).
    lv_to = zabaputil_cl_util_util_context=>time_add_seconds( time = lv_from seconds = 120 ).
    lv_diff = zabaputil_cl_util_util_context=>time_diff_seconds( time_from = lv_from time_to = lv_to ).
    cl_abap_unit_assert=>assert_equals( exp = 120 act = lv_diff ).
  ENDMETHOD.

  METHOD measure_start_stop.
    DATA lv_start TYPE timestampl.
    DATA lv_ms TYPE i.
    DATA temp4 TYPE xsdboolean.
    lv_start = zabaputil_cl_util_util_context=>time_measure_start( ).
    cl_abap_unit_assert=>assert_not_initial( lv_start ).
    " Result is milliseconds, should be >= 0
    lv_ms = zabaputil_cl_util_util_context=>time_measure_stop( lv_start ).
    temp4 = boolc( lv_ms >= 0 ).
    cl_abap_unit_assert=>assert_true( temp4 ).
  ENDMETHOD.

  METHOD stampl_by_date_time.
    DATA temp130 TYPE d.
    DATA temp6 TYPE t.
    DATA lv_ts TYPE timestampl.
    temp130 = `20240101`.
    temp6 = `120000`.
    lv_ts = zabaputil_cl_util_util_context=>time_get_stampl_by_date_time( date = temp130
                                                                time = temp6 ).
    cl_abap_unit_assert=>assert_not_initial( lv_ts ).
  ENDMETHOD.

ENDCLASS.


"! ================================================================
"! EDGE CASES - Bugs & ABAP-isms critical for JS transpilation
"! ================================================================
CLASS ltcl_edge_cases DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.

    " filter_get_range_by_token edge cases
    METHODS token_empty_input              FOR TESTING.
    METHODS token_single_star              FOR TESTING.
    METHODS token_single_equals            FOR TESTING.
    METHODS token_just_number              FOR TESTING.
    METHODS token_with_spaces              FOR TESTING.

    " c_pad_left with space (same bug pattern as c_pad_right)
    METHODS pad_left_with_space            FOR TESTING.
    METHODS pad_left_default               FOR TESTING.

    " CS operator is always case-insensitive (critical for transpiler)
    METHODS filter_by_val_cs_insensitive   FOR TESTING.

    " c_trim edge cases
    METHODS trim_only_newlines             FOR TESTING.
    METHODS trim_mixed_whitespace          FOR TESTING.
    METHODS trim_unicode                   FOR TESTING.

    " c_split edge cases
    METHODS split_empty_input              FOR TESTING.
    METHODS split_only_separator           FOR TESTING.

    " conv_string_to_number edge cases
    METHODS num_one_thousand_no_dot        FOR TESTING.
    METHODS num_european_format            FOR TESTING.
    METHODS num_thousands_only             FOR TESTING.
    METHODS num_only_minus                 FOR TESTING.
    METHODS num_leading_zeros              FOR TESTING.

    " conv_string_to_date edge cases
    METHODS date_short_input               FOR TESTING.
    METHODS date_single_digit_parts        FOR TESTING.

    " check_is_email edge cases
    METHODS email_with_plus                FOR TESTING.
    METHODS email_with_dots                FOR TESTING.
    METHODS email_only_spaces              FOR TESTING.

    " itab_slice edge cases
    METHODS slice_from_exceeds_lines       FOR TESTING.
    METHODS slice_empty_table              FOR TESTING.

    " c_truncate edge cases
    METHODS truncate_max_zero              FOR TESTING.
    METHODS truncate_empty_string          FOR TESTING.

    " data_get_by_path / data_set_by_path edge cases
    METHODS path_with_leading_dash         FOR TESTING.
    METHODS path_set_nested                FOR TESTING.

    " check_is_guid edge cases
    METHODS guid_empty                     FOR TESTING.
    METHODS guid_mixed_case_dashes         FOR TESTING.

    " url_param_set preserves case (after fix)
    METHODS url_set_preserves_value_case   FOR TESTING.

    " boolean_abap_2_json with different boolean types
    METHODS bool_xfeld_true                FOR TESTING.
    METHODS bool_xfeld_false               FOR TESTING.

    " json roundtrip with special characters
    METHODS json_special_chars             FOR TESTING.

    " c_contains case behavior (TRANSPILER CRITICAL)
    METHODS contains_is_always_ci          FOR TESTING.

ENDCLASS.

CLASS ltcl_edge_cases IMPLEMENTATION.

  METHOD token_empty_input.
    " Empty input should not crash - returns empty/initial range
    DATA ls_range TYPE zabaputil_cl_util_util_context=>ty_s_range.
    ls_range = zabaputil_cl_util_util_context=>filter_get_range_by_token( `` ).
    cl_abap_unit_assert=>assert_initial( ls_range-option ).
  ENDMETHOD.

  METHOD token_single_star.
    " Single '*' - the match-all pattern, kept as it was typed
    DATA ls_range TYPE zabaputil_cl_util_util_context=>ty_s_range.
    ls_range = zabaputil_cl_util_util_context=>filter_get_range_by_token( `*` ).
    cl_abap_unit_assert=>assert_equals( exp = `I` act = ls_range-sign ).
    cl_abap_unit_assert=>assert_equals( exp = `CP` act = ls_range-option ).
    cl_abap_unit_assert=>assert_equals( exp = `*` act = ls_range-low ).
  ENDMETHOD.

  METHOD token_single_equals.
    " Just "=" with nothing after → EQ with empty low
    DATA ls_range TYPE zabaputil_cl_util_util_context=>ty_s_range.
    ls_range = zabaputil_cl_util_util_context=>filter_get_range_by_token( `=` ).
    cl_abap_unit_assert=>assert_equals( exp = `EQ` act = ls_range-option ).
    cl_abap_unit_assert=>assert_initial( ls_range-low ).
  ENDMETHOD.

  METHOD token_just_number.
    " Plain number without operator → EQ
    DATA ls_range TYPE zabaputil_cl_util_util_context=>ty_s_range.
    ls_range = zabaputil_cl_util_util_context=>filter_get_range_by_token( `42` ).
    cl_abap_unit_assert=>assert_equals( exp = `EQ` act = ls_range-option ).
    cl_abap_unit_assert=>assert_equals( exp = `42` act = ls_range-low ).
  ENDMETHOD.

  METHOD token_with_spaces.
    " Token with spaces in value
    DATA ls_range TYPE zabaputil_cl_util_util_context=>ty_s_range.
    ls_range = zabaputil_cl_util_util_context=>filter_get_range_by_token( `=hello world` ).
    cl_abap_unit_assert=>assert_equals( exp = `EQ` act = ls_range-option ).
    cl_abap_unit_assert=>assert_equals( exp = `hello world` act = ls_range-low ).
  ENDMETHOD.

  METHOD pad_left_with_space.
    " After fix: space padding should work on c_pad_left too
    cl_abap_unit_assert=>assert_equals( exp = `   hi`
        act = zabaputil_cl_util_util_context=>c_pad_left( val = `hi` len = 5 pad = ' ' ) ).
  ENDMETHOD.

  METHOD pad_left_default.
    " Default '0' should still work
    cl_abap_unit_assert=>assert_equals( exp = `007`
        act = zabaputil_cl_util_util_context=>c_pad_left( val = `7` len = 3 ) ).
  ENDMETHOD.

  METHOD filter_by_val_cs_insensitive.
    " After fix: ignore_case=false now uses find() for true case-sensitivity
    TYPES: BEGIN OF ty, name TYPE string, END OF ty.
    TYPES temp27 TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA lt_tab TYPE temp27.
    DATA temp131 LIKE lt_tab.
    DATA temp132 LIKE LINE OF temp131.
    CLEAR temp131.
    temp132-name = `Hello`.
    INSERT temp132 INTO TABLE temp131.
    temp132-name = `WORLD`.
    INSERT temp132 INTO TABLE temp131.
    temp132-name = `test`.
    INSERT temp132 INTO TABLE temp131.
    lt_tab = temp131.

    " Search for 'hello' with ignore_case = FALSE (case-sensitive)
    " After fix: should NOT match 'Hello' (capital H)
    zabaputil_cl_util_util_context=>itab_filter_by_val( EXPORTING val = `hello` ignore_case = abap_false
                                        CHANGING tab = lt_tab ).
    cl_abap_unit_assert=>assert_equals( exp = 0 act = lines( lt_tab ) ).
  ENDMETHOD.

  METHOD trim_only_newlines.
    " TRANSPILER NOTE: c_trim only removes spaces and horizontal tabs.
    " Newlines are NOT removed by c_trim! (shift_left/right only trim spaces)
    DATA lv_nl LIKE zabaputil_cl_util_util_context=>cv_char_util_newline.
    DATA lv_result TYPE string.
    lv_nl = zabaputil_cl_util_util_context=>cv_char_util_newline.
    lv_result = zabaputil_cl_util_util_context=>c_trim( lv_nl && lv_nl ).
    " Newlines survive trimming
    cl_abap_unit_assert=>assert_not_initial( lv_result ).
  ENDMETHOD.

  METHOD trim_mixed_whitespace.
    DATA lv_tab LIKE zabaputil_cl_util_util_context=>cv_char_util_horizontal_tab.
    lv_tab = zabaputil_cl_util_util_context=>cv_char_util_horizontal_tab.
    cl_abap_unit_assert=>assert_equals( exp = `hello`
        act = zabaputil_cl_util_util_context=>c_trim( ` ` && lv_tab && `hello` && lv_tab && ` ` ) ).
  ENDMETHOD.

  METHOD trim_unicode.
    " Regular non-ASCII should not be trimmed
    cl_abap_unit_assert=>assert_equals( exp = `über`
        act = zabaputil_cl_util_util_context=>c_trim( `  über  ` ) ).
  ENDMETHOD.

  METHOD split_empty_input.
    " TRANSPILER NOTE: ABAP SPLIT of empty string gives table with 0 entries!
    " This differs from JS ''.split(',') which gives [''].
    DATA lt_result TYPE string_table.
    lt_result = zabaputil_cl_util_util_context=>c_split( val = `` sep = `,` ).
    cl_abap_unit_assert=>assert_equals( exp = 0 act = lines( lt_result ) ).
  ENDMETHOD.

  METHOD split_only_separator.
    " TRANSPILER NOTE: ABAP SPLIT ',' AT ',' gives 1 entry (empty string),
    " while JS ','.split(',') gives ['', '']. Different behavior!
    DATA lt_result TYPE string_table.
    DATA temp5 TYPE xsdboolean.
    lt_result = zabaputil_cl_util_util_context=>c_split( val = `,` sep = `,` ).
    " Document actual ABAP behavior:
    temp5 = boolc( lines( lt_result ) >= 1 ).
    cl_abap_unit_assert=>assert_true( temp5 ).
  ENDMETHOD.

  METHOD num_one_thousand_no_dot.
    " a single separator is the decimal one: '1,000' is 1 (European
    " convention) - see conv_string_to_number
    DATA lv_result TYPE decfloat34.
    DATA temp133 TYPE decfloat34.
    lv_result = zabaputil_cl_util_util_context=>conv_string_to_number( `1,000` ).
    temp133 = '1.000'.
    cl_abap_unit_assert=>assert_equals( exp = temp133 act = lv_result ).
  ENDMETHOD.

  METHOD num_european_format.
    " both separators: the last one is the decimal separator
    DATA temp134 TYPE decfloat34.
    DATA temp135 TYPE decfloat34.
    DATA temp136 TYPE decfloat34.
    temp134 = '1234.56'.
    cl_abap_unit_assert=>assert_equals( exp = temp134
                                        act = zabaputil_cl_util_util_context=>conv_string_to_number( `1.234,56` ) ).
    temp135 = '1234567.89'.
    cl_abap_unit_assert=>assert_equals( exp = temp135
                                        act = zabaputil_cl_util_util_context=>conv_string_to_number( `1.234.567,89` ) ).
    temp136 = '1234567.89'.
    cl_abap_unit_assert=>assert_equals( exp = temp136
                                        act = zabaputil_cl_util_util_context=>conv_string_to_number( `1,234,567.89` ) ).
  ENDMETHOD.

  METHOD num_thousands_only.
    " one kind of separator, several times: thousands separators
    DATA temp137 TYPE decfloat34.
    DATA temp138 TYPE decfloat34.
    DATA temp139 TYPE decfloat34.
    temp137 = 1234567.
    cl_abap_unit_assert=>assert_equals( exp = temp137
                                        act = zabaputil_cl_util_util_context=>conv_string_to_number( `1.234.567` ) ).
    temp138 = 1000000.
    cl_abap_unit_assert=>assert_equals( exp = temp138
                                        act = zabaputil_cl_util_util_context=>conv_string_to_number( `1,000,000` ) ).
    temp139 = -1000000.
    cl_abap_unit_assert=>assert_equals( exp = temp139
                                        act = zabaputil_cl_util_util_context=>conv_string_to_number( `-1,000,000` ) ).
  ENDMETHOD.

  METHOD num_only_minus.
    " Just a minus sign
    DATA lv_result TYPE decfloat34.
    DATA temp140 TYPE decfloat34.
    lv_result = zabaputil_cl_util_util_context=>conv_string_to_number( `-` ).
    temp140 = 0.
    cl_abap_unit_assert=>assert_equals( exp = temp140 act = lv_result ).
  ENDMETHOD.

  METHOD num_leading_zeros.
    DATA lv_result TYPE decfloat34.
    DATA temp141 TYPE decfloat34.
    lv_result = zabaputil_cl_util_util_context=>conv_string_to_number( `007` ).
    temp141 = 7.
    cl_abap_unit_assert=>assert_equals( exp = temp141 act = lv_result ).
  ENDMETHOD.

  METHOD date_short_input.
    " fewer digits than the format asks for: no date, and no exception
    DATA lv_result TYPE d.
    lv_result = zabaputil_cl_util_util_context=>conv_string_to_date( val    = `24`
                                                                      format = `YYYY-MM-DD` ).
    cl_abap_unit_assert=>assert_initial( lv_result ).
  ENDMETHOD.

  METHOD date_single_digit_parts.
    " a day or a month written with one digit is read by its part, not
    " digit by digit - `5.3.2024` was an initial date, with a time behind
    " it the year 2410
    DATA temp142 TYPE d.
    DATA temp143 TYPE d.
    DATA temp144 TYPE d.
    temp142 = `20240305`.
    cl_abap_unit_assert=>assert_equals( exp = temp142
                                        act = zabaputil_cl_util_util_context=>conv_string_to_date( val    = `5.3.2024`
                                                                                              format = `DD.MM.YYYY` ) ).
    temp143 = `20240305`.
    cl_abap_unit_assert=>assert_equals( exp = temp143
                                        act = zabaputil_cl_util_util_context=>conv_string_to_date( val    = `5.3.2024 10:30`
                                                                                              format = `DD.MM.YYYY` ) ).
    temp144 = `20240105`.
    cl_abap_unit_assert=>assert_equals( exp = temp144
                                        act = zabaputil_cl_util_util_context=>conv_string_to_date( `2024-1-5` ) ).
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_is_date_valid( `2024-1-5` ) ).
    " a part longer than the format allows, or a year that is too short
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>conv_string_to_date( val    = `15.003.2024`
                                                                                         format = `DD.MM.YYYY` ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>conv_string_to_date( val    = `5.3.24`
                                                                                         format = `DD.MM.YYYY` ) ).
  ENDMETHOD.

  METHOD email_with_plus.
    cl_abap_unit_assert=>assert_true(
        zabaputil_cl_util_util_context=>check_is_email( `user+tag@example.com` ) ).
  ENDMETHOD.

  METHOD email_with_dots.
    cl_abap_unit_assert=>assert_true(
        zabaputil_cl_util_util_context=>check_is_email( `first.last@sub.domain.com` ) ).
  ENDMETHOD.

  METHOD email_only_spaces.
    cl_abap_unit_assert=>assert_false(
        zabaputil_cl_util_util_context=>check_is_email( `   ` ) ).
  ENDMETHOD.

  METHOD slice_from_exceeds_lines.
    TYPES: BEGIN OF ty, id TYPE i, END OF ty.
    TYPES temp28 TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA lt_tab TYPE temp28.
    DATA temp145 LIKE lt_tab.
    DATA temp146 LIKE LINE OF temp145.
    DATA lr_result TYPE REF TO data.
    FIELD-SYMBOLS <tab> TYPE STANDARD TABLE.
    CLEAR temp145.
    temp146-id = 1.
    INSERT temp146 INTO TABLE temp145.
    temp146-id = 2.
    INSERT temp146 INTO TABLE temp145.
    lt_tab = temp145.
    lr_result = zabaputil_cl_util_util_context=>itab_slice( tab = lt_tab from = 99 ).
    ASSIGN lr_result->* TO <tab>.
    cl_abap_unit_assert=>assert_equals( exp = 0 act = lines( <tab> ) ).
  ENDMETHOD.

  METHOD slice_empty_table.
    TYPES: BEGIN OF ty, id TYPE i, END OF ty.
    TYPES temp29 TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA lt_tab TYPE temp29.
    DATA lr_result TYPE REF TO data.
    FIELD-SYMBOLS <tab> TYPE STANDARD TABLE.
    lr_result = zabaputil_cl_util_util_context=>itab_slice( tab = lt_tab from = 1 to = 5 ).
    ASSIGN lr_result->* TO <tab>.
    cl_abap_unit_assert=>assert_equals( exp = 0 act = lines( <tab> ) ).
  ENDMETHOD.

  METHOD truncate_max_zero.
    " max=0 should return empty
    cl_abap_unit_assert=>assert_equals( exp = ``
        act = zabaputil_cl_util_util_context=>c_truncate( val = `hello` max = 0 ) ).
  ENDMETHOD.

  METHOD truncate_empty_string.
    cl_abap_unit_assert=>assert_equals( exp = ``
        act = zabaputil_cl_util_util_context=>c_truncate( val = `` max = 10 ) ).
  ENDMETHOD.

  METHOD path_with_leading_dash.
    " Leading dash creates an empty first segment - should be skipped
    TYPES: BEGIN OF ty, name TYPE string, END OF ty.
    DATA temp147 TYPE ty.
    DATA ls_data LIKE temp147.
    CLEAR temp147.
    temp147-name = `hello`.
    ls_data = temp147.
    cl_abap_unit_assert=>assert_equals( exp = `hello`
        act = zabaputil_cl_util_util_context=>data_get_by_path( data = ls_data path = `-name` ) ).
  ENDMETHOD.

  METHOD path_set_nested.
    TYPES: BEGIN OF ty_inner, city TYPE string, END OF ty_inner.
    TYPES: BEGIN OF ty, address TYPE ty_inner, END OF ty.
    DATA ls_data TYPE ty.
    zabaputil_cl_util_util_context=>data_set_by_path( EXPORTING path = `address-city` value = `Munich`
                                     CHANGING data = ls_data ).
    cl_abap_unit_assert=>assert_equals( exp = `Munich` act = ls_data-address-city ).
  ENDMETHOD.

  METHOD guid_empty.
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_is_guid( `` ) ).
  ENDMETHOD.

  METHOD guid_mixed_case_dashes.
    " Mixed case with dashes (standard GUID format)
    cl_abap_unit_assert=>assert_true(
        zabaputil_cl_util_util_context=>check_is_guid( `550e8400-e29b-41d4-a716-446655440000` ) ).
  ENDMETHOD.

  METHOD url_set_preserves_value_case.
    " After fix: value case should be preserved
    DATA lv_result TYPE string.
    lv_result = zabaputil_cl_util_util_context=>url_param_set(
        url = `a=1` name = `class` value = `ZCL_MY_CLASS` ).
    cl_abap_unit_assert=>assert_true(
        zabaputil_cl_util_util_context=>c_contains( val = lv_result sub = `ZCL_MY_CLASS` ) ).
  ENDMETHOD.

  METHOD bool_xfeld_true.
    DATA lv_xfeld TYPE xfeld VALUE 'X'.
    cl_abap_unit_assert=>assert_equals( exp = `true`
        act = zabaputil_cl_util_util_context=>boolean_abap_2_json( lv_xfeld ) ).
  ENDMETHOD.

  METHOD bool_xfeld_false.
    DATA lv_xfeld TYPE xfeld.
    cl_abap_unit_assert=>assert_equals( exp = `false`
        act = zabaputil_cl_util_util_context=>boolean_abap_2_json( lv_xfeld ) ).
  ENDMETHOD.

  METHOD json_special_chars.
    " JSON with quotes, backslashes, newlines
    TYPES: BEGIN OF ty, text TYPE string, END OF ty.
    DATA temp148 TYPE ty.
    DATA ls_data LIKE temp148.
    DATA lv_json TYPE string.
    DATA ls_back TYPE ty.
    CLEAR temp148.
    temp148-text = `He said "hello" \\ yes`.
    ls_data = temp148.
    lv_json = zabaputil_cl_util_util_context=>json_stringify( ls_data ).
    zabaputil_cl_util_util_context=>json_parse( EXPORTING val = lv_json CHANGING data = ls_back ).
    cl_abap_unit_assert=>assert_equals( exp = ls_data-text act = ls_back-text ).
  ENDMETHOD.

  METHOD contains_is_always_ci.
    " TRANSPILER CRITICAL: Proves that c_contains is case-insensitive
    " JS must implement: val.toLowerCase().includes(sub.toLowerCase())
    cl_abap_unit_assert=>assert_true(
        zabaputil_cl_util_util_context=>c_contains( val = `Hello World` sub = `HELLO` ) ).
    cl_abap_unit_assert=>assert_true(
        zabaputil_cl_util_util_context=>c_contains( val = `HELLO WORLD` sub = `hello` ) ).
    cl_abap_unit_assert=>assert_true(
        zabaputil_cl_util_util_context=>c_contains( val = `HeLLo` sub = `hello` ) ).
  ENDMETHOD.

ENDCLASS.

"! ================================================================
"! Z2UI5_CL_UTIL_EXT - Comprehensive Unit Tests for JS Transpilation
"! ================================================================
"! Few BAL tests: the BAL function modules and CL_BALI_* do not exist in
"! the transpiled runtime, and every bal_* method raises when they fail.
"! (The ASSIGN_TYPE_CONFLICT of bal_search is fixed - the BAL tables are
"! typed generically.) What runs here is what happens before any of them
"! is called.
"! ================================================================
CLASS ltcl_bal_ops DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.
    METHODS delete_without_keys FOR TESTING.
    METHODS read_without_handle FOR TESTING.
    METHODS read_unknown_handle FOR TESTING.

ENDCLASS.

CLASS ltcl_bal_ops IMPLEMENTATION.

  METHOD read_without_handle.
        DATA lx TYPE REF TO zabaputil_cx_util_util_error.
    " no handle is no log: a text that says so, before any BAL call
    TRY.
        zabaputil_cl_util_util_context=>bal_read_by_handle( `` ).
        cl_abap_unit_assert=>fail( `no handle must raise` ).
      CATCH zabaputil_cx_util_util_error INTO lx.
        cl_abap_unit_assert=>assert_char_cp( act = lx->get_text( )
                                             exp = `*no log handle*` ).
    ENDTRY.
  ENDMETHOD.

  METHOD read_unknown_handle.
    " a handle no log has raises - it is never an empty log
    TRY.
        zabaputil_cl_util_util_context=>bal_read_by_handle( `ZABAPUTIL_NO_LOG_HANDLE_00000000` ).
        cl_abap_unit_assert=>fail( `an unknown handle must raise` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
  ENDMETHOD.

  METHOD delete_without_keys.
        DATA lx TYPE REF TO zabaputil_cx_util_util_error.
    " no keys are no filter - they would delete every log of the client
    " (or of every object), so nothing is searched and nothing deleted:
    " no call that could fail is made
    TRY.
        zabaputil_cl_util_util_context=>bal_delete( object    = ``
                                               subobject = ``
                                               id        = `` ).
        zabaputil_cl_util_util_context=>bal_delete_before( `` ).
      CATCH zabaputil_cx_util_util_error INTO lx.
        cl_abap_unit_assert=>fail( lx->get_text( ) ).
    ENDTRY.
  ENDMETHOD.

ENDCLASS.


CLASS ltcl_dyn_call DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.
    METHODS interface_method FOR TESTING RAISING cx_static_check.
    METHODS missing_member   FOR TESTING.
    METHODS typed_values     FOR TESTING.

ENDCLASS.

CLASS zabaputil_cl_util_util_context DEFINITION LOCAL FRIENDS ltcl_dyn_call.

CLASS ltcl_dyn_call IMPLEMENTATION.

  METHOD interface_method.
    " the cloud branches of tr_* reach XCO this way: GET_NODE_TYPE is a
    " method of the interface only (no alias in the class), so it is
    " called as ZABAPUTIL_IF_UTIL_AJS~GET_NODE_TYPE, its one importing
    " parameter filled from arg
    FIELD-SYMBOLS <value> TYPE any.
    DATA lo_json TYPE REF TO zabaputil_cl_util_ajs.
    DATA lr_value TYPE REF TO data.
    lo_json = zabaputil_cl_util_ajs=>parse( `{"a":"x"}` ).
    lr_value = zabaputil_cl_util_util_context=>dyn_call( obj  = lo_json
                                                         name = `get_node_type`
                                                         arg  = `/a` ).
    ASSIGN lr_value->* TO <value>.
    cl_abap_unit_assert=>assert_equals( exp = `str`
                                        act = <value> ).
  ENDMETHOD.

  METHOD missing_member.
    TRY.
        zabaputil_cl_util_util_context=>dyn_call( obj  = zabaputil_cl_util_ajs=>create_empty( )
                                             name = `NO_SUCH_MEMBER` ).
        cl_abap_unit_assert=>fail( ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
  ENDMETHOD.

  METHOD typed_values.
    " what a dynamic call passes is typed like the parameter: a string for
    " a CHAR parameter, a structure by its component names
    TYPES:
      BEGIN OF ty_s_in,
        b TYPE string,
        a TYPE string,
      END OF ty_s_in,
      BEGIN OF ty_s_out,
        a TYPE c LENGTH 2,
        b TYPE i,
      END OF ty_s_out.
    DATA ls_out TYPE ty_s_out.
    FIELD-SYMBOLS <value> TYPE any.

    DATA lr_value TYPE REF TO data.
    DATA temp149 TYPE ty_s_in.
    DATA temp7 TYPE REF TO cl_abap_datadescr.
    lr_value = zabaputil_cl_util_util_context=>dyn_value( type = cl_abap_elemdescr=>get_c( 3 )
                                                           val  = `abcdef` ).
    ASSIGN lr_value->* TO <value>.
    cl_abap_unit_assert=>assert_equals( exp = `abc`
                                        act = <value> ).

    CLEAR temp149.
    temp149-a = `xy`.
    temp149-b = `7`.
    temp7 ?= cl_abap_typedescr=>describe_by_data( ls_out ).
    lr_value = zabaputil_cl_util_util_context=>dyn_value(
                   type = temp7
                   val  = temp149 ).
    ASSIGN lr_value->* TO <value>.
    ls_out = <value>.
    cl_abap_unit_assert=>assert_equals( exp = `xy`
                                        act = ls_out-a ).
    cl_abap_unit_assert=>assert_equals( exp = 7
                                        act = ls_out-b ).
  ENDMETHOD.

ENDCLASS.

"! ================================================================
"! LOCK / DEQUEUE HELPER
"! ================================================================
CLASS ltcl_lock_ops DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.

    METHODS dequeue_from_enqueue           FOR TESTING.
    METHODS dequeue_from_lower             FOR TESTING.
    METHODS dequeue_already_dequeue        FOR TESTING.
    METHODS dequeue_short_name             FOR TESTING.

ENDCLASS.

CLASS ltcl_lock_ops IMPLEMENTATION.

  METHOD dequeue_from_enqueue.
    cl_abap_unit_assert=>assert_equals(
        exp = `DEQUEUE_EVVBAKE`
        act = zabaputil_cl_util_util_context=>lock_get_dequeue_by_enqueue( `ENQUEUE_EVVBAKE` ) ).
  ENDMETHOD.

  METHOD dequeue_from_lower.
    cl_abap_unit_assert=>assert_equals(
        exp = `DEQUEUE_EVVBAKE`
        act = zabaputil_cl_util_util_context=>lock_get_dequeue_by_enqueue( `enqueue_evvbake` ) ).
  ENDMETHOD.

  METHOD dequeue_already_dequeue.
    cl_abap_unit_assert=>assert_equals(
        exp = `DEQUEUE_EVVBAKE`
        act = zabaputil_cl_util_util_context=>lock_get_dequeue_by_enqueue( `DEQUEUE_EVVBAKE` ) ).
  ENDMETHOD.

  METHOD dequeue_short_name.
    cl_abap_unit_assert=>assert_equals(
        exp = `DEQUEUE_EMARA`
        act = zabaputil_cl_util_util_context=>lock_get_dequeue_by_enqueue( `ENQUEUE_EMARA` ) ).
  ENDMETHOD.

ENDCLASS.


"! ================================================================
"! CALENDAR OPERATIONS
"! ================================================================
CLASS ltcl_calendar_ops DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.

    METHODS weekday_monday                 FOR TESTING.
    METHODS weekday_sunday                 FOR TESTING.
    METHODS weekday_wednesday              FOR TESTING.
    METHODS weekday_saturday               FOR TESTING.
    METHODS is_weekend_saturday            FOR TESTING.
    METHODS is_weekend_sunday              FOR TESTING.
    METHODS is_weekend_friday              FOR TESTING.
    METHODS add_workdays_skip_weekend      FOR TESTING.
    METHODS add_workdays_mid_week          FOR TESTING.
    METHODS add_workdays_zero              FOR TESTING.
    METHODS count_workdays_full_week       FOR TESTING.
    METHODS count_workdays_same_day        FOR TESTING.
    METHODS count_workdays_invalid_date    FOR TESTING.
    METHODS count_workdays_backwards       FOR TESTING.

ENDCLASS.

CLASS ltcl_calendar_ops IMPLEMENTATION.

  METHOD weekday_monday.
    DATA temp150 TYPE d.
    temp150 = `20240101`.
    cl_abap_unit_assert=>assert_equals( exp = 1
        act = zabaputil_cl_util_util_context=>cal_get_weekday( temp150 ) ).
  ENDMETHOD.

  METHOD weekday_sunday.
    DATA temp151 TYPE d.
    temp151 = `20240107`.
    cl_abap_unit_assert=>assert_equals( exp = 7
        act = zabaputil_cl_util_util_context=>cal_get_weekday( temp151 ) ).
  ENDMETHOD.

  METHOD weekday_wednesday.
    DATA temp152 TYPE d.
    temp152 = `20240103`.
    cl_abap_unit_assert=>assert_equals( exp = 3
        act = zabaputil_cl_util_util_context=>cal_get_weekday( temp152 ) ).
  ENDMETHOD.

  METHOD weekday_saturday.
    DATA temp153 TYPE d.
    temp153 = `20240106`.
    cl_abap_unit_assert=>assert_equals( exp = 6
        act = zabaputil_cl_util_util_context=>cal_get_weekday( temp153 ) ).
  ENDMETHOD.

  METHOD is_weekend_saturday.
    DATA temp154 TYPE d.
    temp154 = `20240106`.
    cl_abap_unit_assert=>assert_true(
        zabaputil_cl_util_util_context=>cal_is_weekend( temp154 ) ).
  ENDMETHOD.

  METHOD is_weekend_sunday.
    DATA temp155 TYPE d.
    temp155 = `20240107`.
    cl_abap_unit_assert=>assert_true(
        zabaputil_cl_util_util_context=>cal_is_weekend( temp155 ) ).
  ENDMETHOD.

  METHOD is_weekend_friday.
    DATA temp156 TYPE d.
    temp156 = `20240105`.
    cl_abap_unit_assert=>assert_false(
        zabaputil_cl_util_util_context=>cal_is_weekend( temp156 ) ).
  ENDMETHOD.

  METHOD add_workdays_skip_weekend.
    DATA temp157 TYPE d.
    DATA temp8 TYPE d.
    temp157 = `20240318`.
    temp8 = `20240315`.
    cl_abap_unit_assert=>assert_equals(
        exp = temp157
        act = zabaputil_cl_util_util_context=>cal_add_workdays( date = temp8 days = 1 ) ).
  ENDMETHOD.

  METHOD add_workdays_mid_week.
    DATA temp158 TYPE d.
    DATA temp9 TYPE d.
    temp158 = `20240104`.
    temp9 = `20240102`.
    cl_abap_unit_assert=>assert_equals(
        exp = temp158
        act = zabaputil_cl_util_util_context=>cal_add_workdays( date = temp9 days = 2 ) ).
  ENDMETHOD.

  METHOD add_workdays_zero.
    DATA temp159 TYPE d.
    DATA temp10 TYPE d.
    temp159 = `20240315`.
    temp10 = `20240315`.
    cl_abap_unit_assert=>assert_equals(
        exp = temp159
        act = zabaputil_cl_util_util_context=>cal_add_workdays( date = temp10 days = 0 ) ).
  ENDMETHOD.

  METHOD count_workdays_full_week.
    DATA temp160 TYPE d.
    DATA temp11 TYPE d.
    temp160 = `20240101`.
    temp11 = `20240108`.
    cl_abap_unit_assert=>assert_equals(
        exp = 5
        act = zabaputil_cl_util_util_context=>cal_count_workdays( date_from = temp160
                                                      date_to   = temp11 ) ).
  ENDMETHOD.

  METHOD count_workdays_invalid_date.
    " 30 February: the loop never met it and ran forever - a variable, so
    " the syntax check does not reject the literal
    DATA lv_invalid TYPE string.
        DATA temp161 TYPE d.
        DATA temp12 TYPE d.
        DATA temp162 TYPE d.
        DATA temp13 TYPE d.
    lv_invalid = `20240230`.
    TRY.
        temp161 = `20240101`.
        temp12 = lv_invalid.
        zabaputil_cl_util_util_context=>cal_count_workdays( date_from = temp161
                                                       date_to   = temp12 ).
        cl_abap_unit_assert=>fail( `invalid date - must raise` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
    TRY.
        CLEAR temp162.
        temp13 = `20240101`.
        zabaputil_cl_util_util_context=>cal_count_workdays( date_from = temp13
                                                       date_to   = temp162 ).
        cl_abap_unit_assert=>fail( `initial date - must raise` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
  ENDMETHOD.

  METHOD count_workdays_backwards.
    DATA temp163 TYPE d.
    DATA temp14 TYPE d.
    temp163 = `20240108`.
    temp14 = `20240101`.
    cl_abap_unit_assert=>assert_equals(
        exp = 5
        act = zabaputil_cl_util_util_context=>cal_count_workdays( date_from = temp163
                                                             date_to   = temp14 ) ).
  ENDMETHOD.

  METHOD count_workdays_same_day.
    DATA temp164 TYPE d.
    DATA temp15 TYPE d.
    temp164 = `20240101`.
    temp15 = `20240101`.
    cl_abap_unit_assert=>assert_equals(
        exp = 0
        act = zabaputil_cl_util_util_context=>cal_count_workdays( date_from = temp164
                                                      date_to   = temp15 ) ).
  ENDMETHOD.

ENDCLASS.


"! ================================================================
"! ZIP OPERATIONS
"! ================================================================
CLASS ltcl_zip_ops DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.

    METHODS pack_basic                     FOR TESTING.
    METHODS pack_empty                     FOR TESTING.
    METHODS roundtrip                      FOR TESTING.
    METHODS unpack_no_archive              FOR TESTING.
    METHODS one_file_at_a_time             FOR TESTING.

ENDCLASS.

CLASS ltcl_zip_ops IMPLEMENTATION.

  METHOD one_file_at_a_time.
    DATA lo_probe TYPE REF TO object.
    DATA temp165 TYPE zabaputil_cl_util_util_context=>ty_t_zip_file.
    DATA temp166 LIKE LINE OF temp165.
    DATA temp16 TYPE xstring.
    DATA temp17 TYPE xstring.
    DATA lv_zip TYPE xstring.
    DATA lo_zip TYPE REF TO object.
    DATA temp167 TYPE string_table.
    DATA temp169 TYPE xstring.
        DATA temp170 TYPE xstring.
    TRY.
        CREATE OBJECT lo_probe TYPE ('CL_ABAP_ZIP').
      CATCH cx_root.
        RETURN.
    ENDTRY.

    CLEAR temp165.
    temp166-name = `a.txt`.
    temp16 = `41`.
    temp166-content = temp16.
    INSERT temp166 INTO TABLE temp165.
    temp166-name = `dir/b.txt`.
    temp17 = `4242`.
    temp166-content = temp17.
    INSERT temp166 INTO TABLE temp165.
    lv_zip = zabaputil_cl_util_util_context=>zip_pack( temp165 ).
    lo_zip = zabaputil_cl_util_util_context=>zip_load( lv_zip ).
    CLEAR temp167.
    INSERT `a.txt` INTO TABLE temp167.
    INSERT `dir/b.txt` INTO TABLE temp167.
    cl_abap_unit_assert=>assert_equals( exp = temp167
                                        act = zabaputil_cl_util_util_context=>zip_names( lo_zip ) ).
    temp169 = `4242`.
    cl_abap_unit_assert=>assert_equals( exp = temp169
                                        act = zabaputil_cl_util_util_context=>zip_get( zip  = lo_zip
                                                                                  name = `dir/b.txt` ) ).
    TRY.
        zabaputil_cl_util_util_context=>zip_get( zip  = lo_zip
                                            name = `c.txt` ).
        cl_abap_unit_assert=>fail( `a file the archive does not have has to raise` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
    TRY.
        temp170 = `48656C6C6F`.
        zabaputil_cl_util_util_context=>zip_load( temp170 ).
        cl_abap_unit_assert=>fail( `data that is no archive has to raise` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
  ENDMETHOD.

  METHOD unpack_no_archive.
    DATA lo_probe TYPE REF TO object.
        DATA temp171 TYPE xstring.
    TRY.
        CREATE OBJECT lo_probe TYPE ('CL_ABAP_ZIP').
      CATCH cx_root.
        RETURN.
    ENDTRY.

    " bytes that are no archive raise the one exception of this
    " repository - the ZIP class reports them with a classic exception,
    " which nobody took: a dump
    TRY.
        temp171 = `48656C6C6F2C20776F726C6421`.
        zabaputil_cl_util_util_context=>zip_unpack( temp171 ).
        cl_abap_unit_assert=>fail( `data that is no archive has to raise` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
  ENDMETHOD.

  METHOD pack_basic.
    DATA lo_probe TYPE REF TO object.
    DATA temp172 TYPE zabaputil_cl_util_util_context=>ty_t_zip_file.
    DATA temp173 LIKE LINE OF temp172.
    DATA temp18 TYPE xstring.
    DATA lt_files LIKE temp172.
    DATA lv_archive TYPE xstring.
    TRY.
        CREATE OBJECT lo_probe TYPE ('CL_ABAP_ZIP').
      CATCH cx_root.
        RETURN.
    ENDTRY.

    CLEAR temp172.
    temp173-name = `test.txt`.
    temp18 = `48656C6C6F`.
    temp173-content = temp18.
    INSERT temp173 INTO TABLE temp172.
    lt_files = temp172.
    lv_archive = zabaputil_cl_util_util_context=>zip_pack( lt_files ).
    cl_abap_unit_assert=>assert_not_initial( lv_archive ).
  ENDMETHOD.

  METHOD pack_empty.
    DATA lo_probe TYPE REF TO object.
    DATA temp174 TYPE zabaputil_cl_util_util_context=>ty_t_zip_file.
    DATA lt_files LIKE temp174.
    DATA lv_archive TYPE xstring.
    TRY.
        CREATE OBJECT lo_probe TYPE ('CL_ABAP_ZIP').
      CATCH cx_root.
        RETURN.
    ENDTRY.

    CLEAR temp174.
    lt_files = temp174.
    lv_archive = zabaputil_cl_util_util_context=>zip_pack( lt_files ).
    cl_abap_unit_assert=>assert_not_initial( lv_archive ).
  ENDMETHOD.

  METHOD roundtrip.
    DATA lo_probe TYPE REF TO object.
    DATA temp175 TYPE zabaputil_cl_util_util_context=>ty_t_zip_file.
    DATA temp176 LIKE LINE OF temp175.
    DATA temp19 TYPE xstring.
    DATA temp20 TYPE xstring.
    DATA lt_in LIKE temp175.
    DATA lv_archive TYPE xstring.
    DATA lt_out TYPE zabaputil_cl_util_util_context=>ty_t_zip_file.
    DATA ls_in LIKE LINE OF lt_in.
      DATA temp177 TYPE zabaputil_cl_util_util_context=>ty_s_zip_file.
      DATA temp178 TYPE zabaputil_cl_util_util_context=>ty_s_zip_file.
      DATA ls_out LIKE temp177.
    TRY.
        CREATE OBJECT lo_probe TYPE ('CL_ABAP_ZIP').
      CATCH cx_root.
        RETURN.
    ENDTRY.

    CLEAR temp175.
    temp176-name = `a.txt`.
    temp19 = `414141`.
    temp176-content = temp19.
    INSERT temp176 INTO TABLE temp175.
    temp176-name = `b.txt`.
    temp20 = `424242`.
    temp176-content = temp20.
    INSERT temp176 INTO TABLE temp175.
    lt_in = temp175.

    lv_archive = zabaputil_cl_util_util_context=>zip_pack( lt_in ).
    lt_out = zabaputil_cl_util_util_context=>zip_unpack( lv_archive ).

    cl_abap_unit_assert=>assert_equals( exp = 2 act = lines( lt_out ) ).

    LOOP AT lt_in INTO ls_in.
      CLEAR temp177.
      READ TABLE lt_out INTO temp178 WITH KEY name = ls_in-name.
      IF sy-subrc = 0.
        temp177 = temp178.
      ENDIF.
      ls_out = temp177.
      cl_abap_unit_assert=>assert_equals( exp = ls_in-content act = ls_out-content ).
    ENDLOOP.
  ENDMETHOD.

ENDCLASS.


"! ================================================================
"! DEFLATE / ZLIB / ADLER-32 / CODE POINTS
"! ================================================================
CLASS ltcl_gzip_ops DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.

    METHODS gzip_roundtrip                 FOR TESTING.
    METHODS gzip_shrinks                   FOR TESTING.
    METHODS zlib_roundtrip                 FOR TESTING.
    METHODS zlib_header_and_checksum       FOR TESTING.
    METHODS zlib_decompress_foreign        FOR TESTING.
    METHODS zlib_decompress_no_stream      FOR TESTING.
    METHODS adler32_known                  FOR TESTING.
    METHODS adler32_empty                  FOR TESTING.
    METHODS adler32_long                   FOR TESTING.
    METHODS codepoints_ascii               FOR TESTING.
    METHODS codepoints_multibyte           FOR TESTING.
    METHODS codepoints_empty               FOR TESTING.

    METHODS has_gzip
      RETURNING
        VALUE(result) TYPE abap_bool.

ENDCLASS.

CLASS ltcl_gzip_ops IMPLEMENTATION.

  METHOD has_gzip.
        DATA temp179 TYPE xstring.
    TRY.
        temp179 = `00`.
        zabaputil_cl_util_util_context=>gzip_compress( temp179 ).
        result = abap_true.
      CATCH cx_root.
        result = abap_false.
    ENDTRY.
  ENDMETHOD.

  METHOD gzip_roundtrip.
    DATA temp180 TYPE xstring.
    DATA lv_in LIKE temp180.
    DATA lv_packed TYPE xstring.
    IF has_gzip( ) = abap_false.
      RETURN.
    ENDIF.

    temp180 = `48656C6C6F2C2048656C6C6F2C2048656C6C6F21`.
    lv_in = temp180.
    lv_packed = zabaputil_cl_util_util_context=>gzip_compress( lv_in ).
    cl_abap_unit_assert=>assert_not_initial( lv_packed ).
    cl_abap_unit_assert=>assert_equals( exp = lv_in
                                        act = zabaputil_cl_util_util_context=>gzip_decompress( lv_packed ) ).
  ENDMETHOD.

  METHOD gzip_shrinks.
    DATA lv_hex TYPE string.
    DATA temp181 TYPE xstring.
    DATA lv_in LIKE temp181.
    DATA lv_packed TYPE xstring.
    DATA temp6 TYPE xsdboolean.
    IF has_gzip( ) = abap_false.
      RETURN.
    ENDIF.

    DO 500 TIMES.
      lv_hex = lv_hex && `41424344`.
    ENDDO.
    temp181 = lv_hex.
    lv_in = temp181.
    lv_packed = zabaputil_cl_util_util_context=>gzip_compress( lv_in ).
    temp6 = boolc( xstrlen( lv_packed ) < 200 ).
    cl_abap_unit_assert=>assert_true( temp6 ).
  ENDMETHOD.

  METHOD zlib_roundtrip.
    DATA temp182 TYPE xstring.
    DATA lv_in LIKE temp182.
    DATA lv_packed TYPE xstring.
    IF has_gzip( ) = abap_false.
      RETURN.
    ENDIF.

    temp182 = `000102030405060708090A0B0C0D0E0FFFFEFDFC`.
    lv_in = temp182.
    lv_packed = zabaputil_cl_util_util_context=>zlib_compress( lv_in ).
    cl_abap_unit_assert=>assert_equals( exp = lv_in
                                        act = zabaputil_cl_util_util_context=>zlib_decompress( lv_packed ) ).
  ENDMETHOD.

  METHOD zlib_header_and_checksum.
    DATA temp183 TYPE xstring.
    DATA lv_packed TYPE xstring.
    DATA lv_len TYPE i.
    DATA lv_off TYPE i.
    DATA lv_head TYPE xstring.
    DATA lv_tail TYPE xstring.
    DATA temp184 TYPE xstring.
    DATA temp185 TYPE xstring.
    IF has_gzip( ) = abap_false.
      RETURN.
    ENDIF.

    " `Wikipedia` in ASCII, Adler-32 11E60398
    temp183 = `57696B697065646961`.
    lv_packed = zabaputil_cl_util_util_context=>zlib_compress( temp183 ).
    lv_len = xstrlen( lv_packed ).
    lv_off = lv_len - 4.
    lv_head = lv_packed(2).
    lv_tail = lv_packed+lv_off(4).
    temp184 = `789C`.
    cl_abap_unit_assert=>assert_equals( exp = temp184
                                        act = lv_head ).
    temp185 = `11E60398`.
    cl_abap_unit_assert=>assert_equals( exp = temp185
                                        act = lv_tail ).
  ENDMETHOD.

  METHOD zlib_decompress_foreign.
    DATA temp186 TYPE xstring.
    DATA lv_packed LIKE temp186.
    DATA temp187 TYPE xstring.
    IF has_gzip( ) = abap_false.
      RETURN.
    ENDIF.

    " `hello hello hello hello`, packed by another implementation with the
    " best compression - the header is 78 DA there, not 78 9C
    temp186 = `78DACB48CDC9C957C8402701680308B1`.
    lv_packed = temp186.
    temp187 = `68656C6C6F2068656C6C6F2068656C6C6F2068656C6C6F`.
    cl_abap_unit_assert=>assert_equals(
        exp = temp187
        act = zabaputil_cl_util_util_context=>zlib_decompress( lv_packed ) ).
  ENDMETHOD.

  METHOD zlib_decompress_no_stream.
        DATA temp188 TYPE xstring.
        DATA temp189 TYPE xstring.
    TRY.
        temp188 = `0102030405060708`.
        zabaputil_cl_util_util_context=>zlib_decompress( temp188 ).
        cl_abap_unit_assert=>fail( ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.

    TRY.
        temp189 = `789C`.
        zabaputil_cl_util_util_context=>zlib_decompress( temp189 ).
        cl_abap_unit_assert=>fail( ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
  ENDMETHOD.

  METHOD adler32_known.
    DATA temp190 TYPE xstring.
    DATA temp21 TYPE xstring.
    temp190 = `11E60398`.
    temp21 = `57696B697065646961`.
    cl_abap_unit_assert=>assert_equals(
        exp = temp190
        act = zabaputil_cl_util_util_context=>hash_adler32( temp21 ) ).
  ENDMETHOD.

  METHOD adler32_empty.
    DATA lv_empty TYPE xstring.
    DATA temp191 TYPE xstring.
    temp191 = `00000001`.
    cl_abap_unit_assert=>assert_equals( exp = temp191
                                        act = zabaputil_cl_util_util_context=>hash_adler32( lv_empty ) ).
  ENDMETHOD.

  METHOD adler32_long.
    " 5000 bytes FF, past the deferred modulo - the value another
    " implementation computes for them
    DATA lv_hex TYPE string.
    DATA temp192 TYPE xstring.
    DATA temp22 TYPE xstring.
    DO 5000 TIMES.
      lv_hex = lv_hex && `FF`.
    ENDDO.
    temp192 = `54B27596`.
    temp22 = lv_hex.
    cl_abap_unit_assert=>assert_equals( exp = temp192
                                        act = zabaputil_cl_util_util_context=>hash_adler32( temp22 ) ).
  ENDMETHOD.

  METHOD codepoints_ascii.
    DATA lt_cp TYPE zabaputil_cl_util_util_context=>ty_t_codepoint.
    FIELD-SYMBOLS <temp193> LIKE LINE OF lt_cp.
    DATA temp194 LIKE sy-tabix.
    FIELD-SYMBOLS <temp195> LIKE LINE OF lt_cp.
    DATA temp196 LIKE sy-tabix.
    FIELD-SYMBOLS <temp197> LIKE LINE OF lt_cp.
    DATA temp198 LIKE sy-tabix.
    FIELD-SYMBOLS <temp199> LIKE LINE OF lt_cp.
    DATA temp200 LIKE sy-tabix.
    lt_cp = zabaputil_cl_util_util_context=>c_get_codepoints( `Az 0` ).
    cl_abap_unit_assert=>assert_equals( exp = 4 act = lines( lt_cp ) ).
    temp194 = sy-tabix.
    READ TABLE lt_cp INDEX 1 ASSIGNING <temp193>.
    sy-tabix = temp194.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = 65 act = <temp193> ).
    temp196 = sy-tabix.
    READ TABLE lt_cp INDEX 2 ASSIGNING <temp195>.
    sy-tabix = temp196.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = 122 act = <temp195> ).
    temp198 = sy-tabix.
    READ TABLE lt_cp INDEX 3 ASSIGNING <temp197>.
    sy-tabix = temp198.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = 32 act = <temp197> ).
    temp200 = sy-tabix.
    READ TABLE lt_cp INDEX 4 ASSIGNING <temp199>.
    sy-tabix = temp200.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = 48 act = <temp199> ).
  ENDMETHOD.

  METHOD codepoints_multibyte.
    " a-umlaut (C3 A4), the euro sign (E2 82 AC) and U+1F600 (F0 9F 98 80)
    DATA temp201 TYPE xstring.
    DATA lv_text TYPE string.
    DATA lt_cp TYPE zabaputil_cl_util_util_context=>ty_t_codepoint.
    FIELD-SYMBOLS <temp202> LIKE LINE OF lt_cp.
    DATA temp203 LIKE sy-tabix.
    FIELD-SYMBOLS <temp204> LIKE LINE OF lt_cp.
    DATA temp205 LIKE sy-tabix.
    FIELD-SYMBOLS <temp206> LIKE LINE OF lt_cp.
    DATA temp207 LIKE sy-tabix.
    temp201 = `C3A4E282ACF09F9880`.
    lv_text = zabaputil_cl_util_util_context=>conv_get_string_by_xstring(
                        temp201 ).
    lt_cp = zabaputil_cl_util_util_context=>c_get_codepoints( lv_text ).
    cl_abap_unit_assert=>assert_equals( exp = 3 act = lines( lt_cp ) ).
    temp203 = sy-tabix.
    READ TABLE lt_cp INDEX 1 ASSIGNING <temp202>.
    sy-tabix = temp203.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = 228 act = <temp202> ).
    temp205 = sy-tabix.
    READ TABLE lt_cp INDEX 2 ASSIGNING <temp204>.
    sy-tabix = temp205.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = 8364 act = <temp204> ).
    temp207 = sy-tabix.
    READ TABLE lt_cp INDEX 3 ASSIGNING <temp206>.
    sy-tabix = temp207.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = 128512 act = <temp206> ).
  ENDMETHOD.

  METHOD codepoints_empty.
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>c_get_codepoints( `` ) ).
  ENDMETHOD.

ENDCLASS.


"! ================================================================
"! RTTI / TABLE DESCRIPTION
"! ================================================================
CLASS ltcl_rtti_ext DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.

    " The on-prem RTTI path needs the DDIC type DFIES and table DD02T,
    " neither exists in the JS transpiler runtime - probe and skip there
    METHODS check_dfies_available
      RETURNING
        VALUE(result) TYPE abap_bool.

    METHODS dfies_by_table_basic           FOR TESTING.
    METHODS dfies_by_table_has_fields      FOR TESTING.
    METHODS table_descr_basic              FOR TESTING.
    METHODS dfies_by_rollname_basic        FOR TESTING.
    METHODS tab_by_comps                   FOR TESTING.
    METHODS table_buffer_reset_no_raise    FOR TESTING.
    METHODS type_exists                    FOR TESTING.
    METHODS type_nodes_by_name             FOR TESTING.
    METHODS data_by_nodes                  FOR TESTING.
    METHODS dfies_by_rollname_unknown      FOR TESTING.
    METHODS data_element_text_types        FOR TESTING.

ENDCLASS.

CLASS ltcl_rtti_ext IMPLEMENTATION.

  METHOD check_dfies_available.
    DATA lo_descr TYPE REF TO cl_abap_typedescr.
    DATA temp7 TYPE xsdboolean.
    cl_abap_typedescr=>describe_by_name(
      EXPORTING
        p_name         = `DFIES`
      RECEIVING
        p_descr_ref    = lo_descr
      EXCEPTIONS
        type_not_found = 1
        OTHERS         = 2 ).
    temp7 = boolc( sy-subrc = 0 ).
    result = temp7.
  ENDMETHOD.

  METHOD dfies_by_table_basic.
    DATA lt_result TYPE zabaputil_cl_util_util_context=>ty_t_dfies.
    IF check_dfies_available( ) = abap_false.
      RETURN.
    ENDIF.
    lt_result = zabaputil_cl_util_util_context=>rtti_get_t_dfies_by_table_name( `ZABAPUTIL_T_91` ).
    cl_abap_unit_assert=>assert_not_initial( lt_result ).
  ENDMETHOD.

  METHOD dfies_by_table_has_fields.
    DATA lt_result TYPE zabaputil_cl_util_util_context=>ty_t_dfies.
    DATA lv_found LIKE abap_false.
    DATA ls_dfies LIKE LINE OF lt_result.
    IF check_dfies_available( ) = abap_false.
      RETURN.
    ENDIF.
    lt_result = zabaputil_cl_util_util_context=>rtti_get_t_dfies_by_table_name( `ZABAPUTIL_T_91` ).
    lv_found = abap_false.
    LOOP AT lt_result INTO ls_dfies.
      IF ls_dfies-fieldname = `ID`.
        lv_found = abap_true.
        EXIT.
      ENDIF.
    ENDLOOP.
    cl_abap_unit_assert=>assert_true( lv_found ).
  ENDMETHOD.

  METHOD table_buffer_reset_no_raise.
    " no table of that name, or no SBUF_GENERIC_RESET (ABAP Cloud, the JS
    " runtime): nothing happens, and nothing reaches the caller
    zabaputil_cl_util_util_context=>db_reset_table_buffer( `ZZ_NO_SUCH_TABLE_AT_ALL` ).
    cl_abap_unit_assert=>assert_true( abap_true ).
  ENDMETHOD.

  METHOD tab_by_comps.
    DATA lv_id   TYPE string.
    DATA lv_qty  TYPE i.
    FIELD-SYMBOLS <tab> TYPE STANDARD TABLE.
    DATA temp208 TYPE abap_component_tab.
    DATA temp209 LIKE LINE OF temp208.
    DATA temp23 TYPE REF TO cl_abap_datadescr.
    DATA temp24 TYPE REF TO cl_abap_datadescr.
    DATA lr_tab TYPE REF TO data.
    FIELD-SYMBOLS <row> TYPE any.
    FIELD-SYMBOLS <qty> TYPE any.
    CLEAR temp208.
    temp209-name = `ID`.
    temp23 ?= cl_abap_datadescr=>describe_by_data( lv_id ).
    temp209-type = temp23.
    INSERT temp209 INTO TABLE temp208.
    temp209-name = `QTY`.
    temp24 ?= cl_abap_datadescr=>describe_by_data( lv_qty ).
    temp209-type = temp24.
    INSERT temp209 INTO TABLE temp208.
    lr_tab = zabaputil_cl_util_util_context=>rtti_create_tab_by_comps( temp208 ).
    cl_abap_unit_assert=>assert_bound( lr_tab ).
    ASSIGN lr_tab->* TO <tab>.
    cl_abap_unit_assert=>assert_initial( <tab> ).
    INSERT INITIAL LINE INTO TABLE <tab> ASSIGNING <row>.
    ASSIGN COMPONENT `QTY` OF STRUCTURE <row> TO <qty>.
    cl_abap_unit_assert=>assert_subrc( ).
    <qty> = 7.
    cl_abap_unit_assert=>assert_equals( exp = 1 act = lines( <tab> ) ).
  ENDMETHOD.

  METHOD type_exists.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>rtti_check_type_exists( `STRING` ) ).
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>rtti_check_type_exists( `ZABAPUTIL_CL_UTIL_UTIL_CONTEXT` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>rtti_check_type_exists( `ZZ_NO_SUCH_TYPE_AT_ALL` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>rtti_check_type_exists( `` ) ).
  ENDMETHOD.

  METHOD type_nodes_by_name.
    " a table of the dictionary: a structure of fields of characters
    DATA lt_node TYPE zabaputil_cl_util_util_context=>ty_t_type_node.
    FIELD-SYMBOLS <temp210> LIKE LINE OF lt_node.
    DATA temp211 LIKE sy-tabix.
    FIELD-SYMBOLS <temp212> LIKE LINE OF lt_node.
    DATA temp213 LIKE sy-tabix.
    DATA temp8 TYPE xsdboolean.
    DATA temp1 LIKE sy-subrc.
    DATA temp2 LIKE sy-subrc.
    DATA temp3 LIKE sy-tabix.
    DATA ls_id LIKE LINE OF lt_node.
    FIELD-SYMBOLS <temp25> LIKE LINE OF lt_node.
    DATA temp26 LIKE sy-tabix.
    FIELD-SYMBOLS <temp214> LIKE LINE OF lt_node.
    DATA temp215 LIKE sy-tabix.
    lt_node = zabaputil_cl_util_util_context=>rtti_get_t_type_node_by_name( `zabaputil_t_91` ).
    cl_abap_unit_assert=>assert_not_initial( lt_node ).
    temp211 = sy-tabix.
    READ TABLE lt_node INDEX 1 ASSIGNING <temp210>.
    sy-tabix = temp211.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `S` act = <temp210>-kind ).
    temp213 = sy-tabix.
    READ TABLE lt_node INDEX 1 ASSIGNING <temp212>.
    sy-tabix = temp213.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = 0 act = <temp212>-parent ).
    temp2 = sy-subrc.
    temp3 = sy-tabix.
    READ TABLE lt_node WITH KEY name = `ID` TRANSPORTING NO FIELDS.
    temp1 = sy-subrc.
    sy-subrc = temp2.
    sy-tabix = temp3.
    temp8 = boolc( temp1 = 0 ).
    cl_abap_unit_assert=>assert_true( temp8 ).
    temp26 = sy-tabix.
    READ TABLE lt_node WITH KEY name = `ID` ASSIGNING <temp25>.
    sy-tabix = temp26.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    ls_id = <temp25>.
    cl_abap_unit_assert=>assert_equals( exp = 1 act = ls_id-parent ).
    cl_abap_unit_assert=>assert_equals( exp = `E` act = ls_id-kind ).
    cl_abap_unit_assert=>assert_equals( exp = `C` act = ls_id-type ).
    cl_abap_unit_assert=>assert_equals( exp = 32 act = ls_id-length ).
    " an elementary type of the language
    lt_node = zabaputil_cl_util_util_context=>rtti_get_t_type_node_by_name( `STRING` ).
    cl_abap_unit_assert=>assert_equals( exp = 1 act = lines( lt_node ) ).
    temp215 = sy-tabix.
    READ TABLE lt_node INDEX 1 ASSIGNING <temp214>.
    sy-tabix = temp215.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `STRING` act = <temp214>-type ).
    " no data type, and no type at all
    cl_abap_unit_assert=>assert_initial(
        zabaputil_cl_util_util_context=>rtti_get_t_type_node_by_name( `ZABAPUTIL_CL_UTIL_UTIL_CONTEXT` ) ).
    cl_abap_unit_assert=>assert_initial(
        zabaputil_cl_util_util_context=>rtti_get_t_type_node_by_name( `ZZ_NO_SUCH_TYPE_AT_ALL` ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>rtti_get_t_type_node_by_name( `` ) ).
  ENDMETHOD.

  METHOD data_by_nodes.
    FIELD-SYMBOLS <data>  TYPE any.
    FIELD-SYMBOLS <rows>  TYPE STANDARD TABLE.
    FIELD-SYMBOLS <field> TYPE any.

    " a structure: a number text, an amount, a table of rows of two
    " components, a structure without components
    DATA temp216 TYPE zabaputil_cl_util_util_context=>ty_t_type_node.
    DATA temp217 LIKE LINE OF temp216.
    DATA lr_data TYPE REF TO data.
    FIELD-SYMBOLS <row> TYPE any.
    DATA temp218 TYPE zabaputil_cl_util_util_context=>ty_t_type_node.
    CLEAR temp216.
    CLEAR temp217.
    temp217-id = 1.
    temp217-parent = 0.
    temp217-kind = `S`.
    INSERT temp217 INTO TABLE temp216.
    CLEAR temp217.
    temp217-id = 2.
    temp217-parent = 1.
    temp217-kind = `E`.
    temp217-name = `VBELN`.
    temp217-type = `N`.
    temp217-length = 10.
    INSERT temp217 INTO TABLE temp216.
    CLEAR temp217.
    temp217-id = 3.
    temp217-parent = 1.
    temp217-kind = `E`.
    temp217-name = `AMOUNT`.
    temp217-type = `P`.
    temp217-length = 8.
    temp217-decimals = 2.
    INSERT temp217 INTO TABLE temp216.
    CLEAR temp217.
    temp217-id = 4.
    temp217-parent = 1.
    temp217-kind = `T`.
    temp217-name = `T_ITEMS`.
    INSERT temp217 INTO TABLE temp216.
    CLEAR temp217.
    temp217-id = 5.
    temp217-parent = 4.
    temp217-kind = `S`.
    INSERT temp217 INTO TABLE temp216.
    CLEAR temp217.
    temp217-id = 6.
    temp217-parent = 5.
    temp217-kind = `E`.
    temp217-name = `POS`.
    temp217-type = `I`.
    INSERT temp217 INTO TABLE temp216.
    CLEAR temp217.
    temp217-id = 7.
    temp217-parent = 5.
    temp217-kind = `E`.
    temp217-name = `TEXT`.
    temp217-type = `STRING`.
    INSERT temp217 INTO TABLE temp216.
    CLEAR temp217.
    temp217-id = 8.
    temp217-parent = 1.
    temp217-kind = `S`.
    temp217-name = `EMPTY`.
    INSERT temp217 INTO TABLE temp216.
    CLEAR temp217.
    temp217-id = 9.
    temp217-parent = 1.
    temp217-kind = `D`.
    temp217-name = `NOWHERE`.
    temp217-type = `ZZ_NO_SUCH_TYPE_AT_ALL`.
    INSERT temp217 INTO TABLE temp216.
    lr_data = zabaputil_cl_util_util_context=>rtti_create_data_by_nodes( temp216 ).
    cl_abap_unit_assert=>assert_bound( lr_data ).
    ASSIGN lr_data->* TO <data>.

    ASSIGN COMPONENT `VBELN` OF STRUCTURE <data> TO <field>.
    cl_abap_unit_assert=>assert_subrc( ).
    <field> = 42.
    cl_abap_unit_assert=>assert_equals( exp = `0000000042` act = |{ <field> }| ).

    ASSIGN COMPONENT `AMOUNT` OF STRUCTURE <data> TO <field>.
    <field> = '12.345'.
    cl_abap_unit_assert=>assert_equals( exp = `12.35` act = |{ <field> }| ).

    ASSIGN COMPONENT `T_ITEMS` OF STRUCTURE <data> TO <rows>.
    cl_abap_unit_assert=>assert_subrc( ).
    INSERT INITIAL LINE INTO TABLE <rows> ASSIGNING <row>.
    ASSIGN COMPONENT `TEXT` OF STRUCTURE <row> TO <field>.
    cl_abap_unit_assert=>assert_subrc( ).

    " what cannot be made is a text
    ASSIGN COMPONENT `EMPTY` OF STRUCTURE <data> TO <field>.
    <field> = `a text`.
    cl_abap_unit_assert=>assert_equals( exp = `a text` act = <field> ).
    ASSIGN COMPONENT `NOWHERE` OF STRUCTURE <data> TO <field>.
    <field> = `a text`.
    cl_abap_unit_assert=>assert_equals( exp = `a text` act = <field> ).

    " no type, no data
    CLEAR temp218.
    cl_abap_unit_assert=>assert_not_bound( zabaputil_cl_util_util_context=>rtti_create_data_by_nodes( temp218 ) ).
  ENDMETHOD.

  METHOD dfies_by_rollname_basic.
    DATA lo_descr TYPE REF TO cl_abap_typedescr.
    DATA ls_result TYPE zabaputil_cl_util_util_context=>ty_s_dfies.
    DATA temp219 TYPE string.
    IF check_dfies_available( ) = abap_false.
      RETURN.
    ENDIF.
    " the JS runtime knows DFIES but not every DDIC data element
    cl_abap_typedescr=>describe_by_name( EXPORTING  p_name         = `MANDT`
                                         RECEIVING  p_descr_ref    = lo_descr
                                         EXCEPTIONS type_not_found = 1
                                                    OTHERS         = 2 ).
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.
    ls_result = zabaputil_cl_util_util_context=>rtti_get_s_dfies_by_rollname( `MANDT` ).
    " rollname and inttype hold on every runtime - DATATYPE and LENG do
    " not: the JS runtime reports MANDT as CHAR of 6 bytes, a system as CLNT 3
    temp219 = ls_result-rollname.
    cl_abap_unit_assert=>assert_equals( exp = `MANDT`
                                        act = condense( temp219 ) ).
    cl_abap_unit_assert=>assert_equals( exp = `C`
                                        act = ls_result-inttype ).
  ENDMETHOD.

  METHOD dfies_by_rollname_unknown.
    " no data element of that name - empty, not an exception; also the
    " answer on ABAP Cloud and in the JS runtime, which have no DFIES
    DATA ls_result TYPE zabaputil_cl_util_util_context=>ty_s_dfies.
    ls_result = zabaputil_cl_util_util_context=>rtti_get_s_dfies_by_rollname( `ZZ_NO_SUCH_DATA_ELEMENT` ).
    cl_abap_unit_assert=>assert_initial( ls_result ).
  ENDMETHOD.

  METHOD data_element_text_types.
    " each type picks its field of rtti_get_data_element_texts - compared
    " against that method, so the test holds whatever the texts are
    DATA ls_texts TYPE zabaputil_cl_util_util_context=>ty_s_data_element_text.
    ls_texts = zabaputil_cl_util_util_context=>rtti_get_data_element_texts( `MANDT` ).
    cl_abap_unit_assert=>assert_equals(
        exp = ls_texts-header
        act = zabaputil_cl_util_util_context=>rtti_get_data_element_text( val = `MANDT` type = `H` ) ).
    cl_abap_unit_assert=>assert_equals(
        exp = ls_texts-medium
        act = zabaputil_cl_util_util_context=>rtti_get_data_element_text( val = `MANDT` type = `m` ) ).
    cl_abap_unit_assert=>assert_equals(
        exp = ls_texts-long
        act = zabaputil_cl_util_util_context=>rtti_get_data_element_text( val = `MANDT` type = `L` ) ).
    cl_abap_unit_assert=>assert_equals(
        exp = ls_texts-short
        act = zabaputil_cl_util_util_context=>rtti_get_data_element_text( `MANDT` ) ).
    cl_abap_unit_assert=>assert_equals(
        exp = ls_texts-short
        act = zabaputil_cl_util_util_context=>rtti_get_data_element_text( val = `MANDT` type = `X` ) ).
  ENDMETHOD.

  METHOD table_descr_basic.
    DATA lv_result TYPE string.
    IF check_dfies_available( ) = abap_false.
      RETURN.
    ENDIF.
    lv_result = zabaputil_cl_util_util_context=>rtti_get_table_desrc( `ZABAPUTIL_T_91` ).
    cl_abap_unit_assert=>assert_not_initial( lv_result ).
  ENDMETHOD.

ENDCLASS.


"! ================================================================
"! TRANSPORT REQUEST OPERATIONS
"! ================================================================
CLASS ltcl_transport_ops DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.

    METHODS get_user_requests              FOR TESTING.

ENDCLASS.

CLASS ltcl_transport_ops IMPLEMENTATION.

  METHOD get_user_requests.
    DATA lt_result TYPE zabaputil_cl_util_util_context=>ty_t_tr_request.
    lt_result = zabaputil_cl_util_util_context=>tr_get_user_requests( ) ##NEEDED.
  ENDMETHOD.

ENDCLASS.


"! ================================================================
"! TABLE OF STRINGS BY NAMES, TYPE KINDS
"! ================================================================
CLASS ltcl_tab_by_names DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.

    METHODS string_columns                 FOR TESTING.
    METHODS type_kinds                     FOR TESTING.

ENDCLASS.

CLASS ltcl_tab_by_names IMPLEMENTATION.

  METHOD string_columns.
    FIELD-SYMBOLS <tab> TYPE STANDARD TABLE.

    DATA temp220 TYPE string_table.
    DATA lr_tab TYPE REF TO data.
    FIELD-SYMBOLS <row> TYPE any.
    FIELD-SYMBOLS <text> TYPE any.
    CLEAR temp220.
    INSERT `ORDER_ID` INTO TABLE temp220.
    INSERT `TEXT` INTO TABLE temp220.
    lr_tab = zabaputil_cl_util_util_context=>rtti_create_tab_by_names(
                       temp220 ).
    ASSIGN lr_tab->* TO <tab>.
    cl_abap_unit_assert=>assert_initial( <tab> ).

    INSERT INITIAL LINE INTO TABLE <tab> ASSIGNING <row>.
    ASSIGN COMPONENT `TEXT` OF STRUCTURE <row> TO <text>.
    cl_abap_unit_assert=>assert_subrc( ).
    " a string: nothing of a long value is cut off
    <text> = repeat( val = `x`
                     occ = 500 ).
    cl_abap_unit_assert=>assert_equals( exp = 500
                                        act = strlen( <text> ) ).
    " two names, two components
    ASSIGN COMPONENT 3 OF STRUCTURE <row> TO <text>.
    cl_abap_unit_assert=>assert_subrc( exp = 4 ).
  ENDMETHOD.

  METHOD type_kinds.
    DATA lv_char   TYPE c LENGTH 3.
    DATA lv_numc   TYPE n LENGTH 3.
    DATA lv_string TYPE string.
    DATA lv_hex    TYPE x LENGTH 2.
    DATA lv_bytes  TYPE xstring.
    DATA lv_packed TYPE p LENGTH 8 DECIMALS 2.

    cl_abap_unit_assert=>assert_equals( exp = zabaputil_cl_util_util_context=>cv_typedescr_typekind_char
                                        act = zabaputil_cl_util_util_context=>rtti_get_type_kind( lv_char ) ).
    cl_abap_unit_assert=>assert_equals( exp = zabaputil_cl_util_util_context=>cv_typedescr_typekind_num
                                        act = zabaputil_cl_util_util_context=>rtti_get_type_kind( lv_numc ) ).
    cl_abap_unit_assert=>assert_equals( exp = zabaputil_cl_util_util_context=>cv_typedescr_typekind_string
                                        act = zabaputil_cl_util_util_context=>rtti_get_type_kind( lv_string ) ).
    cl_abap_unit_assert=>assert_equals( exp = zabaputil_cl_util_util_context=>cv_typedescr_typekind_hex
                                        act = zabaputil_cl_util_util_context=>rtti_get_type_kind( lv_hex ) ).
    cl_abap_unit_assert=>assert_equals( exp = zabaputil_cl_util_util_context=>cv_typedescr_typekind_xstring
                                        act = zabaputil_cl_util_util_context=>rtti_get_type_kind( lv_bytes ) ).

    " a number by its type kind - a NUMC and a text are none
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>rtti_check_typekind_number(
                                          zabaputil_cl_util_util_context=>rtti_get_type_kind( lv_packed ) ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>rtti_check_typekind_number(
                                           zabaputil_cl_util_util_context=>rtti_get_type_kind( lv_numc ) ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>rtti_check_typekind_number(
                                           zabaputil_cl_util_util_context=>rtti_get_type_kind( lv_string ) ) ).
  ENDMETHOD.

ENDCLASS.

"! ================================================================
"! XML PULL READER
"! ================================================================
CLASS ltcl_xml_reader DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.

    METHODS read
      IMPORTING
        xml           TYPE string
      RETURNING
        VALUE(result) TYPE string.

    METHODS nodes_in_order                 FOR TESTING.
    METHODS attributes                     FOR TESTING.
    METHODS entities_and_blanks            FOR TESTING.
    METHODS namespace_prefix               FOR TESTING.
    METHODS broken_document                FOR TESTING.

ENDCLASS.

CLASS ltcl_xml_reader IMPLEMENTATION.

  METHOD read.
    " every node as one token: +name[attr=value] for an opening, =value for
    " a text, -name for an end
    DATA lv_kind  TYPE string.
    DATA lv_name  TYPE string.
    DATA lv_value TYPE string.
    DATA lt_attr  TYPE zabaputil_cl_util_util_context=>ty_t_xml_attribute.

    DATA lo_reader TYPE REF TO object.
          DATA ls_attr LIKE LINE OF lt_attr.
    lo_reader = zabaputil_cl_util_util_context=>xml_reader_create(
                          zabaputil_cl_util_util_context=>conv_get_xstring_by_string( xml ) ).
    DO.
      zabaputil_cl_util_util_context=>xml_reader_next( EXPORTING reader      = lo_reader
                                                  IMPORTING kind        = lv_kind
                                                            name        = lv_name
                                                            value       = lv_value
                                                            t_attribute = lt_attr ).
      CASE lv_kind.
        WHEN zabaputil_cl_util_util_context=>cs_xml_node-open.
          result = |{ result }+{ lv_name }|.
          LOOP AT lt_attr INTO ls_attr.
            result = |{ result }[{ ls_attr-name }={ ls_attr-value }]|.
          ENDLOOP.
        WHEN zabaputil_cl_util_util_context=>cs_xml_node-value.
          result = |{ result }={ lv_value }|.
        WHEN zabaputil_cl_util_util_context=>cs_xml_node-close.
          result = |{ result }-{ lv_name }|.
        WHEN OTHERS.
          EXIT.
      ENDCASE.
    ENDDO.
  ENDMETHOD.

  METHOD nodes_in_order.
    cl_abap_unit_assert=>assert_equals( exp = `+a+b=1-b+c-c-a`
                                        act = read( `<a><b>1</b><c/></a>` ) ).
  ENDMETHOD.

  METHOD attributes.
    cl_abap_unit_assert=>assert_equals(
        exp = `+row[r=2][spans=1:3]+c[r=A2][t=s]-c-row`
        act = read( `<?xml version="1.0" encoding="UTF-8"?><row r="2" spans="1:3"><c r="A2" t="s"/></row>` ) ).
  ENDMETHOD.

  METHOD entities_and_blanks.
    " an entity arrives decoded, and a text of blanks only is kept
    cl_abap_unit_assert=>assert_equals( exp = `+a+t=a&b<c-t+t=  -t-a`
                                        act = read( `<a><t>a&amp;b&lt;c</t><t>  </t></a>` ) ).
  ENDMETHOD.

  METHOD namespace_prefix.
    " the name without its prefix, on an element and on an attribute
    DATA lv_act TYPE string.
    DATA temp9 TYPE xsdboolean.
    lv_act = read( `<x:a xmlns:x="urn:x" xmlns:r="urn:r"><x:b r:id="rId1"/></x:a>` ).
    temp9 = boolc( lv_act CS `+b[id=rId1]-b-a` ).
    cl_abap_unit_assert=>assert_true( temp9 ).
    cl_abap_unit_assert=>assert_equals( exp = `+a`
                                        act = substring( val = lv_act
                                                         len = 2 ) ).
  ENDMETHOD.

  METHOD broken_document.
    TRY.
        read( `<a><b></a>` ).
        cl_abap_unit_assert=>fail( `a document that is not well-formed has to raise` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
  ENDMETHOD.

ENDCLASS.

"! ================================================================
"! XLSX CONVERSION
"! ================================================================
CLASS ltcl_xlsx_ops DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.

    METHODS xlsx_by_itab_basic             FOR TESTING.
    METHODS xlsx_by_itab_elementary        FOR TESTING.
    METHODS itab_by_xlsx_empty             FOR TESTING.

ENDCLASS.

CLASS ltcl_xlsx_ops IMPLEMENTATION.

  METHOD xlsx_by_itab_basic.
    TYPES: BEGIN OF ty_row,
             text   TYPE string,
             num    TYPE i,
             amount TYPE p LENGTH 8 DECIMALS 2,
             date   TYPE d,
             numc   TYPE n LENGTH 4,
             sub    TYPE string_table,
           END OF ty_row.
    TYPES temp30 TYPE STANDARD TABLE OF ty_row WITH DEFAULT KEY.
DATA lt_tab TYPE temp30.
    DATA temp222 LIKE lt_tab.
    DATA temp223 LIKE LINE OF temp222.
    DATA lt_files TYPE zabaputil_cl_util_util_context=>ty_t_zip_file.
    DATA temp10 TYPE xsdboolean.
    DATA temp4 LIKE sy-subrc.
    DATA temp5 LIKE sy-subrc.
    DATA temp6 LIKE sy-tabix.
    DATA temp11 TYPE xsdboolean.
    DATA temp7 LIKE sy-subrc.
    DATA temp8 LIKE sy-subrc.
    DATA temp9 LIKE sy-tabix.
    DATA lv_sheet TYPE string.
    FIELD-SYMBOLS <temp27> LIKE LINE OF lt_files.
    DATA temp28 LIKE sy-tabix.
    DATA lv_text TYPE string.
    DATA lv_end TYPE string.
    DATA lv_exp TYPE string.
    CLEAR temp222.
    CLEAR temp223.
    temp223-text = `  a&b<c`.
    temp223-num = -5.
    temp223-amount = `-12.5`.
    temp223-date = `20240315`.
    temp223-numc = `0042`.
    INSERT temp223 INTO TABLE temp222.
    CLEAR temp223.
    temp223-text = |x{ cl_abap_char_utilities=>form_feed }y|.
    INSERT temp223 INTO TABLE temp222.
    lt_tab = temp222.

    lt_files = zabaputil_cl_util_util_context=>zip_unpack( zabaputil_cl_util_util_context=>conv_get_xlsx_by_itab( lt_tab ) ).
    cl_abap_unit_assert=>assert_equals( exp = 5
                                        act = lines( lt_files ) ).
    temp5 = sy-subrc.
    temp6 = sy-tabix.
    READ TABLE lt_files WITH KEY name = `[Content_Types].xml` TRANSPORTING NO FIELDS.
    temp4 = sy-subrc.
    sy-subrc = temp5.
    sy-tabix = temp6.
    temp10 = boolc( temp4 = 0 ).
    cl_abap_unit_assert=>assert_true( temp10 ).
    temp8 = sy-subrc.
    temp9 = sy-tabix.
    READ TABLE lt_files WITH KEY name = `xl/workbook.xml` TRANSPORTING NO FIELDS.
    temp7 = sy-subrc.
    sy-subrc = temp8.
    sy-tabix = temp9.
    temp11 = boolc( temp7 = 0 ).
    cl_abap_unit_assert=>assert_true( temp11 ).

    temp28 = sy-tabix.
    READ TABLE lt_files WITH KEY name = `xl/worksheets/sheet1.xml` ASSIGNING <temp27>.
    sy-tabix = temp28.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    lv_sheet = zabaputil_cl_util_util_context=>conv_get_string_by_xstring(
                         <temp27>-content ).
    " a number as value, leading blanks kept, & and < escaped, the form
    " feed XML forbids dropped, a NUMC as text, a date in ISO form, a table
    " column and an initial date empty
    lv_text = `<c t="inlineStr"><is><t xml:space="preserve">`.
    lv_end = `</t></is></c>`.
    lv_exp = `<?xml version="1.0" encoding="UTF-8" standalone="yes"?>`
                && `<worksheet xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main"><sheetData>`
                && |<row>{ lv_text }TEXT{ lv_end }{ lv_text }NUM{ lv_end }{ lv_text }AMOUNT{ lv_end }|
                && |{ lv_text }DATE{ lv_end }{ lv_text }NUMC{ lv_end }{ lv_text }SUB{ lv_end }</row>|
                && |<row>{ lv_text }  a&amp;b&lt;c{ lv_end }<c><v>-5</v></c><c><v>-12.50</v></c>|
                && |{ lv_text }2024-03-15{ lv_end }{ lv_text }0042{ lv_end }<c/></row>|
                && |<row>{ lv_text }xy{ lv_end }<c><v>0</v></c><c><v>0.00</v></c><c/>{ lv_text }0000{ lv_end }<c/></row>|
                && `</sheetData></worksheet>`.
    cl_abap_unit_assert=>assert_equals( exp = lv_exp
                                        act = lv_sheet ).
  ENDMETHOD.

  METHOD xlsx_by_itab_elementary.
    " a table without components is one column
    DATA temp224 TYPE string_table.
    DATA lt_files TYPE zabaputil_cl_util_util_context=>ty_t_zip_file.
    DATA lv_sheet TYPE string.
    FIELD-SYMBOLS <temp29> LIKE LINE OF lt_files.
    DATA temp30 LIKE sy-tabix.
    DATA temp12 TYPE xsdboolean.
    CLEAR temp224.
    INSERT `a` INTO TABLE temp224.
    lt_files = zabaputil_cl_util_util_context=>zip_unpack(
                         zabaputil_cl_util_util_context=>conv_get_xlsx_by_itab( temp224 ) ).
    temp30 = sy-tabix.
    READ TABLE lt_files WITH KEY name = `xl/worksheets/sheet1.xml` ASSIGNING <temp29>.
    sy-tabix = temp30.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    lv_sheet = zabaputil_cl_util_util_context=>conv_get_string_by_xstring(
                         <temp29>-content ).
    temp12 = boolc( lv_sheet CS `<row><c t="inlineStr"><is><t xml:space="preserve">a</t></is></c></row>` ).
    cl_abap_unit_assert=>assert_true( temp12 ).
  ENDMETHOD.

  METHOD itab_by_xlsx_empty.
    DATA lv_xstring TYPE xstring.
    DATA lr_result TYPE REF TO data.
    TRY.
        zabaputil_cl_util_util_context=>conv_get_itab_by_xlsx( EXPORTING val    = lv_xstring
                                                          IMPORTING result = lr_result ) ##NEEDED.
        cl_abap_unit_assert=>fail( `not implemented - must raise` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
  ENDMETHOD.

ENDCLASS.


"! ================================================================
"! SOURCE CODE READING
"! ================================================================
CLASS ltcl_source_ops DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.

    METHODS source_get_method_basic        FOR TESTING.

ENDCLASS.

CLASS ltcl_source_ops IMPLEMENTATION.

  METHOD source_get_method_basic.
    DATA lt_source TYPE string_table.
    lt_source = zabaputil_cl_util_util_context=>source_get_method(
        iv_classname  = `Z2UI5_CL_UTIL`
        iv_methodname = `C_TRIM` ).
    cl_abap_unit_assert=>assert_not_initial( lt_source ).
  ENDMETHOD.

ENDCLASS.

CLASS ltcl_escaping DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.

    METHODS escape_html_special_chars     FOR TESTING.
    METHODS escape_html_no_special        FOR TESTING.
    METHODS escape_json_special_chars     FOR TESTING.
    METHODS url_encode_unreserved         FOR TESTING.
    METHODS url_encode_special            FOR TESTING.
    METHODS url_encode_umlaut             FOR TESTING.
    METHODS url_encode_emoji              FOR TESTING.
    METHODS url_decode_simple             FOR TESTING.
    METHODS url_decode_plus_as_space      FOR TESTING.
    METHODS url_roundtrip                 FOR TESTING.

ENDCLASS.

CLASS ltcl_escaping IMPLEMENTATION.

  METHOD escape_html_special_chars.
    cl_abap_unit_assert=>assert_equals(
        act = zabaputil_cl_util_util_context=>c_escape_html( `<a href="x">Tom & Jerry's</a>` )
        exp = `&lt;a href=&quot;x&quot;&gt;Tom &amp; Jerry&#39;s&lt;/a&gt;` ).
  ENDMETHOD.

  METHOD escape_html_no_special.
    cl_abap_unit_assert=>assert_equals(
        act = zabaputil_cl_util_util_context=>c_escape_html( `hello world` )
        exp = `hello world` ).
  ENDMETHOD.

  METHOD escape_json_special_chars.
    cl_abap_unit_assert=>assert_equals(
        act = zabaputil_cl_util_util_context=>c_escape_json( `say "hi" \ end` )
        exp = `say \"hi\" \\ end` ).
  ENDMETHOD.

  METHOD url_encode_unreserved.
    cl_abap_unit_assert=>assert_equals(
        act = zabaputil_cl_util_util_context=>url_encode( `Hello-World_1.2~x` )
        exp = `Hello-World_1.2~x` ).
  ENDMETHOD.

  METHOD url_encode_special.
    cl_abap_unit_assert=>assert_equals(
        act = zabaputil_cl_util_util_context=>url_encode( `a b&c=d` )
        exp = `a%20b%26c%3Dd` ).
  ENDMETHOD.

  METHOD url_encode_umlaut.
    cl_abap_unit_assert=>assert_equals(
        act = zabaputil_cl_util_util_context=>url_encode( `ä` )
        exp = `%C3%A4` ).
  ENDMETHOD.

  METHOD url_encode_emoji.
    " a character outside the BMP is two UTF-16 code units - encoded as one
    " UTF-8 sequence, not as two broken halves. Built from its bytes: the
    " source stays 7-bit
    DATA temp226 TYPE xstring.
    DATA lv_emoji TYPE string.
    temp226 = `F09F9880`.
    lv_emoji = zabaputil_cl_util_util_context=>conv_get_string_by_xstring( temp226 ).
    cl_abap_unit_assert=>assert_equals(
        act = zabaputil_cl_util_util_context=>url_encode( |a{ lv_emoji }b| )
        exp = `a%F0%9F%98%80b` ).
  ENDMETHOD.

  METHOD url_decode_simple.
    cl_abap_unit_assert=>assert_equals(
        act = zabaputil_cl_util_util_context=>url_decode( `a%20b%26c%3Dd` )
        exp = `a b&c=d` ).
  ENDMETHOD.

  METHOD url_decode_plus_as_space.
    cl_abap_unit_assert=>assert_equals(
        act = zabaputil_cl_util_util_context=>url_decode( `a+b` )
        exp = `a b` ).
  ENDMETHOD.

  METHOD url_roundtrip.
    DATA lv_original TYPE string.
    lv_original = `Straße 5 / Haus?x=1&y=äöü`.
    cl_abap_unit_assert=>assert_equals(
        act = zabaputil_cl_util_util_context=>url_decode( zabaputil_cl_util_util_context=>url_encode( lv_original ) )
        exp = lv_original ).
  ENDMETHOD.

ENDCLASS.

CLASS ltcl_levenshtein DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.

    METHODS distance_classic              FOR TESTING.
    METHODS distance_equal                FOR TESTING.
    METHODS distance_empty_first          FOR TESTING.
    METHODS distance_empty_second         FOR TESTING.
    METHODS distance_single_swap          FOR TESTING.

ENDCLASS.

CLASS ltcl_levenshtein IMPLEMENTATION.

  METHOD distance_classic.
    cl_abap_unit_assert=>assert_equals(
        act = zabaputil_cl_util_util_context=>c_levenshtein( val1 = `kitten`
                                                        val2 = `sitting` )
        exp = 3 ).
  ENDMETHOD.

  METHOD distance_equal.
    cl_abap_unit_assert=>assert_equals(
        act = zabaputil_cl_util_util_context=>c_levenshtein( val1 = `abap`
                                                        val2 = `abap` )
        exp = 0 ).
  ENDMETHOD.

  METHOD distance_empty_first.
    cl_abap_unit_assert=>assert_equals(
        act = zabaputil_cl_util_util_context=>c_levenshtein( val1 = ``
                                                        val2 = `abc` )
        exp = 3 ).
  ENDMETHOD.

  METHOD distance_empty_second.
    cl_abap_unit_assert=>assert_equals(
        act = zabaputil_cl_util_util_context=>c_levenshtein( val1 = `abc`
                                                        val2 = `` )
        exp = 3 ).
  ENDMETHOD.

  METHOD distance_single_swap.
    cl_abap_unit_assert=>assert_equals(
        act = zabaputil_cl_util_util_context=>c_levenshtein( val1 = `flaw`
                                                        val2 = `lawn` )
        exp = 2 ).
  ENDMETHOD.

ENDCLASS.

CLASS ltcl_uuid_conv DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.

    METHODS c32_to_c36                    FOR TESTING.
    METHODS c36_to_c32                    FOR TESTING.
    METHODS c32_to_c22_zero               FOR TESTING.
    METHODS c22_roundtrip                 FOR TESTING.
    METHODS c22_length                    FOR TESTING.

ENDCLASS.

CLASS ltcl_uuid_conv IMPLEMENTATION.

  METHOD c32_to_c36.
    cl_abap_unit_assert=>assert_equals(
        act = zabaputil_cl_util_util_context=>uuid_conv_c32_to_c36( `550E8400E29B41D4A716446655440000` )
        exp = `550E8400-E29B-41D4-A716-446655440000` ).
  ENDMETHOD.

  METHOD c36_to_c32.
    cl_abap_unit_assert=>assert_equals(
        act = zabaputil_cl_util_util_context=>uuid_conv_c36_to_c32( `550e8400-e29b-41d4-a716-446655440000` )
        exp = `550E8400E29B41D4A716446655440000` ).
  ENDMETHOD.

  METHOD c32_to_c22_zero.
    cl_abap_unit_assert=>assert_equals(
        act = zabaputil_cl_util_util_context=>uuid_conv_c32_to_c22( `00000000000000000000000000000000` )
        exp = `AAAAAAAAAAAAAAAAAAAAAA` ).
  ENDMETHOD.

  METHOD c22_roundtrip.
    DATA lv_c32 TYPE string.
    DATA lv_c22 TYPE string.
    lv_c32 = `00112233445566778899AABBCCDDEEFF`.
    lv_c22 = zabaputil_cl_util_util_context=>uuid_conv_c32_to_c22( lv_c32 ).
    cl_abap_unit_assert=>assert_equals(
        act = zabaputil_cl_util_util_context=>uuid_conv_c22_to_c32( lv_c22 )
        exp = lv_c32 ).
  ENDMETHOD.

  METHOD c22_length.
    DATA lv_c22 TYPE string.
    lv_c22 = zabaputil_cl_util_util_context=>uuid_conv_c32_to_c22( `550E8400E29B41D4A716446655440000` ).
    cl_abap_unit_assert=>assert_equals(
        act = strlen( lv_c22 )
        exp = 22 ).
  ENDMETHOD.

ENDCLASS.

CLASS ltcl_itab_aggregations DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.

    TYPES:
      BEGIN OF ty_s_flight,
        carrid TYPE string,
        price  TYPE i,
      END OF ty_s_flight.
    TYPES ty_t_flight TYPE STANDARD TABLE OF ty_s_flight WITH DEFAULT KEY.

    METHODS get_flights
      RETURNING
        VALUE(result) TYPE ty_t_flight.

    METHODS sum_by                        FOR TESTING.
    METHODS sum_by_unknown_field          FOR TESTING.
    METHODS distinct                      FOR TESTING.
    METHODS group_sum_by                  FOR TESTING.
    METHODS group_negative_numbers        FOR TESTING.

ENDCLASS.

CLASS ltcl_itab_aggregations IMPLEMENTATION.

  METHOD get_flights.
    DATA temp227 TYPE ltcl_itab_aggregations=>ty_t_flight.
    DATA temp228 LIKE LINE OF temp227.
    CLEAR temp227.
    temp228-carrid = `LH`.
    temp228-price = 100.
    INSERT temp228 INTO TABLE temp227.
    temp228-carrid = `LH`.
    temp228-price = 150.
    INSERT temp228 INTO TABLE temp227.
    temp228-carrid = `AA`.
    temp228-price = 200.
    INSERT temp228 INTO TABLE temp227.
    temp228-carrid = `LH`.
    temp228-price = 50.
    INSERT temp228 INTO TABLE temp227.
    result = temp227.
  ENDMETHOD.

  METHOD sum_by.
    DATA temp229 TYPE decfloat34.
    temp229 = 500.
    cl_abap_unit_assert=>assert_equals(
        act = zabaputil_cl_util_util_context=>itab_sum_by( tab       = get_flights( )
                                                      fieldname = `PRICE` )
        exp = temp229 ).
  ENDMETHOD.

  METHOD sum_by_unknown_field.
    DATA temp230 TYPE decfloat34.
    temp230 = 0.
    cl_abap_unit_assert=>assert_equals(
        act = zabaputil_cl_util_util_context=>itab_sum_by( tab       = get_flights( )
                                                      fieldname = `DOES_NOT_EXIST` )
        exp = temp230 ).
  ENDMETHOD.

  METHOD distinct.
    DATA lt_distinct TYPE string_table.
    FIELD-SYMBOLS <temp231> LIKE LINE OF lt_distinct.
    DATA temp232 LIKE sy-tabix.
    FIELD-SYMBOLS <temp233> LIKE LINE OF lt_distinct.
    DATA temp234 LIKE sy-tabix.
    lt_distinct = zabaputil_cl_util_util_context=>itab_distinct( tab       = get_flights( )
                                                                  fieldname = `CARRID` ).
    cl_abap_unit_assert=>assert_equals(
        act = lines( lt_distinct )
        exp = 2 ).
    temp232 = sy-tabix.
    READ TABLE lt_distinct INDEX 1 ASSIGNING <temp231>.
    sy-tabix = temp232.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals(
        act = <temp231>
        exp = `LH` ).
    temp234 = sy-tabix.
    READ TABLE lt_distinct INDEX 2 ASSIGNING <temp233>.
    sy-tabix = temp234.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals(
        act = <temp233>
        exp = `AA` ).
  ENDMETHOD.

  METHOD group_negative_numbers.
    " a negative number is written `-5` by distinct, group_sum_by and
    " count_by alike - a plain move wrote `5-`
    TYPES: BEGIN OF ty, grp TYPE i, val TYPE i, END OF ty.
    TYPES temp31 TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA lt_tab TYPE temp31.
    DATA temp235 LIKE lt_tab.
    DATA temp236 LIKE LINE OF temp235.
    DATA lt_distinct TYPE string_table.
    DATA temp237 TYPE string_table.
    DATA lt_sums TYPE zabaputil_cl_util_util_context=>ty_t_name_value.
    FIELD-SYMBOLS <temp239> LIKE LINE OF lt_sums.
    DATA temp240 LIKE sy-tabix.
    FIELD-SYMBOLS <temp241> LIKE LINE OF lt_sums.
    DATA temp242 LIKE sy-tabix.
    DATA lt_count TYPE zabaputil_cl_util_util_context=>ty_t_name_value.
    FIELD-SYMBOLS <temp243> LIKE LINE OF lt_count.
    DATA temp244 LIKE sy-tabix.
    FIELD-SYMBOLS <temp245> LIKE LINE OF lt_count.
    DATA temp246 LIKE sy-tabix.
    FIELD-SYMBOLS <temp247> LIKE LINE OF lt_count.
    DATA temp248 LIKE sy-tabix.
    CLEAR temp235.
    temp236-grp = -5.
    temp236-val = 1.
    INSERT temp236 INTO TABLE temp235.
    temp236-grp = 3.
    temp236-val = 2.
    INSERT temp236 INTO TABLE temp235.
    temp236-grp = -5.
    temp236-val = 4.
    INSERT temp236 INTO TABLE temp235.
    lt_tab = temp235.

    lt_distinct = zabaputil_cl_util_util_context=>itab_distinct( tab       = lt_tab
                                                                  fieldname = `GRP` ).
    CLEAR temp237.
    INSERT `-5` INTO TABLE temp237.
    INSERT `3` INTO TABLE temp237.
    cl_abap_unit_assert=>assert_equals( exp = temp237
                                        act = lt_distinct ).

    lt_sums = zabaputil_cl_util_util_context=>itab_group_sum_by( tab      = lt_tab
                                                                  group_by = `GRP`
                                                                  sum_by   = `VAL` ).
    cl_abap_unit_assert=>assert_equals( exp = 2
                                        act = lines( lt_sums ) ).
    temp240 = sy-tabix.
    READ TABLE lt_sums INDEX 1 ASSIGNING <temp239>.
    sy-tabix = temp240.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `-5`
                                        act = <temp239>-n ).
    temp242 = sy-tabix.
    READ TABLE lt_sums INDEX 1 ASSIGNING <temp241>.
    sy-tabix = temp242.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `5`
                                        act = <temp241>-v ).

    lt_count = zabaputil_cl_util_util_context=>itab_count_by( tab       = lt_tab
                                                               fieldname = `GRP` ).
    temp244 = sy-tabix.
    READ TABLE lt_count INDEX 1 ASSIGNING <temp243>.
    sy-tabix = temp244.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `-5`
                                        act = <temp243>-n ).
    temp246 = sy-tabix.
    READ TABLE lt_count INDEX 1 ASSIGNING <temp245>.
    sy-tabix = temp246.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `2`
                                        act = <temp245>-v ).
    temp248 = sy-tabix.
    READ TABLE lt_count INDEX 2 ASSIGNING <temp247>.
    sy-tabix = temp248.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `3`
                                        act = <temp247>-n ).
  ENDMETHOD.

  METHOD group_sum_by.
    DATA lt_sums TYPE zabaputil_cl_util_util_context=>ty_t_name_value.
    FIELD-SYMBOLS <temp249> LIKE LINE OF lt_sums.
    DATA temp250 LIKE sy-tabix.
    FIELD-SYMBOLS <temp251> LIKE LINE OF lt_sums.
    DATA temp252 LIKE sy-tabix.
    FIELD-SYMBOLS <temp253> LIKE LINE OF lt_sums.
    DATA temp254 LIKE sy-tabix.
    FIELD-SYMBOLS <temp255> LIKE LINE OF lt_sums.
    DATA temp256 LIKE sy-tabix.
    lt_sums = zabaputil_cl_util_util_context=>itab_group_sum_by( tab      = get_flights( )
                                                                  group_by = `CARRID`
                                                                  sum_by   = `PRICE` ).
    cl_abap_unit_assert=>assert_equals(
        act = lines( lt_sums )
        exp = 2 ).
    temp250 = sy-tabix.
    READ TABLE lt_sums INDEX 1 ASSIGNING <temp249>.
    sy-tabix = temp250.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals(
        act = <temp249>-n
        exp = `LH` ).
    temp252 = sy-tabix.
    READ TABLE lt_sums INDEX 1 ASSIGNING <temp251>.
    sy-tabix = temp252.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals(
        act = <temp251>-v
        exp = `300` ).
    temp254 = sy-tabix.
    READ TABLE lt_sums INDEX 2 ASSIGNING <temp253>.
    sy-tabix = temp254.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals(
        act = <temp253>-n
        exp = `AA` ).
    temp256 = sy-tabix.
    READ TABLE lt_sums INDEX 2 ASSIGNING <temp255>.
    sy-tabix = temp256.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals(
        act = <temp255>-v
        exp = `200` ).
  ENDMETHOD.

ENDCLASS.

CLASS ltcl_num_round DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.

    METHODS round_half_up                 FOR TESTING.
    METHODS round_half_up_negative        FOR TESTING.
    METHODS round_up                      FOR TESTING.
    METHODS round_down                    FOR TESTING.
    METHODS round_two_decimals            FOR TESTING.

ENDCLASS.

CLASS ltcl_num_round IMPLEMENTATION.

  METHOD round_half_up.
    DATA temp257 TYPE decfloat34.
    DATA temp31 TYPE decfloat34.
    DATA temp258 TYPE decfloat34.
    DATA temp32 TYPE decfloat34.
    temp257 = '2.5'.
    temp31 = 3.
    cl_abap_unit_assert=>assert_equals(
        act = zabaputil_cl_util_util_context=>num_round( temp257 )
        exp = temp31 ).
    temp258 = '2.4'.
    temp32 = 2.
    cl_abap_unit_assert=>assert_equals(
        act = zabaputil_cl_util_util_context=>num_round( temp258 )
        exp = temp32 ).
  ENDMETHOD.

  METHOD round_half_up_negative.
    DATA temp259 TYPE decfloat34.
    DATA temp33 TYPE decfloat34.
    temp259 = '-2.5'.
    temp33 = -3.
    cl_abap_unit_assert=>assert_equals(
        act = zabaputil_cl_util_util_context=>num_round( temp259 )
        exp = temp33 ).
  ENDMETHOD.

  METHOD round_up.
    DATA temp260 TYPE decfloat34.
    DATA temp34 TYPE decfloat34.
    temp260 = '2.1'.
    temp34 = 3.
    cl_abap_unit_assert=>assert_equals(
        act = zabaputil_cl_util_util_context=>num_round( val  = temp260
                                                    mode = `UP` )
        exp = temp34 ).
  ENDMETHOD.

  METHOD round_down.
    DATA temp261 TYPE decfloat34.
    DATA temp35 TYPE decfloat34.
    temp261 = '2.9'.
    temp35 = 2.
    cl_abap_unit_assert=>assert_equals(
        act = zabaputil_cl_util_util_context=>num_round( val  = temp261
                                                    mode = `DOWN` )
        exp = temp35 ).
  ENDMETHOD.

  METHOD round_two_decimals.
    DATA temp262 TYPE decfloat34.
    DATA temp36 TYPE decfloat34.
    temp262 = '2.345'.
    temp36 = '2.35'.
    cl_abap_unit_assert=>assert_equals(
        act = zabaputil_cl_util_util_context=>num_round( val      = temp262
                                                    decimals = 2 )
        exp = temp36 ).
  ENDMETHOD.

ENDCLASS.

CLASS ltcl_mimetype_lang DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.

    METHODS mimetype_json                 FOR TESTING.
    METHODS mimetype_xlsx                 FOR TESTING.
    METHODS mimetype_uppercase            FOR TESTING.
    METHODS mimetype_unknown              FOR TESTING.
    METHODS lang_sap_to_iso_german        FOR TESTING.
    METHODS lang_sap_to_iso_lowercase     FOR TESTING.
    METHODS lang_iso_to_sap_english       FOR TESTING.
    METHODS lang_iso_to_sap_uppercase     FOR TESTING.

ENDCLASS.

CLASS ltcl_mimetype_lang IMPLEMENTATION.

  METHOD mimetype_json.
    cl_abap_unit_assert=>assert_equals(
        act = zabaputil_cl_util_util_context=>file_get_mimetype( `data.json` )
        exp = `application/json` ).
  ENDMETHOD.

  METHOD mimetype_xlsx.
    cl_abap_unit_assert=>assert_equals(
        act = zabaputil_cl_util_util_context=>file_get_mimetype( `report.xlsx` )
        exp = `application/vnd.openxmlformats-officedocument.spreadsheetml.sheet` ).
  ENDMETHOD.

  METHOD mimetype_uppercase.
    cl_abap_unit_assert=>assert_equals(
        act = zabaputil_cl_util_util_context=>file_get_mimetype( `IMAGE.PNG` )
        exp = `image/png` ).
  ENDMETHOD.

  METHOD mimetype_unknown.
    cl_abap_unit_assert=>assert_equals(
        act = zabaputil_cl_util_util_context=>file_get_mimetype( `file.xyz` )
        exp = `application/octet-stream` ).
  ENDMETHOD.

  METHOD lang_sap_to_iso_german.
    cl_abap_unit_assert=>assert_equals(
        act = zabaputil_cl_util_util_context=>lang_sap_to_iso( `D` )
        exp = `de` ).
  ENDMETHOD.

  METHOD lang_sap_to_iso_lowercase.
    " SAP language keys are case-sensitive - a lower-case key is another
    " language than its upper-case twin (c Catalan vs C Czech), never English
    cl_abap_unit_assert=>assert_differs(
        act = zabaputil_cl_util_util_context=>lang_sap_to_iso( `e` )
        exp = `en` ).
    cl_abap_unit_assert=>assert_differs(
        act = zabaputil_cl_util_util_context=>lang_sap_to_iso( `c` )
        exp = `cs` ).
  ENDMETHOD.

  METHOD lang_iso_to_sap_english.
    cl_abap_unit_assert=>assert_equals(
        act = zabaputil_cl_util_util_context=>lang_iso_to_sap( `en` )
        exp = `E` ).
  ENDMETHOD.

  METHOD lang_iso_to_sap_uppercase.
    cl_abap_unit_assert=>assert_equals(
        act = zabaputil_cl_util_util_context=>lang_iso_to_sap( `DE` )
        exp = `D` ).
  ENDMETHOD.

ENDCLASS.

CLASS ltcl_cur_amounts DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.

    METHODS to_external_zero_decimals     FOR TESTING.
    METHODS to_external_three_decimals    FOR TESTING.
    METHODS to_external_two_decimals      FOR TESTING.
    METHODS to_internal_zero_decimals     FOR TESTING.
    METHODS roundtrip                     FOR TESTING.
    METHODS decimals_not_listed           FOR TESTING.
    METHODS convert_same_currency         FOR TESTING.
    METHODS convert_without_rate          FOR TESTING.

ENDCLASS.

CLASS ltcl_cur_amounts IMPLEMENTATION.

  METHOD convert_same_currency.
    " the same currency is no conversion - no rate is read, the amount stays
    DATA lv_val TYPE decfloat34.
    DATA lv_act TYPE decfloat34.
    lv_val = `12.34`.
    lv_act = zabaputil_cl_util_util_context=>currency_convert( val           = lv_val
                                                          currency_from = `EUR`
                                                          currency_to   = ` eur` ).
    cl_abap_unit_assert=>assert_equals( exp = lv_val
                                        act = lv_act ).
  ENDMETHOD.

  METHOD convert_without_rate.
    " no rate - here: no TCURR and no function module, as in the transpiled
    " runtime - raises instead of answering 0
    DATA lv_act    TYPE decfloat34.
    DATA lv_raised TYPE abap_bool.
    TRY.
        lv_act = zabaputil_cl_util_util_context=>currency_convert( val           = 1
                                                              currency_from = `XYZ`
                                                              currency_to   = `EUR` ).
      CATCH zabaputil_cx_util_util_error.
        lv_raised = abap_true.
    ENDTRY.
    cl_abap_unit_assert=>assert_equals( exp = abap_true
                                        act = lv_raised ).
    cl_abap_unit_assert=>assert_initial( lv_act ).
  ENDMETHOD.

  METHOD decimals_not_listed.
    " what the system does not list - or no table to read, as in the
    " transpiled runtime: a currency has two, a unit is unknown
    cl_abap_unit_assert=>assert_equals( exp = 2
                                        act = zabaputil_cl_util_util_context=>currency_get_decimals( `XYZ` ) ).
    cl_abap_unit_assert=>assert_equals( exp = 2
                                        act = zabaputil_cl_util_util_context=>currency_get_decimals( `` ) ).
    cl_abap_unit_assert=>assert_equals( exp = -1
                                        act = zabaputil_cl_util_util_context=>unit_get_decimals( `XYZ` ) ).
  ENDMETHOD.

  METHOD to_external_zero_decimals.
    " JPY-style currency: stored 123.45 means 12345
    DATA temp263 TYPE decfloat34.
    DATA temp37 TYPE decfloat34.
    temp263 = '123.45'.
    temp37 = 12345.
    cl_abap_unit_assert=>assert_equals(
        act = zabaputil_cl_util_util_context=>cur_amount_to_external( val      = temp263
                                                                 decimals = 0 )
        exp = temp37 ).
  ENDMETHOD.

  METHOD to_external_three_decimals.
    " BHD-style currency: stored 123.45 means 12.345
    DATA temp264 TYPE decfloat34.
    DATA temp38 TYPE decfloat34.
    temp264 = '123.45'.
    temp38 = '12.345'.
    cl_abap_unit_assert=>assert_equals(
        act = zabaputil_cl_util_util_context=>cur_amount_to_external( val      = temp264
                                                                 decimals = 3 )
        exp = temp38 ).
  ENDMETHOD.

  METHOD to_external_two_decimals.
    DATA temp265 TYPE decfloat34.
    DATA temp39 TYPE decfloat34.
    temp265 = '123.45'.
    temp39 = '123.45'.
    cl_abap_unit_assert=>assert_equals(
        act = zabaputil_cl_util_util_context=>cur_amount_to_external( val      = temp265
                                                                 decimals = 2 )
        exp = temp39 ).
  ENDMETHOD.

  METHOD to_internal_zero_decimals.
    DATA temp266 TYPE decfloat34.
    DATA temp40 TYPE decfloat34.
    temp266 = 12345.
    temp40 = '123.45'.
    cl_abap_unit_assert=>assert_equals(
        act = zabaputil_cl_util_util_context=>cur_amount_to_internal( val      = temp266
                                                                 decimals = 0 )
        exp = temp40 ).
  ENDMETHOD.

  METHOD roundtrip.
    DATA temp267 TYPE decfloat34.
    DATA lv_val LIKE temp267.
    temp267 = '987.65'.
    lv_val = temp267.
    cl_abap_unit_assert=>assert_equals(
        act = zabaputil_cl_util_util_context=>cur_amount_to_internal(
                  val      = zabaputil_cl_util_util_context=>cur_amount_to_external( val      = lv_val
                                                                                decimals = 3 )
                  decimals = 3 )
        exp = lv_val ).
  ENDMETHOD.

ENDCLASS.

"! Local exception used by the error_* tests below - a class-specific
"! attribute is exactly what error_get_attributes has to surface.
CLASS lcx_sync_test DEFINITION INHERITING FROM cx_static_check FINAL.

  PUBLIC SECTION.

    DATA mv_detail TYPE string.
    DATA mv_empty  TYPE string ##NEEDED.
    DATA mt_tab    TYPE string_table ##NEEDED.

    METHODS constructor
      IMPORTING
        detail TYPE string OPTIONAL.

ENDCLASS.

CLASS lcx_sync_test IMPLEMENTATION.

  METHOD constructor.
    super->constructor( ).
    mv_detail = detail.
  ENDMETHOD.

ENDCLASS.

"! ================================================================
"! Methods and fixes synced back from the consumers' context classes
"! ================================================================
CLASS ltcl_sync_back DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.

    " rtti_check_clike / rtti_check_printable
    METHODS clike_string                   FOR TESTING.
    METHODS clike_date_time_num            FOR TESTING.
    METHODS clike_int_is_false             FOR TESTING.
    METHODS printable_elementary           FOR TESTING.
    METHODS printable_complex_is_false     FOR TESTING.

    " class_constructor
    METHODS constants_are_filled           FOR TESTING.

    " no-CONV-string( ) rewrites - behaviour must be identical
    METHODS attributes_name_is_trimmed     FOR TESTING.
    METHODS attri_by_any_cache_hits        FOR TESTING.
    METHODS date_valid_after_rewrite       FOR TESTING.

    " error_get_source_position / error_get_attributes
    METHODS position_unbound_is_empty      FOR TESTING.
    METHODS position_bound_no_dump         FOR TESTING.
    METHODS attributes_unbound_is_empty    FOR TESTING.
    METHODS attributes_own_attribute       FOR TESTING.
    METHODS attributes_skip_general        FOR TESTING.

    " unassign_* / rtti_get_classname_by_ref guards
    METHODS unassign_data_unbound          FOR TESTING.
    METHODS unassign_object_unbound        FOR TESTING.
    METHODS unassign_data_bound            FOR TESTING.
    METHODS unassign_object_bound          FOR TESTING.
    METHODS unassign_data_dirty_subrc      FOR TESTING.
    METHODS unassign_data_unbound_dirty    FOR TESTING.
    METHODS classname_unbound_is_empty     FOR TESTING.

    " itab_* fixes
    METHODS filter_elementary_line_type    FOR TESTING.
    METHODS struc_skips_complex_components FOR TESTING.

    " filter tokens / url params
    METHODS token_excluding_is_negated     FOR TESTING.
    METHODS token_including_unchanged      FOR TESTING.
    METHODS token_negated_roundtrip        FOR TESTING.
    METHODS url_lower_case_encoded_equals  FOR TESTING.
    METHODS url_startup_params_first       FOR TESTING.
    METHODS url_encoded_value_survives     FOR TESTING.
    METHODS url_second_question_is_value   FOR TESTING.
    METHODS url_startup_with_siblings      FOR TESTING.
    METHODS url_full_url_with_path         FOR TESTING.

    " msg_get_rap_row - `%CID` / `%MSG` / `%FAIL` are no legal component
    " names in a locally declared type, so the row is built through RTTI.
    " fail = -1 leaves the %FAIL cause out of the row entirely
    METHODS build_rap_row
      IMPORTING
        cid           TYPE string
        msg           TYPE string
        fail          TYPE i
      RETURNING
        VALUE(result) TYPE REF TO data.

    METHODS rap_row_msg_carries_meta       FOR TESTING.
    METHODS rap_row_fail_carries_meta      FOR TESTING.
    METHODS rap_row_quiet_row_is_empty     FOR TESTING.

    " ui5_msg_box_format
    METHODS msg_box_empty_is_skipped       FOR TESTING.
    METHODS msg_box_single_message         FOR TESTING.
    METHODS msg_box_several_messages       FOR TESTING.

ENDCLASS.

CLASS ltcl_sync_back IMPLEMENTATION.

  METHOD clike_string.
    DATA lv_str TYPE string.
    DATA lv_char TYPE c LENGTH 4.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>rtti_check_clike( lv_str ) ).
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>rtti_check_clike( lv_char ) ).
  ENDMETHOD.

  METHOD clike_date_time_num.
    " N/D/T are character-like - they used to be reported as non-clike, so a
    " date handed to msg_get_t was silently dropped instead of rendered
    DATA lv_date TYPE d.
    DATA lv_time TYPE t.
    DATA lv_num  TYPE n LENGTH 4.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>rtti_check_clike( lv_date ) ).
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>rtti_check_clike( lv_time ) ).
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>rtti_check_clike( lv_num ) ).
  ENDMETHOD.

  METHOD clike_int_is_false.
    DATA lv_int TYPE i.
    DATA lt_tab TYPE string_table.
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>rtti_check_clike( lv_int ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>rtti_check_clike( lt_tab ) ).
  ENDMETHOD.

  METHOD printable_elementary.
    DATA lv_int  TYPE i.
    DATA lv_pack TYPE p LENGTH 8 DECIMALS 2.
    DATA lv_str  TYPE string.
    DATA lv_date TYPE d.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>rtti_check_printable( lv_int ) ).
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>rtti_check_printable( lv_pack ) ).
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>rtti_check_printable( lv_str ) ).
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>rtti_check_printable( lv_date ) ).
  ENDMETHOD.

  METHOD printable_complex_is_false.
    " these are the ones a generic |{ val }| would dump on
    DATA lt_tab TYPE string_table.
    DATA ls_struc TYPE ltcl_test_app=>ty_row.
    DATA lo_obj TYPE REF TO ltcl_test_app.
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>rtti_check_printable( lt_tab ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>rtti_check_printable( ls_struc ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>rtti_check_printable( lo_obj ) ).
  ENDMETHOD.

  METHOD constants_are_filled.
    " every environment-abstracted constant the class publishes is set by
    " class_constructor and carries the value of the SAP standard class
    " behind it - a consumer branching on a stored type_kind reads these
    " instead of cl_abap_typedescr directly
    cl_abap_unit_assert=>assert_equals( act = zabaputil_cl_util_util_context=>cv_typedescr_typekind_date
                                        exp = cl_abap_typedescr=>typekind_date ).
    cl_abap_unit_assert=>assert_equals( act = zabaputil_cl_util_util_context=>cv_typedescr_typekind_time
                                        exp = cl_abap_typedescr=>typekind_time ).
    cl_abap_unit_assert=>assert_equals( act = zabaputil_cl_util_util_context=>cv_typedescr_typekind_packed
                                        exp = cl_abap_typedescr=>typekind_packed ).
    cl_abap_unit_assert=>assert_equals( act = zabaputil_cl_util_util_context=>cv_typedescr_kind_elem
                                        exp = cl_abap_typedescr=>kind_elem ).

    " the ones that were already there stay filled - cv_char_util_charsize
    " in particular has callers here that abap2UI5's trimmed copy has not,
    " so it must not follow the downstream class_constructor into removal
    cl_abap_unit_assert=>assert_equals( act = zabaputil_cl_util_util_context=>cv_char_util_charsize
                                        exp = cl_abap_char_utilities=>charsize ).
    cl_abap_unit_assert=>assert_equals( act = zabaputil_cl_util_util_context=>cv_typedescr_kind_struct
                                        exp = cl_abap_typedescr=>kind_struct ).
    cl_abap_unit_assert=>assert_equals( act = zabaputil_cl_util_util_context=>cv_objectdescr_public
                                        exp = cl_abap_objectdescr=>public ).
  ENDMETHOD.

  METHOD attributes_name_is_trimmed.
    " the RTTI name is a CHAR field; the plain assignment into a string
    " drops its trailing blanks, exactly as CONV string( ) did - the name
    " is used both as the lookup key and in ASSIGN val->(lv_name), so a
    " padded name would find no attribute at all
    DATA lx TYPE REF TO lcx_sync_test.
    DATA lt_attri TYPE zabaputil_cl_util_util_context=>ty_t_name_value.
    DATA temp13 TYPE xsdboolean.
    DATA temp10 LIKE sy-subrc.
    DATA temp268 LIKE LINE OF lt_attri.
    DATA lr_attri LIKE REF TO temp268.
    CREATE OBJECT lx TYPE lcx_sync_test EXPORTING DETAIL = `the_detail`.
    lt_attri = zabaputil_cl_util_util_context=>error_get_attributes( lx ).

    READ TABLE lt_attri WITH KEY n = `MV_DETAIL` TRANSPORTING NO FIELDS.
    temp10 = sy-subrc.
    temp13 = boolc( temp10 = 0 ).
    cl_abap_unit_assert=>assert_true( temp13 ).
    LOOP AT lt_attri REFERENCE INTO lr_attri.
      cl_abap_unit_assert=>assert_equals( act = strlen( lr_attri->n )
                                          exp = strlen( condense( lr_attri->n ) ) ).
    ENDLOOP.
  ENDMETHOD.

  METHOD attri_by_any_cache_hits.
    " the cache key is the descriptor's absolute_name, now assigned instead
    " of CONV string( ) - a second call over the same type must still hit
    " the entry the first one wrote, not build a second one
    TYPES: BEGIN OF ty_cached,
             alpha TYPE string,
             beta  TYPE i,
           END OF ty_cached.
    DATA ls_val TYPE ty_cached ##NEEDED.

    DATA lt_first TYPE abap_component_tab.
    DATA lt_second TYPE abap_component_tab.
    lt_first  = zabaputil_cl_util_util_context=>rtti_get_t_attri_by_any( ls_val ).
    lt_second = zabaputil_cl_util_util_context=>rtti_get_t_attri_by_any( ls_val ).

    cl_abap_unit_assert=>assert_equals( act = lines( lt_first )
                                        exp = 2 ).
    cl_abap_unit_assert=>assert_equals( act = lt_second
                                        exp = lt_first ).
  ENDMETHOD.

  METHOD date_valid_after_rewrite.
    " the same shape outside the vendored surface: the rendered date is
    " compared against `00000000`, so the assignment has to produce the
    " eight-character form the CONV produced
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_is_date_valid( `2024-03-15` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_is_date_valid( `0000-00-00` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_is_date_valid( `not-a-date` ) ).
  ENDMETHOD.

  METHOD position_unbound_is_empty.
    DATA lx TYPE REF TO cx_root.
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>error_get_source_position( lx ) ).
  ENDMETHOD.

  METHOD position_bound_no_dump.
        DATA lx TYPE REF TO lcx_sync_test.
        DATA lv_position TYPE string.
    " the contract is "never let the diagnostic be the reason a caller fails"
    " - the content depends on the runtime (empty on the transpiler), that it
    " returns at all is what is asserted here
    TRY.
        RAISE EXCEPTION TYPE lcx_sync_test.
      CATCH lcx_sync_test INTO lx.
        lv_position = zabaputil_cl_util_util_context=>error_get_source_position( lx ).
        cl_abap_unit_assert=>assert_equals( act = zabaputil_cl_util_util_context=>rtti_check_clike( lv_position )
                                            exp = abap_true ).
    ENDTRY.
  ENDMETHOD.

  METHOD attributes_unbound_is_empty.
    DATA lx TYPE REF TO cx_root.
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>error_get_attributes( lx ) ).
  ENDMETHOD.

  METHOD attributes_own_attribute.
    DATA lx TYPE REF TO lcx_sync_test.
    DATA lt_attri TYPE zabaputil_cl_util_util_context=>ty_t_name_value.
    FIELD-SYMBOLS <temp269> LIKE LINE OF lt_attri.
    DATA temp270 LIKE sy-tabix.
    CREATE OBJECT lx TYPE lcx_sync_test EXPORTING DETAIL = `the_detail`.
    lt_attri = zabaputil_cl_util_util_context=>error_get_attributes( lx ).
    temp270 = sy-tabix.
    READ TABLE lt_attri WITH KEY n = `MV_DETAIL` ASSIGNING <temp269>.
    sy-tabix = temp270.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( act = <temp269>-v
                                        exp = `the_detail` ).
  ENDMETHOD.

  METHOD attributes_skip_general.
    DATA lx TYPE REF TO lcx_sync_test.
    DATA lt_attri TYPE zabaputil_cl_util_util_context=>ty_t_name_value.
    DATA temp14 TYPE xsdboolean.
    DATA temp11 LIKE sy-subrc.
    DATA temp15 TYPE xsdboolean.
    DATA temp12 LIKE sy-subrc.
    DATA temp16 TYPE xsdboolean.
    DATA temp13 LIKE sy-subrc.
    DATA temp17 TYPE xsdboolean.
    DATA temp18 LIKE sy-subrc.
    CREATE OBJECT lx TYPE lcx_sync_test EXPORTING DETAIL = `the_detail`.
    lt_attri = zabaputil_cl_util_util_context=>error_get_attributes( lx ).
    " rendered by the caller or without information value
    READ TABLE lt_attri WITH KEY n = `PREVIOUS` TRANSPORTING NO FIELDS.
    temp11 = sy-subrc.
    temp14 = boolc( temp11 = 0 ).
    cl_abap_unit_assert=>assert_false( temp14 ).
    READ TABLE lt_attri WITH KEY n = `TEXTID` TRANSPORTING NO FIELDS.
    temp12 = sy-subrc.
    temp15 = boolc( temp12 = 0 ).
    cl_abap_unit_assert=>assert_false( temp15 ).
    " initial and non-printable attributes carry nothing to show
    READ TABLE lt_attri WITH KEY n = `MV_EMPTY` TRANSPORTING NO FIELDS.
    temp13 = sy-subrc.
    temp16 = boolc( temp13 = 0 ).
    cl_abap_unit_assert=>assert_false( temp16 ).
    READ TABLE lt_attri WITH KEY n = `MT_TAB` TRANSPORTING NO FIELDS.
    temp18 = sy-subrc.
    temp17 = boolc( temp18 = 0 ).
    cl_abap_unit_assert=>assert_false( temp17 ).
  ENDMETHOD.

  METHOD unassign_data_unbound.
    DATA lr_data TYPE REF TO data.
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>unassign_data( lr_data ) ).
  ENDMETHOD.

  METHOD unassign_object_unbound.
    DATA lr_data TYPE REF TO data.
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>unassign_object( lr_data ) ).
  ENDMETHOD.

  METHOD unassign_data_bound.
    DATA lv_str   TYPE string VALUE `payload`.
    DATA lr_inner TYPE REF TO data.
    DATA lr_outer TYPE REF TO data.
    FIELD-SYMBOLS <val> TYPE any.
    DATA lr_act TYPE REF TO data.

    GET REFERENCE OF lv_str INTO lr_inner.
    GET REFERENCE OF lr_inner INTO lr_outer.

    lr_act = zabaputil_cl_util_util_context=>unassign_data( lr_outer ).
    cl_abap_unit_assert=>assert_bound( lr_act ).
    ASSIGN lr_act->* TO <val>.
    cl_abap_unit_assert=>assert_equals( act = <val>
                                        exp = `payload` ).
  ENDMETHOD.

  METHOD unassign_object_bound.
    DATA lo_inner TYPE REF TO object.
    DATA lr_outer TYPE REF TO data.

    CREATE OBJECT lo_inner TYPE ltcl_test_app.
    GET REFERENCE OF lo_inner INTO lr_outer.

    cl_abap_unit_assert=>assert_equals( act = zabaputil_cl_util_util_context=>unassign_object( lr_outer )
                                        exp = lo_inner ).
  ENDMETHOD.

  METHOD unassign_data_dirty_subrc.
    " the guard is the field symbol, not sy-subrc: ASSIGN ref->* of an
    " unbound reference leaves sy-subrc untouched on some runtimes, so a
    " value left over from an earlier statement must not decide the answer.
    " Here a stale 4 must not suppress a perfectly good dereference
    DATA lv_str   TYPE string VALUE `payload`.
    DATA lr_inner TYPE REF TO data.
    DATA lr_outer TYPE REF TO data.
    DATA lt_empty TYPE string_table.
    FIELD-SYMBOLS <lv_none> TYPE string.

    GET REFERENCE OF lv_str INTO lr_inner.
    GET REFERENCE OF lr_inner INTO lr_outer.

    READ TABLE lt_empty INDEX 1 ASSIGNING <lv_none>.
    cl_abap_unit_assert=>assert_differs( act = sy-subrc
                                         exp = 0 ).

    cl_abap_unit_assert=>assert_bound( zabaputil_cl_util_util_context=>unassign_data( lr_outer ) ).
  ENDMETHOD.

  METHOD unassign_data_unbound_dirty.
    " and the other direction: a stale 0 must not let the unassigned field
    " symbol through into `result = <unassign>`
    DATA lr_data  TYPE REF TO data.
    DATA lt_one   TYPE string_table.
    FIELD-SYMBOLS <lv_one> TYPE string.

    INSERT `x` INTO TABLE lt_one.
    READ TABLE lt_one INDEX 1 ASSIGNING <lv_one>.
    cl_abap_unit_assert=>assert_subrc( ).

    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>unassign_data( lr_data ) ).
  ENDMETHOD.

  METHOD classname_unbound_is_empty.
    DATA lo_obj TYPE REF TO object.
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>rtti_get_classname_by_ref( lo_obj ) ).
  ENDMETHOD.

  METHOD filter_elementary_line_type.
    " a table without components used to lose every row, because the failing
    " ASSIGN COMPONENT 1 was read as "no more fields, nothing matched"
    DATA temp271 TYPE string_table.
    DATA lt_tab LIKE temp271.
    FIELD-SYMBOLS <temp273> LIKE LINE OF lt_tab.
    DATA temp274 LIKE sy-tabix.
    CLEAR temp271.
    INSERT `alpha` INTO TABLE temp271.
    INSERT `beta` INTO TABLE temp271.
    INSERT `gamma` INTO TABLE temp271.
    lt_tab = temp271.
    zabaputil_cl_util_util_context=>itab_filter_by_val( EXPORTING val = `et`
                                                   CHANGING  tab = lt_tab ).
    cl_abap_unit_assert=>assert_equals( act = lines( lt_tab )
                                        exp = 1 ).
    temp274 = sy-tabix.
    READ TABLE lt_tab INDEX 1 ASSIGNING <temp273>.
    sy-tabix = temp274.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( act = <temp273>
                                        exp = `beta` ).
  ENDMETHOD.

  METHOD struc_skips_complex_components.
    " only the elementary components survive - a nested structure or a
    " reference would raise an unhandled move error on the value assignment
    DATA:
      BEGIN OF ls_struc,
        name   TYPE string,
        tab    TYPE string_table,
        nested TYPE ltcl_test_app=>ty_row,
        ref    TYPE REF TO data,
        obj    TYPE REF TO object,
      END OF ls_struc.
    DATA lt_result TYPE zabaputil_cl_util_util_context=>ty_t_name_value.
    FIELD-SYMBOLS <temp275> LIKE LINE OF lt_result.
    DATA temp276 LIKE sy-tabix.
    FIELD-SYMBOLS <temp277> LIKE LINE OF lt_result.
    DATA temp278 LIKE sy-tabix.

    ls_struc-name = `the_name`.
    lt_result = zabaputil_cl_util_util_context=>itab_get_by_struc( ls_struc ).

    cl_abap_unit_assert=>assert_equals( act = lines( lt_result )
                                        exp = 1 ).
    temp276 = sy-tabix.
    READ TABLE lt_result INDEX 1 ASSIGNING <temp275>.
    sy-tabix = temp276.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( act = <temp275>-n
                                        exp = `NAME` ).
    temp278 = sy-tabix.
    READ TABLE lt_result INDEX 1 ASSIGNING <temp277>.
    sy-tabix = temp278.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( act = <temp277>-v
                                        exp = `the_name` ).
  ENDMETHOD.

  METHOD token_excluding_is_negated.
    DATA temp279 TYPE zabaputil_cl_util_util_context=>ty_t_range.
    DATA temp280 LIKE LINE OF temp279.
    DATA lt_range LIKE temp279.
    DATA lt_token TYPE zabaputil_cl_util_util_context=>ty_t_token.
    FIELD-SYMBOLS <temp281> LIKE LINE OF lt_token.
    DATA temp282 LIKE sy-tabix.
    CLEAR temp279.
    temp280-sign = `E`.
    temp280-option = `EQ`.
    temp280-low = `4711`.
    INSERT temp280 INTO TABLE temp279.
    lt_range = temp279.
    lt_token = zabaputil_cl_util_util_context=>filter_get_token_t_by_range_t( lt_range ).
    temp282 = sy-tabix.
    READ TABLE lt_token INDEX 1 ASSIGNING <temp281>.
    sy-tabix = temp282.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( act = <temp281>-text
                                        exp = `!(=4711)` ).
  ENDMETHOD.

  METHOD token_negated_roundtrip.
    " every negated token comes back as the range it was rendered from (or
    " its equivalent: I NE x is E EQ x)
    DATA temp283 TYPE zabaputil_cl_util_util_context=>ty_t_range.
    DATA temp284 LIKE LINE OF temp283.
    DATA lt_range LIKE temp283.
    DATA lt_token TYPE zabaputil_cl_util_util_context=>ty_t_token.
    DATA lt_back TYPE zabaputil_cl_util_util_context=>ty_t_range.
    DATA temp285 TYPE zabaputil_cl_util_util_context=>ty_s_range.
    FIELD-SYMBOLS <temp41> LIKE LINE OF lt_back.
    DATA temp42 LIKE sy-tabix.
    DATA temp286 TYPE zabaputil_cl_util_util_context=>ty_s_range.
    FIELD-SYMBOLS <temp43> LIKE LINE OF lt_back.
    DATA temp44 LIKE sy-tabix.
    DATA temp287 TYPE zabaputil_cl_util_util_context=>ty_s_range.
    FIELD-SYMBOLS <temp45> LIKE LINE OF lt_back.
    DATA temp46 LIKE sy-tabix.
    DATA temp288 TYPE zabaputil_cl_util_util_context=>ty_s_range.
    FIELD-SYMBOLS <temp47> LIKE LINE OF lt_back.
    DATA temp48 LIKE sy-tabix.
    DATA temp289 TYPE zabaputil_cl_util_util_context=>ty_s_range.
    FIELD-SYMBOLS <temp49> LIKE LINE OF lt_back.
    DATA temp50 LIKE sy-tabix.
    CLEAR temp283.
    CLEAR temp284.
    temp284-sign = `E`.
    temp284-option = `EQ`.
    temp284-low = `4711`.
    INSERT temp284 INTO TABLE temp283.
    CLEAR temp284.
    temp284-sign = `I`.
    temp284-option = `NE`.
    temp284-low = `4711`.
    INSERT temp284 INTO TABLE temp283.
    CLEAR temp284.
    temp284-sign = `I`.
    temp284-option = `NB`.
    temp284-low = `1`.
    temp284-high = `9`.
    INSERT temp284 INTO TABLE temp283.
    CLEAR temp284.
    temp284-sign = `I`.
    temp284-option = `NP`.
    temp284-low = `ab*`.
    INSERT temp284 INTO TABLE temp283.
    CLEAR temp284.
    temp284-sign = `E`.
    temp284-option = `NE`.
    temp284-low = `5`.
    INSERT temp284 INTO TABLE temp283.
    lt_range = temp283.
    lt_token = zabaputil_cl_util_util_context=>filter_get_token_t_by_range_t( lt_range ).
    lt_back = zabaputil_cl_util_util_context=>filter_get_range_t_by_token_t( lt_token ).

    CLEAR temp285.
    temp285-sign = `E`.
    temp285-option = `EQ`.
    temp285-low = `4711`.
    temp42 = sy-tabix.
    READ TABLE lt_back INDEX 1 ASSIGNING <temp41>.
    sy-tabix = temp42.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = temp285
                                        act = <temp41> ).
    CLEAR temp286.
    temp286-sign = `E`.
    temp286-option = `EQ`.
    temp286-low = `4711`.
    temp44 = sy-tabix.
    READ TABLE lt_back INDEX 2 ASSIGNING <temp43>.
    sy-tabix = temp44.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = temp286
                                        act = <temp43> ).
    CLEAR temp287.
    temp287-sign = `E`.
    temp287-option = `BT`.
    temp287-low = `1`.
    temp287-high = `9`.
    temp46 = sy-tabix.
    READ TABLE lt_back INDEX 3 ASSIGNING <temp45>.
    sy-tabix = temp46.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = temp287
                                        act = <temp45> ).
    CLEAR temp288.
    temp288-sign = `E`.
    temp288-option = `CP`.
    temp288-low = `ab*`.
    temp48 = sy-tabix.
    READ TABLE lt_back INDEX 4 ASSIGNING <temp47>.
    sy-tabix = temp48.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = temp288
                                        act = <temp47> ).
    CLEAR temp289.
    temp289-sign = `I`.
    temp289-option = `EQ`.
    temp289-low = `5`.
    temp50 = sy-tabix.
    READ TABLE lt_back INDEX 5 ASSIGNING <temp49>.
    sy-tabix = temp50.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = temp289
                                        act = <temp49> ).
  ENDMETHOD.

  METHOD token_including_unchanged.
    DATA temp290 TYPE zabaputil_cl_util_util_context=>ty_t_range.
    DATA temp291 LIKE LINE OF temp290.
    DATA lt_range LIKE temp290.
    DATA lt_token TYPE zabaputil_cl_util_util_context=>ty_t_token.
    FIELD-SYMBOLS <temp292> LIKE LINE OF lt_token.
    DATA temp293 LIKE sy-tabix.
    CLEAR temp290.
    temp291-sign = `I`.
    temp291-option = `EQ`.
    temp291-low = `4711`.
    INSERT temp291 INTO TABLE temp290.
    lt_range = temp290.
    lt_token = zabaputil_cl_util_util_context=>filter_get_token_t_by_range_t( lt_range ).
    temp293 = sy-tabix.
    READ TABLE lt_token INDEX 1 ASSIGNING <temp292>.
    sy-tabix = temp293.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( act = <temp292>-text
                                        exp = `=4711` ).
  ENDMETHOD.

  METHOD url_lower_case_encoded_equals.
    " RFC 3986 allows lowercase hex digits in percent-encodings, so the
    " packed value decodes %3d the same way as %3D
    DATA lt_param TYPE zabaputil_cl_util_util_context=>ty_t_name_value.
    FIELD-SYMBOLS <temp294> LIKE LINE OF lt_param.
    DATA temp295 LIKE sy-tabix.
    lt_param = zabaputil_cl_util_util_context=>url_param_get_tab( `?sap-startup-params=name%3dvalue` ).
    temp295 = sy-tabix.
    READ TABLE lt_param WITH KEY n = `name` ASSIGNING <temp294>.
    sy-tabix = temp295.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( act = <temp294>-v
                                        exp = `value` ).
  ENDMETHOD.

  METHOD url_startup_params_first.
    " sap-startup-params as the first/only parameter has no leading & to
    " match on - the wrapper used to stay in the parameter name
    DATA lt_param TYPE zabaputil_cl_util_util_context=>ty_t_name_value.
    FIELD-SYMBOLS <temp296> LIKE LINE OF lt_param.
    DATA temp297 LIKE sy-tabix.
    lt_param = zabaputil_cl_util_util_context=>url_param_get_tab( `?sap-startup-params=name%3Dvalue` ).
    temp297 = sy-tabix.
    READ TABLE lt_param WITH KEY n = `name` ASSIGNING <temp296>.
    sy-tabix = temp297.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( act = <temp296>-v
                                        exp = `value` ).
  ENDMETHOD.

  METHOD url_encoded_value_survives.
    " decoding the WHOLE query first tore every legitimately encoded `&`
    " apart: `a=x%26y` became the two parameters a=x and y= , and
    " url_param_create_url wrote the damage back into every generated link.
    " Only the sap-startup-params value is decoded now
    DATA lt_param TYPE zabaputil_cl_util_util_context=>ty_t_name_value.
    FIELD-SYMBOLS <temp298> LIKE LINE OF lt_param.
    DATA temp299 LIKE sy-tabix.
    FIELD-SYMBOLS <temp300> LIKE LINE OF lt_param.
    DATA temp301 LIKE sy-tabix.
    lt_param = zabaputil_cl_util_util_context=>url_param_get_tab( `?a=x%26y&b=2` ).
    cl_abap_unit_assert=>assert_equals( act = lines( lt_param )
                                        exp = 2 ).
    temp299 = sy-tabix.
    READ TABLE lt_param WITH KEY n = `a` ASSIGNING <temp298>.
    sy-tabix = temp299.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( act = <temp298>-v
                                        exp = `x%26y` ).
    temp301 = sy-tabix.
    READ TABLE lt_param WITH KEY n = `b` ASSIGNING <temp300>.
    sy-tabix = temp301.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( act = <temp300>-v
                                        exp = `2` ).
  ENDMETHOD.

  METHOD url_second_question_is_value.
    " the cut is at the FIRST `?` only - a later one is a legal, unencoded
    " character of a value, and cutting there dropped every parameter
    " before it
    DATA lt_param TYPE zabaputil_cl_util_util_context=>ty_t_name_value.
    FIELD-SYMBOLS <temp302> LIKE LINE OF lt_param.
    DATA temp303 LIKE sy-tabix.
    FIELD-SYMBOLS <temp304> LIKE LINE OF lt_param.
    DATA temp305 LIKE sy-tabix.
    lt_param = zabaputil_cl_util_util_context=>url_param_get_tab( `?app_start=zcl_x&title=why?` ).
    temp303 = sy-tabix.
    READ TABLE lt_param WITH KEY n = `app_start` ASSIGNING <temp302>.
    sy-tabix = temp303.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( act = <temp302>-v
                                        exp = `zcl_x` ).
    temp305 = sy-tabix.
    READ TABLE lt_param WITH KEY n = `title` ASSIGNING <temp304>.
    sy-tabix = temp305.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( act = <temp304>-v
                                        exp = `why?` ).
  ENDMETHOD.

  METHOD url_startup_with_siblings.
    " the packed value is unwrapped in place: what stood next to
    " sap-startup-params in the query stays a parameter of its own
    DATA lt_param TYPE zabaputil_cl_util_util_context=>ty_t_name_value.
    FIELD-SYMBOLS <temp306> LIKE LINE OF lt_param.
    DATA temp307 LIKE sy-tabix.
    FIELD-SYMBOLS <temp308> LIKE LINE OF lt_param.
    DATA temp309 LIKE sy-tabix.
    FIELD-SYMBOLS <temp310> LIKE LINE OF lt_param.
    DATA temp311 LIKE sy-tabix.
    lt_param = zabaputil_cl_util_util_context=>url_param_get_tab(
                         `?sap-ui-tech=x&sap-startup-params=name%3Dvalue%26other%3D2&sap-lang=EN` ).
    temp307 = sy-tabix.
    READ TABLE lt_param WITH KEY n = `name` ASSIGNING <temp306>.
    sy-tabix = temp307.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( act = <temp306>-v
                                        exp = `value` ).
    temp309 = sy-tabix.
    READ TABLE lt_param WITH KEY n = `other` ASSIGNING <temp308>.
    sy-tabix = temp309.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( act = <temp308>-v
                                        exp = `2` ).
    temp311 = sy-tabix.
    READ TABLE lt_param WITH KEY n = `sap-lang` ASSIGNING <temp310>.
    sy-tabix = temp311.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( act = <temp310>-v
                                        exp = `EN` ).
  ENDMETHOD.

  METHOD url_full_url_with_path.
    " a full URL, not just a query string - the path in front of the first
    " `?` is not a parameter
    DATA lt_param TYPE zabaputil_cl_util_util_context=>ty_t_name_value.
    FIELD-SYMBOLS <temp312> LIKE LINE OF lt_param.
    DATA temp313 LIKE sy-tabix.
    lt_param = zabaputil_cl_util_util_context=>url_param_get_tab(
                         `https://host/sap/bc/z2ui5?app_start=zcl_x&b=2` ).
    cl_abap_unit_assert=>assert_equals( act = lines( lt_param )
                                        exp = 2 ).
    temp313 = sy-tabix.
    READ TABLE lt_param WITH KEY n = `app_start` ASSIGNING <temp312>.
    sy-tabix = temp313.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( act = <temp312>-v
                                        exp = `zcl_x` ).
  ENDMETHOD.

  METHOD build_rap_row.

    DATA lt_comp TYPE cl_abap_structdescr=>component_table.
    DATA lo_struct TYPE REF TO cl_abap_structdescr.
    FIELD-SYMBOLS <row>  TYPE any.
    FIELD-SYMBOLS <comp> TYPE any.

    DATA lo_string TYPE REF TO cl_abap_elemdescr.
    DATA temp314 TYPE abap_componentdescr.
    DATA temp315 TYPE abap_componentdescr.
      DATA temp316 TYPE abap_componentdescr.
      DATA temp51 TYPE abap_component_tab.
      DATA temp52 LIKE LINE OF temp51.
    lo_string = cl_abap_elemdescr=>get_string( ).

    CLEAR temp314.
    temp314-name = `%CID`.
    temp314-type = lo_string.
    INSERT temp314 INTO TABLE lt_comp.
    CLEAR temp315.
    temp315-name = `%MSG`.
    temp315-type = lo_string.
    INSERT temp315 INTO TABLE lt_comp.
    IF fail >= 0.
      CLEAR temp316.
      temp316-name = `%FAIL`.
      CLEAR temp51.
      temp52-name = `CAUSE`.
      temp52-type = cl_abap_elemdescr=>get_i( ).
      INSERT temp52 INTO TABLE temp51.
      temp316-type = cl_abap_structdescr=>create( temp51 ).
      INSERT temp316 INTO TABLE lt_comp.
    ENDIF.

    " the handle in a variable: TYPE HANDLE takes no functional method call
    lo_struct = cl_abap_structdescr=>create( lt_comp ).
    CREATE DATA result TYPE HANDLE lo_struct.
    ASSIGN result->* TO <row>.

    ASSIGN COMPONENT `%CID` OF STRUCTURE <row> TO <comp>.
    <comp> = cid.

    ASSIGN COMPONENT `%MSG` OF STRUCTURE <row> TO <comp>.
    <comp> = msg.

    IF fail >= 0.
      ASSIGN COMPONENT `%FAIL-CAUSE` OF STRUCTURE <row> TO <comp>.
      <comp> = fail.
    ENDIF.

  ENDMETHOD.

  METHOD rap_row_msg_carries_meta.
    " the meta block is built lazily now - a row that DOES carry a message
    " must still get it. The row is built through RTTI: `%CID` is no legal
    " component name in a locally declared type
    DATA lr_row TYPE REF TO data.
    FIELD-SYMBOLS <row> TYPE any.
    DATA lt_msg TYPE zabaputil_cl_util_util_context=>ty_t_msg.
    FIELD-SYMBOLS <temp317> LIKE LINE OF lt_msg.
    DATA temp318 LIKE sy-tabix.
    FIELD-SYMBOLS <temp53> LIKE LINE OF <temp317>-t_meta.
    DATA temp54 LIKE sy-tabix.
    lr_row = build_rap_row( cid  = `CID_1`
                                  msg  = `the_message`
                                  fail = -1 ).
    ASSIGN lr_row->* TO <row>.

    lt_msg = zabaputil_cl_util_util_context=>msg_get_t( <row> ).

    cl_abap_unit_assert=>assert_equals( act = lines( lt_msg )
                                        exp = 1 ).
    temp318 = sy-tabix.
    READ TABLE lt_msg INDEX 1 ASSIGNING <temp317>.
    sy-tabix = temp318.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    temp54 = sy-tabix.
    READ TABLE <temp317>-t_meta WITH KEY n = `cid` ASSIGNING <temp53>.
    sy-tabix = temp54.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( act = <temp53>-v
                                        exp = `CID_1` ).
  ENDMETHOD.

  METHOD rap_row_fail_carries_meta.
    " the %FAIL branch is reached without the %MSG branch having built the
    " block - it has to build it itself, or the meta silently went missing
    " on exactly the rows that failed
    DATA lr_row TYPE REF TO data.
    FIELD-SYMBOLS <row> TYPE any.
    DATA lt_msg TYPE zabaputil_cl_util_util_context=>ty_t_msg.
    FIELD-SYMBOLS <temp319> LIKE LINE OF lt_msg.
    DATA temp320 LIKE sy-tabix.
    FIELD-SYMBOLS <temp321> LIKE LINE OF lt_msg.
    DATA temp322 LIKE sy-tabix.
    FIELD-SYMBOLS <temp55> LIKE LINE OF <temp321>-t_meta.
    DATA temp56 LIKE sy-tabix.
    lr_row = build_rap_row( cid  = `CID_2`
                                  msg  = ``
                                  fail = 1 ).
    ASSIGN lr_row->* TO <row>.

    lt_msg = zabaputil_cl_util_util_context=>msg_get_t( <row> ).

    cl_abap_unit_assert=>assert_equals( act = lines( lt_msg )
                                        exp = 1 ).
    temp320 = sy-tabix.
    READ TABLE lt_msg INDEX 1 ASSIGNING <temp319>.
    sy-tabix = temp320.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( act = <temp319>-type
                                        exp = `E` ).
    temp322 = sy-tabix.
    READ TABLE lt_msg INDEX 1 ASSIGNING <temp321>.
    sy-tabix = temp322.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    temp56 = sy-tabix.
    READ TABLE <temp321>-t_meta WITH KEY n = `cid` ASSIGNING <temp55>.
    sy-tabix = temp56.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( act = <temp55>-v
                                        exp = `CID_2` ).
  ENDMETHOD.

  METHOD rap_row_quiet_row_is_empty.
    " the common row: neither a filled %MSG nor a %FAIL. Nothing is
    " reported and - the point of the change - no meta block is built
    DATA lr_row TYPE REF TO data.
    FIELD-SYMBOLS <row> TYPE any.
    lr_row = build_rap_row( cid  = `CID_3`
                                  msg  = ``
                                  fail = -1 ).
    ASSIGN lr_row->* TO <row>.

    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>msg_get_t( <row> ) ).
  ENDMETHOD.

  METHOD msg_box_empty_is_skipped.
    DATA lv_empty TYPE string.
    DATA ls_box TYPE zabaputil_cl_util_util_context=>ty_s_msg_box.
    ls_box = zabaputil_cl_util_util_context=>ui5_msg_box_format( lv_empty ).
    cl_abap_unit_assert=>assert_equals( act = ls_box-skip
                                        exp = abap_true ).
    cl_abap_unit_assert=>assert_initial( ls_box-text ).
  ENDMETHOD.

  METHOD msg_box_single_message.
    DATA ls_box TYPE zabaputil_cl_util_util_context=>ty_s_msg_box.
    ls_box = zabaputil_cl_util_util_context=>ui5_msg_box_format( `the_message` ).
    cl_abap_unit_assert=>assert_equals( act = ls_box-skip
                                        exp = abap_false ).
    cl_abap_unit_assert=>assert_equals( act = ls_box-text
                                        exp = `the_message` ).
    " title and type come from the message type, both are always filled
    cl_abap_unit_assert=>assert_not_initial( ls_box-title ).
    cl_abap_unit_assert=>assert_equals( act = ls_box-type
                                        exp = to_lower( ls_box-title ) ).
    cl_abap_unit_assert=>assert_initial( ls_box-details ).
  ENDMETHOD.

  METHOD msg_box_several_messages.
    DATA temp323 TYPE zabaputil_cl_util_util_context=>ty_t_msg.
    DATA temp324 LIKE LINE OF temp323.
    DATA lt_msg LIKE temp323.
    DATA ls_box TYPE zabaputil_cl_util_util_context=>ty_s_msg_box.
    CLEAR temp323.
    temp324-type = `E`.
    temp324-text = `first`.
    INSERT temp324 INTO TABLE temp323.
    temp324-type = `E`.
    temp324-text = `second`.
    INSERT temp324 INTO TABLE temp323.
    lt_msg = temp323.
    ls_box = zabaputil_cl_util_util_context=>ui5_msg_box_format( lt_msg ).
    cl_abap_unit_assert=>assert_equals( act = ls_box-skip
                                        exp = abap_false ).
    cl_abap_unit_assert=>assert_char_cp( act = ls_box-text
                                         exp = `*2*` ).
    cl_abap_unit_assert=>assert_char_cp( act = ls_box-details
                                         exp = `*<li>first</li>*<li>second</li>*` ).
    " type/title of the box come from the FIRST message, not from the last
    cl_abap_unit_assert=>assert_not_initial( ls_box-title ).
    cl_abap_unit_assert=>assert_equals( act = ls_box-type
                                        exp = to_lower( ls_box-title ) ).
  ENDMETHOD.

ENDCLASS.

"! ================================================================
"! ui5_data_box_format - everything a box can be built from that is
"! not a message, plus rtti_check_table_standard
"! ================================================================
CLASS ltcl_data_box DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PUBLIC SECTION.
    TYPES:
      BEGIN OF ty_s_node,
        name TYPE string,
        next TYPE REF TO data,
      END OF ty_s_node.

  PRIVATE SECTION.

    " elementary values
    METHODS char_is_its_own_text        FOR TESTING.
    METHODS char_empty_is_not_skipped   FOR TESTING.
    METHODS char_markup_moves_to_detail FOR TESTING.
    METHODS number_is_trimmed           FOR TESTING.
    METHODS date_renders                FOR TESTING.

    " complex values
    METHODS empty_table_is_skipped      FOR TESTING.
    METHODS empty_struct_is_skipped     FOR TESTING.
    METHODS table_headline_and_list     FOR TESTING.
    METHODS table_one_entry_is_singular FOR TESTING.
    METHODS table_row_cap_is_announced  FOR TESTING.
    METHODS struct_headline_and_fields  FOR TESTING.
    METHODS object_headline_and_attris  FOR TESTING.
    METHODS exception_renders_its_text  FOR TESTING.
    METHODS dref_renders_the_target     FOR TESTING.
    METHODS cycle_stops_at_depth        FOR TESTING.

    " escaping and the text cap
    METHODS values_are_escaped          FOR TESTING.
    METHODS plain_text_is_capped        FOR TESTING.

    " the hand-over from ui5_msg_box_format
    METHODS non_message_struct_skips    FOR TESTING.

    " rtti_check_table_standard
    METHODS table_standard_true         FOR TESTING.
    METHODS table_sorted_false          FOR TESTING.
    METHODS table_hashed_false          FOR TESTING.
    METHODS table_non_table_false       FOR TESTING.

ENDCLASS.

CLASS ltcl_data_box IMPLEMENTATION.

  METHOD char_is_its_own_text.
    DATA ls_box TYPE zabaputil_cl_util_util_context=>ty_s_msg_box.
    ls_box = zabaputil_cl_util_util_context=>ui5_data_box_format( `plain text` ).
    cl_abap_unit_assert=>assert_equals( act = ls_box-skip
                                        exp = abap_false ).
    cl_abap_unit_assert=>assert_equals( act = ls_box-text
                                        exp = `plain text` ).
    cl_abap_unit_assert=>assert_initial( ls_box-details ).
  ENDMETHOD.

  METHOD char_empty_is_not_skipped.
    " an empty character value is the shape a plain text box has always
    " had, and is not this method's to turn into silence
    DATA lv_empty TYPE string.
    DATA ls_box TYPE zabaputil_cl_util_util_context=>ty_s_msg_box.
    ls_box = zabaputil_cl_util_util_context=>ui5_data_box_format( lv_empty ).
    cl_abap_unit_assert=>assert_equals( act = ls_box-skip
                                        exp = abap_false ).
    cl_abap_unit_assert=>assert_initial( ls_box-text ).
  ENDMETHOD.

  METHOD char_markup_moves_to_detail.
    " markup in the box text would be shown as the tags it is written with,
    " so it goes into the details and the plain text behind it stays the
    " headline
    DATA ls_box TYPE zabaputil_cl_util_util_context=>ty_s_msg_box.
    DATA temp18 TYPE xsdboolean.
    DATA temp19 TYPE xsdboolean.
    DATA temp20 TYPE xsdboolean.
    ls_box = zabaputil_cl_util_util_context=>ui5_data_box_format( `<b>bold</b> and <i>italic</i>` ).
    cl_abap_unit_assert=>assert_equals( act = ls_box-details
                                        exp = `<b>bold</b> and <i>italic</i>` ).
    temp18 = boolc( ls_box-text CS `<b>` ).
    cl_abap_unit_assert=>assert_false( temp18 ).
    temp19 = boolc( ls_box-text CS `bold` ).
    cl_abap_unit_assert=>assert_true( temp19 ).
    temp20 = boolc( ls_box-text CS `italic` ).
    cl_abap_unit_assert=>assert_true( temp20 ).
  ENDMETHOD.

  METHOD number_is_trimmed.
    " a number reaches a character target right-aligned in the length its
    " type needs - ` 42` is not what the value says
    DATA lv_int TYPE i VALUE 42.
    DATA ls_box TYPE zabaputil_cl_util_util_context=>ty_s_msg_box.
    ls_box = zabaputil_cl_util_util_context=>ui5_data_box_format( lv_int ).
    cl_abap_unit_assert=>assert_equals( act = ls_box-text
                                        exp = `42` ).
    cl_abap_unit_assert=>assert_initial( ls_box-details ).
  ENDMETHOD.

  METHOD date_renders.
    DATA lv_date TYPE d VALUE '20260904'.
    DATA ls_box TYPE zabaputil_cl_util_util_context=>ty_s_msg_box.
    ls_box = zabaputil_cl_util_util_context=>ui5_data_box_format( lv_date ).
    cl_abap_unit_assert=>assert_equals( act = ls_box-text
                                        exp = `20260904` ).
  ENDMETHOD.

  METHOD empty_table_is_skipped.
    " a caller that hands over the result table of a call it just made
    " expects no box when the call returned nothing
    DATA lt_empty TYPE string_table.
    cl_abap_unit_assert=>assert_equals(
        act = zabaputil_cl_util_util_context=>ui5_data_box_format( lt_empty )-skip
        exp = abap_true ).
  ENDMETHOD.

  METHOD empty_struct_is_skipped.
    TYPES: BEGIN OF ty_s,
             alpha TYPE string,
             beta  TYPE i,
           END OF ty_s.
    DATA ls_empty TYPE ty_s.
    cl_abap_unit_assert=>assert_equals(
        act = zabaputil_cl_util_util_context=>ui5_data_box_format( ls_empty )-skip
        exp = abap_true ).
  ENDMETHOD.

  METHOD table_headline_and_list.
    DATA lt_tab TYPE string_table.
    DATA ls_box TYPE zabaputil_cl_util_util_context=>ty_s_msg_box.

    INSERT `first` INTO TABLE lt_tab.
    INSERT `second` INTO TABLE lt_tab.

    ls_box = zabaputil_cl_util_util_context=>ui5_data_box_format( lt_tab ).
    cl_abap_unit_assert=>assert_equals( act = ls_box-skip
                                        exp = abap_false ).
    cl_abap_unit_assert=>assert_equals( act = ls_box-text
                                        exp = `Table with 2 entries` ).
    " rows are an ORDERED list - the position of a row is information
    cl_abap_unit_assert=>assert_char_cp( act = ls_box-details
                                         exp = `<ol>*<li>first</li>*<li>second</li>*</ol>` ).
  ENDMETHOD.

  METHOD table_one_entry_is_singular.
    DATA lt_tab TYPE string_table.

    INSERT `only` INTO TABLE lt_tab.

    cl_abap_unit_assert=>assert_equals(
        act = zabaputil_cl_util_util_context=>ui5_data_box_format( lt_tab )-text
        exp = `Table with 1 entry` ).
  ENDMETHOD.

  METHOD table_row_cap_is_announced.
    " the cap is announced in the output rather than applied silently -
    " a truncated dump that does not say so is a wrong dump
    DATA lt_tab TYPE string_table.
    DATA lv_no  TYPE i.
      DATA temp325 LIKE LINE OF lt_tab.
    DATA ls_box TYPE zabaputil_cl_util_util_context=>ty_s_msg_box.
    DATA temp21 TYPE xsdboolean.

    DO 120 TIMES.
      lv_no = lv_no + 1.
      temp325 = |row{ lv_no }|.
      INSERT temp325 INTO TABLE lt_tab.
    ENDDO.

    ls_box = zabaputil_cl_util_util_context=>ui5_data_box_format( lt_tab ).
    cl_abap_unit_assert=>assert_equals( act = ls_box-text
                                        exp = `Table with 120 entries` ).
    cl_abap_unit_assert=>assert_char_cp( act = ls_box-details
                                         exp = `*20 more entries*` ).
    cl_abap_unit_assert=>assert_char_cp( act = ls_box-details
                                         exp = `*<li>row100</li>*` ).
    temp21 = boolc( ls_box-details CS `<li>row101</li>` ).
    cl_abap_unit_assert=>assert_false( temp21 ).
  ENDMETHOD.

  METHOD struct_headline_and_fields.
    TYPES: BEGIN OF ty_s,
             alpha TYPE string,
             beta  TYPE i,
           END OF ty_s.
    DATA ls_val TYPE ty_s.
    DATA ls_box TYPE zabaputil_cl_util_util_context=>ty_s_msg_box.

    ls_val-alpha = `the_value`.
    ls_val-beta  = 7.

    ls_box = zabaputil_cl_util_util_context=>ui5_data_box_format( ls_val ).
    cl_abap_unit_assert=>assert_equals( act = ls_box-text
                                        exp = `Structure with 2 fields` ).
    cl_abap_unit_assert=>assert_char_cp( act = ls_box-details
                                         exp = `*<strong>ALPHA</strong>: the_value*` ).
    cl_abap_unit_assert=>assert_char_cp( act = ls_box-details
                                         exp = `*<strong>BETA</strong>: 7*` ).
  ENDMETHOD.

  METHOD object_headline_and_attris.
    DATA lo_obj TYPE REF TO ltcl_test_app.
    DATA ls_box TYPE zabaputil_cl_util_util_context=>ty_s_msg_box.
    DATA temp22 TYPE xsdboolean.
    DATA temp23 TYPE xsdboolean.
    CREATE OBJECT lo_obj TYPE ltcl_test_app.
    lo_obj->mv_val = `instance_state`.

    ls_box = zabaputil_cl_util_util_context=>ui5_data_box_format( lo_obj ).
    cl_abap_unit_assert=>assert_equals( act = ls_box-text
                                        exp = `Object LTCL_TEST_APP` ).
    cl_abap_unit_assert=>assert_char_cp( act = ls_box-details
                                         exp = `*<strong>MV_VAL</strong>: instance_state*` ).
    " a constant belongs to the type and a class attribute to nobody -
    " neither is this instance's state
    temp22 = boolc( ls_box-details CS `SV_STATUS` ).
    cl_abap_unit_assert=>assert_false( temp22 ).
    temp23 = boolc( ls_box-details CS `SV_VAR` ).
    cl_abap_unit_assert=>assert_false( temp23 ).
  ENDMETHOD.

  METHOD exception_renders_its_text.
    " an exception carries its own text, and that text is the whole story -
    " its attributes are the placeholders already substituted into it
    DATA lx TYPE REF TO zabaputil_cx_util_util_error.
    DATA ls_box TYPE zabaputil_cl_util_util_context=>ty_s_msg_box.
    DATA temp24 TYPE xsdboolean.
    CREATE OBJECT lx TYPE zabaputil_cx_util_util_error EXPORTING val = `the_failure`.

    ls_box = zabaputil_cl_util_util_context=>ui5_data_box_format( lx ).
    cl_abap_unit_assert=>assert_char_cp( act = ls_box-text
                                         exp = `Object ZABAPUTIL_CX_UTIL_UTIL_ERROR*` ).
    cl_abap_unit_assert=>assert_char_cp( act = ls_box-details
                                         exp = `*the_failure*` ).
    temp24 = boolc( ls_box-details CS `<strong>MS_ERROR` ).
    cl_abap_unit_assert=>assert_false( temp24 ).
  ENDMETHOD.

  METHOD dref_renders_the_target.
    DATA lv_str  TYPE string VALUE `behind_the_reference`.
    DATA lr_data TYPE REF TO data.

    GET REFERENCE OF lv_str INTO lr_data.

    cl_abap_unit_assert=>assert_char_cp(
        act = zabaputil_cl_util_util_context=>ui5_data_box_format( lr_data )-details
        exp = `*behind_the_reference*` ).
  ENDMETHOD.

  METHOD cycle_stops_at_depth.
    " a structure that points at itself: the walk has to stop, and say in
    " the output where it did, instead of running the stack out
    DATA ls_node TYPE ty_s_node.
    DATA ls_box TYPE zabaputil_cl_util_util_context=>ty_s_msg_box.

    ls_node-name = `loop`.
    GET REFERENCE OF ls_node INTO ls_node-next.

    ls_box = zabaputil_cl_util_util_context=>ui5_data_box_format( ls_node ).
    cl_abap_unit_assert=>assert_char_cp( act = ls_box-details
                                         exp = `*<em>...</em>*` ).
  ENDMETHOD.

  METHOD values_are_escaped.
    " every rendered value goes through the catalogue's own escaping - a
    " value is data, never markup of the report it appears in
    TYPES: BEGIN OF ty_s,
             payload TYPE string,
           END OF ty_s.
    DATA ls_val TYPE ty_s.
    DATA ls_box TYPE zabaputil_cl_util_util_context=>ty_s_msg_box.
    DATA temp25 TYPE xsdboolean.

    ls_val-payload = `<script>alert("x")</script>`.

    ls_box = zabaputil_cl_util_util_context=>ui5_data_box_format( ls_val ).
    temp25 = boolc( ls_box-details CS `<script>` ).
    cl_abap_unit_assert=>assert_false( temp25 ).
    cl_abap_unit_assert=>assert_char_cp( act = ls_box-details
                                         exp = `*&lt;script&gt;*` ).
  ENDMETHOD.

  METHOD plain_text_is_capped.
    " the headline is one line of a box - what does not fit is in the
    " details anyway, and the cut says that it was cut
    DATA lv_markup TYPE string.
    DATA lv_no     TYPE i.
    DATA ls_box TYPE zabaputil_cl_util_util_context=>ty_s_msg_box.

    lv_markup = `<p>`.
    DO 60 TIMES.
      lv_no = lv_no + 1.
      lv_markup = lv_markup && |word{ lv_no } |.
    ENDDO.
    lv_markup = lv_markup && `</p>`.

    ls_box = zabaputil_cl_util_util_context=>ui5_data_box_format( lv_markup ).
    cl_abap_unit_assert=>assert_equals( act = ls_box-details
                                        exp = lv_markup ).
    cl_abap_unit_assert=>assert_char_cp( act = ls_box-text
                                         exp = `*...` ).
    cl_abap_unit_assert=>assert_equals( act = strlen( ls_box-text )
                                        exp = 203 ).
  ENDMETHOD.

  METHOD non_message_struct_skips.
    " the hand-over: a structure carrying none of the message components
    " is data, not a message. ui5_msg_box_format says so with `skip`, and
    " that is what lets a caller fall through to ui5_data_box_format
    TYPES: BEGIN OF ty_s,
             alpha TYPE string,
             beta  TYPE i,
           END OF ty_s.
    DATA ls_val TYPE ty_s.
    DATA ls_data TYPE zabaputil_cl_util_util_context=>ty_s_msg_box.

    ls_val-alpha = `not_a_message`.
    ls_val-beta  = 3.

    cl_abap_unit_assert=>assert_equals(
        act = zabaputil_cl_util_util_context=>ui5_msg_box_format( ls_val )-skip
        exp = abap_true ).

    " and the fall-through has something to show
    ls_data = zabaputil_cl_util_util_context=>ui5_data_box_format( ls_val ).
    cl_abap_unit_assert=>assert_equals( act = ls_data-skip
                                        exp = abap_false ).
    cl_abap_unit_assert=>assert_char_cp( act = ls_data-details
                                         exp = `*not_a_message*` ).
  ENDMETHOD.

  METHOD table_standard_true.
    TYPES temp32 TYPE STANDARD TABLE OF string WITH DEFAULT KEY.
DATA lt_tab  TYPE temp32.
    DATA lr_data TYPE REF TO data.

    GET REFERENCE OF lt_tab INTO lr_data.

    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>rtti_check_table_standard( lr_data ) ).
  ENDMETHOD.

  METHOD table_sorted_false.
    TYPES temp33 TYPE SORTED TABLE OF string WITH UNIQUE KEY table_line.
DATA lt_tab  TYPE temp33.
    DATA lr_data TYPE REF TO data.

    GET REFERENCE OF lt_tab INTO lr_data.

    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>rtti_check_table_standard( lr_data ) ).
  ENDMETHOD.

  METHOD table_hashed_false.
    TYPES temp34 TYPE HASHED TABLE OF string WITH UNIQUE KEY table_line.
DATA lt_tab  TYPE temp34.
    DATA lr_data TYPE REF TO data.

    GET REFERENCE OF lt_tab INTO lr_data.

    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>rtti_check_table_standard( lr_data ) ).
  ENDMETHOD.

  METHOD table_non_table_false.
    " (the unbound reference has no test here: the transpiled
    " describe_by_data_ref throws a raw runtime error the CATCH does not
    " see, where ABAP raises a catchable exception)
    DATA lv_str  TYPE string.
    DATA lr_data TYPE REF TO data.

    GET REFERENCE OF lv_str INTO lr_data.

    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>rtti_check_table_standard( lr_data ) ).
  ENDMETHOD.

ENDCLASS.


" methods harvested from abap2UI5 (z2ui5_cl_ui5_util_context, 2026-10): the
" generic escape, string, URL and HTTP helpers its core classes carried
CLASS ltcl_sync_core_helpers DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.
    METHODS test_url_origin        FOR TESTING RAISING cx_static_check.
    METHODS test_etag_match_rules  FOR TESTING RAISING cx_static_check.
    METHODS test_escape_json       FOR TESTING RAISING cx_static_check.
    METHODS test_escape_js         FOR TESTING RAISING cx_static_check.
    METHODS test_escape_xml        FOR TESTING RAISING cx_static_check.
    METHODS test_base64_roundtrip  FOR TESTING RAISING cx_static_check.
    METHODS test_truncate          FOR TESTING RAISING cx_static_check.
    METHODS test_filter_chars      FOR TESTING RAISING cx_static_check.
    METHODS test_cut_at            FOR TESTING RAISING cx_static_check.
    METHODS test_url_authority     FOR TESTING RAISING cx_static_check.
    METHODS test_hash_checksum     FOR TESTING RAISING cx_static_check.
    METHODS test_ui5_binding_literal FOR TESTING RAISING cx_static_check.
    METHODS test_ui5_handler_string FOR TESTING RAISING cx_static_check.
    METHODS test_ui5_braces_balanced FOR TESTING RAISING cx_static_check.

ENDCLASS.

CLASS ltcl_sync_core_helpers IMPLEMENTATION.

  METHOD test_ui5_binding_literal.

    cl_abap_unit_assert=>assert_equals( exp = `a \{/PATH\} \\\\server`
                                        act = zabaputil_cl_util_util_context=>ui5_escape_binding_literal( `a {/PATH} \\server` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `plain`
                                        act = zabaputil_cl_util_util_context=>ui5_escape_binding_literal( `plain` ) ).

  ENDMETHOD.

  METHOD test_ui5_handler_string.

    DATA lv_raw TYPE string.
    lv_raw = `it's a\b` && zabaputil_cl_util_util_context=>cv_char_util_cr_lf && `c`.
    cl_abap_unit_assert=>assert_equals( exp = `it\'s a\\b\nc`
                                        act = zabaputil_cl_util_util_context=>ui5_escape_handler_string( lv_raw ) ).
    cl_abap_unit_assert=>assert_equals( exp = `EVENT_ID`
                                        act = zabaputil_cl_util_util_context=>ui5_escape_handler_string( `EVENT_ID` ) ).

  ENDMETHOD.

  METHOD test_ui5_braces_balanced.

    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>ui5_check_braces_balanced( `{/A}` ) ).
    " a brace inside a string of the expression is text
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>ui5_check_braces_balanced( `{= ${/A} === '}' }` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>ui5_check_braces_balanced( `{0` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>ui5_check_braces_balanced( `}{` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>ui5_check_braces_balanced( `{'a}` ) ).

  ENDMETHOD.

  METHOD test_url_origin.

    cl_abap_unit_assert=>assert_equals( exp = `https://sdk.openui5.org`
                                        act = zabaputil_cl_util_util_context=>url_get_origin(
                                                  `https://sdk.openui5.org/resources/sap-ui-cachebuster/sap-ui-core.js` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `https://cdn.example:8443`
                                        act = zabaputil_cl_util_util_context=>url_get_origin(
                                                  `https://cdn.example:8443/ui5/resources/sap-ui-core.js?x=1` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `http://cdn.example`
                                        act = zabaputil_cl_util_util_context=>url_get_origin( `HTTP://cdn.example?q` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `//cdn.example`
                                        act = zabaputil_cl_util_util_context=>url_get_origin( `//cdn.example/resources/sap-ui-core.js` ) ).
    " the host alone, no path at all
    cl_abap_unit_assert=>assert_equals( exp = `https://cdn.example`
                                        act = zabaputil_cl_util_util_context=>url_get_origin( `https://cdn.example` ) ).
    " relative: the page's own origin, nothing to announce
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>url_get_origin(
                                             `/sap/public/bc/ui5_ui5/1/resources/sap-ui-core.js` ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>url_get_origin( `resources/sap-ui-core.js` ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>url_get_origin( `` ) ).
    " no host, or userinfo in front of it: nothing rather than a guess
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>url_get_origin( `https:///x.js` ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>url_get_origin( `https://u:p@cdn.example/x.js` ) ).

  ENDMETHOD.

  METHOD test_etag_match_rules.

    DATA lv_tag TYPE string.
    lv_tag = `"1.0-11-22-33"`.

    " exact, weak, listed, any, the Apache suffix - all a match
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>http_check_etag_match(
        if_none_match = `"1.0-11-22-33"`
        etag          = lv_tag ) ).
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>http_check_etag_match(
        if_none_match = `W/"1.0-11-22-33"`
        etag          = lv_tag ) ).
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>http_check_etag_match(
        if_none_match = `"a" , "1.0-11-22-33" ,"b"`
        etag          = lv_tag ) ).
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>http_check_etag_match(
        if_none_match = `*`
        etag          = lv_tag ) ).
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>http_check_etag_match(
        if_none_match = `"1.0-11-22-33-gzip"`
        etag          = lv_tag ) ).

    " another tag, a tag that merely starts like ours, nothing at all
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>http_check_etag_match(
        if_none_match = `"1.0-99-99-99"`
        etag          = lv_tag ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>http_check_etag_match(
        if_none_match = `"1.0-11-22-33-x"`
        etag          = lv_tag ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>http_check_etag_match(
        if_none_match = ``
        etag          = lv_tag ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>http_check_etag_match(
        if_none_match = `*`
        etag          = `` ) ).

  ENDMETHOD.

  METHOD test_escape_json.

    DATA lv_raw TYPE string.
    lv_raw = `a"b\c` && zabaputil_cl_util_util_context=>cv_char_util_horizontal_tab
                   && zabaputil_cl_util_util_context=>cv_char_util_cr_lf && `d`.
    cl_abap_unit_assert=>assert_equals( exp = `a\"b\\c\t\r\nd`
                                        act = zabaputil_cl_util_util_context=>c_escape_json( lv_raw ) ).
    cl_abap_unit_assert=>assert_equals( exp = `plain </b>`
                                        act = zabaputil_cl_util_util_context=>c_escape_json( `plain </b>` ) ).

  ENDMETHOD.

  METHOD test_escape_js.

    " both quotes, the backslash, the line terminators and the end of an
    " inline script - the backslash first, or it would double the others
    DATA lv_raw TYPE string.
    lv_raw = `a"b'c\d</e` && zabaputil_cl_util_util_context=>cv_char_util_cr_lf && `f`.
    cl_abap_unit_assert=>assert_equals( exp = `a\"b\'c\\d<\/e\r\nf`
                                        act = zabaputil_cl_util_util_context=>c_escape_js( lv_raw ) ).
    cl_abap_unit_assert=>assert_equals( exp = `/sap/bc/z2ui5`
                                        act = zabaputil_cl_util_util_context=>c_escape_js( `/sap/bc/z2ui5` ) ).

  ENDMETHOD.

  METHOD test_escape_xml.

    " the entities, the whitespace as character references, and a form feed
    " (illegal in XML 1.0 even as a reference) dropped
    DATA temp326 TYPE xstring.
    DATA lv_ff TYPE string.
    DATA lv_raw TYPE string.
    DATA temp327 TYPE xstring.
    DATA lv_nonchar TYPE string.
    temp326 = `0C`.
    lv_ff = zabaputil_cl_util_util_context=>conv_get_string_by_xstring( temp326 ).
    lv_raw = `a&b<c>d"e'f` && zabaputil_cl_util_util_context=>cv_char_util_newline
                   && zabaputil_cl_util_util_context=>cv_char_util_horizontal_tab && lv_ff && `g`.
    cl_abap_unit_assert=>assert_equals( exp = `a&amp;b&lt;c&gt;d&quot;e'f&#xA;&#x9;g`
                                        act = zabaputil_cl_util_util_context=>c_escape_xml( lv_raw ) ).
    cl_abap_unit_assert=>assert_equals( exp = `plain`
                                        act = zabaputil_cl_util_util_context=>c_escape_xml( `plain` ) ).

    " the non-characters U+FFFE and U+FFFF are dropped like a control
    " character - the XMLView parser refuses the document for one of them
    temp327 = `EFBFBE` && `EFBFBF`.
    lv_nonchar = zabaputil_cl_util_util_context=>conv_get_string_by_xstring( temp327 ).
    cl_abap_unit_assert=>assert_equals( exp = `ab`
                                        act = zabaputil_cl_util_util_context=>c_escape_xml( `a` && lv_nonchar && `b` ) ).

  ENDMETHOD.

  METHOD test_base64_roundtrip.

    DATA lv_empty TYPE xstring.

    DATA lv_xstr TYPE xstring.
    DATA lv_b64 TYPE string.
    lv_xstr = zabaputil_cl_util_util_context=>conv_get_xstring_by_string( `Hello` ).
    lv_b64 = zabaputil_cl_util_util_context=>conv_encode_x_base64( lv_xstr ).

    cl_abap_unit_assert=>assert_equals( exp = `SGVsbG8=`
                                        act = lv_b64 ).
    cl_abap_unit_assert=>assert_equals( exp = lv_xstr
                                        act = zabaputil_cl_util_util_context=>conv_decode_x_base64( lv_b64 ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>conv_encode_x_base64( lv_empty ) ).

  ENDMETHOD.

  METHOD test_truncate.

    cl_abap_unit_assert=>assert_equals( exp = `abcdefg...`
                                        act = zabaputil_cl_util_util_context=>c_truncate( val = `abcdefghijklmn`
                                                                                     max = 10 ) ).
    cl_abap_unit_assert=>assert_equals( exp = `abcdefghij`
                                        act = zabaputil_cl_util_util_context=>c_truncate( val = `abcdefghij`
                                                                                     max = 10 ) ).
    " no room for the ellipsis: a plain cut
    cl_abap_unit_assert=>assert_equals( exp = `ab`
                                        act = zabaputil_cl_util_util_context=>c_truncate( val = `abcdef`
                                                                                     max = 2 ) ).

  ENDMETHOD.

  METHOD test_filter_chars.

    cl_abap_unit_assert=>assert_equals( exp = `ZCL_X`
                                        act = zabaputil_cl_util_util_context=>c_filter_chars(
                                                  val     = `ZCL_X"><script>`
                                                  allowed = `ABCDEFGHIJKLMNOPQRSTUVWXYZ_` ) ).
    " nothing to strip: the value itself
    cl_abap_unit_assert=>assert_equals( exp = `abc`
                                        act = zabaputil_cl_util_util_context=>c_filter_chars( val     = `abc`
                                                                                         allowed = `abc` ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>c_filter_chars( val     = ``
                                                                                    allowed = `abc` ) ).

  ENDMETHOD.

  METHOD test_cut_at.

    cl_abap_unit_assert=>assert_equals( exp = `ZCL_X`
                                        act = zabaputil_cl_util_util_context=>c_cut_at( val = `ZCL_X?a=1`
                                                                                   sub = `?` ) ).
    " sub absent: the whole value, not the empty one substring_before answers
    cl_abap_unit_assert=>assert_equals( exp = `ZCL_X`
                                        act = zabaputil_cl_util_util_context=>c_cut_at( val = `ZCL_X`
                                                                                   sub = `?` ) ).

  ENDMETHOD.

  METHOD test_url_authority.

    cl_abap_unit_assert=>assert_equals( exp = `host.example:8443`
                                        act = zabaputil_cl_util_util_context=>url_get_authority(
                                                  `HTTPS://Host.Example:8443/path?q#f` ) ).
    " a default port is no port, whatever the scheme
    cl_abap_unit_assert=>assert_equals( exp = `host.example`
                                        act = zabaputil_cl_util_util_context=>url_get_authority( `host.example:443` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `host.example`
                                        act = zabaputil_cl_util_util_context=>url_get_authority( `http://host.example:80/` ) ).

  ENDMETHOD.

  METHOD test_hash_checksum.

    DATA lv_a TYPE string.
    DATA lv_b TYPE string.
    DATA temp26 TYPE xsdboolean.
    lv_a = zabaputil_cl_util_util_context=>hash_checksum( `<html>shell content A</html>` ).
    lv_b = zabaputil_cl_util_util_context=>hash_checksum( `<html>shell content B</html>` ).
    cl_abap_unit_assert=>assert_not_initial( lv_a ).
    cl_abap_unit_assert=>assert_differs( exp = lv_a
                                         act = lv_b ).
    cl_abap_unit_assert=>assert_equals( exp = lv_a
                                        act = zabaputil_cl_util_util_context=>hash_checksum( `<html>shell content A</html>` ) ).
    " the byte count leads
    temp26 = boolc( lv_a CP `28-*` ).
    cl_abap_unit_assert=>assert_true( temp26 ).

  ENDMETHOD.

ENDCLASS.


" an object with one public attribute, for rtti_get_t_attri_by_oref
CLASS ltcl_attri_probe DEFINITION FINAL FOR TESTING.
  PUBLIC SECTION.
    DATA mv_text TYPE string ##NEEDED.
  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS ltcl_attri_probe IMPLEMENTATION.
ENDCLASS.


" harvested from abap2UI5 (z2ui5_cl_ui5_util_context, ltcl_coverage): the
" methods its framework calls, each with a test of its own
CLASS ltcl_coverage DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.
    TYPES:
      BEGIN OF ty_s_flat,
        text TYPE string,
        date TYPE d,
        time TYPE t,
        flag TYPE abap_bool,
        num  TYPE i,
      END OF ty_s_flat.
    TYPES ty_t_flat TYPE STANDARD TABLE OF ty_s_flat WITH DEFAULT KEY.
    TYPES ty_t_sorted TYPE SORTED TABLE OF ty_s_flat WITH UNIQUE KEY text.
    TYPES:
      BEGIN OF ty_s_nested,
        id   TYPE string,
        flat TYPE ty_s_flat,
      END OF ty_s_nested.
    TYPES BEGIN OF ty_s_incl.
    TYPES name TYPE string.
    TYPES END OF ty_s_incl.
    TYPES BEGIN OF ty_s_with_incl.
    INCLUDE TYPE ty_s_incl.
    TYPES zip TYPE string.
    TYPES END OF ty_s_with_incl.
    TYPES BEGIN OF ty_s_with_suffix.
    TYPES zip TYPE string.
    INCLUDE TYPE ty_s_flat AS s_flat RENAMING WITH SUFFIX _x.
    TYPES END OF ty_s_with_suffix.
    TYPES BEGIN OF ty_s_with_deep.
    TYPES zip TYPE string.
    INCLUDE TYPE ty_s_nested AS s_nested RENAMING WITH SUFFIX _x.
    TYPES END OF ty_s_with_deep.
    TYPES:
      BEGIN OF ty_s_stamps,
        ts  TYPE timestamp,
        tsl TYPE timestampl,
      END OF ty_s_stamps.

    METHODS test_check_table_standard FOR TESTING RAISING cx_static_check.
    METHODS test_typedescr_by_data    FOR TESTING RAISING cx_static_check.
    METHODS test_flat_components      FOR TESTING RAISING cx_static_check.
    METHODS test_wide_numbers         FOR TESTING RAISING cx_static_check.
    METHODS test_flat_components_none FOR TESTING RAISING cx_static_check.
    METHODS test_flat_components_incl FOR TESTING RAISING cx_static_check.
    METHODS test_flat_components_stamp FOR TESTING RAISING cx_static_check.
    METHODS test_iso_by_stamp         FOR TESTING RAISING cx_static_check.
    METHODS test_attri_by_include     FOR TESTING RAISING cx_static_check.
    METHODS test_expand_components    FOR TESTING RAISING cx_static_check.
    METHODS test_unassign_initial     FOR TESTING RAISING cx_static_check.
    METHODS test_unassign_object      FOR TESTING RAISING cx_static_check.
    METHODS test_unassign_data        FOR TESTING RAISING cx_static_check.
    METHODS test_as_data_ref          FOR TESTING RAISING cx_static_check.
    METHODS test_timestampl           FOR TESTING RAISING cx_static_check.
    METHODS test_attri_by_oref        FOR TESTING RAISING cx_static_check.
    METHODS test_check_abap_cloud     FOR TESTING RAISING cx_static_check.
    METHODS test_classes_impl_intf    FOR TESTING RAISING cx_static_check.
    METHODS test_sy_get               FOR TESTING RAISING cx_static_check.
    METHODS test_class_load_error     FOR TESTING RAISING cx_static_check.
    METHODS test_namespaced           FOR TESTING RAISING cx_static_check.
    METHODS test_int_digits           FOR TESTING RAISING cx_static_check.

ENDCLASS.


CLASS ltcl_coverage IMPLEMENTATION.

  METHOD test_check_table_standard.

    DATA lt_std TYPE ty_t_flat.
    DATA lt_sorted TYPE ty_t_sorted.
    DATA ls_flat TYPE ty_s_flat.

    DATA temp328 LIKE REF TO lt_std.
    DATA temp329 LIKE REF TO lt_sorted.
    DATA temp330 LIKE REF TO ls_flat.
    GET REFERENCE OF lt_std INTO temp328.
cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>rtti_check_table_standard( temp328 ) ).
    GET REFERENCE OF lt_sorted INTO temp329.
cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>rtti_check_table_standard( temp329 ) ).
    GET REFERENCE OF ls_flat INTO temp330.
cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>rtti_check_table_standard( temp330 ) ).

  ENDMETHOD.

  METHOD test_typedescr_by_data.

    DATA ls_flat TYPE ty_s_flat.
    DATA lt_flat TYPE ty_t_flat.

    cl_abap_unit_assert=>assert_equals( exp = cl_abap_typedescr=>kind_struct
                                        act = zabaputil_cl_util_util_context=>rtti_get_typedescr_by_data( ls_flat )->kind ).
    cl_abap_unit_assert=>assert_equals( exp = cl_abap_typedescr=>kind_table
                                        act = zabaputil_cl_util_util_context=>rtti_get_typedescr_by_data( lt_flat )->kind ).

  ENDMETHOD.

  METHOD test_flat_components.

    DATA lt_flat TYPE ty_t_flat.

    " the line of a standard table, every component with its json_kind
    DATA temp331 LIKE REF TO lt_flat.
DATA lt_comp TYPE zabaputil_cl_util_util_context=>ty_t_flat_comp.
    FIELD-SYMBOLS <temp332> LIKE LINE OF lt_comp.
    DATA temp333 LIKE sy-tabix.
    FIELD-SYMBOLS <temp334> LIKE LINE OF lt_comp.
    DATA temp335 LIKE sy-tabix.
    FIELD-SYMBOLS <temp336> LIKE LINE OF lt_comp.
    DATA temp337 LIKE sy-tabix.
    FIELD-SYMBOLS <temp338> LIKE LINE OF lt_comp.
    DATA temp339 LIKE sy-tabix.
    FIELD-SYMBOLS <temp340> LIKE LINE OF lt_comp.
    DATA temp341 LIKE sy-tabix.
    FIELD-SYMBOLS <temp342> LIKE LINE OF lt_comp.
    DATA temp343 LIKE sy-tabix.
    GET REFERENCE OF lt_flat INTO temp331.
lt_comp = zabaputil_cl_util_util_context=>rtti_get_flat_components( temp331 ).

    cl_abap_unit_assert=>assert_equals( exp = 5
                                        act = lines( lt_comp ) ).
    temp333 = sy-tabix.
    READ TABLE lt_comp INDEX 1 ASSIGNING <temp332>.
    sy-tabix = temp333.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `TEXT`
                                        act = <temp332>-name ).
    temp335 = sy-tabix.
    READ TABLE lt_comp INDEX 1 ASSIGNING <temp334>.
    sy-tabix = temp335.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `S`
                                        act = <temp334>-json_kind ).
    temp337 = sy-tabix.
    READ TABLE lt_comp INDEX 2 ASSIGNING <temp336>.
    sy-tabix = temp337.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `D`
                                        act = <temp336>-json_kind ).
    temp339 = sy-tabix.
    READ TABLE lt_comp INDEX 3 ASSIGNING <temp338>.
    sy-tabix = temp339.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `T`
                                        act = <temp338>-json_kind ).
    temp341 = sy-tabix.
    READ TABLE lt_comp INDEX 4 ASSIGNING <temp340>.
    sy-tabix = temp341.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `B`
                                        act = <temp340>-json_kind ).
    temp343 = sy-tabix.
    READ TABLE lt_comp INDEX 5 ASSIGNING <temp342>.
    sy-tabix = temp343.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `N`
                                        act = <temp342>-json_kind ).

  ENDMETHOD.

  METHOD test_wide_numbers.

    TYPES ty_p9 TYPE p LENGTH 9 DECIMALS 2.
    TYPES ty_p8 TYPE p LENGTH 8 DECIMALS 2.
    TYPES:
      BEGIN OF ty_s_wide,
        text   TYPE string,
        amount TYPE ty_p9,
      END OF ty_s_wide.
    TYPES ty_t_wide TYPE STANDARD TABLE OF ty_s_wide WITH DEFAULT KEY.
    DATA lv_p9 TYPE ty_p9.
    DATA lv_p8 TYPE ty_p8.
    DATA lv_f TYPE f.
    DATA lv_i TYPE i.
    DATA lv_stampl TYPE timestampl.
    DATA lt_wide TYPE ty_t_wide.
    DATA lt_flat TYPE ty_t_flat.
    DATA lr_null TYPE REF TO data.

    " more than 15 digits: wide - a double would round it
    DATA temp344 LIKE REF TO lv_p9.
    DATA temp345 LIKE REF TO lv_p8.
    DATA temp346 LIKE REF TO lv_f.
    DATA temp347 LIKE REF TO lv_i.
    DATA temp348 LIKE REF TO lv_stampl.
    DATA temp349 LIKE REF TO lt_wide.
    DATA temp350 LIKE REF TO lt_flat.
    DATA temp351 LIKE REF TO lt_wide.
DATA lt_comp TYPE zabaputil_cl_util_util_context=>ty_t_flat_comp.
    FIELD-SYMBOLS <temp352> LIKE LINE OF lt_comp.
    DATA temp353 LIKE sy-tabix.
    GET REFERENCE OF lv_p9 INTO temp344.
cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>rtti_check_wide_numbers( temp344 ) ).
    " 15 digits fit, a float IS a double, an integer is short
    GET REFERENCE OF lv_p8 INTO temp345.
cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>rtti_check_wide_numbers( temp345 ) ).
    GET REFERENCE OF lv_f INTO temp346.
cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>rtti_check_wide_numbers( temp346 ) ).
    GET REFERENCE OF lv_i INTO temp347.
cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>rtti_check_wide_numbers( temp347 ) ).
    " a timestamp travels as ISO text, not as a number
    GET REFERENCE OF lv_stampl INTO temp348.
cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>rtti_check_wide_numbers( temp348 ) ).
    " anywhere below a table: in the line's components
    GET REFERENCE OF lt_wide INTO temp349.
cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>rtti_check_wide_numbers( temp349 ) ).
    GET REFERENCE OF lt_flat INTO temp350.
cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>rtti_check_wide_numbers( temp350 ) ).
    " nothing to describe
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>rtti_check_wide_numbers( lr_null ) ).

    " the json_kind of a wide number is P, of a short one N
    GET REFERENCE OF lt_wide INTO temp351.
lt_comp = zabaputil_cl_util_util_context=>rtti_get_flat_components( temp351 ).
    temp353 = sy-tabix.
    READ TABLE lt_comp WITH KEY name = `AMOUNT` ASSIGNING <temp352>.
    sy-tabix = temp353.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `P`
                                        act = <temp352>-json_kind ).

  ENDMETHOD.

  METHOD test_flat_components_none.

    DATA lt_sorted TYPE ty_t_sorted.
    DATA ls_nested TYPE ty_s_nested.
    DATA lv_text TYPE string.

    " a sorted table, a nested structure, a scalar: none is flat
    DATA temp354 LIKE REF TO lt_sorted.
    DATA temp355 LIKE REF TO ls_nested.
    DATA temp356 LIKE REF TO lv_text.
    GET REFERENCE OF lt_sorted INTO temp354.
cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>rtti_get_flat_components( temp354 ) ).
    GET REFERENCE OF ls_nested INTO temp355.
cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>rtti_get_flat_components( temp355 ) ).
    GET REFERENCE OF lv_text INTO temp356.
cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>rtti_get_flat_components( temp356 ) ).

  ENDMETHOD.

  METHOD test_attri_by_include.

    DATA ls_with_incl TYPE ty_s_with_incl.
    DATA lv_text TYPE string.

    DATA temp357 TYPE REF TO cl_abap_datadescr.
    DATA lt_comp TYPE abap_component_tab.
    FIELD-SYMBOLS <temp358> LIKE LINE OF lt_comp.
    DATA temp359 LIKE sy-tabix.
    FIELD-SYMBOLS <temp360> LIKE LINE OF lt_comp.
    DATA temp361 LIKE sy-tabix.
        DATA temp362 TYPE REF TO cl_abap_datadescr.
    temp357 ?= cl_abap_typedescr=>describe_by_data( ls_with_incl ).
    lt_comp = zabaputil_cl_util_util_context=>rtti_get_t_attri_by_include(
        temp357 ).
    cl_abap_unit_assert=>assert_equals( exp = 2
                                        act = lines( lt_comp ) ).
    temp359 = sy-tabix.
    READ TABLE lt_comp INDEX 1 ASSIGNING <temp358>.
    sy-tabix = temp359.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `NAME`
                                        act = <temp358>-name ).
    temp361 = sy-tabix.
    READ TABLE lt_comp INDEX 2 ASSIGNING <temp360>.
    sy-tabix = temp361.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `ZIP`
                                        act = <temp360>-name ).

    " no structure: the error names it, it is no dump
    TRY.
        temp362 ?= cl_abap_typedescr=>describe_by_data( lv_text ).
        zabaputil_cl_util_util_context=>rtti_get_t_attri_by_include(
            temp362 ).
        cl_abap_unit_assert=>fail( `a non-structure include must raise` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.

  ENDMETHOD.

  METHOD test_expand_components.

    DATA ls_with_incl TYPE ty_s_with_incl.

    DATA temp363 TYPE REF TO cl_abap_structdescr.
    DATA lt_raw TYPE abap_component_tab.
    DATA lt_comp TYPE abap_component_tab.
    DATA temp27 TYPE xsdboolean.
    DATA temp19 LIKE sy-subrc.
    temp363 ?= cl_abap_typedescr=>describe_by_data( ls_with_incl ).
    lt_raw = temp363->get_components( ).
    lt_comp = zabaputil_cl_util_util_context=>expand_components( lt_raw ).

    cl_abap_unit_assert=>assert_equals( exp = 2
                                        act = lines( lt_comp ) ).
    READ TABLE lt_comp WITH KEY as_include = abap_true TRANSPORTING NO FIELDS.
    temp19 = sy-subrc.
    temp27 = boolc( temp19 = 0 ).
    cl_abap_unit_assert=>assert_false( temp27 ).

    " the recursion guard: past 16 levels the expansion refuses
    TRY.
        zabaputil_cl_util_util_context=>expand_components( val   = lt_raw
                                                      depth = 17 ).
        cl_abap_unit_assert=>fail( `the depth guard must raise` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.

  ENDMETHOD.

  METHOD test_unassign_initial.

    DATA lv_empty TYPE string.
    DATA lv_full TYPE string VALUE `x`.
    DATA lr_none TYPE REF TO data.
    DATA temp364 LIKE REF TO lv_empty.
    DATA temp365 LIKE REF TO lv_full.

    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_unassign_initial( lr_none ) ).
    GET REFERENCE OF lv_empty INTO temp364.
cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_unassign_initial( temp364 ) ).
    GET REFERENCE OF lv_full INTO temp365.
cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_unassign_initial( temp365 ) ).

  ENDMETHOD.

  METHOD test_unassign_object.

    DATA lo_probe TYPE REF TO ltcl_attri_probe.
    DATA lr_oref TYPE REF TO data.
    DATA lo_back TYPE REF TO object.
    DATA temp28 TYPE xsdboolean.
    CREATE OBJECT lo_probe.
    GET REFERENCE OF lo_probe INTO lr_oref.

    lo_back = zabaputil_cl_util_util_context=>unassign_object( lr_oref ).

    cl_abap_unit_assert=>assert_bound( lo_back ).
    temp28 = boolc( lo_back = lo_probe ).
    cl_abap_unit_assert=>assert_true( temp28 ).

  ENDMETHOD.

  METHOD test_unassign_data.

    DATA lv_text TYPE string VALUE `x`.
    DATA lr_text TYPE REF TO data.
    DATA lr_outer TYPE REF TO data.
    DATA lr_back TYPE REF TO data.
    DATA temp29 TYPE xsdboolean.
    GET REFERENCE OF lv_text INTO lr_text.
    GET REFERENCE OF lr_text INTO lr_outer.

    lr_back = zabaputil_cl_util_util_context=>unassign_data( lr_outer ).

    temp29 = boolc( lr_back = lr_text ).
    cl_abap_unit_assert=>assert_true( temp29 ).

  ENDMETHOD.

  METHOD test_as_data_ref.

    DATA lv_text TYPE string VALUE `x`.

    DATA lr_ref TYPE REF TO data.
    FIELD-SYMBOLS <val> TYPE data.
    lr_ref = zabaputil_cl_util_util_context=>conv_get_as_data_ref( lv_text ).

    cl_abap_unit_assert=>assert_bound( lr_ref ).
    ASSIGN lr_ref->* TO <val>.
    cl_abap_unit_assert=>assert_equals( exp = `x`
                                        act = <val> ).

  ENDMETHOD.

  METHOD test_timestampl.

    DATA lv_first TYPE timestampl.
    DATA lv_second TYPE timestampl.
    DATA temp30 TYPE xsdboolean.
    lv_first = zabaputil_cl_util_util_context=>time_get_timestampl( ).
    lv_second = zabaputil_cl_util_util_context=>time_get_timestampl( ).

    cl_abap_unit_assert=>assert_not_initial( lv_first ).
    temp30 = boolc( lv_second >= lv_first ).
    cl_abap_unit_assert=>assert_true( temp30 ).

  ENDMETHOD.

  METHOD test_attri_by_oref.

    DATA lo_probe TYPE REF TO ltcl_attri_probe.
    DATA lt_attri TYPE abap_attrdescr_tab.
    DATA temp31 TYPE xsdboolean.
    DATA temp20 LIKE sy-subrc.
    CREATE OBJECT lo_probe.

    lt_attri = zabaputil_cl_util_util_context=>rtti_get_t_attri_by_oref( lo_probe ).

    READ TABLE lt_attri WITH KEY name = `MV_TEXT` TRANSPORTING NO FIELDS.
    temp20 = sy-subrc.
    temp31 = boolc( temp20 = 0 ).
    cl_abap_unit_assert=>assert_true( temp31 ).

  ENDMETHOD.

  METHOD test_check_abap_cloud.

    " the answer is latched - the second call gives the first one's answer
    DATA lv_first TYPE abap_bool.
    lv_first = zabaputil_cl_util_util_context=>check_abap_cloud( ).

    cl_abap_unit_assert=>assert_equals( exp = lv_first
                                        act = zabaputil_cl_util_util_context=>check_abap_cloud( ) ).

  ENDMETHOD.

  METHOD test_flat_components_incl.

    DATA ls_incl   TYPE ty_s_with_incl.
    DATA ls_suffix TYPE ty_s_with_suffix.
    DATA ls_deep   TYPE ty_s_with_deep.

    " the fields of an include in its place, under the names the structure
    " addresses them by - the name of the include itself is none of them
    DATA temp366 LIKE REF TO ls_incl.
DATA lt_comp TYPE zabaputil_cl_util_util_context=>ty_t_flat_comp.
    DATA temp32 TYPE xsdboolean.
    DATA temp21 LIKE sy-subrc.
    DATA temp22 LIKE sy-subrc.
    DATA temp23 LIKE sy-tabix.
    DATA temp33 TYPE xsdboolean.
    DATA temp24 LIKE sy-subrc.
    DATA temp25 LIKE sy-subrc.
    DATA temp26 LIKE sy-tabix.
    DATA temp367 LIKE REF TO ls_suffix.
    FIELD-SYMBOLS <temp368> LIKE LINE OF lt_comp.
    DATA temp369 LIKE sy-tabix.
    FIELD-SYMBOLS <temp370> LIKE LINE OF lt_comp.
    DATA temp371 LIKE sy-tabix.
    FIELD-SYMBOLS <temp372> LIKE LINE OF lt_comp.
    DATA temp373 LIKE sy-tabix.
    FIELD-SYMBOLS <temp374> LIKE LINE OF lt_comp.
    DATA temp375 LIKE sy-tabix.
    DATA temp34 TYPE xsdboolean.
    DATA temp27 LIKE sy-subrc.
    FIELD-SYMBOLS <cell> TYPE any.
    DATA temp376 LIKE LINE OF lt_comp.
    DATA lr_comp LIKE REF TO temp376.
      DATA temp35 TYPE xsdboolean.
    DATA temp377 LIKE REF TO ls_deep.
    GET REFERENCE OF ls_incl INTO temp366.
lt_comp = zabaputil_cl_util_util_context=>rtti_get_flat_components( temp366 ).
    cl_abap_unit_assert=>assert_equals( exp = 2
                                        act = lines( lt_comp ) ).
    temp22 = sy-subrc.
    temp23 = sy-tabix.
    READ TABLE lt_comp WITH KEY name = `NAME` TRANSPORTING NO FIELDS.
    temp21 = sy-subrc.
    sy-subrc = temp22.
    sy-tabix = temp23.
    temp32 = boolc( temp21 = 0 ).
    cl_abap_unit_assert=>assert_true( temp32 ).
    temp25 = sy-subrc.
    temp26 = sy-tabix.
    READ TABLE lt_comp WITH KEY name = `ZIP` TRANSPORTING NO FIELDS.
    temp24 = sy-subrc.
    sy-subrc = temp25.
    sy-tabix = temp26.
    temp33 = boolc( temp24 = 0 ).
    cl_abap_unit_assert=>assert_true( temp33 ).

    GET REFERENCE OF ls_suffix INTO temp367.
lt_comp = zabaputil_cl_util_util_context=>rtti_get_flat_components( temp367 ).
    cl_abap_unit_assert=>assert_equals( exp = 6
                                        act = lines( lt_comp ) ).
    temp369 = sy-tabix.
    READ TABLE lt_comp WITH KEY name = `TEXT_X` ASSIGNING <temp368>.
    sy-tabix = temp369.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `S`
                                        act = <temp368>-json_kind ).
    temp371 = sy-tabix.
    READ TABLE lt_comp WITH KEY name = `DATE_X` ASSIGNING <temp370>.
    sy-tabix = temp371.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `D`
                                        act = <temp370>-json_kind ).
    temp373 = sy-tabix.
    READ TABLE lt_comp WITH KEY name = `FLAG_X` ASSIGNING <temp372>.
    sy-tabix = temp373.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `B`
                                        act = <temp372>-json_kind ).
    temp375 = sy-tabix.
    READ TABLE lt_comp WITH KEY name = `NUM_X` ASSIGNING <temp374>.
    sy-tabix = temp375.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `N`
                                        act = <temp374>-json_kind ).
    READ TABLE lt_comp WITH KEY name = `S_FLAT` TRANSPORTING NO FIELDS.
    temp27 = sy-subrc.
    temp34 = boolc( temp27 = 0 ).
    cl_abap_unit_assert=>assert_false( temp34 ).
    " every name is one the row can be read by
    LOOP AT lt_comp REFERENCE INTO lr_comp.
      UNASSIGN <cell>.
      ASSIGN COMPONENT lr_comp->name OF STRUCTURE ls_suffix TO <cell>.
      temp35 = boolc( <cell> IS ASSIGNED ).
      cl_abap_unit_assert=>assert_true( act = temp35
                                        msg = lr_comp->name ).
    ENDLOOP.

    " an include that brings a nested structure: not flat
    GET REFERENCE OF ls_deep INTO temp377.
cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>rtti_get_flat_components( temp377 ) ).

  ENDMETHOD.

  METHOD test_flat_components_stamp.

    DATA ls_stamps TYPE ty_s_stamps.

    DATA temp378 LIKE REF TO ls_stamps.
DATA lt_comp TYPE zabaputil_cl_util_util_context=>ty_t_flat_comp.
    FIELD-SYMBOLS <temp379> LIKE LINE OF lt_comp.
    DATA temp380 LIKE sy-tabix.
    FIELD-SYMBOLS <temp381> LIKE LINE OF lt_comp.
    DATA temp382 LIKE sy-tabix.
    GET REFERENCE OF ls_stamps INTO temp378.
lt_comp = zabaputil_cl_util_util_context=>rtti_get_flat_components( temp378 ).

    temp380 = sy-tabix.
    READ TABLE lt_comp WITH KEY name = `TS` ASSIGNING <temp379>.
    sy-tabix = temp380.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `U`
                                        act = <temp379>-json_kind ).
    temp382 = sy-tabix.
    READ TABLE lt_comp WITH KEY name = `TSL` ASSIGNING <temp381>.
    sy-tabix = temp382.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `L`
                                        act = <temp381>-json_kind ).

  ENDMETHOD.

  METHOD test_iso_by_stamp.

    DATA lv_ts  TYPE timestamp.
    DATA lv_tsl TYPE timestampl.

    cl_abap_unit_assert=>assert_equals( exp = `0000-00-00T00:00:00Z`
                                        act = zabaputil_cl_util_util_context=>time_get_iso_by_stamp( lv_ts ) ).
    cl_abap_unit_assert=>assert_equals( exp = `0000-00-00T00:00:00.0Z`
                                        act = zabaputil_cl_util_util_context=>time_get_iso_by_stampl( lv_tsl ) ).

    lv_ts  = '20240229230000'.
    lv_tsl = '20240229230000.5'.
    cl_abap_unit_assert=>assert_equals( exp = `2024-02-29T23:00:00Z`
                                        act = zabaputil_cl_util_util_context=>time_get_iso_by_stamp( lv_ts ) ).
    cl_abap_unit_assert=>assert_equals( exp = `2024-02-29T23:00:00.5Z`
                                        act = zabaputil_cl_util_util_context=>time_get_iso_by_stampl( lv_tsl ) ).
    " set from a literal, so exact on every runtime - every digit of the
    " fraction, and the trailing zeros of a shorter one dropped
    lv_tsl = '20240229235959.1234567'.
    cl_abap_unit_assert=>assert_equals( exp = `2024-02-29T23:59:59.1234567Z`
                                        act = zabaputil_cl_util_util_context=>time_get_iso_by_stampl( lv_tsl ) ).
    lv_tsl = '20240229235959.1200000'.
    cl_abap_unit_assert=>assert_equals( exp = `2024-02-29T23:59:59.12Z`
                                        act = zabaputil_cl_util_util_context=>time_get_iso_by_stampl( lv_tsl ) ).

  ENDMETHOD.

  METHOD test_sy_get.

    " the one reader of the system fields hands out what SYST holds - the
    " user the draft service binds a draft to, and a date and a time the
    " error context can print
    DATA ls_sy TYPE zabaputil_cl_util_util_context=>ty_s_sy.
    ls_sy = zabaputil_cl_util_util_context=>sy_get( ).

    cl_abap_unit_assert=>assert_equals( exp = sy-uname
                                        act = ls_sy-uname ).
    cl_abap_unit_assert=>assert_equals( exp = sy-sysid
                                        act = ls_sy-sysid ).
    cl_abap_unit_assert=>assert_not_initial( ls_sy-datum ).
    cl_abap_unit_assert=>assert_not_initial( ls_sy-saprl ).

  ENDMETHOD.

  METHOD test_class_load_error.

    " a class that describes fine and one that does not exist at all have
    " no load error - only a class that exists and fails to load has one
    cl_abap_unit_assert=>assert_not_bound(
        zabaputil_cl_util_util_context=>rtti_get_class_load_error( `ZABAPUTIL_CL_UTIL_UTIL_CONTEXT` ) ).
    cl_abap_unit_assert=>assert_not_bound(
        zabaputil_cl_util_util_context=>rtti_get_class_load_error( `ZCL_THIS_CLASS_DOES_NOT_EXIST` ) ).

  ENDMETHOD.

  METHOD test_namespaced.

    DATA ls_flat   TYPE ty_s_flat.
    DATA lt_flat   TYPE ty_t_flat.
    DATA ls_suffix TYPE ty_s_with_suffix.
    DATA lr_none   TYPE REF TO data.

    " no component name starts with a namespace - not even one of an
    " include, nor one in a table line; an initial reference is no type
    DATA temp383 LIKE REF TO ls_flat.
    DATA temp384 LIKE REF TO lt_flat.
    DATA temp385 LIKE REF TO ls_suffix.
    GET REFERENCE OF ls_flat INTO temp383.
cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>rtti_check_namespaced( temp383 ) ).
    GET REFERENCE OF lt_flat INTO temp384.
cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>rtti_check_namespaced( temp384 ) ).
    GET REFERENCE OF ls_suffix INTO temp385.
cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>rtti_check_namespaced( temp385 ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>rtti_check_namespaced( lr_none ) ).

  ENDMETHOD.

  METHOD test_int_digits.

    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_int_digits( `42` ) ).
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_int_digits( ` 007 ` ) ).
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_int_digits( `999999999` ) ).
    " what would round, carry a sign or an exponent, overflow, or is empty
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_int_digits( `1.5` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_int_digits( `-1` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_int_digits( `1e3` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_int_digits( `1 000` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_int_digits( `1234567890` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_int_digits( `  ` ) ).

  ENDMETHOD.

  METHOD test_classes_impl_intf.

    " the repository lookup is the environment's, and this catalog ships no
    " interface with a known implementation - so the test holds what any
    " answer must hold: no row without a class name, and nothing for an
    " interface that does not exist
    DATA lt_classes TYPE zabaputil_cl_util_util_context=>ty_t_classes.
    DATA temp36 TYPE xsdboolean.
    DATA temp28 LIKE sy-subrc.
    TRY.
        lt_classes = zabaputil_cl_util_util_context=>rtti_get_classes_impl_intf( `IF_SERIALIZABLE_OBJECT` ).
      CATCH cx_root.
        RETURN.
    ENDTRY.
    READ TABLE lt_classes WITH KEY classname = `` TRANSPORTING NO FIELDS.
    temp28 = sy-subrc.
    temp36 = boolc( temp28 = 0 ).
    cl_abap_unit_assert=>assert_false( temp36 ).

    TRY.
        lt_classes = zabaputil_cl_util_util_context=>rtti_get_classes_impl_intf( `ZABAPUTIL_IF_DOES_NOT_EXIST` ).
      CATCH cx_root.
        RETURN.
    ENDTRY.
    cl_abap_unit_assert=>assert_initial( lt_classes ).

  ENDMETHOD.

ENDCLASS.


" methods harvested from abap2UI5 in the full sync (2026-10): the tests its
" copy carries for them, the class lookups on the ajson mirror, which ships
" a class with a known interface here
CLASS ltcl_sync_downstream DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.
    METHODS test_hash_string           FOR TESTING RAISING cx_static_check.
    METHODS test_hash_fallback         FOR TESTING RAISING cx_static_check.
    METHODS test_impl_intf_app         FOR TESTING RAISING cx_static_check.
    METHODS test_impl_intf_lower_case  FOR TESTING RAISING cx_static_check.
    METHODS test_impl_intf_no_app      FOR TESTING RAISING cx_static_check.
    METHODS test_impl_intf_no_class    FOR TESTING RAISING cx_static_check.
    METHODS test_impl_intf_interface   FOR TESTING RAISING cx_static_check.
    METHODS test_ref_type_name_lookup  FOR TESTING RAISING cx_static_check.
    METHODS test_ref_type_name_intf    FOR TESTING RAISING cx_static_check.
    METHODS test_ref_type_name_class   FOR TESTING RAISING cx_static_check.
    METHODS test_ref_type_name_no_ref  FOR TESTING RAISING cx_static_check.
    METHODS test_rtti_initial_reference FOR TESTING RAISING cx_static_check.
    METHODS test_class_exists_lower    FOR TESTING RAISING cx_static_check.
    METHODS test_class_exists_case     FOR TESTING RAISING cx_static_check.
    METHODS test_diff_ms_fraction      FOR TESTING RAISING cx_static_check.
    METHODS test_diff_ms_minute_wrap   FOR TESTING RAISING cx_static_check.
    METHODS test_diff_ms_midnight      FOR TESTING RAISING cx_static_check.
    METHODS test_diff_ms_negative      FOR TESTING RAISING cx_static_check.
    METHODS test_diff_ms_initial       FOR TESTING RAISING cx_static_check.
    METHODS test_diff_ms_leap_day      FOR TESTING RAISING cx_static_check.
    METHODS test_srtti_pair_roundtrip  FOR TESTING RAISING cx_static_check.
    METHODS html_get_plain_text        FOR TESTING RAISING cx_static_check.

ENDCLASS.

CLASS zabaputil_cl_util_util_context DEFINITION LOCAL FRIENDS ltcl_sync_downstream.

CLASS ltcl_sync_downstream IMPLEMENTATION.

  METHOD test_hash_string.

    " the one promise: equal texts give equal answers, different texts
    " different ones - on every runtime. Where cl_abap_message_digest
    " exists (a system, and open-abap-core under npm run unit) the answer
    " is the SHA-256 of the characters; where it does not, the text itself,
    " and the comparison holds as before
    DATA lv_abc TYPE string.
    DATA lv_again TYPE string.
    DATA lv_other TYPE string.
    DATA lv_empty TYPE string.
    lv_abc   = zabaputil_cl_util_util_context=>hash_string( `abc` ).
    lv_again = zabaputil_cl_util_util_context=>hash_string( `abc` ).
    lv_other = zabaputil_cl_util_util_context=>hash_string( `abd` ).
    lv_empty = zabaputil_cl_util_util_context=>hash_string( `` ).

    cl_abap_unit_assert=>assert_equals( exp = lv_abc
                                        act = lv_again ).
    cl_abap_unit_assert=>assert_differs( exp = lv_abc
                                         act = lv_other ).
    cl_abap_unit_assert=>assert_differs( exp = lv_abc
                                         act = lv_empty ).

    IF zabaputil_cl_util_util_context=>rtti_check_class_exists( `CL_ABAP_MESSAGE_DIGEST` ) = abap_true.
      cl_abap_unit_assert=>assert_equals( exp = `BA7816BF8F01CFEA414140DE5DAE2223B00361A396177A9CB410FF61F20015AD`
                                          act = to_upper( lv_abc ) ).
      cl_abap_unit_assert=>assert_equals( exp = 64
                                          act = strlen( lv_empty ) ).
    ELSE.
      cl_abap_unit_assert=>assert_equals( exp = `abc`
                                          act = lv_abc ).
      cl_abap_unit_assert=>assert_initial( lv_empty ).
    ENDIF.

  ENDMETHOD.

  METHOD test_hash_fallback.

    " the fallback branch on every runtime: a digest class that does not
    " exist answers nothing, and hash_string( ) then answers the text
    " itself (asserted above where the runtime has no digest class)
    DATA lv_long TYPE string.
    lv_long = repeat( val = `{"ROW":"value"}`
                            occ = 1000 ).
    " (a class that exists without the method is the same CATCH on a system
    " - CX_SY_DYN_CALL_ILLEGAL_METHOD - and a JS TypeError no CATCH sees in
    " the transpiled runtime, so it is not asserted here)
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>hash_string_by_class(
                                             val       = lv_long
                                             classname = `ZZ_NO_SUCH_DIGEST_CLASS` ) ).

  ENDMETHOD.

  METHOD test_impl_intf_app.

    cl_abap_unit_assert=>assert_true(
        zabaputil_cl_util_util_context=>rtti_check_class_impl_intf( class = `ZABAPUTIL_CL_UTIL_AJS`
                                                               intf  = `ZABAPUTIL_IF_UTIL_AJS` ) ).

  ENDMETHOD.

  METHOD test_impl_intf_lower_case.

    " the interface name is normalised the way a class name is
    cl_abap_unit_assert=>assert_true(
        zabaputil_cl_util_util_context=>rtti_check_class_impl_intf( class = `ZABAPUTIL_CL_UTIL_AJS`
                                                               intf  = `zabaputil_if_util_ajs` ) ).

  ENDMETHOD.

  METHOD test_impl_intf_no_app.

    " exists, is a class, implements something else entirely
    cl_abap_unit_assert=>assert_false(
        zabaputil_cl_util_util_context=>rtti_check_class_impl_intf( class = `ZABAPUTIL_CL_UTIL_UTIL_CONTEXT`
                                                               intf  = `ZABAPUTIL_IF_UTIL_AJS` ) ).

  ENDMETHOD.

  METHOD test_impl_intf_no_class.

    cl_abap_unit_assert=>assert_false(
        zabaputil_cl_util_util_context=>rtti_check_class_impl_intf( class = `ZCL_THIS_CLASS_DOES_NOT_EXIST`
                                                               intf  = `ZABAPUTIL_IF_UTIL_AJS` ) ).

  ENDMETHOD.

  METHOD test_impl_intf_interface.

    " an interface is not a class - it cannot be created, so it is no app
    cl_abap_unit_assert=>assert_false(
        zabaputil_cl_util_util_context=>rtti_check_class_impl_intf( class = `ZABAPUTIL_IF_UTIL_AJS`
                                                               intf  = `ZABAPUTIL_IF_UTIL_AJS` ) ).

  ENDMETHOD.

  METHOD test_ref_type_name_lookup.

    " what a consumer does with it: the implementation pre-check of a
    " dynamically named class, with no name spelled out at all
    DATA li_app TYPE REF TO zabaputil_if_util_ajs.
    DATA lo_app TYPE REF TO object.

    lo_app = zabaputil_cl_util_ajs=>create_empty( ).
    cl_abap_unit_assert=>assert_true(
        zabaputil_cl_util_util_context=>rtti_check_class_impl_intf(
            class = zabaputil_cl_util_util_context=>rtti_get_classname_by_ref( lo_app )
            intf  = zabaputil_cl_util_util_context=>rtti_get_ref_type_name( li_app ) ) ).

  ENDMETHOD.

  METHOD test_ref_type_name_intf.

    " the name a dynamic lookup needs, taken from a declaration - which a
    " namespace rename rewrites - instead of a literal, which it does not
    DATA li_app TYPE REF TO zabaputil_if_util_ajs.

    cl_abap_unit_assert=>assert_equals(
        exp = `ZABAPUTIL_IF_UTIL_AJS`
        act = zabaputil_cl_util_util_context=>rtti_get_ref_type_name( li_app ) ).

  ENDMETHOD.

  METHOD test_ref_type_name_class.

    DATA lo_exit TYPE REF TO zabaputil_cl_util_util_context.

    cl_abap_unit_assert=>assert_equals(
        exp = `ZABAPUTIL_CL_UTIL_UTIL_CONTEXT`
        act = zabaputil_cl_util_util_context=>rtti_get_ref_type_name( lo_exit ) ).

  ENDMETHOD.

  METHOD test_ref_type_name_no_ref.

    " a value that is no reference is a programming error at the caller -
    " it raises, it never answers with a name
    DATA lv_text TYPE string.
        DATA lx TYPE REF TO zabaputil_cx_util_util_error.
        DATA temp37 TYPE xsdboolean.

    TRY.
        zabaputil_cl_util_util_context=>rtti_get_ref_type_name( lv_text ).
        cl_abap_unit_assert=>fail( `a string is no typed reference` ).
      CATCH zabaputil_cx_util_util_error INTO lx.
        temp37 = boolc( lx->get_text( ) CS `RTTI_NOT_AN_OBJECT_REFERENCE` ).
        cl_abap_unit_assert=>assert_true( temp37 ).
    ENDTRY.

  ENDMETHOD.

  METHOD test_rtti_initial_reference.

    " describe_by_*_ref raise the classic exception REFERENCE_IS_INITIAL for an
    " initial reference, a runtime error no CATCH reaches - the helpers answer
    " empty where every failure means "no", and raise where a result is owed
    DATA lr_data TYPE REF TO data.
    DATA lo_obj  TYPE REF TO object.
        DATA lx_data TYPE REF TO zabaputil_cx_util_util_error.
        DATA temp38 TYPE xsdboolean.
        DATA lx_obj TYPE REF TO zabaputil_cx_util_util_error.
        DATA temp39 TYPE xsdboolean.

    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>rtti_check_table_standard( lr_data ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>rtti_get_flat_components( lr_data ) ).

    TRY.
        zabaputil_cl_util_util_context=>rtti_get_typedescr_by_data_ref( lr_data ).
        cl_abap_unit_assert=>fail( `an initial data reference has no type` ).
      CATCH zabaputil_cx_util_util_error INTO lx_data.
        temp38 = boolc( lx_data->get_text( ) CS `RTTI_REFERENCE_IS_INITIAL` ).
        cl_abap_unit_assert=>assert_true( temp38 ).
    ENDTRY.

    TRY.
        zabaputil_cl_util_util_context=>rtti_get_t_attri_by_oref( lo_obj ).
        cl_abap_unit_assert=>fail( `an initial object reference has no attributes` ).
      CATCH zabaputil_cx_util_util_error INTO lx_obj.
        temp39 = boolc( lx_obj->get_text( ) CS `RTTI_REFERENCE_IS_INITIAL` ).
        cl_abap_unit_assert=>assert_true( temp39 ).
    ENDTRY.

  ENDMETHOD.

  METHOD test_class_exists_lower.

    " the answer is cached under the upper-case name, and RTTI is asked in
    " that spelling too: it used to be asked in the caller's, so a class
    " first asked in lower case could be cached as missing for the whole
    " roll area. The name comes from a typed reference (a namespace rename
    " rewrites it) and is asked here first - no other test asks for it
    DATA lo_class TYPE REF TO zabaputil_cl_util_util_http.
    DATA lv_name TYPE string.
    lv_name = zabaputil_cl_util_util_context=>rtti_get_ref_type_name( lo_class ).

    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>rtti_check_class_exists( to_lower( lv_name ) ) ).
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>rtti_check_class_exists( lv_name ) ).

  ENDMETHOD.

  METHOD test_class_exists_case.

    " the answer is cached per upper-case name, so the spelling of the FIRST
    " question must not decide the answer to every later one
    DATA li_app TYPE REF TO zabaputil_if_util_ajs.
    DATA lv_name TYPE string.
    lv_name = zabaputil_cl_util_util_context=>rtti_get_ref_type_name( li_app ).

    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>rtti_check_class_exists( `zz_no_such_class_4711` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>rtti_check_class_exists( `ZZ_NO_SUCH_CLASS_4711` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>rtti_check_class_exists( `` ) ).
    " an interface is no class
    cl_abap_unit_assert=>assert_equals(
        exp = zabaputil_cl_util_util_context=>rtti_check_class_exists( lv_name )
        act = zabaputil_cl_util_util_context=>rtti_check_class_exists( to_lower( lv_name ) ) ).

  ENDMETHOD.

  METHOD test_diff_ms_fraction.

    " below a second - what cl_abap_tstmp=>subtract loses in the transpiled
    " runtime, which answers whole seconds there
    cl_abap_unit_assert=>assert_equals(
        exp = 250
        act = zabaputil_cl_util_util_context=>time_diff_milliseconds( time_from = `20261003101500.1000000`
                                                                 time_to   = `20261003101500.3500000` ) ).

  ENDMETHOD.

  METHOD test_diff_ms_minute_wrap.

    " a timestamp is YYYYMMDDhhmmss, not a count - 10:15:59.75 to
    " 10:16:00.25 is 500 ms, while the digits differ by 40.5. Quarters, not
    " the tenths of abap2UI5's copy of this test: the transpiled runtime
    " this repository pins holds a timestampl as a binary float, where .9
    " and .1 are not exact (the tenths answered 203 for 200 ms) - .75 and
    " .25 are, so the test checks the wrap and not the float
    cl_abap_unit_assert=>assert_equals(
        exp = 500
        act = zabaputil_cl_util_util_context=>time_diff_milliseconds( time_from = `20261003101559.7500000`
                                                                 time_to   = `20261003101600.2500000` ) ).
    cl_abap_unit_assert=>assert_equals(
        exp = 3600000
        act = zabaputil_cl_util_util_context=>time_diff_milliseconds( time_from = `20261003095959.0000000`
                                                                 time_to   = `20261003105959.0000000` ) ).

  ENDMETHOD.

  METHOD test_diff_ms_midnight.

    " across midnight and a year end
    cl_abap_unit_assert=>assert_equals(
        exp = 1500
        act = zabaputil_cl_util_util_context=>time_diff_milliseconds( time_from = `20261231235959.5000000`
                                                                 time_to   = `20270101000001.0000000` ) ).

  ENDMETHOD.

  METHOD test_diff_ms_negative.

    cl_abap_unit_assert=>assert_equals(
        exp = -1000
        act = zabaputil_cl_util_util_context=>time_diff_milliseconds( time_from = `20261003101501.0000000`
                                                                 time_to   = `20261003101500.0000000` ) ).

  ENDMETHOD.

  METHOD test_diff_ms_initial.

    DATA lv_initial TYPE timestampl.

    cl_abap_unit_assert=>assert_equals(
        exp = 0
        act = zabaputil_cl_util_util_context=>time_diff_milliseconds( time_from = lv_initial
                                                                 time_to   = `20261003101500.0000000` ) ).

  ENDMETHOD.

  METHOD test_diff_ms_leap_day.

    " the 29th of February counts in a leap year and does not exist in any
    " other - a day is 86 400 000 ms either way
    cl_abap_unit_assert=>assert_equals(
        exp = 2 * 86400000
        act = zabaputil_cl_util_util_context=>time_diff_milliseconds( time_from = `20240228120000.0000000`
                                                                 time_to   = `20240301120000.0000000` ) ).
    cl_abap_unit_assert=>assert_equals(
        exp = 86400000
        act = zabaputil_cl_util_util_context=>time_diff_milliseconds( time_from = `20250228120000.0000000`
                                                                 time_to   = `20250301120000.0000000` ) ).

  ENDMETHOD.

  METHOD html_get_plain_text.

    " tags become blanks, entities their characters, an unclosed tag takes
    " the rest with it - and a `<` of the text is no tag
    cl_abap_unit_assert=>assert_equals(
        exp = `a b`
        act = zabaputil_cl_util_util_context=>html_get_plain( `<td>a</td><td>b</td>` ) ).
    cl_abap_unit_assert=>assert_equals(
        exp = `x < y & z`
        act = zabaputil_cl_util_util_context=>html_get_plain( `<p>x &lt; y &amp; z</p>` ) ).
    cl_abap_unit_assert=>assert_equals(
        exp = `a`
        act = zabaputil_cl_util_util_context=>html_get_plain( `a <b` ) ).
    cl_abap_unit_assert=>assert_equals(
        exp = `1 < 2 3`
        act = zabaputil_cl_util_util_context=>html_get_plain( `1 < 2<br>3` ) ).
    cl_abap_unit_assert=>assert_equals(
        exp = `a < b > c`
        act = zabaputil_cl_util_util_context=>html_get_plain( `a < b > c` ) ).

  ENDMETHOD.

  METHOD test_srtti_pair_roundtrip.

    " type and data as two documents: neither carries the other, and the
    " pair parses back into the same table - the combined document (one
    " lex for the type, one for the data) is what every draft used to carry
    FIELD-SYMBOLS <tab>  TYPE STANDARD TABLE.
    FIELD-SYMBOLS <back> TYPE STANDARD TABLE.
    FIELD-SYMBOLS <row>  TYPE any.
    FIELD-SYMBOLS <col>  TYPE any.
    DATA lv_col   TYPE string.
    DATA lv_type  TYPE string.
    DATA lv_data  TYPE string.

    " a runtime-built line type, like a table an app creates dynamically
    DATA temp386 TYPE cl_abap_structdescr=>component_table.
    DATA temp387 LIKE LINE OF temp386.
    DATA temp57 TYPE REF TO cl_abap_datadescr.
    DATA lt_comp LIKE temp386.
    DATA lo_tab TYPE REF TO cl_abap_tabledescr.
    DATA lr_tab TYPE REF TO data.
    DATA temp40 TYPE xsdboolean.
    DATA temp41 TYPE xsdboolean.
    DATA lr_back TYPE REF TO data.
    CLEAR temp386.
    temp387-name = `COL1`.
    temp57 ?= cl_abap_datadescr=>describe_by_data( lv_col ).
    temp387-type = temp57.
    INSERT temp387 INTO TABLE temp386.
    lt_comp = temp386.
    lo_tab = cl_abap_tabledescr=>create( p_line_type  = cl_abap_structdescr=>create( lt_comp )
                                               p_table_kind = cl_abap_tabledescr=>tablekind_std ).
    CREATE DATA lr_tab TYPE HANDLE lo_tab.
    ASSIGN lr_tab->* TO <tab>.
    INSERT INITIAL LINE INTO TABLE <tab> ASSIGNING <row>.
    ASSIGN COMPONENT `COL1` OF STRUCTURE <row> TO <col>.
    cl_abap_unit_assert=>assert_subrc( ).
    <col> = `payload-value`.

    zabaputil_cl_util_util_context=>xml_srtti_stringify_pair( EXPORTING data    = <tab>
                                                         IMPORTING ev_type = lv_type
                                                                   ev_data = lv_data ).
    cl_abap_unit_assert=>assert_not_initial( lv_type ).
    cl_abap_unit_assert=>assert_not_initial( lv_data ).
    temp40 = boolc( lv_type CS `payload-value` ).
    cl_abap_unit_assert=>assert_false( temp40 ).
    temp41 = boolc( lv_data CS `payload-value` ).
    cl_abap_unit_assert=>assert_true( temp41 ).

    lr_back = zabaputil_cl_util_util_context=>xml_srtti_parse_pair( iv_type = lv_type
                                                                     iv_data = lv_data ).
    ASSIGN lr_back->* TO <back>.
    cl_abap_unit_assert=>assert_equals( exp = 1
                                        act = lines( <back> ) ).
    READ TABLE <back> INDEX 1 ASSIGNING <row>.
    cl_abap_unit_assert=>assert_subrc( ).
    ASSIGN COMPONENT `COL1` OF STRUCTURE <row> TO <col>.
    cl_abap_unit_assert=>assert_subrc( ).
    cl_abap_unit_assert=>assert_equals( exp = `payload-value`
                                        act = <col> ).

  ENDMETHOD.

ENDCLASS.


CLASS ltcl_filter_where DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.
    METHODS includes_or            FOR TESTING RAISING cx_static_check.
    METHODS excludes_and           FOR TESTING RAISING cx_static_check.
    METHODS include_and_exclude    FOR TESTING RAISING cx_static_check.
    METHODS fields_and             FOR TESTING RAISING cx_static_check.
    METHODS quote_doubled          FOR TESTING RAISING cx_static_check.
    METHODS pattern_escaped        FOR TESTING RAISING cx_static_check.
    METHODS name_not_a_field       FOR TESTING RAISING cx_static_check.
    METHODS dfies_where_escaped    FOR TESTING RAISING cx_static_check.
ENDCLASS.


CLASS ltcl_filter_where IMPLEMENTATION.

  METHOD includes_or.

    DATA temp388 TYPE zabaputil_cl_util_util_context=>ty_t_filter_multi.
    DATA temp389 LIKE LINE OF temp388.
    DATA temp58 TYPE zabaputil_cl_util_util_context=>ty_t_range.
    DATA temp59 LIKE LINE OF temp58.
    DATA lv_where TYPE string.
    CLEAR temp388.
    temp389-name = `F`.
    CLEAR temp58.
    temp59-sign = `I`.
    temp59-option = `EQ`.
    temp59-low = `A`.
    INSERT temp59 INTO TABLE temp58.
    temp59-sign = `I`.
    temp59-option = `EQ`.
    temp59-low = `B`.
    INSERT temp59 INTO TABLE temp58.
    temp389-t_range = temp58.
    INSERT temp389 INTO TABLE temp388.
    lv_where = zabaputil_cl_util_util_context=>filter_get_sql_where( temp388 ).

    cl_abap_unit_assert=>assert_equals( exp = `( F = 'A' OR F = 'B' )`
                                        act = lv_where ).

  ENDMETHOD.

  METHOD excludes_and.

    " a row is kept only if it misses every excluded value
    DATA temp390 TYPE zabaputil_cl_util_util_context=>ty_t_filter_multi.
    DATA temp391 LIKE LINE OF temp390.
    DATA temp60 TYPE zabaputil_cl_util_util_context=>ty_t_range.
    DATA temp61 LIKE LINE OF temp60.
    DATA lv_where TYPE string.
    CLEAR temp390.
    temp391-name = `F`.
    CLEAR temp60.
    temp61-sign = `E`.
    temp61-option = `EQ`.
    temp61-low = `X`.
    INSERT temp61 INTO TABLE temp60.
    temp61-sign = `E`.
    temp61-option = `EQ`.
    temp61-low = `Y`.
    INSERT temp61 INTO TABLE temp60.
    temp391-t_range = temp60.
    INSERT temp391 INTO TABLE temp390.
    lv_where = zabaputil_cl_util_util_context=>filter_get_sql_where( temp390 ).

    cl_abap_unit_assert=>assert_equals( exp = `( F <> 'X' AND F <> 'Y' )`
                                        act = lv_where ).

  ENDMETHOD.

  METHOD include_and_exclude.

    DATA temp392 TYPE zabaputil_cl_util_util_context=>ty_t_filter_multi.
    DATA temp393 LIKE LINE OF temp392.
    DATA temp62 TYPE zabaputil_cl_util_util_context=>ty_t_range.
    DATA temp63 LIKE LINE OF temp62.
    DATA lv_where TYPE string.
    CLEAR temp392.
    temp393-name = `F`.
    CLEAR temp62.
    temp63-sign = `I`.
    temp63-option = `CP`.
    temp63-low = `A*`.
    INSERT temp63 INTO TABLE temp62.
    temp63-sign = `E`.
    temp63-option = `EQ`.
    temp63-low = `AB`.
    INSERT temp63 INTO TABLE temp62.
    temp393-t_range = temp62.
    INSERT temp393 INTO TABLE temp392.
    lv_where = zabaputil_cl_util_util_context=>filter_get_sql_where( temp392 ).

    cl_abap_unit_assert=>assert_equals( exp = `( ( F LIKE 'A%' ESCAPE '#' ) AND F <> 'AB' )`
                                        act = lv_where ).

  ENDMETHOD.

  METHOD fields_and.

    DATA temp394 TYPE zabaputil_cl_util_util_context=>ty_t_filter_multi.
    DATA temp395 LIKE LINE OF temp394.
    DATA temp64 TYPE zabaputil_cl_util_util_context=>ty_t_range.
    DATA temp65 LIKE LINE OF temp64.
    DATA temp66 TYPE zabaputil_cl_util_util_context=>ty_t_range.
    DATA temp67 LIKE LINE OF temp66.
    DATA temp68 TYPE zabaputil_cl_util_util_context=>ty_t_range.
    DATA lv_where TYPE string.
    CLEAR temp394.
    temp395-name = `F`.
    CLEAR temp64.
    temp65-sign = `I`.
    temp65-option = `EQ`.
    temp65-low = `A`.
    INSERT temp65 INTO TABLE temp64.
    temp395-t_range = temp64.
    INSERT temp395 INTO TABLE temp394.
    temp395-name = `G`.
    CLEAR temp66.
    temp67-sign = `E`.
    temp67-option = `EQ`.
    temp67-low = `B`.
    INSERT temp67 INTO TABLE temp66.
    temp395-t_range = temp66.
    INSERT temp395 INTO TABLE temp394.
    temp395-name = `H`.
    CLEAR temp68.
    temp395-t_range = temp68.
    INSERT temp395 INTO TABLE temp394.
    lv_where = zabaputil_cl_util_util_context=>filter_get_sql_where( temp394 ).

    cl_abap_unit_assert=>assert_equals( exp = `( F = 'A' ) AND ( G <> 'B' )`
                                        act = lv_where ).

  ENDMETHOD.

  METHOD quote_doubled.

    DATA temp396 TYPE zabaputil_cl_util_util_context=>ty_t_filter_multi.
    DATA temp397 LIKE LINE OF temp396.
    DATA temp69 TYPE zabaputil_cl_util_util_context=>ty_t_range.
    DATA temp70 LIKE LINE OF temp69.
    DATA lv_where TYPE string.
    CLEAR temp396.
    temp397-name = `F`.
    CLEAR temp69.
    temp70-sign = `I`.
    temp70-option = `EQ`.
    temp70-low = `O'Neil`.
    INSERT temp70 INTO TABLE temp69.
    temp397-t_range = temp69.
    INSERT temp397 INTO TABLE temp396.
    lv_where = zabaputil_cl_util_util_context=>filter_get_sql_where( temp396 ).

    cl_abap_unit_assert=>assert_equals( exp = `( F = 'O''Neil' )`
                                        act = lv_where ).

  ENDMETHOD.

  METHOD pattern_escaped.

    " * and + are the wildcards - a typed _ or % only matches itself, and
    " the CP escape #* is a plain star (no wildcard, nothing to escape in LIKE)
    DATA temp398 TYPE zabaputil_cl_util_util_context=>ty_t_filter_multi.
    DATA temp399 LIKE LINE OF temp398.
    DATA temp71 TYPE zabaputil_cl_util_util_context=>ty_t_range.
    DATA temp72 LIKE LINE OF temp71.
    DATA lv_where TYPE string.
    CLEAR temp398.
    temp399-name = `F`.
    CLEAR temp71.
    temp72-sign = `I`.
    temp72-option = `CP`.
    temp72-low = `Z_T%#*+`.
    INSERT temp72 INTO TABLE temp71.
    temp399-t_range = temp71.
    INSERT temp399 INTO TABLE temp398.
    lv_where = zabaputil_cl_util_util_context=>filter_get_sql_where( temp398 ).

    cl_abap_unit_assert=>assert_equals( exp = `( F LIKE 'Z#_T#%*_' ESCAPE '#' )`
                                        act = lv_where ).

  ENDMETHOD.

  METHOD name_not_a_field.

    " a name that is no plain field name never reaches the WHERE clause
    DATA temp400 TYPE zabaputil_cl_util_util_context=>ty_t_filter_multi.
    DATA temp401 LIKE LINE OF temp400.
    DATA temp73 TYPE zabaputil_cl_util_util_context=>ty_t_range.
    DATA temp74 LIKE LINE OF temp73.
    DATA temp75 TYPE zabaputil_cl_util_util_context=>ty_t_range.
    DATA temp76 LIKE LINE OF temp75.
    DATA lv_where TYPE string.
    CLEAR temp400.
    temp401-name = `F = 'A' OR EXISTS ( SELECT bname FROM usr02 ) OR F`.
    CLEAR temp73.
    temp74-sign = `I`.
    temp74-option = `EQ`.
    temp74-low = `A`.
    INSERT temp74 INTO TABLE temp73.
    temp401-t_range = temp73.
    INSERT temp401 INTO TABLE temp400.
    temp401-name = `G`.
    CLEAR temp75.
    temp76-sign = `I`.
    temp76-option = `EQ`.
    temp76-low = `B`.
    INSERT temp76 INTO TABLE temp75.
    temp401-t_range = temp75.
    INSERT temp401 INTO TABLE temp400.
    lv_where = zabaputil_cl_util_util_context=>filter_get_sql_where( temp400 ).

    cl_abap_unit_assert=>assert_equals( exp = `( G = 'B' )`
                                        act = lv_where ).

  ENDMETHOD.

  METHOD dfies_where_escaped.

    TYPES:
      BEGIN OF ty_s_row,
        f TYPE string,
      END OF ty_s_row.
    DATA ls_row TYPE ty_s_row.
    DATA temp402 LIKE REF TO ls_row.
DATA temp77 TYPE zabaputil_cl_util_util_context=>ty_t_dfies.
DATA temp78 LIKE LINE OF temp77.
DATA lv_where TYPE string.

    " a typed quote cannot end the literal, a typed # % _ only matches itself
    ls_row-f = `O'N_1%#`.

    GET REFERENCE OF ls_row INTO temp402.
CLEAR temp77.
temp78-fieldname = `F`.
INSERT temp78 INTO TABLE temp77.
lv_where = zabaputil_cl_util_util_context=>tab_get_where_by_dfies(
        mv_check_tab_field = `F`
        ms_data_row        = temp402
        it_dfies           = temp77 ).

    cl_abap_unit_assert=>assert_equals( exp = ` ( F LIKE '%O''N#_1#%##%' ESCAPE '#' )`
                                        act = lv_where ).

  ENDMETHOD.

ENDCLASS.


CLASS ltcl_ui5_binding DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.
    METHODS binding_date_time     FOR TESTING.
    METHODS binding_numbers       FOR TESTING.
    METHODS binding_currency_unit FOR TESTING.
    METHODS binding_plain         FOR TESTING.
    METHODS binding_comp          FOR TESTING.

ENDCLASS.


CLASS ltcl_ui5_binding IMPLEMENTATION.

  METHOD binding_date_time.

    DATA lv_date TYPE d.
    DATA lv_time TYPE t.

    cl_abap_unit_assert=>assert_equals(
        exp = `{path: '/DATE', type: 'DateType', formatOptions: {source: {pattern: 'yyyy-MM-dd'}}}`
        act = zabaputil_cl_util_util_context=>ui5_binding_typed( path = `/DATE`
                                                        val  = lv_date ) ).
    cl_abap_unit_assert=>assert_equals(
        exp = `{path: 'TIME', type: 'TimeType', formatOptions: {source: {pattern: 'HH:mm:ss'}}}`
        act = zabaputil_cl_util_util_context=>ui5_binding_typed( path = `TIME`
                                                        val  = lv_time ) ).

  ENDMETHOD.

  METHOD binding_numbers.

    DATA lv_int    TYPE i.
    DATA lv_packed TYPE p LENGTH 10 DECIMALS 3.
    DATA lv_float  TYPE f.

    cl_abap_unit_assert=>assert_equals(
        exp = `{path: 'N', type: 'IntType', formatOptions: {groupingEnabled: true}}`
        act = zabaputil_cl_util_util_context=>ui5_binding_typed( path = `N`
                                                        val  = lv_int ) ).
    cl_abap_unit_assert=>assert_equals(
        exp = `{path: 'P', type: 'FloatType', formatOptions: {minFractionDigits: 3, maxFractionDigits: 3, groupingEnabled: true}}`
        act = zabaputil_cl_util_util_context=>ui5_binding_typed( path = `P`
                                                        val  = lv_packed ) ).
    cl_abap_unit_assert=>assert_equals(
        exp = `{path: 'F', type: 'FloatType', formatOptions: {groupingEnabled: true}}`
        act = zabaputil_cl_util_util_context=>ui5_binding_typed( path = `F`
                                                        val  = lv_float ) ).

  ENDMETHOD.

  METHOD binding_currency_unit.

    DATA lv_amount TYPE p LENGTH 10 DECIMALS 2.

    cl_abap_unit_assert=>assert_equals(
        exp = `{parts: [{path: 'PRICE'}, {path: 'CURRENCY'}], type: 'CurrType', formatOptions: {showMeasure: false}}`
        act = zabaputil_cl_util_util_context=>ui5_binding_typed( path          = `PRICE`
                                                        val           = lv_amount
                                                        currency_path = `CURRENCY` ) ).
    cl_abap_unit_assert=>assert_equals(
        exp = `{parts: [{path: 'MENGE'}, {path: 'MEINS'}], type: 'UnitType', formatOptions: {showMeasure: false}}`
        act = zabaputil_cl_util_util_context=>ui5_binding_typed( path      = `MENGE`
                                                        val       = lv_amount
                                                        unit_path = `MEINS` ) ).

  ENDMETHOD.

  METHOD binding_plain.

    DATA lv_text TYPE string.
    DATA lv_char TYPE c LENGTH 10.
    DATA lv_flag TYPE abap_bool.

    cl_abap_unit_assert=>assert_equals( exp = `{TEXT}`
                                        act = zabaputil_cl_util_util_context=>ui5_binding_typed( path = `TEXT`
                                                                                        val  = lv_text ) ).
    cl_abap_unit_assert=>assert_equals( exp = `{/CHAR}`
                                        act = zabaputil_cl_util_util_context=>ui5_binding_typed( path = `/CHAR`
                                                                                        val  = lv_char ) ).
    cl_abap_unit_assert=>assert_equals( exp = `{FLAG}`
                                        act = zabaputil_cl_util_util_context=>ui5_binding_typed( path = `FLAG`
                                                                                        val  = lv_flag ) ).
    cl_abap_unit_assert=>assert_char_cp( exp = `*CurrType: 'sap/ui/model/type/Currency'*`
                                         act = zabaputil_cl_util_util_context=>ui5_get_type_require( ) ).

  ENDMETHOD.

  METHOD binding_comp.

    TYPES:
      BEGIN OF ty_s_row,
        fldate TYPE d,
        price  TYPE p LENGTH 8 DECIMALS 2,
        text   TYPE string,
      END OF ty_s_row.
    DATA ls_row TYPE ty_s_row.

    cl_abap_unit_assert=>assert_equals(
        exp = `{path: 'FLDATE', type: 'DateType', formatOptions: {source: {pattern: 'yyyy-MM-dd'}}}`
        act = zabaputil_cl_util_util_context=>ui5_binding_typed_comp( struc = ls_row
                                                             comp  = `fldate` ) ).
    " a local type has no DDIC reference field - the amount is a number
    cl_abap_unit_assert=>assert_equals(
        exp = `{path: 'PRICE', type: 'FloatType', formatOptions: {minFractionDigits: 2, maxFractionDigits: 2, groupingEnabled: true}}`
        act = zabaputil_cl_util_util_context=>ui5_binding_typed_comp( struc = ls_row
                                                             comp  = `PRICE` ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>rtti_get_ref_field( struc = ls_row
                                                                                   comp  = `PRICE` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `{TEXT}`
                                        act = zabaputil_cl_util_util_context=>ui5_binding_typed_comp( struc = ls_row
                                                                                             comp  = `TEXT` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `{MISSING}`
                                        act = zabaputil_cl_util_util_context=>ui5_binding_typed_comp( struc = ls_row
                                                                                             comp  = `MISSING` ) ).

  ENDMETHOD.

ENDCLASS.


CLASS ltcl_barcode_gs1 DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.
    CLASS-METHODS gs
      RETURNING
        VALUE(result) TYPE string.

    METHODS parse_raw_with_gs        FOR TESTING.
    METHODS parse_human_readable     FOR TESTING.
    METHODS parse_custom_separator   FOR TESTING.
    METHODS parse_measure_decimals   FOR TESTING.
    METHODS parse_sscc_and_gln       FOR TESTING.
    METHODS parse_date_day_zero      FOR TESTING.
    METHODS parse_date_century       FOR TESTING.
    METHODS parse_trailing_cr_lf     FOR TESTING.
    METHODS parse_check_digit_off    FOR TESTING.
    METHODS parse_errors             FOR TESTING.
    METHODS build_roundtrip          FOR TESTING.
    METHODS build_human_readable     FOR TESTING.
    METHODS build_check_digit     FOR TESTING.
    METHODS get_value_prefix         FOR TESTING.
    METHODS check_digit              FOR TESTING.

ENDCLASS.


CLASS ltcl_barcode_gs1 IMPLEMENTATION.

  METHOD gs.

    DATA temp403 TYPE xstring.
    temp403 = `1D`.
    result = zabaputil_cl_util_util_context=>conv_get_string_by_xstring( temp403 ).

  ENDMETHOD.

  METHOD parse_raw_with_gs.

    DATA lt_gs1 TYPE zabaputil_cl_util_util_context=>ty_t_gs1.
    FIELD-SYMBOLS <temp404> LIKE LINE OF lt_gs1.
    DATA temp405 LIKE sy-tabix.
    FIELD-SYMBOLS <temp406> LIKE LINE OF lt_gs1.
    DATA temp407 LIKE sy-tabix.
    FIELD-SYMBOLS <temp408> LIKE LINE OF lt_gs1.
    DATA temp409 LIKE sy-tabix.
    FIELD-SYMBOLS <temp410> LIKE LINE OF lt_gs1.
    DATA temp411 LIKE sy-tabix.
    DATA temp412 TYPE d.
    FIELD-SYMBOLS <temp79> LIKE LINE OF lt_gs1.
    DATA temp80 LIKE sy-tabix.
    FIELD-SYMBOLS <temp413> LIKE LINE OF lt_gs1.
    DATA temp414 LIKE sy-tabix.
    FIELD-SYMBOLS <temp415> LIKE LINE OF lt_gs1.
    DATA temp416 LIKE sy-tabix.
    FIELD-SYMBOLS <temp417> LIKE LINE OF lt_gs1.
    DATA temp418 LIKE sy-tabix.
    FIELD-SYMBOLS <temp419> LIKE LINE OF lt_gs1.
    DATA temp420 LIKE sy-tabix.
    lt_gs1 = zabaputil_cl_util_util_context=>barcode_gs1_parse(
        val      = |]C10109506000134352172512311010ABC123{ gs( ) }21XYZ|
        ref_date = `20250601` ).

    cl_abap_unit_assert=>assert_equals( exp = 4
                                        act = lines( lt_gs1 ) ).
    temp405 = sy-tabix.
    READ TABLE lt_gs1 INDEX 1 ASSIGNING <temp404>.
    sy-tabix = temp405.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `01`
                                        act = <temp404>-ai ).
    temp407 = sy-tabix.
    READ TABLE lt_gs1 INDEX 1 ASSIGNING <temp406>.
    sy-tabix = temp407.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `GTIN`
                                        act = <temp406>-title ).
    temp409 = sy-tabix.
    READ TABLE lt_gs1 INDEX 1 ASSIGNING <temp408>.
    sy-tabix = temp409.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `09506000134352`
                                        act = <temp408>-value ).
    temp411 = sy-tabix.
    READ TABLE lt_gs1 INDEX 2 ASSIGNING <temp410>.
    sy-tabix = temp411.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `17`
                                        act = <temp410>-ai ).
    temp412 = `20251231`.
    temp80 = sy-tabix.
    READ TABLE lt_gs1 INDEX 2 ASSIGNING <temp79>.
    sy-tabix = temp80.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = temp412
                                        act = <temp79>-date ).
    temp414 = sy-tabix.
    READ TABLE lt_gs1 INDEX 3 ASSIGNING <temp413>.
    sy-tabix = temp414.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `10`
                                        act = <temp413>-ai ).
    temp416 = sy-tabix.
    READ TABLE lt_gs1 INDEX 3 ASSIGNING <temp415>.
    sy-tabix = temp416.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `10ABC123`
                                        act = <temp415>-value ).
    temp418 = sy-tabix.
    READ TABLE lt_gs1 INDEX 4 ASSIGNING <temp417>.
    sy-tabix = temp418.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `21`
                                        act = <temp417>-ai ).
    temp420 = sy-tabix.
    READ TABLE lt_gs1 INDEX 4 ASSIGNING <temp419>.
    sy-tabix = temp420.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `XYZ`
                                        act = <temp419>-value ).

  ENDMETHOD.

  METHOD parse_human_readable.

    DATA lt_gs1 TYPE zabaputil_cl_util_util_context=>ty_t_gs1.
    FIELD-SYMBOLS <temp421> LIKE LINE OF lt_gs1.
    DATA temp422 LIKE sy-tabix.
    FIELD-SYMBOLS <temp423> LIKE LINE OF lt_gs1.
    DATA temp424 LIKE sy-tabix.
    DATA temp425 TYPE d.
    FIELD-SYMBOLS <temp81> LIKE LINE OF lt_gs1.
    DATA temp82 LIKE sy-tabix.
    lt_gs1 = zabaputil_cl_util_util_context=>barcode_gs1_parse(
        val      = `(01)09506000134352(17)251231(10)ABC123(21)XYZ`
        ref_date = `20250601` ).

    cl_abap_unit_assert=>assert_equals( exp = 4
                                        act = lines( lt_gs1 ) ).
    temp422 = sy-tabix.
    READ TABLE lt_gs1 INDEX 3 ASSIGNING <temp421>.
    sy-tabix = temp422.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `ABC123`
                                        act = <temp421>-value ).
    temp424 = sy-tabix.
    READ TABLE lt_gs1 INDEX 3 ASSIGNING <temp423>.
    sy-tabix = temp424.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `BATCH/LOT`
                                        act = <temp423>-title ).
    temp425 = `20251231`.
    temp82 = sy-tabix.
    READ TABLE lt_gs1 INDEX 2 ASSIGNING <temp81>.
    sy-tabix = temp82.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = temp425
                                        act = <temp81>-date ).

  ENDMETHOD.

  METHOD parse_custom_separator.

    DATA lt_gs1 TYPE zabaputil_cl_util_util_context=>ty_t_gs1.
    FIELD-SYMBOLS <temp426> LIKE LINE OF lt_gs1.
    DATA temp427 LIKE sy-tabix.
    FIELD-SYMBOLS <temp428> LIKE LINE OF lt_gs1.
    DATA temp429 LIKE sy-tabix.
    FIELD-SYMBOLS <temp430> LIKE LINE OF lt_gs1.
    DATA temp431 LIKE sy-tabix.
    lt_gs1 = zabaputil_cl_util_util_context=>barcode_gs1_parse( val       = `10LOT42|3712|0109506000134352`
                                                                 separator = `|` ).

    cl_abap_unit_assert=>assert_equals( exp = 3
                                        act = lines( lt_gs1 ) ).
    temp427 = sy-tabix.
    READ TABLE lt_gs1 INDEX 1 ASSIGNING <temp426>.
    sy-tabix = temp427.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `LOT42`
                                        act = <temp426>-value ).
    temp429 = sy-tabix.
    READ TABLE lt_gs1 INDEX 2 ASSIGNING <temp428>.
    sy-tabix = temp429.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `12`
                                        act = <temp428>-value ).
    temp431 = sy-tabix.
    READ TABLE lt_gs1 INDEX 2 ASSIGNING <temp430>.
    sy-tabix = temp431.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `COUNT`
                                        act = <temp430>-title ).

  ENDMETHOD.

  METHOD parse_measure_decimals.

    DATA lt_gs1 TYPE zabaputil_cl_util_util_context=>ty_t_gs1.
    FIELD-SYMBOLS <temp432> LIKE LINE OF lt_gs1.
    DATA temp433 LIKE sy-tabix.
    FIELD-SYMBOLS <temp434> LIKE LINE OF lt_gs1.
    DATA temp435 LIKE sy-tabix.
    FIELD-SYMBOLS <temp436> LIKE LINE OF lt_gs1.
    DATA temp437 LIKE sy-tabix.
    FIELD-SYMBOLS <temp438> LIKE LINE OF lt_gs1.
    DATA temp439 LIKE sy-tabix.
    lt_gs1 = zabaputil_cl_util_util_context=>barcode_gs1_parse( `01095060001343523103001250` ).

    temp433 = sy-tabix.
    READ TABLE lt_gs1 INDEX 2 ASSIGNING <temp432>.
    sy-tabix = temp433.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `3103`
                                        act = <temp432>-ai ).
    temp435 = sy-tabix.
    READ TABLE lt_gs1 INDEX 2 ASSIGNING <temp434>.
    sy-tabix = temp435.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `001250`
                                        act = <temp434>-value ).
    temp437 = sy-tabix.
    READ TABLE lt_gs1 INDEX 2 ASSIGNING <temp436>.
    sy-tabix = temp437.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = 3
                                        act = <temp436>-decimals ).
    temp439 = sy-tabix.
    READ TABLE lt_gs1 INDEX 2 ASSIGNING <temp438>.
    sy-tabix = temp439.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `NET WEIGHT (kg)`
                                        act = <temp438>-title ).

  ENDMETHOD.

  METHOD parse_sscc_and_gln.

    DATA lt_gs1 TYPE zabaputil_cl_util_util_context=>ty_t_gs1.
    FIELD-SYMBOLS <temp440> LIKE LINE OF lt_gs1.
    DATA temp441 LIKE sy-tabix.
    FIELD-SYMBOLS <temp442> LIKE LINE OF lt_gs1.
    DATA temp443 LIKE sy-tabix.
    FIELD-SYMBOLS <temp444> LIKE LINE OF lt_gs1.
    DATA temp445 LIKE sy-tabix.
    FIELD-SYMBOLS <temp446> LIKE LINE OF lt_gs1.
    DATA temp447 LIKE sy-tabix.
    lt_gs1 = zabaputil_cl_util_util_context=>barcode_gs1_parse( `001061414112345678974109506000000008` ).

    temp441 = sy-tabix.
    READ TABLE lt_gs1 INDEX 1 ASSIGNING <temp440>.
    sy-tabix = temp441.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `SSCC`
                                        act = <temp440>-title ).
    temp443 = sy-tabix.
    READ TABLE lt_gs1 INDEX 1 ASSIGNING <temp442>.
    sy-tabix = temp443.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `106141411234567897`
                                        act = <temp442>-value ).
    temp445 = sy-tabix.
    READ TABLE lt_gs1 INDEX 2 ASSIGNING <temp444>.
    sy-tabix = temp445.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `410`
                                        act = <temp444>-ai ).
    temp447 = sy-tabix.
    READ TABLE lt_gs1 INDEX 2 ASSIGNING <temp446>.
    sy-tabix = temp447.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `9506000000008`
                                        act = <temp446>-value ).

  ENDMETHOD.

  METHOD parse_date_day_zero.

    " day 00 means the last day of the month - February of a leap year
    DATA lt_gs1 TYPE zabaputil_cl_util_util_context=>ty_t_gs1.
    DATA temp448 TYPE d.
    FIELD-SYMBOLS <temp83> LIKE LINE OF lt_gs1.
    DATA temp84 LIKE sy-tabix.
    DATA temp449 TYPE d.
    FIELD-SYMBOLS <temp85> LIKE LINE OF lt_gs1.
    DATA temp86 LIKE sy-tabix.
    lt_gs1 = zabaputil_cl_util_util_context=>barcode_gs1_parse( val      = `15240200`
                                                                 ref_date = `20250101` ).

    temp448 = `20240229`.
    temp84 = sy-tabix.
    READ TABLE lt_gs1 INDEX 1 ASSIGNING <temp83>.
    sy-tabix = temp84.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = temp448
                                        act = <temp83>-date ).

    lt_gs1 = zabaputil_cl_util_util_context=>barcode_gs1_parse( val      = `17251200`
                                                          ref_date = `20250101` ).
    temp449 = `20251231`.
    temp86 = sy-tabix.
    READ TABLE lt_gs1 INDEX 1 ASSIGNING <temp85>.
    sy-tabix = temp86.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = temp449
                                        act = <temp85>-date ).

  ENDMETHOD.

  METHOD parse_date_century.

    " sliding window: up to 50 years ahead stays in this century, further
    " ahead belongs to the past one
    DATA lt_gs1 TYPE zabaputil_cl_util_util_context=>ty_t_gs1.
    DATA temp450 TYPE d.
    FIELD-SYMBOLS <temp87> LIKE LINE OF lt_gs1.
    DATA temp88 LIKE sy-tabix.
    DATA temp451 TYPE d.
    FIELD-SYMBOLS <temp89> LIKE LINE OF lt_gs1.
    DATA temp90 LIKE sy-tabix.
    DATA temp452 TYPE d.
    FIELD-SYMBOLS <temp91> LIKE LINE OF lt_gs1.
    DATA temp92 LIKE sy-tabix.
    lt_gs1 = zabaputil_cl_util_util_context=>barcode_gs1_parse( val      = `11750101`
                                                                 ref_date = `20250101` ).
    temp450 = `20750101`.
    temp88 = sy-tabix.
    READ TABLE lt_gs1 INDEX 1 ASSIGNING <temp87>.
    sy-tabix = temp88.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = temp450
                                        act = <temp87>-date ).

    lt_gs1 = zabaputil_cl_util_util_context=>barcode_gs1_parse( val      = `11760101`
                                                          ref_date = `20250101` ).
    temp451 = `19760101`.
    temp90 = sy-tabix.
    READ TABLE lt_gs1 INDEX 1 ASSIGNING <temp89>.
    sy-tabix = temp90.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = temp451
                                        act = <temp89>-date ).

    lt_gs1 = zabaputil_cl_util_util_context=>barcode_gs1_parse( val      = `11020101`
                                                          ref_date = `20980101` ).
    temp452 = `21020101`.
    temp92 = sy-tabix.
    READ TABLE lt_gs1 INDEX 1 ASSIGNING <temp91>.
    sy-tabix = temp92.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = temp452
                                        act = <temp91>-date ).

  ENDMETHOD.

  METHOD parse_trailing_cr_lf.

    DATA lt_gs1 TYPE zabaputil_cl_util_util_context=>ty_t_gs1.
    FIELD-SYMBOLS <temp453> LIKE LINE OF lt_gs1.
    DATA temp454 LIKE sy-tabix.
    lt_gs1 = zabaputil_cl_util_util_context=>barcode_gs1_parse(
        |10ABC{ zabaputil_cl_util_util_context=>cv_char_util_cr_lf }| ).

    cl_abap_unit_assert=>assert_equals( exp = 1
                                        act = lines( lt_gs1 ) ).
    temp454 = sy-tabix.
    READ TABLE lt_gs1 INDEX 1 ASSIGNING <temp453>.
    sy-tabix = temp454.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `ABC`
                                        act = <temp453>-value ).

  ENDMETHOD.

  METHOD parse_check_digit_off.

    DATA lt_gs1 TYPE zabaputil_cl_util_util_context=>ty_t_gs1.
    FIELD-SYMBOLS <temp455> LIKE LINE OF lt_gs1.
    DATA temp456 LIKE sy-tabix.
    lt_gs1 = zabaputil_cl_util_util_context=>barcode_gs1_parse( val         = `0109506000134353`
                                                                 check_digit = abap_false ).

    temp456 = sy-tabix.
    READ TABLE lt_gs1 INDEX 1 ASSIGNING <temp455>.
    sy-tabix = temp456.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `09506000134353`
                                        act = <temp455>-value ).

  ENDMETHOD.

  METHOD parse_errors.

    DATA lt_bad TYPE string_table.

    DATA temp457 TYPE string_table.
    DATA lv_bad LIKE LINE OF lt_bad.
    CLEAR temp457.
    INSERT `0409506000134352` INTO TABLE temp457.
    INSERT `010950600013435` INTO TABLE temp457.
    INSERT `0109506000134353` INTO TABLE temp457.
    INSERT `01095060001343AB` INTO TABLE temp457.
    INSERT `17251301` INTO TABLE temp457.
    INSERT `17250230` INTO TABLE temp457.
    INSERT `10ABCDEFGHIJKLMNOPQRSTU` INTO TABLE temp457.
    INSERT `(10)` INTO TABLE temp457.
    INSERT `(99999)ABC` INTO TABLE temp457.
    lt_bad = temp457.                   " unknown AI, readable form

    LOOP AT lt_bad INTO lv_bad.
      TRY.
          zabaputil_cl_util_util_context=>barcode_gs1_parse( val      = lv_bad
                                                        ref_date = `20250601` ).
          cl_abap_unit_assert=>fail( |no exception for { lv_bad }| ).
        CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
      ENDTRY.
    ENDLOOP.

  ENDMETHOD.

  METHOD build_roundtrip.

    DATA lv_code TYPE string.
    DATA lt_gs1 TYPE zabaputil_cl_util_util_context=>ty_t_gs1.
    lv_code = |0109506000134352{ `10ABC` }{ gs( ) }3103001250{ `21XYZ` }|.

    lt_gs1 = zabaputil_cl_util_util_context=>barcode_gs1_parse( lv_code ).

    cl_abap_unit_assert=>assert_equals( exp = lv_code
                                        act = zabaputil_cl_util_util_context=>barcode_gs1_build( lt_gs1 ) ).
    cl_abap_unit_assert=>assert_equals(
        exp = `0109506000134352` && `10ABC|3103001250` && `21XYZ`
        act = zabaputil_cl_util_util_context=>barcode_gs1_build( t_gs1     = lt_gs1
                                                            separator = `|` ) ).

  ENDMETHOD.

  METHOD build_human_readable.

    DATA temp459 TYPE zabaputil_cl_util_util_context=>ty_t_gs1.
    DATA temp460 LIKE LINE OF temp459.
    DATA lt_gs1 LIKE temp459.
    CLEAR temp459.
    temp460-ai = `01`.
    temp460-value = `09506000134352`.
    INSERT temp460 INTO TABLE temp459.
    temp460-ai = `10`.
    temp460-value = `ABC`.
    INSERT temp460 INTO TABLE temp459.
    lt_gs1 = temp459.

    cl_abap_unit_assert=>assert_equals(
        exp = `(01)09506000134352(10)ABC`
        act = zabaputil_cl_util_util_context=>barcode_gs1_build( t_gs1          = lt_gs1
                                                            human_readable = abap_true ) ).

  ENDMETHOD.

  METHOD build_check_digit.

    " a key one digit short gets its check digit, a full one stays as it is,
    " and a value that is no key, or no digits, is not touched
    DATA temp461 TYPE zabaputil_cl_util_util_context=>ty_t_gs1.
    DATA temp462 LIKE LINE OF temp461.
    DATA lt_gs1 LIKE temp461.
    DATA temp463 TYPE zabaputil_cl_util_util_context=>ty_t_gs1.
    DATA temp464 LIKE LINE OF temp463.
    DATA lv_code TYPE string.
    CLEAR temp461.
    temp462-ai = `00`.
    temp462-value = `34012345000000001`.
    INSERT temp462 INTO TABLE temp461.
    temp462-ai = `01`.
    temp462-value = `09506000134352`.
    INSERT temp462 INTO TABLE temp461.
    temp462-ai = `414`.
    temp462-value = `401234500000`.
    INSERT temp462 INTO TABLE temp461.
    temp462-ai = `02`.
    temp462-value = `0401234500000`.
    INSERT temp462 INTO TABLE temp461.
    temp462-ai = `10`.
    temp462-value = `1234567890123`.
    INSERT temp462 INTO TABLE temp461.
    lt_gs1 = temp461.

    cl_abap_unit_assert=>assert_equals(
        exp = `(00)340123450000000017(01)09506000134352(414)4012345000009(02)04012345000009(10)1234567890123`
        act = zabaputil_cl_util_util_context=>barcode_gs1_build( t_gs1          = lt_gs1
                                                            human_readable = abap_true
                                                            check_digit    = abap_true ) ).

    " without the option nothing is added
    CLEAR temp463.
    temp464-ai = `00`.
    temp464-value = `34012345000000001`.
    INSERT temp464 INTO TABLE temp463.
    cl_abap_unit_assert=>assert_equals(
        exp = `(00)34012345000000001`
        act = zabaputil_cl_util_util_context=>barcode_gs1_build(
                  t_gs1          = temp463
                  human_readable = abap_true ) ).

    " what is built with it is what the parser accepts with its check
    lv_code = zabaputil_cl_util_util_context=>barcode_gs1_build( t_gs1       = lt_gs1
                                                                  check_digit = abap_true ).
    cl_abap_unit_assert=>assert_equals(
        exp = `340123450000000017`
        act = zabaputil_cl_util_util_context=>barcode_gs1_get_value(
                  t_gs1 = zabaputil_cl_util_util_context=>barcode_gs1_parse( lv_code )
                  ai    = `00` ) ).

  ENDMETHOD.

  METHOD get_value_prefix.

    DATA lt_gs1 TYPE zabaputil_cl_util_util_context=>ty_t_gs1.
    lt_gs1 = zabaputil_cl_util_util_context=>barcode_gs1_parse( `01095060001343523103001250` ).

    cl_abap_unit_assert=>assert_equals( exp = `09506000134352`
                                        act = zabaputil_cl_util_util_context=>barcode_gs1_get_value( t_gs1 = lt_gs1
                                                                                                ai    = `01` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `001250`
                                        act = zabaputil_cl_util_util_context=>barcode_gs1_get_value( t_gs1 = lt_gs1
                                                                                                ai    = `310` ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>barcode_gs1_get_value( t_gs1 = lt_gs1
                                                                                           ai    = `10` ) ).

  ENDMETHOD.

  METHOD check_digit.

    cl_abap_unit_assert=>assert_equals( exp = `2`
                                        act = zabaputil_cl_util_util_context=>barcode_gs1_calc_check_digit( `0950600013435` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `7`
                                        act = zabaputil_cl_util_util_context=>barcode_gs1_calc_check_digit( `10614141123456789` ) ).
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_is_gs1_check_digit( `09506000134352` ) ).
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_is_gs1_check_digit( `9506000000008` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_is_gs1_check_digit( `09506000134353` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_is_gs1_check_digit( `ABC` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_is_gs1_check_digit( `7` ) ).

  ENDMETHOD.

ENDCLASS.

CLASS ltcl_barcode_split DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.
    CLASS-METHODS gs
      RETURNING
        VALUE(result) TYPE string.

    CLASS-METHODS to_text
      IMPORTING
        t_value       TYPE zabaputil_cl_util_util_context=>ty_t_barcode_value
      RETURNING
        VALUE(result) TYPE string.

    METHODS separator_in_order      FOR TESTING.
    METHODS separator_optional_tail FOR TESTING.
    METHODS separator_trailing_crlf FOR TESTING.
    METHODS separator_errors        FOR TESTING.
    METHODS position_fields         FOR TESTING.
    METHODS position_to_the_end     FOR TESTING.
    METHODS position_padding        FOR TESTING.
    METHODS position_errors         FOR TESTING.
    METHODS prefix_single_field     FOR TESTING.
    METHODS prefix_several_with_gs  FOR TESTING.
    METHODS prefix_own_separator    FOR TESTING.
    METHODS prefix_longest_wins     FOR TESTING.
    METHODS prefix_result_order     FOR TESTING.
    METHODS prefix_errors           FOR TESTING.

ENDCLASS.


CLASS ltcl_barcode_split IMPLEMENTATION.

  METHOD gs.

    DATA temp465 TYPE xstring.
    temp465 = `1D`.
    result = zabaputil_cl_util_util_context=>conv_get_string_by_xstring( temp465 ).

  ENDMETHOD.

  METHOD to_text.

    DATA ls_value LIKE LINE OF t_value.
    LOOP AT t_value INTO ls_value.
      result = |{ result }{ ls_value-name }={ ls_value-value };|.
    ENDLOOP.

  ENDMETHOD.

  METHOD separator_in_order.

    DATA temp466 TYPE zabaputil_cl_util_util_context=>ty_t_barcode_field.
    DATA temp467 LIKE LINE OF temp466.
    DATA lt_value TYPE zabaputil_cl_util_util_context=>ty_t_barcode_value.
    CLEAR temp466.
    temp467-name = `MATERIAL`.
    INSERT temp467 INTO TABLE temp466.
    temp467-name = `BATCH`.
    INSERT temp467 INTO TABLE temp466.
    temp467-name = `QUANTITY`.
    INSERT temp467 INTO TABLE temp466.
    lt_value = zabaputil_cl_util_util_context=>barcode_split_separator(
                         val       = `4711|LOT42|12`
                         separator = `|`
                         t_field   = temp466 ).

    cl_abap_unit_assert=>assert_equals( exp = `MATERIAL=4711;BATCH=LOT42;QUANTITY=12;`
                                        act = to_text( lt_value ) ).

  ENDMETHOD.

  METHOD separator_optional_tail.

    " an optional field may be missing at the end or empty in the middle
    DATA temp468 TYPE zabaputil_cl_util_util_context=>ty_t_barcode_field.
    DATA temp469 LIKE LINE OF temp468.
    DATA lt_field LIKE temp468.
    CLEAR temp468.
    CLEAR temp469.
    temp469-name = `MATERIAL`.
    INSERT temp469 INTO TABLE temp468.
    CLEAR temp469.
    temp469-name = `BATCH`.
    temp469-optional = abap_true.
    INSERT temp469 INTO TABLE temp468.
    CLEAR temp469.
    temp469-name = `QUANTITY`.
    temp469-optional = abap_true.
    INSERT temp469 INTO TABLE temp468.
    lt_field = temp468.

    cl_abap_unit_assert=>assert_equals(
        exp = `MATERIAL=4711;`
        act = to_text( zabaputil_cl_util_util_context=>barcode_split_separator( val       = `4711`
                                                                           separator = `;`
                                                                           t_field   = lt_field ) ) ).
    cl_abap_unit_assert=>assert_equals(
        exp = `MATERIAL=4711;QUANTITY=12;`
        act = to_text( zabaputil_cl_util_util_context=>barcode_split_separator( val       = `4711;;12`
                                                                           separator = `;`
                                                                           t_field   = lt_field ) ) ).

  ENDMETHOD.

  METHOD separator_trailing_crlf.

    DATA temp470 TYPE zabaputil_cl_util_util_context=>ty_t_barcode_field.
    DATA temp471 LIKE LINE OF temp470.
    DATA lt_value TYPE zabaputil_cl_util_util_context=>ty_t_barcode_value.
    CLEAR temp470.
    temp471-name = `MATERIAL`.
    INSERT temp471 INTO TABLE temp470.
    temp471-name = `BATCH`.
    INSERT temp471 INTO TABLE temp470.
    lt_value = zabaputil_cl_util_util_context=>barcode_split_separator(
                         val       = |4711-LOT42{ zabaputil_cl_util_util_context=>cv_char_util_cr_lf }|
                         separator = `-`
                         t_field   = temp470 ).

    cl_abap_unit_assert=>assert_equals( exp = `MATERIAL=4711;BATCH=LOT42;`
                                        act = to_text( lt_value ) ).

  ENDMETHOD.

  METHOD separator_errors.

    DATA temp472 TYPE zabaputil_cl_util_util_context=>ty_t_barcode_field.
    DATA temp473 LIKE LINE OF temp472.
    DATA lt_field LIKE temp472.
    DATA lt_bad TYPE string_table.
    DATA temp474 TYPE string_table.
    DATA lv_bad LIKE LINE OF lt_bad.
    CLEAR temp472.
    CLEAR temp473.
    temp473-name = `MATERIAL`.
    temp473-len = 6.
    INSERT temp473 INTO TABLE temp472.
    CLEAR temp473.
    temp473-name = `BATCH`.
    INSERT temp473 INTO TABLE temp472.
    lt_field = temp472.

    CLEAR temp474.
    INSERT `4711|LOT42|12` INTO TABLE temp474.
    INSERT `4711` INTO TABLE temp474.
    INSERT `4711|` INTO TABLE temp474.
    INSERT `1234567|LOT42` INTO TABLE temp474.
    lt_bad = temp474.                " material longer than 6

    LOOP AT lt_bad INTO lv_bad.
      TRY.
          zabaputil_cl_util_util_context=>barcode_split_separator( val       = lv_bad
                                                              separator = `|`
                                                              t_field   = lt_field ).
          cl_abap_unit_assert=>fail( |no exception for { lv_bad }| ).
        CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
      ENDTRY.
    ENDLOOP.

    TRY.
        zabaputil_cl_util_util_context=>barcode_split_separator( val       = `4711|LOT42`
                                                            separator = ``
                                                            t_field   = lt_field ).
        cl_abap_unit_assert=>fail( `no exception without a separator` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.

  ENDMETHOD.

  METHOD position_fields.

    DATA temp476 TYPE zabaputil_cl_util_util_context=>ty_t_barcode_field.
    DATA temp477 LIKE LINE OF temp476.
    DATA lt_value TYPE zabaputil_cl_util_util_context=>ty_t_barcode_value.
    CLEAR temp476.
    temp477-name = `MATERIAL`.
    temp477-pos = 1.
    temp477-len = 7.
    INSERT temp477 INTO TABLE temp476.
    temp477-name = `BATCH`.
    temp477-pos = 8.
    temp477-len = 6.
    INSERT temp477 INTO TABLE temp476.
    temp477-name = `QUANTITY`.
    temp477-pos = 14.
    temp477-len = 3.
    INSERT temp477 INTO TABLE temp476.
    lt_value = zabaputil_cl_util_util_context=>barcode_split_position(
                         val     = `0004711LOT42A012`
                         t_field = temp476 ).

    cl_abap_unit_assert=>assert_equals( exp = `MATERIAL=0004711;BATCH=LOT42A;QUANTITY=012;`
                                        act = to_text( lt_value ) ).

  ENDMETHOD.

  METHOD position_to_the_end.

    " len 0 takes the rest, and a field may end before its len does
    DATA temp478 TYPE zabaputil_cl_util_util_context=>ty_t_barcode_field.
    DATA temp479 LIKE LINE OF temp478.
    DATA lt_value TYPE zabaputil_cl_util_util_context=>ty_t_barcode_value.
    CLEAR temp478.
    CLEAR temp479.
    temp479-name = `TYPE`.
    temp479-pos = 1.
    temp479-len = 2.
    INSERT temp479 INTO TABLE temp478.
    CLEAR temp479.
    temp479-name = `NUMBER`.
    temp479-pos = 3.
    INSERT temp479 INTO TABLE temp478.
    CLEAR temp479.
    temp479-name = `TAIL`.
    temp479-pos = 6.
    temp479-len = 10.
    INSERT temp479 INTO TABLE temp478.
    lt_value = zabaputil_cl_util_util_context=>barcode_split_position(
                         val     = `AB12345`
                         t_field = temp478 ).

    cl_abap_unit_assert=>assert_equals( exp = `TYPE=AB;NUMBER=12345;TAIL=45;`
                                        act = to_text( lt_value ) ).

  ENDMETHOD.

  METHOD position_padding.

    DATA temp480 TYPE zabaputil_cl_util_util_context=>ty_t_barcode_field.
    DATA temp481 LIKE LINE OF temp480.
    DATA lt_value TYPE zabaputil_cl_util_util_context=>ty_t_barcode_value.
    CLEAR temp480.
    CLEAR temp481.
    temp481-name = `MATERIAL`.
    temp481-pos = 1.
    temp481-len = 10.
    INSERT temp481 INTO TABLE temp480.
    CLEAR temp481.
    temp481-name = `BATCH`.
    temp481-pos = 11.
    temp481-len = 6.
    INSERT temp481 INTO TABLE temp480.
    CLEAR temp481.
    temp481-name = `NOTE`.
    temp481-pos = 17.
    temp481-len = 4.
    temp481-optional = abap_true.
    INSERT temp481 INTO TABLE temp480.
    lt_value = zabaputil_cl_util_util_context=>barcode_split_position(
                         val     = `4711      LOT42 `
                         t_field = temp480 ).

    cl_abap_unit_assert=>assert_equals( exp = `MATERIAL=4711;BATCH=LOT42;`
                                        act = to_text( lt_value ) ).

  ENDMETHOD.

  METHOD position_errors.

    DATA lt_field TYPE zabaputil_cl_util_util_context=>ty_t_barcode_field.
        DATA temp482 TYPE zabaputil_cl_util_util_context=>ty_t_barcode_field.
        DATA temp483 LIKE LINE OF temp482.
        DATA temp484 TYPE zabaputil_cl_util_util_context=>ty_t_barcode_field.
        DATA temp485 LIKE LINE OF temp484.

    " a field beyond the end of the barcode
    TRY.
        CLEAR temp482.
        temp483-name = `MATERIAL`.
        temp483-pos = 1.
        temp483-len = 4.
        INSERT temp483 INTO TABLE temp482.
        temp483-name = `BATCH`.
        temp483-pos = 5.
        temp483-len = 4.
        INSERT temp483 INTO TABLE temp482.
        lt_field = temp482.
        zabaputil_cl_util_util_context=>barcode_split_position( val     = `4711`
                                                           t_field = lt_field ).
        cl_abap_unit_assert=>fail( `no exception for a field beyond the end` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.

    " a field that holds blanks only
    TRY.
        zabaputil_cl_util_util_context=>barcode_split_position( val     = `4711    `
                                                           t_field = lt_field ).
        cl_abap_unit_assert=>fail( `no exception for an empty field` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.

    " a field without a position
    TRY.
        CLEAR temp484.
        temp485-name = `MATERIAL`.
        temp485-len = 4.
        INSERT temp485 INTO TABLE temp484.
        lt_field = temp484.
        zabaputil_cl_util_util_context=>barcode_split_position( val     = `4711`
                                                           t_field = lt_field ).
        cl_abap_unit_assert=>fail( `no exception for a field without pos` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.

  ENDMETHOD.

  METHOD prefix_single_field.

    " one scan, one field - the prefix says which one
    DATA temp486 TYPE zabaputil_cl_util_util_context=>ty_t_barcode_field.
    DATA temp487 LIKE LINE OF temp486.
    DATA lt_field LIKE temp486.
    CLEAR temp486.
    temp487-name = `MATERIAL`.
    temp487-prefix = `P`.
    temp487-optional = abap_true.
    INSERT temp487 INTO TABLE temp486.
    temp487-name = `QUANTITY`.
    temp487-prefix = `Q`.
    temp487-optional = abap_true.
    INSERT temp487 INTO TABLE temp486.
    lt_field = temp486.

    cl_abap_unit_assert=>assert_equals(
        exp = `QUANTITY=12;`
        act = to_text( zabaputil_cl_util_util_context=>barcode_split_prefix( val     = `Q12`
                                                                        t_field = lt_field ) ) ).

  ENDMETHOD.

  METHOD prefix_several_with_gs.

    DATA temp488 TYPE zabaputil_cl_util_util_context=>ty_t_barcode_field.
    DATA temp489 LIKE LINE OF temp488.
    DATA lt_value TYPE zabaputil_cl_util_util_context=>ty_t_barcode_value.
    CLEAR temp488.
    temp489-name = `MATERIAL`.
    temp489-prefix = `P`.
    INSERT temp489 INTO TABLE temp488.
    temp489-name = `QUANTITY`.
    temp489-prefix = `Q`.
    INSERT temp489 INTO TABLE temp488.
    temp489-name = `BATCH`.
    temp489-prefix = `1T`.
    INSERT temp489 INTO TABLE temp488.
    lt_value = zabaputil_cl_util_util_context=>barcode_split_prefix(
                         val     = |P4711{ gs( ) }Q12{ gs( ) }1TLOT42|
                         t_field = temp488 ).

    cl_abap_unit_assert=>assert_equals( exp = `MATERIAL=4711;QUANTITY=12;BATCH=LOT42;`
                                        act = to_text( lt_value ) ).

  ENDMETHOD.

  METHOD prefix_own_separator.

    DATA temp490 TYPE zabaputil_cl_util_util_context=>ty_t_barcode_field.
    DATA temp491 LIKE LINE OF temp490.
    DATA lt_value TYPE zabaputil_cl_util_util_context=>ty_t_barcode_value.
    CLEAR temp490.
    temp491-name = `MATERIAL`.
    temp491-prefix = `P`.
    INSERT temp491 INTO TABLE temp490.
    temp491-name = `QUANTITY`.
    temp491-prefix = `Q`.
    INSERT temp491 INTO TABLE temp490.
    lt_value = zabaputil_cl_util_util_context=>barcode_split_prefix(
                         val       = `P4711~Q12`
                         separator = `~`
                         t_field   = temp490 ).

    cl_abap_unit_assert=>assert_equals( exp = `MATERIAL=4711;QUANTITY=12;`
                                        act = to_text( lt_value ) ).

  ENDMETHOD.

  METHOD prefix_longest_wins.

    " `1T` and `1` both fit `1TLOT42` - the longer prefix is the field
    DATA temp492 TYPE zabaputil_cl_util_util_context=>ty_t_barcode_field.
    DATA temp493 LIKE LINE OF temp492.
    DATA lt_value TYPE zabaputil_cl_util_util_context=>ty_t_barcode_value.
    CLEAR temp492.
    temp493-name = `SUPPLIER`.
    temp493-prefix = `1`.
    temp493-optional = abap_true.
    INSERT temp493 INTO TABLE temp492.
    temp493-name = `BATCH`.
    temp493-prefix = `1T`.
    temp493-optional = abap_true.
    INSERT temp493 INTO TABLE temp492.
    lt_value = zabaputil_cl_util_util_context=>barcode_split_prefix(
                         val     = `1TLOT42`
                         t_field = temp492 ).

    cl_abap_unit_assert=>assert_equals( exp = `BATCH=LOT42;`
                                        act = to_text( lt_value ) ).

  ENDMETHOD.

  METHOD prefix_result_order.

    " the result follows t_field, whatever order the label has
    DATA temp494 TYPE zabaputil_cl_util_util_context=>ty_t_barcode_field.
    DATA temp495 LIKE LINE OF temp494.
    DATA lt_value TYPE zabaputil_cl_util_util_context=>ty_t_barcode_value.
    CLEAR temp494.
    temp495-name = `MATERIAL`.
    temp495-prefix = `P`.
    INSERT temp495 INTO TABLE temp494.
    temp495-name = `QUANTITY`.
    temp495-prefix = `Q`.
    INSERT temp495 INTO TABLE temp494.
    lt_value = zabaputil_cl_util_util_context=>barcode_split_prefix(
                         val       = `Q12|P4711`
                         separator = `|`
                         t_field   = temp494 ).

    cl_abap_unit_assert=>assert_equals( exp = `MATERIAL=4711;QUANTITY=12;`
                                        act = to_text( lt_value ) ).

  ENDMETHOD.

  METHOD prefix_errors.

    DATA temp496 TYPE zabaputil_cl_util_util_context=>ty_t_barcode_field.
    DATA temp497 LIKE LINE OF temp496.
    DATA lt_field LIKE temp496.
    DATA lt_bad TYPE string_table.
    DATA temp498 TYPE string_table.
    DATA lv_bad LIKE LINE OF lt_bad.
    CLEAR temp496.
    CLEAR temp497.
    temp497-name = `MATERIAL`.
    temp497-prefix = `P`.
    temp497-len = 6.
    INSERT temp497 INTO TABLE temp496.
    CLEAR temp497.
    temp497-name = `QUANTITY`.
    temp497-prefix = `Q`.
    temp497-optional = abap_true.
    INSERT temp497 INTO TABLE temp496.
    lt_field = temp496.

    CLEAR temp498.
    INSERT `X4711` INTO TABLE temp498.
    INSERT `Q12` INTO TABLE temp498.
    INSERT `P` INTO TABLE temp498.
    INSERT `P4711|P4712` INTO TABLE temp498.
    INSERT `P1234567` INTO TABLE temp498.
    lt_bad = temp498.                     " material longer than 6

    LOOP AT lt_bad INTO lv_bad.
      TRY.
          zabaputil_cl_util_util_context=>barcode_split_prefix( val       = lv_bad
                                                           separator = `|`
                                                           t_field   = lt_field ).
          cl_abap_unit_assert=>fail( |no exception for { lv_bad }| ).
        CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
      ENDTRY.
    ENDLOOP.

  ENDMETHOD.

ENDCLASS.


CLASS ltcl_system_task DEFINITION FINAL FOR TESTING.

  PUBLIC SECTION.
    DATA input  TYPE i.
    DATA output TYPE i.
    METHODS run.

ENDCLASS.


CLASS ltcl_system_task IMPLEMENTATION.

  METHOD run.

    IF input < 0.
      RAISE EXCEPTION TYPE zabaputil_cx_util_util_error
        EXPORTING
          val = `negative input`.
    ENDIF.
    output = input * 2.

  ENDMETHOD.

ENDCLASS.


CLASS ltcl_system_api DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.
    METHODS bintab_roundtrip          FOR TESTING.
    METHODS longtext_lines_split      FOR TESTING.
    METHODS longtext_lines_join       FOR TESTING.
    METHODS longtext_lines_roundtrip  FOR TESTING.
    METHODS longtext_lines_blank_cut  FOR TESTING.
    METHODS parallel_sequential       FOR TESTING.

ENDCLASS.


CLASS ltcl_system_api IMPLEMENTATION.

  METHOD bintab_roundtrip.

    TYPES ty_x4 TYPE x LENGTH 4.
    TYPES temp35 TYPE STANDARD TABLE OF ty_x4 WITH DEFAULT KEY.
DATA lt_bin TYPE temp35.

    DATA temp500 TYPE xstring.
    DATA lv_x LIKE temp500.
    DATA temp501 TYPE xstring.
    temp500 = `00112233445566778899`.
    lv_x = temp500.
    zabaputil_cl_util_util_context=>conv_get_bintab_by_xstring( EXPORTING val    = lv_x
                                                           IMPORTING result = lt_bin ).
    cl_abap_unit_assert=>assert_equals( exp = 3
                                        act = lines( lt_bin ) ).

    " the last line is padded - the length cuts the padding off again
    cl_abap_unit_assert=>assert_equals( exp = lv_x
                                        act = zabaputil_cl_util_util_context=>conv_get_xstring_by_bintab( val    = lt_bin
                                                                                                     length = 10 ) ).
    temp501 = `001122334455667788990000`.
    cl_abap_unit_assert=>assert_equals( exp = temp501
                                        act = zabaputil_cl_util_util_context=>conv_get_xstring_by_bintab( lt_bin ) ).

  ENDMETHOD.

  METHOD longtext_lines_split.

    DATA lv_long TYPE string.
    DATA lt_line TYPE zabaputil_cl_util_util_context=>ty_t_longtext_line.
    FIELD-SYMBOLS <temp502> LIKE LINE OF lt_line.
    DATA temp503 LIKE sy-tabix.
    FIELD-SYMBOLS <temp504> LIKE LINE OF lt_line.
    DATA temp505 LIKE sy-tabix.
    FIELD-SYMBOLS <temp506> LIKE LINE OF lt_line.
    DATA temp507 LIKE sy-tabix.
    FIELD-SYMBOLS <temp508> LIKE LINE OF lt_line.
    DATA temp509 LIKE sy-tabix.
    FIELD-SYMBOLS <temp510> LIKE LINE OF lt_line.
    DATA temp511 LIKE sy-tabix.
    FIELD-SYMBOLS <temp512> LIKE LINE OF lt_line.
    DATA temp513 LIKE sy-tabix.
    FIELD-SYMBOLS <temp514> LIKE LINE OF lt_line.
    DATA temp515 LIKE sy-tabix.
    FIELD-SYMBOLS <temp516> LIKE LINE OF lt_line.
    DATA temp517 LIKE sy-tabix.
    FIELD-SYMBOLS <temp518> LIKE LINE OF lt_line.
    DATA temp519 LIKE sy-tabix.
    lv_long = repeat( val = `abcdefghij`
                            occ = 30 ).

    lt_line = zabaputil_cl_util_util_context=>longtext_to_lines(
        |first{ zabaputil_cl_util_util_context=>cv_char_util_cr_lf }{ zabaputil_cl_util_util_context=>cv_char_util_newline }{ lv_long }| ).

    cl_abap_unit_assert=>assert_equals( exp = 5
                                        act = lines( lt_line ) ).
    temp503 = sy-tabix.
    READ TABLE lt_line INDEX 1 ASSIGNING <temp502>.
    sy-tabix = temp503.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `*`
                                        act = <temp502>-format ).
    temp505 = sy-tabix.
    READ TABLE lt_line INDEX 1 ASSIGNING <temp504>.
    sy-tabix = temp505.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `first`
                                        act = <temp504>-line ).
    " the empty line stays an empty paragraph
    temp507 = sy-tabix.
    READ TABLE lt_line INDEX 2 ASSIGNING <temp506>.
    sy-tabix = temp507.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `*`
                                        act = <temp506>-format ).
    temp509 = sy-tabix.
    READ TABLE lt_line INDEX 2 ASSIGNING <temp508>.
    sy-tabix = temp509.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_initial( <temp508>-line ).
    " 300 characters: 132 + 132 + 36, the continuation lines with `=`
    temp511 = sy-tabix.
    READ TABLE lt_line INDEX 3 ASSIGNING <temp510>.
    sy-tabix = temp511.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `*`
                                        act = <temp510>-format ).
    temp513 = sy-tabix.
    READ TABLE lt_line INDEX 3 ASSIGNING <temp512>.
    sy-tabix = temp513.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = 132
                                        act = strlen( <temp512>-line ) ).
    temp515 = sy-tabix.
    READ TABLE lt_line INDEX 4 ASSIGNING <temp514>.
    sy-tabix = temp515.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `=`
                                        act = <temp514>-format ).
    temp517 = sy-tabix.
    READ TABLE lt_line INDEX 5 ASSIGNING <temp516>.
    sy-tabix = temp517.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `=`
                                        act = <temp516>-format ).
    temp519 = sy-tabix.
    READ TABLE lt_line INDEX 5 ASSIGNING <temp518>.
    sy-tabix = temp519.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = 36
                                        act = strlen( <temp518>-line ) ).

  ENDMETHOD.

  METHOD longtext_lines_join.

    DATA temp520 TYPE zabaputil_cl_util_util_context=>ty_t_longtext_line.
    DATA temp521 LIKE LINE OF temp520.
    DATA lt_line LIKE temp520.
    CLEAR temp520.
    temp521-format = `*`.
    temp521-line = `Dear`.
    INSERT temp521 INTO TABLE temp520.
    temp521-format = ``.
    temp521-line = `customer,`.
    INSERT temp521 INTO TABLE temp520.
    temp521-format = `/`.
    temp521-line = `thank`.
    INSERT temp521 INTO TABLE temp520.
    temp521-format = `=`.
    temp521-line = `s.`.
    INSERT temp521 INTO TABLE temp520.
    lt_line = temp520.

    cl_abap_unit_assert=>assert_equals(
        exp = |Dear customer,{ zabaputil_cl_util_util_context=>cv_char_util_newline }thanks.|
        act = zabaputil_cl_util_util_context=>longtext_from_lines( lt_line ) ).

  ENDMETHOD.

  METHOD longtext_lines_blank_cut.

    " a blank exactly at the 132-character boundary
    DATA lv_text TYPE string.
    DATA lt_line TYPE zabaputil_cl_util_util_context=>ty_t_longtext_line.
    FIELD-SYMBOLS <temp522> LIKE LINE OF lt_line.
    DATA temp523 LIKE sy-tabix.
    FIELD-SYMBOLS <temp524> LIKE LINE OF lt_line.
    DATA temp525 LIKE sy-tabix.
    DATA lv_tdline TYPE c LENGTH 132.
    DATA temp526 LIKE LINE OF lt_line.
    DATA lr_line LIKE REF TO temp526.
    lv_text = repeat( val = `a`
                            occ = 131 ) && ` next word`.
    lt_line = zabaputil_cl_util_util_context=>longtext_to_lines( lv_text ).

    cl_abap_unit_assert=>assert_equals( exp = 2
                                        act = lines( lt_line ) ).
    " no chunk ends in a blank - TDLINE (CHAR132) would drop it
    temp523 = sy-tabix.
    READ TABLE lt_line INDEX 1 ASSIGNING <temp522>.
    sy-tabix = temp523.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = 131
                                        act = strlen( <temp522>-line ) ).
    temp525 = sy-tabix.
    READ TABLE lt_line INDEX 2 ASSIGNING <temp524>.
    sy-tabix = temp525.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = ` next word`
                                        act = <temp524>-line ).

    " as stored: every line through CHAR132 and back
    LOOP AT lt_line REFERENCE INTO lr_line.
      lv_tdline = lr_line->line.
      lr_line->line = lv_tdline.
    ENDLOOP.
    cl_abap_unit_assert=>assert_equals( exp = lv_text
                                        act = zabaputil_cl_util_util_context=>longtext_from_lines( lt_line ) ).

  ENDMETHOD.

  METHOD longtext_lines_roundtrip.

    DATA lv_text TYPE string.
    lv_text = |line one{ zabaputil_cl_util_util_context=>cv_char_util_newline }{ zabaputil_cl_util_util_context=>cv_char_util_newline }|
                 && repeat( val = `0123456789`
                            occ = 20 ).

    cl_abap_unit_assert=>assert_equals(
        exp = lv_text
        act = zabaputil_cl_util_util_context=>longtext_from_lines( zabaputil_cl_util_util_context=>longtext_to_lines( lv_text ) ) ).

  ENDMETHOD.

  METHOD parallel_sequential.

    DATA lo_ok TYPE REF TO ltcl_system_task.
    DATA lo_fail TYPE REF TO ltcl_system_task.
    DATA temp527 TYPE zabaputil_cl_util_util_context=>ty_t_object.
    DATA lt_result TYPE zabaputil_cl_util_util_context=>ty_t_parallel.
    FIELD-SYMBOLS <temp529> LIKE LINE OF lt_result.
    DATA temp530 LIKE sy-tabix.
    FIELD-SYMBOLS <temp531> LIKE LINE OF lt_result.
    DATA temp532 LIKE sy-tabix.
    FIELD-SYMBOLS <temp533> LIKE LINE OF lt_result.
    DATA temp534 LIKE sy-tabix.
    CREATE OBJECT lo_ok TYPE ltcl_system_task.
    lo_ok->input = 21.
    CREATE OBJECT lo_fail TYPE ltcl_system_task.
    lo_fail->input = -1.

    CLEAR temp527.
    INSERT lo_ok INTO TABLE temp527.
    INSERT lo_fail INTO TABLE temp527.
    lt_result = zabaputil_cl_util_util_context=>parallel_run( t_task     = temp527
                                                               sequential = abap_true
                                                               method     = `RUN` ).

    cl_abap_unit_assert=>assert_equals( exp = 2
                                        act = lines( lt_result ) ).
    cl_abap_unit_assert=>assert_equals( exp = 42
                                        act = lo_ok->output ).
    temp530 = sy-tabix.
    READ TABLE lt_result INDEX 1 ASSIGNING <temp529>.
    sy-tabix = temp530.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_initial( <temp529>-message ).
    temp532 = sy-tabix.
    READ TABLE lt_result INDEX 2 ASSIGNING <temp531>.
    sy-tabix = temp532.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = 2
                                        act = <temp531>-index ).
    temp534 = sy-tabix.
    READ TABLE lt_result INDEX 2 ASSIGNING <temp533>.
    sy-tabix = temp534.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_char_cp( exp = `*negative input*`
                                         act = <temp533>-message ).

  ENDMETHOD.

ENDCLASS.

CLASS ltcl_bapi_ops DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.
    " the components of BAPIRET2 the bapi_* methods read and write - no
    " DDIC type, which is what makes the methods generic
    TYPES:
      BEGIN OF ty_s_ret,
        type       TYPE c LENGTH 1,
        id         TYPE c LENGTH 20,
        number     TYPE n LENGTH 3,
        message    TYPE c LENGTH 220,
        message_v1 TYPE c LENGTH 50,
        message_v2 TYPE c LENGTH 50,
        message_v3 TYPE c LENGTH 50,
        message_v4 TYPE c LENGTH 50,
      END OF ty_s_ret,
      ty_t_ret TYPE STANDARD TABLE OF ty_s_ret WITH DEFAULT KEY.

    METHODS check_is_error          FOR TESTING.
    METHODS check_is_error_msgty    FOR TESTING.
    METHODS finish_without_commit   FOR TESTING.
    METHODS finish_keeps_error_flag FOR TESTING.
    METHODS msg_add_text            FOR TESTING.
    METHODS msg_add_exception       FOR TESTING.
    METHODS msg_add_bapiret2        FOR TESTING.
    METHODS msg_add_bapiret2_empty  FOR TESTING.
    METHODS msg_add_ty_t_bapiret    FOR TESTING.
    METHODS msg_add_table_prott     FOR TESTING.
    METHODS msg_add_table_mesg      FOR TESTING.
    METHODS alpha_in                FOR TESTING.
    METHODS alpha_out               FOR TESTING.
    METHODS number_to_string_short  FOR TESTING.
    METHODS comp_as_string          FOR TESTING.
    METHODS msg_texts_and_ui5       FOR TESTING.

ENDCLASS.


CLASS ltcl_bapi_ops IMPLEMENTATION.

  METHOD check_is_error.

    DATA lt_ret TYPE ty_t_ret.

    DATA temp535 TYPE ltcl_bapi_ops=>ty_t_ret.
    DATA temp536 LIKE LINE OF temp535.
    DATA temp537 TYPE ltcl_bapi_ops=>ty_t_ret.
    DATA temp538 LIKE LINE OF temp537.
    DATA temp539 TYPE ltcl_bapi_ops=>ty_t_ret.
    DATA temp540 LIKE LINE OF temp539.
    DATA temp541 TYPE ltcl_bapi_ops=>ty_t_ret.
    DATA temp542 LIKE LINE OF temp541.
    CLEAR temp535.
    temp536-type = `S`.
    INSERT temp536 INTO TABLE temp535.
    temp536-type = `W`.
    INSERT temp536 INTO TABLE temp535.
    lt_ret = temp535.
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>bapi_check_is_error( lt_ret ) ).

    CLEAR temp537.
    temp538-type = `S`.
    INSERT temp538 INTO TABLE temp537.
    temp538-type = `E`.
    INSERT temp538 INTO TABLE temp537.
    lt_ret = temp537.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>bapi_check_is_error( lt_ret ) ).

    CLEAR temp539.
    temp540-type = `A`.
    INSERT temp540 INTO TABLE temp539.
    lt_ret = temp539.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>bapi_check_is_error( lt_ret ) ).

    CLEAR temp541.
    temp542-type = `X`.
    INSERT temp542 INTO TABLE temp541.
    lt_ret = temp541.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>bapi_check_is_error( lt_ret ) ).

    CLEAR lt_ret.
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>bapi_check_is_error( lt_ret ) ).

  ENDMETHOD.

  METHOD check_is_error_msgty.

    TYPES:
      BEGIN OF ty_s_prot,
        msgty TYPE c LENGTH 1,
      END OF ty_s_prot.
    TYPES temp36 TYPE STANDARD TABLE OF ty_s_prot WITH DEFAULT KEY.
DATA lt_prot TYPE temp36.

    DATA temp543 LIKE lt_prot.
    DATA temp544 LIKE LINE OF temp543.
    CLEAR temp543.
    temp544-msgty = `I`.
    INSERT temp544 INTO TABLE temp543.
    temp544-msgty = `E`.
    INSERT temp544 INTO TABLE temp543.
    lt_prot = temp543.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>bapi_check_is_error( lt_prot ) ).

  ENDMETHOD.

  METHOD finish_without_commit.

    DATA lt_ret      TYPE ty_t_ret.
    DATA lv_is_error TYPE abap_bool.

    DATA temp545 TYPE ltcl_bapi_ops=>ty_t_ret.
    DATA temp546 LIKE LINE OF temp545.
    DATA temp547 TYPE ltcl_bapi_ops=>ty_t_ret.
    DATA temp548 LIKE LINE OF temp547.
    CLEAR temp545.
    temp546-type = `S`.
    temp546-message = `ok`.
    INSERT temp546 INTO TABLE temp545.
    lt_ret = temp545.
    zabaputil_cl_util_util_context=>bapi_finish( CHANGING ct_bapiret  = lt_ret
                                                     cv_is_error = lv_is_error ).
    cl_abap_unit_assert=>assert_false( lv_is_error ).
    cl_abap_unit_assert=>assert_equals( exp = 1
                                        act = lines( lt_ret ) ).

    CLEAR temp547.
    temp548-type = `E`.
    temp548-message = `failed`.
    INSERT temp548 INTO TABLE temp547.
    lt_ret = temp547.
    zabaputil_cl_util_util_context=>bapi_finish( CHANGING ct_bapiret  = lt_ret
                                                     cv_is_error = lv_is_error ).
    cl_abap_unit_assert=>assert_true( lv_is_error ).

  ENDMETHOD.

  METHOD finish_keeps_error_flag.

    DATA lt_ret      TYPE ty_t_ret.
    DATA lv_is_error TYPE abap_bool.
    DATA temp549 TYPE ltcl_bapi_ops=>ty_t_ret.
    DATA temp550 LIKE LINE OF temp549.

    " an error flagged by the caller itself survives success messages
    lv_is_error = abap_true.
    CLEAR temp549.
    temp550-type = `S`.
    INSERT temp550 INTO TABLE temp549.
    lt_ret = temp549.
    zabaputil_cl_util_util_context=>bapi_finish( CHANGING ct_bapiret  = lt_ret
                                                     cv_is_error = lv_is_error ).
    cl_abap_unit_assert=>assert_true( lv_is_error ).

  ENDMETHOD.

  METHOD msg_add_text.

    DATA lt_ret TYPE ty_t_ret.
    FIELD-SYMBOLS <temp551> LIKE LINE OF lt_ret.
    DATA temp552 LIKE sy-tabix.
    FIELD-SYMBOLS <temp553> LIKE LINE OF lt_ret.
    DATA temp554 LIKE sy-tabix.
    FIELD-SYMBOLS <temp555> LIKE LINE OF lt_ret.
    DATA temp556 LIKE sy-tabix.

    zabaputil_cl_util_util_context=>bapi_msg_add_text( EXPORTING iv_text    = `not found`
                                                  CHANGING  ct_bapiret = lt_ret ).
    zabaputil_cl_util_util_context=>bapi_msg_add_text( EXPORTING iv_text    = `just saying`
                                                            iv_type    = `I`
                                                  CHANGING  ct_bapiret = lt_ret ).

    cl_abap_unit_assert=>assert_equals( exp = 2
                                        act = lines( lt_ret ) ).
    temp552 = sy-tabix.
    READ TABLE lt_ret INDEX 1 ASSIGNING <temp551>.
    sy-tabix = temp552.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `E`
                                        act = <temp551>-type ).
    temp554 = sy-tabix.
    READ TABLE lt_ret INDEX 1 ASSIGNING <temp553>.
    sy-tabix = temp554.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `not found`
                                        act = <temp553>-message ).
    temp556 = sy-tabix.
    READ TABLE lt_ret INDEX 2 ASSIGNING <temp555>.
    sy-tabix = temp556.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `I`
                                        act = <temp555>-type ).

  ENDMETHOD.

  METHOD msg_add_exception.

    DATA lt_ret TYPE ty_t_ret.
        DATA lx_error TYPE REF TO cx_root.
    FIELD-SYMBOLS <temp557> LIKE LINE OF lt_ret.
    DATA temp558 LIKE sy-tabix.
    FIELD-SYMBOLS <temp559> LIKE LINE OF lt_ret.
    DATA temp560 LIKE sy-tabix.

    TRY.
        RAISE EXCEPTION TYPE zabaputil_cx_util_util_error
          EXPORTING
            val = `the error text`.
      CATCH cx_root INTO lx_error.
        zabaputil_cl_util_util_context=>bapi_msg_add_exception( EXPORTING ix_error   = lx_error
                                                           CHANGING  ct_bapiret = lt_ret ).
    ENDTRY.

    cl_abap_unit_assert=>assert_equals( exp = 1
                                        act = lines( lt_ret ) ).
    temp558 = sy-tabix.
    READ TABLE lt_ret INDEX 1 ASSIGNING <temp557>.
    sy-tabix = temp558.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `E`
                                        act = <temp557>-type ).
    temp560 = sy-tabix.
    READ TABLE lt_ret INDEX 1 ASSIGNING <temp559>.
    sy-tabix = temp560.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `the error text`
                                        act = <temp559>-message ).

  ENDMETHOD.

  METHOD msg_add_bapiret2.

    DATA lt_ret TYPE ty_t_ret.

    DATA temp561 TYPE ty_s_ret.
    FIELD-SYMBOLS <temp562> LIKE LINE OF lt_ret.
    DATA temp563 LIKE sy-tabix.
    FIELD-SYMBOLS <temp564> LIKE LINE OF lt_ret.
    DATA temp565 LIKE sy-tabix.
    CLEAR temp561.
    temp561-type = `W`.
    temp561-id = `V1`.
    temp561-number = `123`.
    temp561-message = `careful`.
    zabaputil_cl_util_util_context=>bapi_msg_add_bapiret2(
      EXPORTING is_return  = temp561
      CHANGING  ct_bapiret = lt_ret ).

    cl_abap_unit_assert=>assert_equals( exp = 1
                                        act = lines( lt_ret ) ).
    temp563 = sy-tabix.
    READ TABLE lt_ret INDEX 1 ASSIGNING <temp562>.
    sy-tabix = temp563.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `V1`
                                        act = <temp562>-id ).
    temp565 = sy-tabix.
    READ TABLE lt_ret INDEX 1 ASSIGNING <temp564>.
    sy-tabix = temp565.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `123`
                                        act = <temp564>-number ).

  ENDMETHOD.

  METHOD msg_add_ty_t_bapiret.

    " the public message table takes a message and reports the error
    DATA lt_ret TYPE zabaputil_cl_util_util_context=>ty_t_bapiret.

    DATA temp566 TYPE zabaputil_cl_util_util_context=>ty_s_bapiret.
    FIELD-SYMBOLS <temp567> LIKE LINE OF lt_ret.
    DATA temp568 LIKE sy-tabix.
    FIELD-SYMBOLS <temp569> LIKE LINE OF lt_ret.
    DATA temp570 LIKE sy-tabix.
    CLEAR temp566.
    temp566-type = `E`.
    temp566-id = `V1`.
    temp566-number = `123`.
    temp566-message = `stop`.
    temp566-message_v1 = `A`.
    zabaputil_cl_util_util_context=>bapi_msg_add_bapiret2(
      EXPORTING is_return  = temp566
      CHANGING  ct_bapiret = lt_ret ).

    cl_abap_unit_assert=>assert_equals( exp = 1
                                        act = lines( lt_ret ) ).
    temp568 = sy-tabix.
    READ TABLE lt_ret INDEX 1 ASSIGNING <temp567>.
    sy-tabix = temp568.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `123`
                                        act = <temp567>-number ).
    temp570 = sy-tabix.
    READ TABLE lt_ret INDEX 1 ASSIGNING <temp569>.
    sy-tabix = temp570.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `A`
                                        act = <temp569>-message_v1 ).
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>bapi_check_is_error( lt_ret ) ).

  ENDMETHOD.

  METHOD msg_add_bapiret2_empty.

    DATA lt_ret TYPE ty_t_ret.

    DATA temp571 TYPE ty_s_ret.
    CLEAR temp571.
    zabaputil_cl_util_util_context=>bapi_msg_add_bapiret2( EXPORTING is_return  = temp571
                                                      CHANGING  ct_bapiret = lt_ret ).
    cl_abap_unit_assert=>assert_initial( lt_ret ).

  ENDMETHOD.

  METHOD msg_add_table_prott.

    TYPES:
      BEGIN OF ty_s_prot,
        msgty TYPE c LENGTH 1,
        msgid TYPE c LENGTH 20,
        msgno TYPE n LENGTH 3,
        msgv1 TYPE c LENGTH 50,
      END OF ty_s_prot.
    TYPES temp37 TYPE STANDARD TABLE OF ty_s_prot WITH DEFAULT KEY.
DATA lt_prot TYPE temp37.
    DATA lt_ret  TYPE ty_t_ret.

    DATA temp572 LIKE lt_prot.
    DATA temp573 LIKE LINE OF temp572.
    FIELD-SYMBOLS <temp574> LIKE LINE OF lt_ret.
    DATA temp575 LIKE sy-tabix.
    FIELD-SYMBOLS <temp576> LIKE LINE OF lt_ret.
    DATA temp577 LIKE sy-tabix.
    FIELD-SYMBOLS <temp578> LIKE LINE OF lt_ret.
    DATA temp579 LIKE sy-tabix.
    FIELD-SYMBOLS <temp580> LIKE LINE OF lt_ret.
    DATA temp581 LIKE sy-tabix.
    CLEAR temp572.
    temp573-msgty = `E`.
    temp573-msgid = `00`.
    temp573-msgno = `001`.
    temp573-msgv1 = `value`.
    INSERT temp573 INTO TABLE temp572.
    lt_prot = temp572.
    zabaputil_cl_util_util_context=>bapi_msg_add_table( EXPORTING it_table   = lt_prot
                                                   CHANGING  ct_bapiret = lt_ret ).

    cl_abap_unit_assert=>assert_equals( exp = 1
                                        act = lines( lt_ret ) ).
    temp575 = sy-tabix.
    READ TABLE lt_ret INDEX 1 ASSIGNING <temp574>.
    sy-tabix = temp575.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `E`
                                        act = <temp574>-type ).
    temp577 = sy-tabix.
    READ TABLE lt_ret INDEX 1 ASSIGNING <temp576>.
    sy-tabix = temp577.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `00`
                                        act = <temp576>-id ).
    temp579 = sy-tabix.
    READ TABLE lt_ret INDEX 1 ASSIGNING <temp578>.
    sy-tabix = temp579.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `001`
                                        act = <temp578>-number ).
    temp581 = sy-tabix.
    READ TABLE lt_ret INDEX 1 ASSIGNING <temp580>.
    sy-tabix = temp581.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `value`
                                        act = <temp580>-message_v1 ).
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>bapi_check_is_error( lt_ret ) ).

  ENDMETHOD.

  METHOD msg_add_table_mesg.

    " MESG names the message class ARBGB and the number TXTNR
    TYPES:
      BEGIN OF ty_s_mesg,
        msgty TYPE c LENGTH 1,
        arbgb TYPE c LENGTH 20,
        txtnr TYPE c LENGTH 3,
        text  TYPE c LENGTH 73,
      END OF ty_s_mesg.
    TYPES temp38 TYPE STANDARD TABLE OF ty_s_mesg WITH DEFAULT KEY.
DATA lt_mesg TYPE temp38.
    DATA lt_ret  TYPE ty_t_ret.

    DATA temp582 LIKE lt_mesg.
    DATA temp583 LIKE LINE OF temp582.
    FIELD-SYMBOLS <temp584> LIKE LINE OF lt_ret.
    DATA temp585 LIKE sy-tabix.
    FIELD-SYMBOLS <temp586> LIKE LINE OF lt_ret.
    DATA temp587 LIKE sy-tabix.
    FIELD-SYMBOLS <temp588> LIKE LINE OF lt_ret.
    DATA temp589 LIKE sy-tabix.
    FIELD-SYMBOLS <temp590> LIKE LINE OF lt_ret.
    DATA temp591 LIKE sy-tabix.
    CLEAR temp582.
    temp583-msgty = `W`.
    temp583-arbgb = `VL`.
    temp583-txtnr = `042`.
    temp583-text = `a warning`.
    INSERT temp583 INTO TABLE temp582.
    lt_mesg = temp582.
    zabaputil_cl_util_util_context=>bapi_msg_add_table( EXPORTING it_table   = lt_mesg
                                                   CHANGING  ct_bapiret = lt_ret ).

    cl_abap_unit_assert=>assert_equals( exp = 1
                                        act = lines( lt_ret ) ).
    temp585 = sy-tabix.
    READ TABLE lt_ret INDEX 1 ASSIGNING <temp584>.
    sy-tabix = temp585.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `W`
                                        act = <temp584>-type ).
    temp587 = sy-tabix.
    READ TABLE lt_ret INDEX 1 ASSIGNING <temp586>.
    sy-tabix = temp587.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `VL`
                                        act = <temp586>-id ).
    temp589 = sy-tabix.
    READ TABLE lt_ret INDEX 1 ASSIGNING <temp588>.
    sy-tabix = temp589.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `042`
                                        act = <temp588>-number ).
    temp591 = sy-tabix.
    READ TABLE lt_ret INDEX 1 ASSIGNING <temp590>.
    sy-tabix = temp591.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `a warning`
                                        act = <temp590>-message ).

  ENDMETHOD.

  METHOD alpha_in.

    cl_abap_unit_assert=>assert_equals( exp = `0080001234`
                                        act = zabaputil_cl_util_util_context=>conv_alpha_in( `80001234` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `000000000000004711`
                                        act = zabaputil_cl_util_util_context=>conv_alpha_in( iv_value  = ` 4711 `
                                                                                        iv_length = 18 ) ).
    cl_abap_unit_assert=>assert_equals( exp = `MAT-1`
                                        act = zabaputil_cl_util_util_context=>conv_alpha_in( `MAT-1` ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>conv_alpha_in( `` ) ).

  ENDMETHOD.

  METHOD alpha_out.

    cl_abap_unit_assert=>assert_equals( exp = `80001234`
                                        act = zabaputil_cl_util_util_context=>conv_alpha_out( `0080001234` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `MAT-1`
                                        act = zabaputil_cl_util_util_context=>conv_alpha_out( ` MAT-1` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `0`
                                        act = zabaputil_cl_util_util_context=>conv_alpha_out( `0000` ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>conv_alpha_out( `` ) ).

  ENDMETHOD.

  METHOD number_to_string_short.

    DATA lv_quan TYPE p LENGTH 13 DECIMALS 3.

    lv_quan = '12.5'.
    cl_abap_unit_assert=>assert_equals( exp = `12,5`
                                        act = zabaputil_cl_util_util_context=>conv_number_to_string_short( lv_quan ) ).
    lv_quan = 120.
    cl_abap_unit_assert=>assert_equals( exp = `120`
                                        act = zabaputil_cl_util_util_context=>conv_number_to_string_short( lv_quan ) ).
    lv_quan = '-0.25'.
    cl_abap_unit_assert=>assert_equals( exp = `-0.25`
                                        act = zabaputil_cl_util_util_context=>conv_number_to_string_short(
                                                  val         = lv_quan
                                                  sep_decimal = '.' ) ).
    lv_quan = 0.
    cl_abap_unit_assert=>assert_equals( exp = `0`
                                        act = zabaputil_cl_util_util_context=>conv_number_to_string_short( lv_quan ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>conv_number_to_string_short(
                                             val           = lv_quan
                                             zero_as_blank = abap_true ) ).
    cl_abap_unit_assert=>assert_equals( exp = `7`
                                        act = zabaputil_cl_util_util_context=>conv_number_to_string_short( 7 ) ).

  ENDMETHOD.

  METHOD msg_texts_and_ui5.

    TYPES temp39 TYPE STANDARD TABLE OF bapiret2 WITH DEFAULT KEY.
DATA lt_bapiret TYPE temp39.
    DATA ls_bapiret TYPE bapiret2.
    DATA lt_text TYPE string_table.
    FIELD-SYMBOLS <temp592> LIKE LINE OF lt_text.
    DATA temp593 LIKE sy-tabix.
    DATA lt_ui5 TYPE zabaputil_cl_util_util_context=>ty_t_ui5_msg.
    FIELD-SYMBOLS <temp594> LIKE LINE OF lt_ui5.
    DATA temp595 LIKE sy-tabix.
    FIELD-SYMBOLS <temp596> LIKE LINE OF lt_ui5.
    DATA temp597 LIKE sy-tabix.
    FIELD-SYMBOLS <temp598> LIKE LINE OF lt_ui5.
    DATA temp599 LIKE sy-tabix.

    ls_bapiret-type    = `E`.
    ls_bapiret-message = `first`.
    INSERT ls_bapiret INTO TABLE lt_bapiret.
    ls_bapiret-type    = `W`.
    ls_bapiret-message = `second`.
    INSERT ls_bapiret INTO TABLE lt_bapiret.

    lt_text = zabaputil_cl_util_util_context=>msg_get_texts( lt_bapiret ).
    cl_abap_unit_assert=>assert_equals( exp = 2
                                        act = lines( lt_text ) ).
    temp593 = sy-tabix.
    READ TABLE lt_text INDEX 2 ASSIGNING <temp592>.
    sy-tabix = temp593.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `second`
                                        act = <temp592> ).

    lt_ui5 = zabaputil_cl_util_util_context=>ui5_get_msg_t( lt_bapiret ).
    temp595 = sy-tabix.
    READ TABLE lt_ui5 INDEX 1 ASSIGNING <temp594>.
    sy-tabix = temp595.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `Error`
                                        act = <temp594>-type ).
    temp597 = sy-tabix.
    READ TABLE lt_ui5 INDEX 2 ASSIGNING <temp596>.
    sy-tabix = temp597.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `Warning`
                                        act = <temp596>-type ).
    temp599 = sy-tabix.
    READ TABLE lt_ui5 INDEX 1 ASSIGNING <temp598>.
    sy-tabix = temp599.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `first`
                                        act = <temp598>-text ).

  ENDMETHOD.

  METHOD comp_as_string.

    TYPES:
      BEGIN OF ty_s_row,
        matnr TYPE c LENGTH 18,
        menge TYPE p LENGTH 13 DECIMALS 3,
        sub   TYPE string_table,
      END OF ty_s_row.
    DATA ls_row TYPE ty_s_row.

    ls_row-matnr = ` P-100`.
    ls_row-menge = 2.
    cl_abap_unit_assert=>assert_equals( exp = `P-100`
                                        act = zabaputil_cl_util_util_context=>rtti_get_comp_as_string( val  = ls_row
                                                                                                    comp = `MATNR` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `2.000`
                                        act = zabaputil_cl_util_util_context=>rtti_get_comp_as_string( val  = ls_row
                                                                                                    comp = `MENGE` ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>rtti_get_comp_as_string( val  = ls_row
                                                                                               comp = `SUB` ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>rtti_get_comp_as_string( val  = ls_row
                                                                                               comp = `NONE` ) ).

  ENDMETHOD.

ENDCLASS.

"! Regression tests for defects found by comparing the behaviour with what
"! the method names promise - each test is the input that went wrong.
CLASS ltcl_fixes DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.
    TYPES:
      BEGIN OF ty_s_row,
        col1 TYPE string,
        col2 TYPE string,
      END OF ty_s_row,
      ty_t_row TYPE STANDARD TABLE OF ty_s_row WITH DEFAULT KEY.

    METHODS date_impossible          FOR TESTING.
    METHODS date_leap_year           FOR TESTING.
    METHODS paginate_exact_pages     FOR TESTING.
    METHODS token_operator_alone     FOR TESTING.
    METHODS token_patterns           FOR TESTING.
    METHODS token_pattern_roundtrip  FOR TESTING.
    METHODS numeric_needs_digit      FOR TESTING.
    METHODS number_trailing_minus    FOR TESTING.
    METHODS pad_multi_char           FOR TESTING.
    METHODS mimetype_empty_name      FOR TESTING.
    METHODS round_modes              FOR TESTING.
    METHODS number_string_rounds     FOR TESTING.
    METHODS email_malformed          FOR TESTING.
    METHODS language_codes           FOR TESTING.
    METHODS json_control_chars       FOR TESTING.
    METHODS url_decode_invalid_hex   FOR TESTING.
    METHODS data_uri_base64          FOR TESTING.
    METHODS data_uri_percent         FOR TESTING.
    METHODS data_uri_mime_by_name    FOR TESTING.
    METHODS file_name_by_path        FOR TESTING.
    METHODS xml_unescape             FOR TESTING.
    METHODS csv_quotes_special_cells FOR TESTING.
    METHODS csv_reads_own_output     FOR TESTING.
    METHODS csv_reads_quoted_cells   FOR TESTING.
    METHODS csv_quote_edge_cases     FOR TESTING.
    METHODS csv_empty_input          FOR TESTING.
    METHODS csv_byte_order_mark      FOR TESTING.
    METHODS csv_fallback_name_taken  FOR TESTING.
    METHODS csv_cells_header_text    FOR TESTING.
    METHODS csv_cells_quotes         FOR TESTING.
    METHODS csv_cells_line_ends      FOR TESTING.
    METHODS csv_cells_separator      FOR TESTING.
    METHODS csv_cells_empty          FOR TESTING.
    METHODS sql_like_escape          FOR TESTING.
    METHODS sql_like_cp_escape       FOR TESTING.
    METHODS sql_lowercase_keywords   FOR TESTING.
    METHODS sql_keyword_in_literal   FOR TESTING.
    METHODS sql_exclude_roundtrip    FOR TESTING.
    METHODS sql_groups_keep_parens   FOR TESTING.
    METHODS sql_tabname_with_keyword FOR TESTING.
    METHODS sql_roundtrip_kept       FOR TESTING.
    METHODS sql_not_a_filter         FOR TESTING.

ENDCLASS.

CLASS ltcl_fixes IMPLEMENTATION.

  METHOD date_impossible.
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_is_date_valid( `2024-02-30` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_is_date_valid( `2024-13-45` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_is_date_valid( `2024-04-31` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_is_date_valid( `2024-00-10` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_is_date_valid( `24` ) ).
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_is_date_valid( `2024-12-31` ) ).
  ENDMETHOD.

  METHOD date_leap_year.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_is_date_valid( `2024-02-29` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_is_date_valid( `2023-02-29` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_is_date_valid( `1900-02-29` ) ).
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_is_date_valid( `2000-02-29` ) ).
  ENDMETHOD.

  METHOD paginate_exact_pages.
    DATA lv_pages TYPE i.
    DATA temp600 TYPE ty_t_row.
    DATA temp601 LIKE LINE OF temp600.
    DATA lt_tab LIKE temp600.
    CLEAR temp600.
    temp601-col1 = `1`.
    INSERT temp601 INTO TABLE temp600.
    temp601-col1 = `2`.
    INSERT temp601 INTO TABLE temp600.
    temp601-col1 = `3`.
    INSERT temp601 INTO TABLE temp600.
    temp601-col1 = `4`.
    INSERT temp601 INTO TABLE temp600.
    temp601-col1 = `5`.
    INSERT temp601 INTO TABLE temp600.
    temp601-col1 = `6`.
    INSERT temp601 INTO TABLE temp600.
    temp601-col1 = `7`.
    INSERT temp601 INTO TABLE temp600.
    lt_tab = temp600.
    zabaputil_cl_util_util_context=>itab_paginate( EXPORTING tab         = lt_tab
                                                        page_size   = 4
                                              IMPORTING total_pages = lv_pages ).
    cl_abap_unit_assert=>assert_equals( exp = 2 act = lv_pages ).

    DELETE lt_tab FROM 5.
    zabaputil_cl_util_util_context=>itab_paginate( EXPORTING tab         = lt_tab
                                                        page_size   = 2
                                              IMPORTING total_pages = lv_pages ).
    cl_abap_unit_assert=>assert_equals( exp = 2 act = lv_pages ).

    zabaputil_cl_util_util_context=>itab_paginate( EXPORTING tab         = lt_tab
                                                        page_size   = 3
                                              IMPORTING total_pages = lv_pages ).
    cl_abap_unit_assert=>assert_equals( exp = 2 act = lv_pages ).
  ENDMETHOD.

  METHOD token_operator_alone.
    DATA ls_range TYPE zabaputil_cl_util_util_context=>ty_s_range.
    ls_range = zabaputil_cl_util_util_context=>filter_get_range_by_token( `<` ).
    cl_abap_unit_assert=>assert_equals( exp = `LT` act = ls_range-option ).
    cl_abap_unit_assert=>assert_initial( ls_range-low ).
    ls_range = zabaputil_cl_util_util_context=>filter_get_range_by_token( `>` ).
    cl_abap_unit_assert=>assert_equals( exp = `GT` act = ls_range-option ).
    ls_range = zabaputil_cl_util_util_context=>filter_get_range_by_token( `<=` ).
    cl_abap_unit_assert=>assert_equals( exp = `LE` act = ls_range-option ).
    cl_abap_unit_assert=>assert_initial( ls_range-low ).
  ENDMETHOD.

  METHOD token_patterns.
    DATA ls_range TYPE zabaputil_cl_util_util_context=>ty_s_range.
    TYPES temp40 TYPE RANGE OF string.
DATA lt_range TYPE temp40.
    DATA temp602 LIKE lt_range.
    DATA temp603 LIKE LINE OF temp602.
    DATA temp42 TYPE xsdboolean.
    DATA temp43 TYPE xsdboolean.
    ls_range = zabaputil_cl_util_util_context=>filter_get_range_by_token( `*abc` ).
    cl_abap_unit_assert=>assert_equals( exp = `I` act = ls_range-sign ).
    cl_abap_unit_assert=>assert_equals( exp = `CP` act = ls_range-option ).
    cl_abap_unit_assert=>assert_equals( exp = `*abc` act = ls_range-low ).

    ls_range = zabaputil_cl_util_util_context=>filter_get_range_by_token( `abc*` ).
    cl_abap_unit_assert=>assert_equals( exp = `CP` act = ls_range-option ).
    cl_abap_unit_assert=>assert_equals( exp = `abc*` act = ls_range-low ).

    " the pattern works as one: the range selects by it
    CLEAR temp602.
    temp603-sign = `I`.
    temp603-option = `CP`.
    temp603-low = ls_range-low.
    INSERT temp603 INTO TABLE temp602.
    lt_range = temp602.
    temp42 = boolc( `abcdef` IN lt_range ).
    cl_abap_unit_assert=>assert_true( temp42 ).
    temp43 = boolc( `xabc` IN lt_range ).
    cl_abap_unit_assert=>assert_false( temp43 ).
  ENDMETHOD.

  METHOD token_pattern_roundtrip.
    DATA temp604 TYPE zabaputil_cl_util_util_context=>ty_t_range.
    DATA temp605 LIKE LINE OF temp604.
    DATA lt_range LIKE temp604.
    DATA lt_token TYPE zabaputil_cl_util_util_context=>ty_t_token.
    FIELD-SYMBOLS <temp606> LIKE LINE OF lt_token.
    DATA temp607 LIKE sy-tabix.
    FIELD-SYMBOLS <temp608> LIKE LINE OF lt_token.
    DATA temp609 LIKE sy-tabix.
    CLEAR temp604.
    temp605-sign = `I`.
    temp605-option = `CP`.
    temp605-low = `abc*`.
    INSERT temp605 INTO TABLE temp604.
    temp605-sign = `I`.
    temp605-option = `CP`.
    temp605-low = `xyz`.
    INSERT temp605 INTO TABLE temp604.
    lt_range = temp604.
    lt_token = zabaputil_cl_util_util_context=>filter_get_token_t_by_range_t( lt_range ).
    temp607 = sy-tabix.
    READ TABLE lt_token INDEX 1 ASSIGNING <temp606>.
    sy-tabix = temp607.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `abc*` act = <temp606>-key ).
    " a CP row without an asterisk keeps the rendering it always had
    temp609 = sy-tabix.
    READ TABLE lt_token INDEX 2 ASSIGNING <temp608>.
    sy-tabix = temp609.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `*xyz*` act = <temp608>-key ).
  ENDMETHOD.

  METHOD numeric_needs_digit.
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_is_numeric_string( `-` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_is_numeric_string( `+` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_is_numeric_string( `.` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_is_numeric_string( `-.` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_is_numeric_string( `-5-` ) ).
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_is_numeric_string( `-1.5` ) ).
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_is_numeric_string( `123-` ) ).
  ENDMETHOD.

  METHOD number_trailing_minus.
    DATA temp610 TYPE decfloat34.
    DATA temp611 TYPE decfloat34.
    DATA temp612 TYPE decfloat34.
    temp610 = '-123'.
    cl_abap_unit_assert=>assert_equals( exp = temp610
                                        act = zabaputil_cl_util_util_context=>conv_string_to_number( `123-` ) ).
    temp611 = '-1.5'.
    cl_abap_unit_assert=>assert_equals( exp = temp611
                                        act = zabaputil_cl_util_util_context=>conv_string_to_number( `1,5-` ) ).
    temp612 = '-7'.
    cl_abap_unit_assert=>assert_equals( exp = temp612
                                        act = zabaputil_cl_util_util_context=>conv_string_to_number( `-7` ) ).
  ENDMETHOD.

  METHOD pad_multi_char.
    cl_abap_unit_assert=>assert_equals( exp = `aba5`
                                        act = zabaputil_cl_util_util_context=>c_pad_left( val = `5` len = 4 pad = 'ab' ) ).
    cl_abap_unit_assert=>assert_equals( exp = `5aba`
                                        act = zabaputil_cl_util_util_context=>c_pad_right( val = `5` len = 4 pad = 'ab' ) ).
    cl_abap_unit_assert=>assert_equals( exp = `005`
                                        act = zabaputil_cl_util_util_context=>c_pad_left( val = `5` len = 3 ) ).
  ENDMETHOD.

  METHOD mimetype_empty_name.
    cl_abap_unit_assert=>assert_equals( exp = `application/octet-stream`
                                        act = zabaputil_cl_util_util_context=>file_get_mimetype( `` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `application/pdf`
                                        act = zabaputil_cl_util_util_context=>file_get_mimetype( `a.b.PDF` ) ).
  ENDMETHOD.

  METHOD round_modes.
    DATA temp613 TYPE decfloat34.
    DATA temp93 TYPE decfloat34.
    DATA temp614 TYPE decfloat34.
    DATA temp94 TYPE decfloat34.
    DATA temp615 TYPE decfloat34.
    DATA temp95 TYPE decfloat34.
    DATA temp616 TYPE decfloat34.
    DATA temp96 TYPE decfloat34.
    DATA temp617 TYPE decfloat34.
    DATA temp97 TYPE decfloat34.
    DATA temp618 TYPE decfloat34.
    DATA temp98 TYPE decfloat34.
    DATA temp619 TYPE decfloat34.
    DATA temp99 TYPE decfloat34.
    DATA temp620 TYPE decfloat34.
    DATA temp100 TYPE decfloat34.
    temp613 = '2'.
    temp93 = '2.5'.
    cl_abap_unit_assert=>assert_equals( exp = temp613
      act = zabaputil_cl_util_util_context=>num_round( val = temp93 mode = `HALF_EVEN` ) ).
    temp614 = '4'.
    temp94 = '3.5'.
    cl_abap_unit_assert=>assert_equals( exp = temp614
      act = zabaputil_cl_util_util_context=>num_round( val = temp94 mode = `HALF_EVEN` ) ).
    temp615 = '2'.
    temp95 = '2.5'.
    cl_abap_unit_assert=>assert_equals( exp = temp615
      act = zabaputil_cl_util_util_context=>num_round( val = temp95 mode = `HALF_DOWN` ) ).
    temp616 = '3'.
    temp96 = '2.1'.
    cl_abap_unit_assert=>assert_equals( exp = temp616
      act = zabaputil_cl_util_util_context=>num_round( val = temp96 mode = `CEILING` ) ).
    temp617 = '-2'.
    temp97 = '-2.9'.
    cl_abap_unit_assert=>assert_equals( exp = temp617
      act = zabaputil_cl_util_util_context=>num_round( val = temp97 mode = `CEILING` ) ).
    temp618 = '-3'.
    temp98 = '-2.1'.
    cl_abap_unit_assert=>assert_equals( exp = temp618
      act = zabaputil_cl_util_util_context=>num_round( val = temp98 mode = `FLOOR` ) ).
    temp619 = '2'.
    temp99 = '2.9'.
    cl_abap_unit_assert=>assert_equals( exp = temp619
      act = zabaputil_cl_util_util_context=>num_round( val = temp99 mode = `FLOOR` ) ).
    temp620 = '2.35'.
    temp100 = '2.345'.
    cl_abap_unit_assert=>assert_equals( exp = temp620
      act = zabaputil_cl_util_util_context=>num_round( val = temp100 decimals = 2 ) ).
  ENDMETHOD.

  METHOD number_string_rounds.
    DATA temp621 TYPE decfloat34.
    DATA temp622 TYPE decfloat34.
    DATA temp623 TYPE decfloat34.
    DATA temp624 TYPE decfloat34.
    temp621 = '1.999'.
    cl_abap_unit_assert=>assert_equals( exp = `2.00`
      act = zabaputil_cl_util_util_context=>conv_number_to_string( val = temp621 decimals = 2 ) ).
    temp622 = '0.5'.
    cl_abap_unit_assert=>assert_equals( exp = `1`
      act = zabaputil_cl_util_util_context=>conv_number_to_string( val = temp622 decimals = 0 ) ).
    temp623 = '-0.4'.
    cl_abap_unit_assert=>assert_equals( exp = `0`
      act = zabaputil_cl_util_util_context=>conv_number_to_string( val = temp623 decimals = 0 ) ).
    temp624 = '1234.567'.
    cl_abap_unit_assert=>assert_equals( exp = `1,234.57`
      act = zabaputil_cl_util_util_context=>conv_number_to_string( val           = temp624
                                                              decimals      = 2
                                                              sep_thousands = ',' ) ).
  ENDMETHOD.

  METHOD email_malformed.
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_is_email( `a@.` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_is_email( `a@b.` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_is_email( `a@.com` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_is_email( `john doe@x.y` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_is_email( `a@b..c` ) ).
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_is_email( `first.last@sub.example.org` ) ).
  ENDMETHOD.

  METHOD language_codes.
    cl_abap_unit_assert=>assert_equals( exp = `cs` act = zabaputil_cl_util_util_context=>lang_sap_to_iso( 'C' ) ).
    cl_abap_unit_assert=>assert_equals( exp = `ar` act = zabaputil_cl_util_util_context=>lang_sap_to_iso( 'A' ) ).
    cl_abap_unit_assert=>assert_equals( exp = `zh` act = zabaputil_cl_util_util_context=>lang_sap_to_iso( '1' ) ).
    cl_abap_unit_assert=>assert_equals( exp = `1` act = zabaputil_cl_util_util_context=>lang_iso_to_sap( `zh` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `C` act = zabaputil_cl_util_util_context=>lang_iso_to_sap( `cs` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `D` act = zabaputil_cl_util_util_context=>lang_iso_to_sap( `de` ) ).
  ENDMETHOD.

  METHOD json_control_chars.
    DATA lv_text TYPE string.
    DATA temp625 TYPE xstring.
    DATA lv_ctrl TYPE string.
    DATA temp626 TYPE xstring.
    DATA lv_nul TYPE string.
    lv_text = |a{ cl_abap_char_utilities=>form_feed }b{ cl_abap_char_utilities=>backspace }c|.
    cl_abap_unit_assert=>assert_equals( exp = `a\fb\bc`
                                        act = zabaputil_cl_util_util_context=>c_escape_json( lv_text ) ).
    temp625 = `411F42`.
    lv_ctrl = zabaputil_cl_util_util_context=>conv_get_string_by_xstring( temp625 ).
    cl_abap_unit_assert=>assert_equals( exp = `A\u001FB`
                                        act = zabaputil_cl_util_util_context=>c_escape_json( lv_ctrl ) ).
    temp626 = `410042`.
    lv_nul = zabaputil_cl_util_util_context=>conv_get_string_by_xstring( temp626 ).
    cl_abap_unit_assert=>assert_equals( exp = `A\u0000B`
                                        act = zabaputil_cl_util_util_context=>c_escape_json( lv_nul ) ).
    cl_abap_unit_assert=>assert_equals( exp = `say \"hi\"\n`
                                        act = zabaputil_cl_util_util_context=>c_escape_json( |say "hi"\n| ) ).
    cl_abap_unit_assert=>assert_equals( exp = `plain`
                                        act = zabaputil_cl_util_util_context=>c_escape_json( `plain` ) ).
  ENDMETHOD.

  METHOD data_uri_base64.
    " `;base64` in the header, or no header at all: base64
    DATA temp627 TYPE xstring.
    DATA temp628 TYPE xstring.
    DATA ls_file TYPE zabaputil_cl_util_util_context=>ty_s_data_uri.
    temp627 = `414243`.
    cl_abap_unit_assert=>assert_equals(
        exp = temp627
        act = zabaputil_cl_util_util_context=>conv_get_xstring_by_data_uri( `data:text/plain;charset=utf-8;base64,QUJD` ) ).
    temp628 = `414243`.
    cl_abap_unit_assert=>assert_equals(
        exp = temp628
        act = zabaputil_cl_util_util_context=>conv_get_xstring_by_data_uri( `QUJD` ) ).
    ls_file = zabaputil_cl_util_util_context=>conv_get_file_by_data_uri( `data:Image/PNG;base64,QUJD` ).
    cl_abap_unit_assert=>assert_equals( exp = `image/png`
                                        act = ls_file-mime_type ).
  ENDMETHOD.

  METHOD data_uri_percent.
    " no `;base64`: the payload is percent-encoded - it was base64-decoded
    " all the same and came out as garbage. `+` stays a plus
    DATA temp629 TYPE xstring.
    DATA ls_file TYPE zabaputil_cl_util_util_context=>ty_s_data_uri.
    DATA temp630 TYPE xstring.
    temp629 = `4120422B43FF`.
    cl_abap_unit_assert=>assert_equals(
        exp = temp629
        act = zabaputil_cl_util_util_context=>conv_get_xstring_by_data_uri( `data:text/plain,A%20B+C%ff` ) ).
    ls_file = zabaputil_cl_util_util_context=>conv_get_file_by_data_uri( `data:,x` ).
    temp630 = `78`.
    cl_abap_unit_assert=>assert_equals( exp = temp630
                                        act = ls_file-content ).
    cl_abap_unit_assert=>assert_initial( ls_file-mime_type ).
  ENDMETHOD.

  METHOD data_uri_mime_by_name.
    " no MIME type, or only octet-stream, in the URI: the file name decides
    DATA ls_file TYPE zabaputil_cl_util_util_context=>ty_s_data_uri.
    ls_file = zabaputil_cl_util_util_context=>conv_get_file_by_data_uri(
                        val       = `data:application/octet-stream;base64,QUJD`
                        file_name = `notes.txt` ).
    cl_abap_unit_assert=>assert_equals( exp = `text/plain`
                                        act = ls_file-mime_type ).
    ls_file = zabaputil_cl_util_util_context=>conv_get_file_by_data_uri( val       = `data:image/png;base64,QUJD`
                                                                    file_name = `notes.txt` ).
    cl_abap_unit_assert=>assert_equals( exp = `image/png`
                                        act = ls_file-mime_type ).
  ENDMETHOD.

  METHOD xml_unescape.
    DATA temp631 TYPE xstring.
    cl_abap_unit_assert=>assert_equals(
        exp = `<a href="x">'&'</a>`
        act = zabaputil_cl_util_util_context=>c_unescape_xml( `&lt;a href=&quot;x&quot;&gt;&apos;&amp;&apos;&lt;/a&gt;` ) ).
    " an escaped reference stays a reference
    cl_abap_unit_assert=>assert_equals( exp = `&lt;`
                                        act = zabaputil_cl_util_util_context=>c_unescape_xml( `&amp;lt;` ) ).
    " character references, decimal and hex, as c_escape_xml writes them
    cl_abap_unit_assert=>assert_equals( exp = |a\nb\tc\rd A|
                                        act = zabaputil_cl_util_util_context=>c_unescape_xml( `a&#xA;b&#9;c&#xD;d&#32;&#x41;` ) ).
    temp631 = `C3A9E282AC`.
    cl_abap_unit_assert=>assert_equals(
        exp = zabaputil_cl_util_util_context=>conv_get_string_by_xstring( temp631 )
        act = zabaputil_cl_util_util_context=>c_unescape_xml( `&#xE9;&#8364;` ) ).
    " what is no reference, or names no character XML allows, stays
    cl_abap_unit_assert=>assert_equals( exp = `a & b &unknown; &lt &#0; &#xZZ; &#;`
                                        act = zabaputil_cl_util_util_context=>c_unescape_xml( `a & b &unknown; &lt &#0; &#xZZ; &#;` ) ).
    " the round trip of c_escape_xml
    cl_abap_unit_assert=>assert_equals(
        exp = |x < "y" & z\nnext|
        act = zabaputil_cl_util_util_context=>c_unescape_xml( zabaputil_cl_util_util_context=>c_escape_xml( |x < "y" & z\nnext| ) ) ).
  ENDMETHOD.

  METHOD file_name_by_path.
    cl_abap_unit_assert=>assert_equals(
        exp = `report.xlsx`
        act = zabaputil_cl_util_util_context=>file_get_name_by_path( `C:\fakepath\report.xlsx` ) ).
    cl_abap_unit_assert=>assert_equals(
        exp = `b.txt`
        act = zabaputil_cl_util_util_context=>file_get_name_by_path( `/home/a\b.txt` ) ).
    cl_abap_unit_assert=>assert_equals(
        exp = `plain.csv`
        act = zabaputil_cl_util_util_context=>file_get_name_by_path( `plain.csv` ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>file_get_name_by_path( `dir/` ) ).
  ENDMETHOD.

  METHOD url_decode_invalid_hex.
    cl_abap_unit_assert=>assert_equals( exp = `a%ZZb`
                                        act = zabaputil_cl_util_util_context=>url_decode( `a%ZZb` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `a b`
                                        act = zabaputil_cl_util_util_context=>url_decode( `a%20b` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `100%`
                                        act = zabaputil_cl_util_util_context=>url_decode( `100%` ) ).
    " escapes that are no UTF-8 stay as they were written
    cl_abap_unit_assert=>assert_equals( exp = `a%FFb`
                                        act = zabaputil_cl_util_util_context=>url_decode( `a%FFb` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `a%C3`
                                        act = zabaputil_cl_util_util_context=>url_decode( `a%C3` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `a b%e9`
                                        act = zabaputil_cl_util_util_context=>url_decode( `a%20b%e9` ) ).
  ENDMETHOD.

  METHOD csv_quotes_special_cells.
    DATA temp632 TYPE ty_t_row.
    DATA temp633 LIKE LINE OF temp632.
    DATA lt_tab LIKE temp632.
    DATA lv_csv TYPE string.
    DATA lv_exp TYPE string.
    CLEAR temp632.
    temp633-col1 = `a;b`.
    temp633-col2 = `say "hi"`.
    INSERT temp633 INTO TABLE temp632.
    temp633-col1 = |line1\nline2|.
    temp633-col2 = `plain`.
    INSERT temp633 INTO TABLE temp632.
    lt_tab = temp632.
    lv_csv = zabaputil_cl_util_util_context=>itab_get_csv_by_itab( lt_tab ).
    lv_exp = |COL1;COL2\r\n"a;b";"say ""hi"""\r\n"line1\nline2";plain|.
    cl_abap_unit_assert=>assert_equals( exp = lv_exp act = lv_csv ).
  ENDMETHOD.

  METHOD csv_reads_own_output.
    FIELD-SYMBOLS <lt_back> TYPE STANDARD TABLE.
    DATA temp634 TYPE ty_t_row.
    DATA temp635 LIKE LINE OF temp634.
    DATA lt_tab LIKE temp634.
    DATA lr_back TYPE REF TO data.
    DATA lt_back TYPE ty_t_row.
    FIELD-SYMBOLS <temp1> TYPE any.
    FIELD-SYMBOLS <temp2> LIKE LINE OF lt_back.
    CLEAR temp634.
    temp635-col1 = `a;b`.
    temp635-col2 = `say "hi"`.
    INSERT temp635 INTO TABLE temp634.
    temp635-col1 = |line1\nline2|.
    temp635-col2 = ``.
    INSERT temp635 INTO TABLE temp634.
    temp635-col1 = `a value that is longer than forty characters in total`.
    temp635-col2 = `x`.
    INSERT temp635 INTO TABLE temp634.
    lt_tab = temp634.
    lr_back = zabaputil_cl_util_util_context=>itab_get_itab_by_csv(
                      zabaputil_cl_util_util_context=>itab_get_csv_by_itab( lt_tab ) ).
    ASSIGN lr_back->* TO <lt_back>.
    CLEAR lt_back.
    LOOP AT <lt_back> ASSIGNING <temp1>.
      APPEND INITIAL LINE TO lt_back ASSIGNING <temp2>.
      MOVE-CORRESPONDING <temp1> TO <temp2>.
    ENDLOOP.
    cl_abap_unit_assert=>assert_equals( exp = lt_tab act = lt_back ).
  ENDMETHOD.

  METHOD csv_reads_quoted_cells.
    FIELD-SYMBOLS <lt_back> TYPE STANDARD TABLE.
    " LF only, a separator behind the last column, a blank and a digit in the header
    DATA lr_back TYPE REF TO data.
    lr_back = zabaputil_cl_util_util_context=>itab_get_itab_by_csv( |First Name;2nd;\nx;"p;q";\n\ny;z;\n| ).
    ASSIGN lr_back->* TO <lt_back>.
    cl_abap_unit_assert=>assert_equals( exp = 2 act = lines( <lt_back> ) ).
    cl_abap_unit_assert=>assert_equals(
      exp = `[{"c_2nd":"p;q","first_name":"x"},{"c_2nd":"z","first_name":"y"}]`
      act = zabaputil_cl_util_util_context=>json_stringify( <lt_back> ) ).
  ENDMETHOD.

  METHOD csv_quote_edge_cases.
    FIELD-SYMBOLS <lt_back> TYPE STANDARD TABLE.
    " CR alone ends a row; text behind a closing quote belongs to the cell;
    " a quote inside a cell is text; an empty quoted cell; a quote that is
    " never closed runs to the end of the text
    DATA lr_back TYPE REF TO data.
    lr_back = zabaputil_cl_util_util_context=>itab_get_itab_by_csv( |H1;H2\r"a""b"x;c"d\r"";\n"open;end| ).
    ASSIGN lr_back->* TO <lt_back>.
    cl_abap_unit_assert=>assert_equals(
      exp = `[{"h1":"a\"bx","h2":"c\"d"},{"h1":"","h2":""},{"h1":"open;end","h2":""}]`
      act = zabaputil_cl_util_util_context=>json_stringify( <lt_back> ) ).
  ENDMETHOD.

  METHOD csv_fallback_name_taken.
    " the name a repeated column falls back to is in the header already
    FIELD-SYMBOLS <back> TYPE STANDARD TABLE.
    DATA lr_back TYPE REF TO data.
    FIELD-SYMBOLS <row> TYPE data.
    FIELD-SYMBOLS <field> TYPE any.
    lr_back = zabaputil_cl_util_util_context=>itab_get_itab_by_csv( |A;COL3;A\nx;y;z| ).
    ASSIGN lr_back->* TO <back>.
    READ TABLE <back> INDEX 1 ASSIGNING <row>.
    ASSIGN COMPONENT `COL3_2` OF STRUCTURE <row> TO <field>.
    cl_abap_unit_assert=>assert_subrc( exp = 0 ).
    cl_abap_unit_assert=>assert_equals( exp = `z`
                                        act = <field> ).
  ENDMETHOD.

  METHOD csv_cells_header_text.
    " the header as the file writes it - blanks, case, a leading digit, a
    " name twice - and a byte order mark in front of it dropped
    DATA temp636 TYPE xstring.
    DATA lv_bom TYPE string.
    DATA lt_cells TYPE zabaputil_cl_util_util_context=>ty_t_csv_cells.
    DATA temp637 TYPE string_table.
    FIELD-SYMBOLS <temp101> LIKE LINE OF lt_cells.
    DATA temp102 LIKE sy-tabix.
    DATA temp639 TYPE string_table.
    FIELD-SYMBOLS <temp103> LIKE LINE OF lt_cells.
    DATA temp104 LIKE sy-tabix.
    temp636 = `EFBBBF`.
    lv_bom = zabaputil_cl_util_util_context=>conv_get_string_by_xstring( temp636 ).
    lt_cells = zabaputil_cl_util_util_context=>csv_get_cells( |{ lv_bom }Order date;2nd value;Order date\r\nx;y;z\r\n| ).
    cl_abap_unit_assert=>assert_equals( exp = 2
                                        act = lines( lt_cells ) ).
    CLEAR temp637.
    INSERT `Order date` INTO TABLE temp637.
    INSERT `2nd value` INTO TABLE temp637.
    INSERT `Order date` INTO TABLE temp637.
    temp102 = sy-tabix.
    READ TABLE lt_cells INDEX 1 ASSIGNING <temp101>.
    sy-tabix = temp102.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = temp637
                                        act = <temp101> ).
    CLEAR temp639.
    INSERT `x` INTO TABLE temp639.
    INSERT `y` INTO TABLE temp639.
    INSERT `z` INTO TABLE temp639.
    temp104 = sy-tabix.
    READ TABLE lt_cells INDEX 2 ASSIGNING <temp103>.
    sy-tabix = temp104.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = temp639
                                        act = <temp103> ).
  ENDMETHOD.

  METHOD csv_cells_quotes.
    " a separator and a line break inside quotes, a doubled quote, an empty
    " quoted cell, a quoted header, a quote inside a cell that is not quoted
    DATA lt_cells TYPE zabaputil_cl_util_util_context=>ty_t_csv_cells.
    DATA temp641 TYPE string_table.
    FIELD-SYMBOLS <temp105> LIKE LINE OF lt_cells.
    DATA temp106 LIKE sy-tabix.
    DATA temp643 TYPE string_table.
    DATA temp107 LIKE LINE OF temp643.
    FIELD-SYMBOLS <temp108> LIKE LINE OF lt_cells.
    DATA temp109 LIKE sy-tabix.
    DATA temp645 TYPE string_table.
    FIELD-SYMBOLS <temp110> LIKE LINE OF lt_cells.
    DATA temp111 LIKE sy-tabix.
    DATA temp647 TYPE string_table.
    FIELD-SYMBOLS <temp112> LIKE LINE OF lt_cells.
    DATA temp113 LIKE sy-tabix.
    lt_cells = zabaputil_cl_util_util_context=>csv_get_cells(
                       |"Name; first";"Say ""hi"""\n"a;b";"line1\r\nline2"\n"";c"d\n"""";""""""| ).
    cl_abap_unit_assert=>assert_equals( exp = 4
                                        act = lines( lt_cells ) ).
    CLEAR temp641.
    INSERT `Name; first` INTO TABLE temp641.
    INSERT `Say "hi"` INTO TABLE temp641.
    temp106 = sy-tabix.
    READ TABLE lt_cells INDEX 1 ASSIGNING <temp105>.
    sy-tabix = temp106.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = temp641
                                        act = <temp105> ).
    CLEAR temp643.
    INSERT `a;b` INTO TABLE temp643.
    temp107 = |line1\r\nline2|.
    INSERT temp107 INTO TABLE temp643.
    temp109 = sy-tabix.
    READ TABLE lt_cells INDEX 2 ASSIGNING <temp108>.
    sy-tabix = temp109.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = temp643
                                        act = <temp108> ).
    CLEAR temp645.
    INSERT `` INTO TABLE temp645.
    INSERT `c"d` INTO TABLE temp645.
    temp111 = sy-tabix.
    READ TABLE lt_cells INDEX 3 ASSIGNING <temp110>.
    sy-tabix = temp111.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = temp645
                                        act = <temp110> ).
    CLEAR temp647.
    INSERT `"` INTO TABLE temp647.
    INSERT `""` INTO TABLE temp647.
    temp113 = sy-tabix.
    READ TABLE lt_cells INDEX 4 ASSIGNING <temp112>.
    sy-tabix = temp113.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = temp647
                                        act = <temp112> ).
  ENDMETHOD.

  METHOD csv_cells_line_ends.
    " CRLF, LF and CR end a row; an empty row and the empty last line are
    " left out; a row keeps the cells it was written with
    DATA temp649 TYPE zabaputil_cl_util_util_context=>ty_t_csv_cells.
    DATA temp114 TYPE string_table.
    DATA temp116 TYPE string_table.
    DATA temp118 TYPE string_table.
    DATA temp120 TYPE string_table.
    DATA lt_exp LIKE temp649.
    CLEAR temp649.
    CLEAR temp114.
    INSERT `A` INTO TABLE temp114.
    INSERT `B` INTO TABLE temp114.
    INSERT temp114 INTO TABLE temp649.
    CLEAR temp116.
    INSERT `1` INTO TABLE temp116.
    INSERT `2` INTO TABLE temp116.
    INSERT temp116 INTO TABLE temp649.
    CLEAR temp118.
    INSERT `3` INTO TABLE temp118.
    INSERT temp118 INTO TABLE temp649.
    CLEAR temp120.
    INSERT `4` INTO TABLE temp120.
    INSERT `5` INTO TABLE temp120.
    INSERT `` INTO TABLE temp120.
    INSERT temp120 INTO TABLE temp649.
    lt_exp = temp649.
    cl_abap_unit_assert=>assert_equals(
        exp = lt_exp
        act = zabaputil_cl_util_util_context=>csv_get_cells( |A;B\r\n1;2\n\n3\r4;5;\r\n| ) ).
    " the same without a line end behind the last row
    cl_abap_unit_assert=>assert_equals(
        exp = lt_exp
        act = zabaputil_cl_util_util_context=>csv_get_cells( |A;B\r\n1;2\n3\r4;5;| ) ).
    " and with several empty lines at the end
    cl_abap_unit_assert=>assert_equals(
        exp = lt_exp
        act = zabaputil_cl_util_util_context=>csv_get_cells( |A;B\r\n1;2\n3\r4;5;\r\n\r\n\n| ) ).
  ENDMETHOD.

  METHOD csv_cells_separator.
    " another separator: the default one is text then
    DATA lt_cells TYPE zabaputil_cl_util_util_context=>ty_t_csv_cells.
    DATA temp651 TYPE string_table.
    FIELD-SYMBOLS <temp122> LIKE LINE OF lt_cells.
    DATA temp123 LIKE sy-tabix.
    DATA temp653 TYPE string_table.
    FIELD-SYMBOLS <temp124> LIKE LINE OF lt_cells.
    DATA temp125 LIKE sy-tabix.
    DATA temp655 TYPE string_table.
    FIELD-SYMBOLS <temp126> LIKE LINE OF lt_cells.
    DATA temp127 LIKE sy-tabix.
    lt_cells = zabaputil_cl_util_util_context=>csv_get_cells( val       = |Name,Note\n"Doe, Jane",a;b\n|
                                                                    separator = `,` ).
    CLEAR temp651.
    INSERT `Name` INTO TABLE temp651.
    INSERT `Note` INTO TABLE temp651.
    temp123 = sy-tabix.
    READ TABLE lt_cells INDEX 1 ASSIGNING <temp122>.
    sy-tabix = temp123.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = temp651
                                        act = <temp122> ).
    CLEAR temp653.
    INSERT `Doe, Jane` INTO TABLE temp653.
    INSERT `a;b` INTO TABLE temp653.
    temp125 = sy-tabix.
    READ TABLE lt_cells INDEX 2 ASSIGNING <temp124>.
    sy-tabix = temp125.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = temp653
                                        act = <temp124> ).
    " a tab
    lt_cells = zabaputil_cl_util_util_context=>csv_get_cells( val       = |a\tb c\n|
                                                              separator = |\t| ).
    CLEAR temp655.
    INSERT `a` INTO TABLE temp655.
    INSERT `b c` INTO TABLE temp655.
    temp127 = sy-tabix.
    READ TABLE lt_cells INDEX 1 ASSIGNING <temp126>.
    sy-tabix = temp127.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = temp655
                                        act = <temp126> ).
  ENDMETHOD.

  METHOD csv_cells_empty.
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>csv_get_cells( `` ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>csv_get_cells( |\r\n\n| ) ).
    " no separator, nothing to split by
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>csv_get_cells( val       = `a;b`
                                                                                        separator = `` ) ).
  ENDMETHOD.

  METHOD csv_byte_order_mark.
    FIELD-SYMBOLS <lt_back> TYPE STANDARD TABLE.
    DATA temp657 TYPE xstring.
    DATA lv_bom TYPE string.
    DATA lr_back TYPE REF TO data.
    temp657 = `EFBBBF`.
    lv_bom = zabaputil_cl_util_util_context=>conv_get_string_by_xstring( temp657 ).
    lr_back = zabaputil_cl_util_util_context=>itab_get_itab_by_csv( |{ lv_bom }NAME;CITY\r\nx;y\r\n| ).
    ASSIGN lr_back->* TO <lt_back>.
    cl_abap_unit_assert=>assert_equals( exp = `[{"city":"y","name":"x"}]`
                                        act = zabaputil_cl_util_util_context=>json_stringify( <lt_back> ) ).
  ENDMETHOD.

  METHOD csv_empty_input.
    DATA lr_back TYPE REF TO data.
    lr_back = zabaputil_cl_util_util_context=>itab_get_itab_by_csv( `` ).
    cl_abap_unit_assert=>assert_not_bound( lr_back ).
  ENDMETHOD.

  METHOD sql_like_escape.
    DATA temp658 TYPE zabaputil_cl_util_util_context=>ty_t_filter_multi.
    DATA temp659 LIKE LINE OF temp658.
    DATA temp128 TYPE zabaputil_cl_util_util_context=>ty_t_range.
    DATA temp129 LIKE LINE OF temp128.
    DATA lt_filter LIKE temp658.
    DATA lv_where TYPE string.
    DATA lt_back TYPE zabaputil_cl_util_util_context=>ty_t_filter_multi.
    FIELD-SYMBOLS <temp660> LIKE LINE OF lt_back.
    DATA temp661 LIKE sy-tabix.
    FIELD-SYMBOLS <temp662> LIKE LINE OF lt_filter.
    DATA temp663 LIKE sy-tabix.
    FIELD-SYMBOLS <temp130> LIKE LINE OF lt_back.
    DATA temp131 LIKE sy-tabix.
    CLEAR temp658.
    temp659-name = `F`.
    CLEAR temp128.
    temp129-sign = `I`.
    temp129-option = `CP`.
    temp129-low = `A_50%*`.
    INSERT temp129 INTO TABLE temp128.
    temp659-t_range = temp128.
    INSERT temp659 INTO TABLE temp658.
    lt_filter = temp658.
    lv_where = zabaputil_cl_util_util_context=>filter_get_sql_where( lt_filter ).
    lt_back = zabaputil_cl_util_util_context=>filter_get_multi_by_sql_where( lv_where ).
    cl_abap_unit_assert=>assert_equals( exp = 1 act = lines( lt_back ) ).
    temp661 = sy-tabix.
    READ TABLE lt_back INDEX 1 ASSIGNING <temp660>.
    sy-tabix = temp661.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `F` act = <temp660>-name ).
    temp663 = sy-tabix.
    READ TABLE lt_filter INDEX 1 ASSIGNING <temp662>.
    sy-tabix = temp663.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    temp131 = sy-tabix.
    READ TABLE lt_back INDEX 1 ASSIGNING <temp130>.
    sy-tabix = temp131.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = <temp662>-t_range act = <temp130>-t_range ).
  ENDMETHOD.

  METHOD sql_like_cp_escape.
    " # makes the next CP character plain: #* is a star, ## a hash
    DATA temp664 TYPE zabaputil_cl_util_util_context=>ty_t_filter_multi.
    DATA temp665 LIKE LINE OF temp664.
    DATA temp132 TYPE zabaputil_cl_util_util_context=>ty_t_range.
    DATA temp133 LIKE LINE OF temp132.
    DATA lv_cond TYPE string.
    DATA temp44 TYPE xsdboolean.
    DATA temp666 TYPE zabaputil_cl_util_util_context=>ty_t_filter_multi.
    DATA temp667 LIKE LINE OF temp666.
    DATA temp134 TYPE zabaputil_cl_util_util_context=>ty_t_range.
    DATA temp135 LIKE LINE OF temp134.
    DATA lt_filter LIKE temp666.
    DATA lt_back TYPE zabaputil_cl_util_util_context=>ty_t_filter_multi.
    FIELD-SYMBOLS <temp668> LIKE LINE OF lt_filter.
    DATA temp669 LIKE sy-tabix.
    FIELD-SYMBOLS <temp136> LIKE LINE OF lt_back.
    DATA temp137 LIKE sy-tabix.
    CLEAR temp664.
    temp665-name = `F`.
    CLEAR temp132.
    temp133-sign = `I`.
    temp133-option = `CP`.
    temp133-low = `A#*B##C*`.
    INSERT temp133 INTO TABLE temp132.
    temp665-t_range = temp132.
    INSERT temp665 INTO TABLE temp664.
    lv_cond = zabaputil_cl_util_util_context=>filter_get_sql_where( temp664 ).
    temp44 = boolc( lv_cond CS `LIKE 'A*B##C%' ESCAPE '#'` ).
    cl_abap_unit_assert=>assert_true( temp44 ).
    CLEAR temp666.
    temp667-name = `F`.
    CLEAR temp134.
    temp135-sign = `I`.
    temp135-option = `CP`.
    temp135-low = `A#*B##C+D*`.
    INSERT temp135 INTO TABLE temp134.
    temp667-t_range = temp134.
    INSERT temp667 INTO TABLE temp666.
    lt_filter = temp666.
    lt_back = zabaputil_cl_util_util_context=>filter_get_multi_by_sql_where(
                      zabaputil_cl_util_util_context=>filter_get_sql_where( lt_filter ) ).
    temp669 = sy-tabix.
    READ TABLE lt_filter INDEX 1 ASSIGNING <temp668>.
    sy-tabix = temp669.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    temp137 = sy-tabix.
    READ TABLE lt_back INDEX 1 ASSIGNING <temp136>.
    sy-tabix = temp137.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = <temp668>-t_range act = <temp136>-t_range ).
  ENDMETHOD.

  METHOD sql_lowercase_keywords.
    DATA lt_filter TYPE zabaputil_cl_util_util_context=>ty_t_filter_multi.
    FIELD-SYMBOLS <temp670> LIKE LINE OF lt_filter.
    DATA temp671 LIKE sy-tabix.
    FIELD-SYMBOLS <temp672> LIKE LINE OF lt_filter.
    DATA temp673 LIKE sy-tabix.
    FIELD-SYMBOLS <temp138> LIKE LINE OF <temp672>-t_range.
    DATA temp139 LIKE sy-tabix.
    FIELD-SYMBOLS <temp674> LIKE LINE OF lt_filter.
    DATA temp675 LIKE sy-tabix.
    FIELD-SYMBOLS <temp676> LIKE LINE OF lt_filter.
    DATA temp677 LIKE sy-tabix.
    FIELD-SYMBOLS <temp140> LIKE LINE OF <temp676>-t_range.
    DATA temp141 LIKE sy-tabix.
    FIELD-SYMBOLS <temp678> LIKE LINE OF lt_filter.
    DATA temp679 LIKE sy-tabix.
    FIELD-SYMBOLS <temp142> LIKE LINE OF <temp678>-t_range.
    DATA temp143 LIKE sy-tabix.
    FIELD-SYMBOLS <temp680> LIKE LINE OF lt_filter.
    DATA temp681 LIKE sy-tabix.
    FIELD-SYMBOLS <temp144> LIKE LINE OF <temp680>-t_range.
    DATA temp145 LIKE sy-tabix.
    FIELD-SYMBOLS <temp682> LIKE LINE OF lt_filter.
    DATA temp683 LIKE sy-tabix.
    FIELD-SYMBOLS <temp146> LIKE LINE OF <temp682>-t_range.
    DATA temp147 LIKE sy-tabix.
    lt_filter = zabaputil_cl_util_util_context=>filter_get_multi_by_sql_where(
                        `a = '1' and b like 'X%' and c between '1' and '5'` ).
    cl_abap_unit_assert=>assert_equals( exp = 3 act = lines( lt_filter ) ).
    temp671 = sy-tabix.
    READ TABLE lt_filter INDEX 1 ASSIGNING <temp670>.
    sy-tabix = temp671.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `a` act = <temp670>-name ).
    temp673 = sy-tabix.
    READ TABLE lt_filter INDEX 1 ASSIGNING <temp672>.
    sy-tabix = temp673.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    temp139 = sy-tabix.
    READ TABLE <temp672>-t_range INDEX 1 ASSIGNING <temp138>.
    sy-tabix = temp139.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `1` act = <temp138>-low ).
    temp675 = sy-tabix.
    READ TABLE lt_filter INDEX 2 ASSIGNING <temp674>.
    sy-tabix = temp675.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `b` act = <temp674>-name ).
    temp677 = sy-tabix.
    READ TABLE lt_filter INDEX 2 ASSIGNING <temp676>.
    sy-tabix = temp677.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    temp141 = sy-tabix.
    READ TABLE <temp676>-t_range INDEX 1 ASSIGNING <temp140>.
    sy-tabix = temp141.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `CP` act = <temp140>-option ).
    temp679 = sy-tabix.
    READ TABLE lt_filter INDEX 2 ASSIGNING <temp678>.
    sy-tabix = temp679.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    temp143 = sy-tabix.
    READ TABLE <temp678>-t_range INDEX 1 ASSIGNING <temp142>.
    sy-tabix = temp143.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `X*` act = <temp142>-low ).
    temp681 = sy-tabix.
    READ TABLE lt_filter INDEX 3 ASSIGNING <temp680>.
    sy-tabix = temp681.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    temp145 = sy-tabix.
    READ TABLE <temp680>-t_range INDEX 1 ASSIGNING <temp144>.
    sy-tabix = temp145.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `BT` act = <temp144>-option ).
    temp683 = sy-tabix.
    READ TABLE lt_filter INDEX 3 ASSIGNING <temp682>.
    sy-tabix = temp683.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    temp147 = sy-tabix.
    READ TABLE <temp682>-t_range INDEX 1 ASSIGNING <temp146>.
    sy-tabix = temp147.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `5` act = <temp146>-high ).
  ENDMETHOD.

  METHOD sql_keyword_in_literal.
    DATA lt_filter TYPE zabaputil_cl_util_util_context=>ty_t_filter_multi.
    FIELD-SYMBOLS <temp684> LIKE LINE OF lt_filter.
    DATA temp685 LIKE sy-tabix.
    FIELD-SYMBOLS <temp686> LIKE LINE OF lt_filter.
    DATA temp687 LIKE sy-tabix.
    FIELD-SYMBOLS <temp148> LIKE LINE OF <temp686>-t_range.
    DATA temp149 LIKE sy-tabix.
    FIELD-SYMBOLS <temp688> LIKE LINE OF lt_filter.
    DATA temp689 LIKE sy-tabix.
    FIELD-SYMBOLS <temp150> LIKE LINE OF <temp688>-t_range.
    DATA temp151 LIKE sy-tabix.
    lt_filter = zabaputil_cl_util_util_context=>filter_get_multi_by_sql_where( `TEXT = 'A LIKE B <> C'` ).
    temp685 = sy-tabix.
    READ TABLE lt_filter INDEX 1 ASSIGNING <temp684>.
    sy-tabix = temp685.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `TEXT` act = <temp684>-name ).
    temp687 = sy-tabix.
    READ TABLE lt_filter INDEX 1 ASSIGNING <temp686>.
    sy-tabix = temp687.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    temp149 = sy-tabix.
    READ TABLE <temp686>-t_range INDEX 1 ASSIGNING <temp148>.
    sy-tabix = temp149.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `EQ` act = <temp148>-option ).
    temp689 = sy-tabix.
    READ TABLE lt_filter INDEX 1 ASSIGNING <temp688>.
    sy-tabix = temp689.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    temp151 = sy-tabix.
    READ TABLE <temp688>-t_range INDEX 1 ASSIGNING <temp150>.
    sy-tabix = temp151.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `A LIKE B <> C` act = <temp150>-low ).
  ENDMETHOD.

  METHOD sql_exclude_roundtrip.
    DATA temp690 TYPE zabaputil_cl_util_util_context=>ty_t_filter_multi.
    DATA temp691 LIKE LINE OF temp690.
    DATA temp152 TYPE zabaputil_cl_util_util_context=>ty_t_range.
    DATA temp153 LIKE LINE OF temp152.
    DATA temp154 TYPE zabaputil_cl_util_util_context=>ty_t_range.
    DATA temp155 LIKE LINE OF temp154.
    DATA lt_filter LIKE temp690.
    DATA lv_where TYPE string.
    DATA lt_back TYPE zabaputil_cl_util_util_context=>ty_t_filter_multi.
    FIELD-SYMBOLS <temp692> LIKE LINE OF lt_filter.
    DATA temp693 LIKE sy-tabix.
    FIELD-SYMBOLS <temp156> LIKE LINE OF lt_back.
    DATA temp157 LIKE sy-tabix.
    FIELD-SYMBOLS <temp694> LIKE LINE OF lt_filter.
    DATA temp695 LIKE sy-tabix.
    FIELD-SYMBOLS <temp158> LIKE LINE OF lt_back.
    DATA temp159 LIKE sy-tabix.
    CLEAR temp690.
    temp691-name = `F`.
    CLEAR temp152.
    CLEAR temp153.
    temp153-sign = `I`.
    temp153-option = `CP`.
    temp153-low = `A*`.
    INSERT temp153 INTO TABLE temp152.
    CLEAR temp153.
    temp153-sign = `I`.
    temp153-option = `EQ`.
    temp153-low = `B`.
    INSERT temp153 INTO TABLE temp152.
    CLEAR temp153.
    temp153-sign = `E`.
    temp153-option = `EQ`.
    temp153-low = `AB`.
    INSERT temp153 INTO TABLE temp152.
    CLEAR temp153.
    temp153-sign = `E`.
    temp153-option = `BT`.
    temp153-low = `AC`.
    temp153-high = `AD`.
    INSERT temp153 INTO TABLE temp152.
    temp691-t_range = temp152.
    INSERT temp691 INTO TABLE temp690.
    temp691-name = `G`.
    CLEAR temp154.
    temp155-sign = `E`.
    temp155-option = `EQ`.
    temp155-low = `1`.
    INSERT temp155 INTO TABLE temp154.
    temp155-sign = `E`.
    temp155-option = `EQ`.
    temp155-low = `2`.
    INSERT temp155 INTO TABLE temp154.
    temp691-t_range = temp154.
    INSERT temp691 INTO TABLE temp690.
    lt_filter = temp690.
    lv_where = zabaputil_cl_util_util_context=>filter_get_sql_where( lt_filter ).
    lt_back = zabaputil_cl_util_util_context=>filter_get_multi_by_sql_where( lv_where ).
    cl_abap_unit_assert=>assert_equals( exp = 2 act = lines( lt_back ) ).
    temp693 = sy-tabix.
    READ TABLE lt_filter INDEX 1 ASSIGNING <temp692>.
    sy-tabix = temp693.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    temp157 = sy-tabix.
    READ TABLE lt_back INDEX 1 ASSIGNING <temp156>.
    sy-tabix = temp157.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = <temp692>-t_range act = <temp156>-t_range ).
    temp695 = sy-tabix.
    READ TABLE lt_filter INDEX 2 ASSIGNING <temp694>.
    sy-tabix = temp695.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    temp159 = sy-tabix.
    READ TABLE lt_back INDEX 2 ASSIGNING <temp158>.
    sy-tabix = temp159.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = <temp694>-t_range act = <temp158>-t_range ).
  ENDMETHOD.

  METHOD sql_groups_keep_parens.
    DATA lt_filter TYPE zabaputil_cl_util_util_context=>ty_t_filter_multi.
    FIELD-SYMBOLS <temp696> LIKE LINE OF lt_filter.
    DATA temp697 LIKE sy-tabix.
    FIELD-SYMBOLS <temp698> LIKE LINE OF lt_filter.
    DATA temp699 LIKE sy-tabix.
    FIELD-SYMBOLS <temp700> LIKE LINE OF lt_filter.
    DATA temp701 LIKE sy-tabix.
    FIELD-SYMBOLS <temp160> LIKE LINE OF <temp700>-t_range.
    DATA temp161 LIKE sy-tabix.
    lt_filter = zabaputil_cl_util_util_context=>filter_get_multi_by_sql_where( `( A = '1' ) OR ( A = '2' )` ).
    cl_abap_unit_assert=>assert_equals( exp = 1 act = lines( lt_filter ) ).
    temp697 = sy-tabix.
    READ TABLE lt_filter INDEX 1 ASSIGNING <temp696>.
    sy-tabix = temp697.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `A` act = <temp696>-name ).
    temp699 = sy-tabix.
    READ TABLE lt_filter INDEX 1 ASSIGNING <temp698>.
    sy-tabix = temp699.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = 2 act = lines( <temp698>-t_range ) ).
    temp701 = sy-tabix.
    READ TABLE lt_filter INDEX 1 ASSIGNING <temp700>.
    sy-tabix = temp701.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    temp161 = sy-tabix.
    READ TABLE <temp700>-t_range INDEX 2 ASSIGNING <temp160>.
    sy-tabix = temp161.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `2` act = <temp160>-low ).
  ENDMETHOD.

  METHOD sql_roundtrip_kept.
    " each WHERE comes back from its filters as a WHERE of the same rows
    DATA lt_filter TYPE zabaputil_cl_util_util_context=>ty_t_filter_multi.
    DATA ls_sql TYPE zabaputil_cl_util_util_context=>ty_s_sql.
    FIELD-SYMBOLS <temp702> LIKE LINE OF ls_sql-t_filter.
    DATA temp703 LIKE sy-tabix.
    FIELD-SYMBOLS <temp162> LIKE LINE OF <temp702>-t_range.
    DATA temp163 LIKE sy-tabix.
    lt_filter = zabaputil_cl_util_util_context=>filter_get_multi_by_sql_where( `A IN ('1','2') AND B = '3'` ).
    cl_abap_unit_assert=>assert_equals( exp = `( A = '1' OR A = '2' ) AND ( B = '3' )`
                                        act = zabaputil_cl_util_util_context=>filter_get_sql_where( lt_filter ) ).

    lt_filter = zabaputil_cl_util_util_context=>filter_get_multi_by_sql_where( `A='1' AND B >= '3'` ).
    cl_abap_unit_assert=>assert_equals( exp = `( A = '1' ) AND ( B >= '3' )`
                                        act = zabaputil_cl_util_util_context=>filter_get_sql_where( lt_filter ) ).

    lt_filter = zabaputil_cl_util_util_context=>filter_get_multi_by_sql_where( `ZBETWEEN = 'X' AND F = 'Y'` ).
    cl_abap_unit_assert=>assert_equals( exp = `( ZBETWEEN = 'X' ) AND ( F = 'Y' )`
                                        act = zabaputil_cl_util_util_context=>filter_get_sql_where( lt_filter ) ).

    lt_filter = zabaputil_cl_util_util_context=>filter_get_multi_by_sql_where( `A NOT IN ( '1', '2' )` ).
    cl_abap_unit_assert=>assert_equals( exp = `( A <> '1' AND A <> '2' )`
                                        act = zabaputil_cl_util_util_context=>filter_get_sql_where( lt_filter ) ).

    lt_filter = zabaputil_cl_util_util_context=>filter_get_multi_by_sql_where( `( A = '1' OR A = '2' ) AND ( A = '3' OR A = '4' )` ).
    cl_abap_unit_assert=>assert_equals( exp = `( A = '1' OR A = '2' ) AND ( A = '3' OR A = '4' )`
                                        act = zabaputil_cl_util_util_context=>filter_get_sql_where( lt_filter ) ).

    lt_filter = zabaputil_cl_util_util_context=>filter_get_multi_by_sql_where( `( A = '1' AND A <> '2' )` ).
    cl_abap_unit_assert=>assert_equals( exp = `( A = '1' AND A <> '2' )`
                                        act = zabaputil_cl_util_util_context=>filter_get_sql_where( lt_filter ) ).

    ls_sql = zabaputil_cl_util_util_context=>filter_get_sql_by_sql_string( `SELECT * FROM ztab WHERE a = '1' ORDER BY b` ).
    cl_abap_unit_assert=>assert_equals( exp = `a = '1'` act = ls_sql-where ).
    temp703 = sy-tabix.
    READ TABLE ls_sql-t_filter INDEX 1 ASSIGNING <temp702>.
    sy-tabix = temp703.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    temp163 = sy-tabix.
    READ TABLE <temp702>-t_range INDEX 1 ASSIGNING <temp162>.
    sy-tabix = temp163.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `1` act = <temp162>-low ).
  ENDMETHOD.

  METHOD sql_not_a_filter.
    " a condition a filter cannot say raises - it was dropped or rewritten
    DATA temp704 TYPE string_table.
    DATA lt_where LIKE temp704.
    DATA lv_where LIKE LINE OF lt_where.
    CLEAR temp704.
    INSERT `A = '1' OR B = '2'` INTO TABLE temp704.
    INSERT `NOT A = '1' AND B = '2'` INTO TABLE temp704.
    INSERT `( A = '1' OR A IS NULL ) AND B = '1'` INTO TABLE temp704.
    INSERT `( A = '1' AND B = '2' ) OR C = '3'` INTO TABLE temp704.
    INSERT `A = '1' OR A = '2' AND A = '3'` INTO TABLE temp704.
    INSERT `A = '1' ORDER BY b` INTO TABLE temp704.
    INSERT `A IN ( SELECT b FROM c )` INTO TABLE temp704.
    INSERT `A NOT IN ('1') OR A = '2'` INTO TABLE temp704.
    INSERT `A = 'open` INTO TABLE temp704.
    lt_where = temp704.
    LOOP AT lt_where INTO lv_where.
      TRY.
          zabaputil_cl_util_util_context=>filter_get_multi_by_sql_where( lv_where ).
          cl_abap_unit_assert=>fail( |no exception for { lv_where }| ).
        CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
      ENDTRY.
    ENDLOOP.
  ENDMETHOD.

  METHOD sql_tabname_with_keyword.
    DATA ls_sql TYPE zabaputil_cl_util_util_context=>ty_s_sql.
    ls_sql = zabaputil_cl_util_util_context=>filter_get_sql_by_sql_string( `SELECT FROM zmy_fields WHERE a = '1'` ).
    cl_abap_unit_assert=>assert_equals( exp = `ZMY_FIELDS` act = ls_sql-tabname ).
    ls_sql = zabaputil_cl_util_util_context=>filter_get_sql_by_sql_string( `select from zwhereused` ).
    cl_abap_unit_assert=>assert_equals( exp = `ZWHEREUSED` act = ls_sql-tabname ).
  ENDMETHOD.

ENDCLASS.

CLASS ltcl_file_encoding DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.
    METHODS file_utf8         FOR TESTING.
    METHODS file_windows_1252 FOR TESTING.
    METHODS rap_cause_text    FOR TESTING.

ENDCLASS.

CLASS zabaputil_cl_util_util_context DEFINITION LOCAL FRIENDS ltcl_file_encoding.

CLASS ltcl_file_encoding IMPLEMENTATION.

  METHOD file_utf8.
    " H + a-umlaut in UTF-8 - hex, as a literal umlaut breaks the 7-bit rule
    DATA temp706 TYPE xstring.
    DATA lv_text TYPE string.
    DATA temp707 TYPE xstring.
    temp706 = `48C3A4`.
    lv_text = zabaputil_cl_util_util_context=>conv_get_string_by_file( temp706 ).
    temp707 = `48C3A4`.
    cl_abap_unit_assert=>assert_equals(
        exp = temp707
        act = zabaputil_cl_util_util_context=>conv_get_xstring_by_string( lv_text ) ).
  ENDMETHOD.

  METHOD file_windows_1252.
    " H + a-umlaut as Excel's plain "CSV" writes it on Windows: E4 alone is not UTF-8
    DATA temp708 TYPE xstring.
    DATA lv_text TYPE string.
    DATA temp709 TYPE xstring.
    temp708 = `48E4`.
    lv_text = zabaputil_cl_util_util_context=>conv_get_string_by_file( temp708 ).
    temp709 = `48C3A4`.
    cl_abap_unit_assert=>assert_equals(
        exp = temp709
        act = zabaputil_cl_util_util_context=>conv_get_xstring_by_string( lv_text ) ).
  ENDMETHOD.

  METHOD rap_cause_text.
    " the base values of IF_ABAP_BEHV=>T_FAIL_CAUSE, not a running number
    cl_abap_unit_assert=>assert_equals( exp = 404
                                        act = zabaputil_cl_util_util_context=>msg_get_rap_cause_value( `not_found` ) ).
    cl_abap_unit_assert=>assert_equals( exp = 4221
                                        act = zabaputil_cl_util_util_context=>msg_get_rap_cause_value( `DISABLED` ) ).
    cl_abap_unit_assert=>assert_equals( exp = -1
                                        act = zabaputil_cl_util_util_context=>msg_get_rap_cause_value( `SOMETHING_NEW` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `Entity not found`
                                        act = zabaputil_cl_util_util_context=>msg_get_rap_fail_text( 404 ) ).
    cl_abap_unit_assert=>assert_equals( exp = `Entity is locked`
                                        act = zabaputil_cl_util_util_context=>msg_get_rap_fail_text( 423 ) ).
  ENDMETHOD.

ENDCLASS.

CLASS ltcl_text_by_user DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.

    " what the expectations are built of: the formatting of the user is
    " whatever the system says, the decimals are what is tested
    TYPES ty_p0 TYPE p LENGTH 16 DECIMALS 0.
    TYPES ty_p1 TYPE p LENGTH 16 DECIMALS 1.
    TYPES ty_p2 TYPE p LENGTH 16 DECIMALS 2.
    TYPES ty_p3 TYPE p LENGTH 16 DECIMALS 3.

    METHODS date_and_time      FOR TESTING.
    METHODS initial_date_empty FOR TESTING.
    METHODS number_decimals    FOR TESTING.
    METHODS amount_currency    FOR TESTING.
    METHODS quantity_unknown   FOR TESTING.
    METHODS text_stays         FOR TESTING.

ENDCLASS.

CLASS ltcl_text_by_user IMPLEMENTATION.

  METHOD date_and_time.
    DATA lv_date TYPE d VALUE '20261128'.
    DATA lv_time TYPE t VALUE '134501'.
    cl_abap_unit_assert=>assert_equals( exp = |{ lv_date DATE = USER }|
                                        act = zabaputil_cl_util_util_context=>conv_get_text_by_user( lv_date ) ).
    cl_abap_unit_assert=>assert_equals( exp = |{ lv_time TIME = USER }|
                                        act = zabaputil_cl_util_util_context=>conv_get_text_by_user( lv_time ) ).
  ENDMETHOD.

  METHOD initial_date_empty.
    DATA lv_date TYPE d.
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>conv_get_text_by_user( lv_date ) ).
  ENDMETHOD.

  METHOD number_decimals.
    DATA lv_value TYPE p LENGTH 8 DECIMALS 3 VALUE '1234.500'.
    " as many decimals as the value has, without the zeros at its end
    DATA temp710 TYPE ty_p1.
    DATA temp711 TYPE ty_p0.
    DATA temp712 TYPE ty_p2.
    DATA temp713 TYPE ty_p0.
    temp710 = '1234.5'.
    cl_abap_unit_assert=>assert_equals( exp = |{ temp710 NUMBER = USER }|
                                        act = zabaputil_cl_util_util_context=>conv_get_text_by_user( lv_value ) ).
    temp711 = 42.
    cl_abap_unit_assert=>assert_equals( exp = |{ temp711 NUMBER = USER }|
                                        act = zabaputil_cl_util_util_context=>conv_get_text_by_user( 42 ) ).
    " the decimals asked for, rounded
    temp712 = '1234.50'.
    cl_abap_unit_assert=>assert_equals( exp = |{ temp712 NUMBER = USER }|
                                        act = zabaputil_cl_util_util_context=>conv_get_text_by_user( val      = lv_value
                                                                                                decimals = 2 ) ).
    temp713 = 1235.
    cl_abap_unit_assert=>assert_equals( exp = |{ temp713 NUMBER = USER }|
                                        act = zabaputil_cl_util_util_context=>conv_get_text_by_user( val      = lv_value
                                                                                                decimals = 0 ) ).
  ENDMETHOD.

  METHOD amount_currency.
    " EUR has two decimals everywhere: the amount keeps both, even zeros
    DATA lv_amount TYPE p LENGTH 8 DECIMALS 2 VALUE '-1234.50'.
    DATA temp714 TYPE ty_p2.
    temp714 = '-1234.50'.
    cl_abap_unit_assert=>assert_equals( exp = |{ temp714 NUMBER = USER }|
                                        act = zabaputil_cl_util_util_context=>conv_get_text_by_user( val      = lv_amount
                                                                                                currency = `EUR` ) ).
  ENDMETHOD.

  METHOD quantity_unknown.
    " a unit no system knows: the quantity without the zeros at its end
    DATA lv_quantity TYPE p LENGTH 8 DECIMALS 3 VALUE '12.500'.
    DATA temp715 TYPE ty_p1.
    DATA temp716 TYPE ty_p3.
    cl_abap_unit_assert=>assert_equals( exp = -1
                                        act = zabaputil_cl_util_util_context=>unit_get_decimals( `Q#9` ) ).
    temp715 = '12.5'.
    cl_abap_unit_assert=>assert_equals( exp = |{ temp715 NUMBER = USER }|
                                        act = zabaputil_cl_util_util_context=>conv_get_text_by_user( val  = lv_quantity
                                                                                                unit = `Q#9` ) ).
    temp716 = '12.5'.
    cl_abap_unit_assert=>assert_equals( exp = |{ temp716 NUMBER = USER }|
                                        act = zabaputil_cl_util_util_context=>conv_get_text_by_user( val      = lv_quantity
                                                                                                unit     = `Q#9`
                                                                                                decimals = 3 ) ).
  ENDMETHOD.

  METHOD text_stays.
    cl_abap_unit_assert=>assert_equals( exp = `ABC`
                                        act = zabaputil_cl_util_util_context=>conv_get_text_by_user( `ABC` ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>conv_get_text_by_user( `` ) ).
  ENDMETHOD.

ENDCLASS.


CLASS ltcl_sys_auth_docu DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.
    METHODS table_name_not_plain   FOR TESTING RAISING cx_static_check.
    METHODS select_check_auth_name FOR TESTING RAISING cx_static_check.
    METHODS count_check_auth_name  FOR TESTING RAISING cx_static_check.
    METHODS tcode_empty            FOR TESTING RAISING cx_static_check.
    METHODS job_log_unknown        FOR TESTING RAISING cx_static_check.
    METHODS profile_param_unknown  FOR TESTING RAISING cx_static_check.
    METHODS docu_empty             FOR TESTING RAISING cx_static_check.
    METHODS docu_unknown           FOR TESTING RAISING cx_static_check.
    METHODS docu_msg_object        FOR TESTING RAISING cx_static_check.

ENDCLASS.


CLASS ltcl_sys_auth_docu IMPLEMENTATION.

  METHOD table_name_not_plain.
    " refused before any check, on every system - FROM ( ... ) takes the name as it is
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>auth_check_table_display( `` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>auth_check_table_display( `T100 AS A` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>auth_check_table_display( `T100 JOIN USR02` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>auth_check_table_display( `T100,USR02` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>auth_check_table_display( `( SELECT * FROM USR02 )` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>auth_check_table_display(
        `A234567890123456789012345678901` ) ).
  ENDMETHOD.

  METHOD select_check_auth_name.
        DATA lx TYPE REF TO zabaputil_cx_util_util_error.
    TRY.
        zabaputil_cl_util_util_context=>db_select_by_name( tabname    = `T100 AS A`
                                                      check_auth = abap_true ).
        cl_abap_unit_assert=>fail( `no exception for a name that is not plain` ).
      CATCH zabaputil_cx_util_util_error INTO lx.
        cl_abap_unit_assert=>assert_char_cp( act = lx->get_text( )
                                             exp = `*DB_NO_AUTHORIZATION*` ).
    ENDTRY.
  ENDMETHOD.

  METHOD count_check_auth_name.
        DATA lx TYPE REF TO zabaputil_cx_util_util_error.
    TRY.
        zabaputil_cl_util_util_context=>db_count_by_name( tabname    = `T100 JOIN USR02`
                                                     check_auth = abap_true ).
        cl_abap_unit_assert=>fail( `no exception for a name that is not plain` ).
      CATCH zabaputil_cx_util_util_error INTO lx.
        cl_abap_unit_assert=>assert_char_cp( act = lx->get_text( )
                                             exp = `*DB_NO_AUTHORIZATION*` ).
    ENDTRY.
  ENDMETHOD.

  METHOD tcode_empty.
    TRY.
        cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>auth_check_tcode( `` ) ).
        cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_abap_cloud( ) ).
      CATCH zabaputil_cx_util_util_error.
        " ABAP Cloud has no transaction codes
        cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_abap_cloud( ) ).
    ENDTRY.
  ENDMETHOD.

  METHOD job_log_unknown.
    TRY.
        cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>job_get_log( jobname  = ``
                                                                                     jobcount = `` ) ).
        cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>job_get_log(
                                                 jobname  = `ZABAPUTIL_NO_SUCH_JOB`
                                                 jobcount = `99999999` ) ).
      CATCH zabaputil_cx_util_util_error.
        cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_abap_cloud( ) ).
    ENDTRY.
  ENDMETHOD.

  METHOD profile_param_unknown.
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>param_get_profile( `` ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>param_get_profile( `zabaputil/no_such_parameter` ) ).
  ENDMETHOD.

  METHOD docu_empty.
    TRY.
        cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>docu_read( id     = ``
                                                                                   object = `` ) ).
      CATCH zabaputil_cx_util_util_error.
        cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_abap_cloud( ) ).
    ENDTRY.
  ENDMETHOD.

  METHOD docu_unknown.
    TRY.
        cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>docu_read(
                                                 id     = `DE`
                                                 object = `ZABAPUTIL_NO_SUCH_ELEMENT` ) ).
      CATCH zabaputil_cx_util_util_error.
        cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_abap_cloud( ) ).
    ENDTRY.
  ENDMETHOD.

  METHOD docu_msg_object.
    " DOCU_GET object of a message long text: class padded to 20, number of 3 digits
    cl_abap_unit_assert=>assert_equals( exp = `ZTEST               001`
                                        act = zabaputil_cl_util_util_context=>docu_get_msg_object( msgid = `ztest`
                                                                                              msgno = `1` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `00                  123`
                                        act = zabaputil_cl_util_util_context=>docu_get_msg_object( msgid = `00`
                                                                                              msgno = `123` ) ).
  ENDMETHOD.

ENDCLASS.


CLASS ltcl_calendar_ext DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.
    METHODS week_iso              FOR TESTING RAISING cx_static_check.
    METHODS quarter_and_day       FOR TESTING RAISING cx_static_check.
    METHODS month_and_week_bounds FOR TESTING RAISING cx_static_check.
    METHODS add_months            FOR TESTING RAISING cx_static_check.
    METHODS years_between         FOR TESTING RAISING cx_static_check.
    METHODS user_and_utc_now      FOR TESTING RAISING cx_static_check.
    METHODS csv_separator         FOR TESTING RAISING cx_static_check.
    METHODS csv_elementary_lines  FOR TESTING RAISING cx_static_check.
    METHODS mimetype_without_dot  FOR TESTING RAISING cx_static_check.
    METHODS describe_unknown_type FOR TESTING RAISING cx_static_check.
    METHODS mail_without_recipient FOR TESTING RAISING cx_static_check.
    METHODS numrange_quantity      FOR TESTING RAISING cx_static_check.

ENDCLASS.


CLASS ltcl_calendar_ext IMPLEMENTATION.

  METHOD week_iso.
    " Monday 30.12.2024 to Sunday 05.01.2025 is week 1 of 2025
    cl_abap_unit_assert=>assert_equals( exp = 1
                                        act = zabaputil_cl_util_util_context=>cal_get_week( '20241231' ) ).
    cl_abap_unit_assert=>assert_equals( exp = 2025
                                        act = zabaputil_cl_util_util_context=>cal_get_week_year( '20241231' ) ).
    " Friday 01.01.2027 belongs to week 53 of 2026
    cl_abap_unit_assert=>assert_equals( exp = 53
                                        act = zabaputil_cl_util_util_context=>cal_get_week( '20270101' ) ).
    cl_abap_unit_assert=>assert_equals( exp = 2026
                                        act = zabaputil_cl_util_util_context=>cal_get_week_year( '20270101' ) ).
    cl_abap_unit_assert=>assert_equals( exp = 11
                                        act = zabaputil_cl_util_util_context=>cal_get_week( '20240315' ) ).
  ENDMETHOD.

  METHOD quarter_and_day.
    cl_abap_unit_assert=>assert_equals( exp = 1
                                        act = zabaputil_cl_util_util_context=>cal_get_quarter( '20240331' ) ).
    cl_abap_unit_assert=>assert_equals( exp = 2
                                        act = zabaputil_cl_util_util_context=>cal_get_quarter( '20240401' ) ).
    cl_abap_unit_assert=>assert_equals( exp = 4
                                        act = zabaputil_cl_util_util_context=>cal_get_quarter( '20241231' ) ).
    cl_abap_unit_assert=>assert_equals( exp = 1
                                        act = zabaputil_cl_util_util_context=>cal_get_day_of_year( '20240101' ) ).
    cl_abap_unit_assert=>assert_equals( exp = 366
                                        act = zabaputil_cl_util_util_context=>cal_get_day_of_year( '20241231' ) ).
  ENDMETHOD.

  METHOD month_and_week_bounds.
    DATA temp717 TYPE d.
    DATA temp718 TYPE d.
    DATA temp719 TYPE d.
    DATA temp720 TYPE d.
    DATA temp721 TYPE d.
    DATA temp722 TYPE d.
    temp717 = '20240201'.
    cl_abap_unit_assert=>assert_equals( exp = temp717
                                        act = zabaputil_cl_util_util_context=>cal_get_first_day_of_month( '20240215' ) ).
    temp718 = '20240229'.
    cl_abap_unit_assert=>assert_equals( exp = temp718
                                        act = zabaputil_cl_util_util_context=>cal_get_last_day_of_month( '20240215' ) ).
    temp719 = '20231231'.
    cl_abap_unit_assert=>assert_equals( exp = temp719
                                        act = zabaputil_cl_util_util_context=>cal_get_last_day_of_month( '20231201' ) ).
    " Friday 15.03.2024: Monday 11th, Sunday 17th
    temp720 = '20240311'.
    cl_abap_unit_assert=>assert_equals( exp = temp720
                                        act = zabaputil_cl_util_util_context=>cal_get_first_day_of_week( '20240315' ) ).
    temp721 = '20240317'.
    cl_abap_unit_assert=>assert_equals( exp = temp721
                                        act = zabaputil_cl_util_util_context=>cal_get_last_day_of_week( '20240315' ) ).
    temp722 = '20240311'.
    cl_abap_unit_assert=>assert_equals( exp = temp722
                                        act = zabaputil_cl_util_util_context=>cal_get_first_day_of_week( '20240311' ) ).
  ENDMETHOD.

  METHOD add_months.
    DATA temp723 TYPE d.
    DATA temp724 TYPE d.
    DATA temp725 TYPE d.
    DATA temp726 TYPE d.
    temp723 = '20240229'.
    cl_abap_unit_assert=>assert_equals( exp = temp723
                                        act = zabaputil_cl_util_util_context=>cal_add_months( date   = '20240131'
                                                                                         months = 1 ) ).
    temp724 = '20250115'.
    cl_abap_unit_assert=>assert_equals( exp = temp724
                                        act = zabaputil_cl_util_util_context=>cal_add_months( date   = '20241115'
                                                                                         months = 2 ) ).
    temp725 = '20231130'.
    cl_abap_unit_assert=>assert_equals( exp = temp725
                                        act = zabaputil_cl_util_util_context=>cal_add_months( date   = '20240331'
                                                                                         months = -4 ) ).
    temp726 = '20240315'.
    cl_abap_unit_assert=>assert_equals( exp = temp726
                                        act = zabaputil_cl_util_util_context=>cal_add_months( date   = '20240315'
                                                                                         months = 0 ) ).
  ENDMETHOD.

  METHOD years_between.
    cl_abap_unit_assert=>assert_equals( exp = 0
                                        act = zabaputil_cl_util_util_context=>cal_get_years_between( date_from = '20200229'
                                                                                                date_to   = '20210228' ) ).
    cl_abap_unit_assert=>assert_equals( exp = 1
                                        act = zabaputil_cl_util_util_context=>cal_get_years_between( date_from = '20200229'
                                                                                                date_to   = '20210301' ) ).
    cl_abap_unit_assert=>assert_equals( exp = 34
                                        act = zabaputil_cl_util_util_context=>cal_get_years_between( date_from = '19900615'
                                                                                                date_to   = '20240615' ) ).
    cl_abap_unit_assert=>assert_equals( exp = -1
                                        act = zabaputil_cl_util_util_context=>cal_get_years_between( date_from = '20240615'
                                                                                                date_to   = '20230101' ) ).
  ENDMETHOD.

  METHOD user_and_utc_now.
    DATA ls_utc TYPE zabaputil_cl_util_util_context=>ty_s_now.
    DATA lv_stamp TYPE timestampl.
    DATA lv_diff TYPE timestampl.
    DATA temp45 TYPE xsdboolean.
    DATA ls_user TYPE zabaputil_cl_util_util_context=>ty_s_now.
    ls_utc = zabaputil_cl_util_util_context=>time_get_utc_now( ).
    cl_abap_unit_assert=>assert_equals( exp = `UTC`
                                        act = ls_utc-time_zone ).
    cl_abap_unit_assert=>assert_not_initial( ls_utc-date ).
    " the date and time of the UTC result are its time stamp
    lv_stamp = zabaputil_cl_util_util_context=>time_stampl_from_tz( date = ls_utc-date
                                                                     time = ls_utc-time
                                                                     tz   = `UTC` ).
    " whole seconds - cut on a system, rounded by the transpiled runtime
    lv_diff = abs( ls_utc-timestampl - lv_stamp ).
    temp45 = boolc( lv_diff < 1 ).
    cl_abap_unit_assert=>assert_true( temp45 ).
    ls_user = zabaputil_cl_util_util_context=>time_get_user_now( ).
    cl_abap_unit_assert=>assert_not_initial( ls_user-date ).
  ENDMETHOD.

  METHOD csv_separator.
    TYPES:
      BEGIN OF ty_s_row,
        name  TYPE string,
        value TYPE string,
      END OF ty_s_row.
    TYPES temp41 TYPE STANDARD TABLE OF ty_s_row WITH DEFAULT KEY.
DATA lt_tab TYPE temp41.
    FIELD-SYMBOLS <back> TYPE STANDARD TABLE.
    FIELD-SYMBOLS <row>  TYPE any.
    FIELD-SYMBOLS <cell> TYPE any.

    DATA temp727 LIKE lt_tab.
    DATA temp728 LIKE LINE OF temp727.
    DATA lv_csv TYPE string.
    DATA lr_back TYPE REF TO data.
    CLEAR temp727.
    temp728-name = `a`.
    temp728-value = `1,5`.
    INSERT temp728 INTO TABLE temp727.
    temp728-name = `b;c`.
    temp728-value = `2`.
    INSERT temp728 INTO TABLE temp727.
    lt_tab = temp727.
    lv_csv = zabaputil_cl_util_util_context=>itab_get_csv_by_itab( val       = lt_tab
                                                                    separator = `,` ).
    cl_abap_unit_assert=>assert_equals(
        exp = |NAME,VALUE{ cl_abap_char_utilities=>cr_lf }a,"1,5"{ cl_abap_char_utilities=>cr_lf }b;c,2|
        act = lv_csv ).
    lr_back = zabaputil_cl_util_util_context=>itab_get_itab_by_csv( val       = lv_csv
                                                                     separator = `,` ).
    ASSIGN lr_back->* TO <back>.
    cl_abap_unit_assert=>assert_equals( exp = 2
                                        act = lines( <back> ) ).
    " not ASSIGN COMPONENT ... OF STRUCTURE <back>[ 1 ]: the 7.02 downport
    " drops the component of that form
    LOOP AT <back> ASSIGNING <row>.
      EXIT.
    ENDLOOP.
    ASSIGN COMPONENT `VALUE` OF STRUCTURE <row> TO <cell>.
    cl_abap_unit_assert=>assert_equals( exp = `1,5`
                                        act = <cell> ).
  ENDMETHOD.

  METHOD csv_elementary_lines.
    DATA temp729 TYPE string_table.
    DATA lt_lines LIKE temp729.
    CLEAR temp729.
    INSERT `x` INTO TABLE temp729.
    INSERT `y;z` INTO TABLE temp729.
    lt_lines = temp729.
    cl_abap_unit_assert=>assert_equals(
        exp = |TABLE_LINE{ cl_abap_char_utilities=>cr_lf }x{ cl_abap_char_utilities=>cr_lf }"y;z"|
        act = zabaputil_cl_util_util_context=>itab_get_csv_by_itab( lt_lines ) ).
  ENDMETHOD.

  METHOD mimetype_without_dot.
    cl_abap_unit_assert=>assert_equals( exp = `application/octet-stream`
                                        act = zabaputil_cl_util_util_context=>file_get_mimetype( `pdf` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `application/pdf`
                                        act = zabaputil_cl_util_util_context=>file_get_mimetype( `x.pdf` ) ).
  ENDMETHOD.

  METHOD numrange_quantity.
        DATA lx TYPE REF TO zabaputil_cx_util_util_error.
    " no number range is asked for no number
    TRY.
        zabaputil_cl_util_util_context=>numrange_get( object   = `ZNONE`
                                                 quantity = 0 ).
        cl_abap_unit_assert=>fail( `quantity 0 must raise` ).
      CATCH zabaputil_cx_util_util_error INTO lx.
        cl_abap_unit_assert=>assert_char_cp( exp = `*quantity*`
                                             act = lx->get_text( ) ).
    ENDTRY.
  ENDMETHOD.

  METHOD mail_without_recipient.
        DATA lx TYPE REF TO zabaputil_cx_util_util_error.
    " a list of only separators is no recipient - refused before anything
    " is built or sent
    TRY.
        zabaputil_cl_util_util_context=>mail_send( to      = ` ; , `
                                              subject = `x`
                                              body    = `y` ).
        cl_abap_unit_assert=>fail( `no recipient must raise` ).
      CATCH zabaputil_cx_util_util_error INTO lx.
        cl_abap_unit_assert=>assert_char_cp( exp = `*no recipient*`
                                             act = lx->get_text( ) ).
    ENDTRY.
  ENDMETHOD.

  METHOD describe_unknown_type.
    TRY.
        zabaputil_cl_util_util_context=>rtti_describe_by_name( `ZABAPUTIL_NO_SUCH_TYPE_X1` ).
        cl_abap_unit_assert=>fail( `an unknown type must raise` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
    cl_abap_unit_assert=>assert_bound( zabaputil_cl_util_util_context=>rtti_describe_by_name( `STRING` ) ).
  ENDMETHOD.


ENDCLASS.


"! ================================================================
"! ATTACHMENTS, TRANSPORTS OF COPIES, LOCK OBJECTS, USERS, JOBS
"! What runs without a system: the checks of the input, the forms of the
"! names, and that every method answers or raises on both platforms.
"! ================================================================
CLASS ltcl_sys_admin DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.
    METHODS gos_delete_not_attached  FOR TESTING RAISING cx_static_check.
    METHODS target_single_system     FOR TESTING RAISING cx_static_check.
    METHODS target_empty             FOR TESTING RAISING cx_static_check.
    METHODS target_group             FOR TESTING RAISING cx_static_check.
    METHODS requests_answer          FOR TESTING RAISING cx_static_check.
    METHODS import_on_cloud          FOR TESTING RAISING cx_static_check.
    METHODS lock_function_names      FOR TESTING RAISING cx_static_check.
    METHODS lock_objects_answer      FOR TESTING RAISING cx_static_check.
    METHODS lock_call_message        FOR TESTING RAISING cx_static_check.
    METHODS clients_answer           FOR TESTING RAISING cx_static_check.
    METHODS users_answer             FOR TESTING RAISING cx_static_check.
    METHODS event_empty              FOR TESTING RAISING cx_static_check.
    METHODS auth_without_activity    FOR TESTING RAISING cx_static_check.

ENDCLASS.


CLASS ltcl_sys_admin IMPLEMENTATION.

  METHOD gos_delete_not_attached.
        DATA lx TYPE REF TO zabaputil_cx_util_util_error.
    " a document id from a user that is not attached to the object is
    " refused before anything is deleted - on ABAP Cloud GOS is not there
    TRY.
        zabaputil_cl_util_util_context=>gos_delete( object_type = `BUS2012`
                                               object_key  = `ZABAPUTIL_NONE`
                                               doc_id      = `FOL00000000000000000000000000000000000000000001` ).
        cl_abap_unit_assert=>fail( `no exception for a document that is not attached` ).
      CATCH zabaputil_cx_util_util_error INTO lx.
        cl_abap_unit_assert=>assert_not_initial( lx->get_text( ) ).
    ENDTRY.
    TRY.
        zabaputil_cl_util_util_context=>gos_delete( object_type = `BUS2012`
                                               object_key  = `ZABAPUTIL_NONE`
                                               doc_id      = `` ).
        cl_abap_unit_assert=>fail( `no exception for an empty document id` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
  ENDMETHOD.

  METHOD target_single_system.
    " no transport group: the target is the one system, as it was given
    DATA lt_systems TYPE string_table.
    FIELD-SYMBOLS <temp731> LIKE LINE OF lt_systems.
    DATA temp732 LIKE sy-tabix.
    FIELD-SYMBOLS <temp733> LIKE LINE OF lt_systems.
    DATA temp734 LIKE sy-tabix.
    lt_systems = zabaputil_cl_util_util_context=>tr_get_target_systems( `qas.100` ).
    cl_abap_unit_assert=>assert_equals( exp = 1
                                        act = lines( lt_systems ) ).
    temp732 = sy-tabix.
    READ TABLE lt_systems INDEX 1 ASSIGNING <temp731>.
    sy-tabix = temp732.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `QAS.100`
                                        act = <temp731> ).
    lt_systems = zabaputil_cl_util_util_context=>tr_get_target_systems( ` PRD ` ).
    temp734 = sy-tabix.
    READ TABLE lt_systems INDEX 1 ASSIGNING <temp733>.
    sy-tabix = temp734.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `PRD`
                                        act = <temp733> ).
  ENDMETHOD.

  METHOD target_empty.
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>tr_get_target_systems( `` ) ).
  ENDMETHOD.

  METHOD target_group.
    " a group that does not exist has no systems
    TRY.
        cl_abap_unit_assert=>assert_initial(
            zabaputil_cl_util_util_context=>tr_get_target_systems( `/ZABAPUTIL_NONE/` ) ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
        " ABAP Cloud, or a runtime without the table
    ENDTRY.
  ENDMETHOD.

  METHOD requests_answer.
        DATA temp735 TYPE zabaputil_cl_util_util_context=>ty_t_range.
        DATA temp736 LIKE LINE OF temp735.
        DATA lt_result TYPE zabaputil_cl_util_util_context=>ty_t_tr_header.
    " a request number nobody has: no row
    TRY.
        CLEAR temp735.
        temp736-sign = `I`.
        temp736-option = `EQ`.
        temp736-low = `ZZZK999999`.
        INSERT temp736 INTO TABLE temp735.
        lt_result = zabaputil_cl_util_util_context=>tr_get_requests(
                              t_trkorr      = temp735
                              with_released = abap_true
                              with_tasks    = abap_true
                              with_copies   = abap_true ).
        cl_abap_unit_assert=>assert_initial( lt_result ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
        " ABAP Cloud, or a runtime without the table
    ENDTRY.
  ENDMETHOD.

  METHOD import_on_cloud.
    " TMS is not on ABAP Cloud: an exception, never a dump and never a 0
    IF zabaputil_cl_util_util_context=>check_abap_cloud( ) = abap_false.
      RETURN.
    ENDIF.
    TRY.
        zabaputil_cl_util_util_context=>tr_import( trkorr           = `ZZZK999999`
                                              target_system    = `ZZZ.100`
                                              max_wait_seconds = 1 ).
        cl_abap_unit_assert=>fail( `no exception on ABAP Cloud` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
  ENDMETHOD.

  METHOD lock_function_names.
    " what is no lock module by its name is refused before any lookup
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>lock_check_function( `` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>lock_check_function( `RFC_PING` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>lock_check_function( `ENQUEUE_` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>lock_check_function( `ENQUEUE_EZ OR 1=1` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>lock_check_function(
                                           `ENQUEUE_EZABAPUTILNAMETOOLONG` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>lock_check_function( `/ABC/` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>lock_check_function( `/ENQUEUE_EZOBJ` ) ).
    " a well-formed name of a lock object no system has
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>lock_check_function( `ENQUEUE_EZABAPUTIL0` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>lock_check_function( `/ABC/DEQUEUE_EZOBJ` ) ).
  ENDMETHOD.

  METHOD lock_objects_answer.
        DATA temp737 TYPE zabaputil_cl_util_util_context=>ty_t_range.
        DATA temp738 LIKE LINE OF temp737.
    TRY.
        CLEAR temp737.
        temp738-sign = `I`.
        temp738-option = `EQ`.
        temp738-low = `EZABAPUTIL0`.
        INSERT temp738 INTO TABLE temp737.
        cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>lock_get_objects(
                                                 t_name = temp737 ) ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
        " ABAP Cloud, or a runtime without the table
    ENDTRY.
  ENDMETHOD.

  METHOD lock_call_message.
    " a module that does not exist: no lock, and a text that names it
    DATA lv_subrc TYPE i.
    DATA lv_result TYPE abap_bool.
    DATA lv_message TYPE string.
    zabaputil_cl_util_util_context=>lock_call_function( EXPORTING val     = `ENQUEUE_EZABAPUTIL0`
                                                   IMPORTING subrc   = lv_subrc
                                                             result  = lv_result
                                                             message = lv_message ).
    cl_abap_unit_assert=>assert_false( lv_result ).
    cl_abap_unit_assert=>assert_differs( exp = 0
                                         act = lv_subrc ).
    cl_abap_unit_assert=>assert_char_cp( act = lv_message
                                         exp = `*ENQUEUE_EZABAPUTIL0*` ).
  ENDMETHOD.

  METHOD clients_answer.
        DATA lt_clients TYPE zabaputil_cl_util_util_context=>ty_t_client.
          DATA temp739 TYPE string.
          FIELD-SYMBOLS <temp164> LIKE LINE OF lt_clients.
          DATA temp165 LIKE sy-tabix.
    " ABAP Cloud: the one client of the tenant; elsewhere T000, which the
    " runtime of the tests may not have
    TRY.
        lt_clients = zabaputil_cl_util_util_context=>sys_get_clients( ).
        IF zabaputil_cl_util_util_context=>check_abap_cloud( ) = abap_true.
          cl_abap_unit_assert=>assert_equals( exp = 1
                                              act = lines( lt_clients ) ).
          temp739 = sy-mandt.
          temp165 = sy-tabix.
          READ TABLE lt_clients INDEX 1 ASSIGNING <temp164>.
          sy-tabix = temp165.
          IF sy-subrc <> 0.
            ASSERT 1 = 0.
          ENDIF.
          cl_abap_unit_assert=>assert_equals( exp = temp739
                                              act = <temp164>-client ).
        ENDIF.
      CATCH zabaputil_cx_util_util_error.
        cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_abap_cloud( ) ).
    ENDTRY.
  ENDMETHOD.

  METHOD users_answer.
        DATA temp740 TYPE zabaputil_cl_util_util_context=>ty_t_range.
        DATA temp741 LIKE LINE OF temp740.
    TRY.
        CLEAR temp740.
        temp741-sign = `I`.
        temp741-option = `EQ`.
        temp741-low = `ZABAPUTIL_NONE`.
        INSERT temp741 INTO TABLE temp740.
        cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>user_get_list(
                                                 t_name = temp740 ) ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
        " ABAP Cloud, or a runtime without the table
    ENDTRY.
  ENDMETHOD.

  METHOD event_empty.
    TRY.
        zabaputil_cl_util_util_context=>job_event_raise( `` ).
        cl_abap_unit_assert=>fail( `no exception for an empty event` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
  ENDMETHOD.

  METHOD auth_without_activity.
    " both forms run - with ACTVT and, for an object without it, the field
    " alone. What they answer is the system's: the transpiled runtime of
    " these tests grants every check, a system refuses an unknown object
    DATA lv_with TYPE abap_bool.
    DATA lv_without TYPE abap_bool.
    lv_with = zabaputil_cl_util_util_context=>auth_check( object = `ZABAPUTIL0`
                                                           field  = `ZFIELD`
                                                           value  = `X` ).
    lv_without = zabaputil_cl_util_util_context=>auth_check( object   = `ZABAPUTIL0`
                                                              field    = `ZFIELD`
                                                              value    = `X`
                                                              activity = `` ).
    cl_abap_unit_assert=>assert_equals( exp = lv_with
                                        act = lv_without ).
  ENDMETHOD.

ENDCLASS.


"! ================================================================
"! JOB LIST, NUMBER RANGE INTERVALS
"! ================================================================
CLASS ltcl_sys_lists DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.
    METHODS jobs_answer      FOR TESTING RAISING cx_static_check.
    METHODS intervals_answer FOR TESTING RAISING cx_static_check.
    METHODS printers_answer  FOR TESTING RAISING cx_static_check.
    METHODS default_printer  FOR TESTING RAISING cx_static_check.
    METHODS spool_no_device  FOR TESTING RAISING cx_static_check.
    METHODS spool_no_content FOR TESTING RAISING cx_static_check.
    METHODS roles_answer     FOR TESTING RAISING cx_static_check.

ENDCLASS.


CLASS ltcl_sys_lists IMPLEMENTATION.

  METHOD jobs_answer.
        DATA temp742 TYPE zabaputil_cl_util_util_context=>ty_t_range.
        DATA temp743 LIKE LINE OF temp742.
    " a job name nobody has: no row
    TRY.
        CLEAR temp742.
        temp743-sign = `I`.
        temp743-option = `EQ`.
        temp743-low = `ZABAPUTIL_NONE`.
        INSERT temp743 INTO TABLE temp742.
        cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>job_search(
                                                 t_name    = temp742
                                                 date_from = '20260101'
                                                 date_to   = '20261231' ) ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
        " ABAP Cloud, or a runtime without the table
    ENDTRY.
  ENDMETHOD.

  METHOD intervals_answer.
        DATA temp744 TYPE zabaputil_cl_util_util_context=>ty_t_range.
        DATA temp745 LIKE LINE OF temp744.
    TRY.
        CLEAR temp744.
        temp745-sign = `I`.
        temp745-option = `EQ`.
        temp745-low = `ZABAPUTIL0`.
        INSERT temp745 INTO TABLE temp744.
        cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>numrange_get_intervals(
                                                 t_object = temp744 ) ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
        " ABAP Cloud, or a runtime without the table
    ENDTRY.
  ENDMETHOD.

  METHOD printers_answer.
        DATA temp746 TYPE zabaputil_cl_util_util_context=>ty_t_range.
        DATA temp747 LIKE LINE OF temp746.
    TRY.
        CLEAR temp746.
        temp747-sign = `I`.
        temp747-option = `EQ`.
        temp747-low = `ZABAPUTIL_NONE`.
        INSERT temp747 INTO TABLE temp746.
        cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>print_get_printers(
                                                 t_name = temp746 ) ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
        " ABAP Cloud, or a runtime without the table
    ENDTRY.
  ENDMETHOD.

  METHOD default_printer.
    " a user nobody has: no printer
    TRY.
        cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>print_get_default_printer( `ZABAPUTIL_NONE` ) ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
        " ABAP Cloud, or a runtime without the table
    ENDTRY.
  ENDMETHOD.

  METHOD spool_no_device.
    " a device nobody defined: no request is opened, on any target
    TRY.
        zabaputil_cl_util_util_context=>spool_create( printer = `ZABAPUTIL_NO_SUCH_PRINTER`
                                                      content = zabaputil_cl_util_util_context=>conv_get_xstring_by_string( `^XA^XZ` ) ).
        cl_abap_unit_assert=>fail( `a spool request for a device that does not exist` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
  ENDMETHOD.

  METHOD spool_no_content.
        DATA temp748 TYPE xstring.
    TRY.
        CLEAR temp748.
        zabaputil_cl_util_util_context=>spool_create( printer = `LP01`
                                                      content = temp748 ).
        cl_abap_unit_assert=>fail( `a spool request without content` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
  ENDMETHOD.

  METHOD roles_answer.
    " a user nobody has: no roles
    TRY.
        cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>user_get_roles( user = `ZABAPUTIL_NO` ) ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
        " ABAP Cloud, or a runtime without the table
    ENDTRY.
  ENDMETHOD.

ENDCLASS.


"! ================================================================
"! LOCK MODULE WITH A NAMESPACE
"! ================================================================
CLASS ltcl_lock_namespace DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.
    METHODS unknown_module_named FOR TESTING RAISING cx_static_check.

ENDCLASS.


CLASS ltcl_lock_namespace IMPLEMENTATION.

  METHOD unknown_module_named.
    " a namespaced module no system has: no lock, no dump, a text with its name
    DATA lv_result TYPE abap_bool.
    DATA lv_message TYPE string.
    zabaputil_cl_util_util_context=>lock_call_function( EXPORTING val     = `/ZABAPUT/ENQUEUE_EZNONE`
                                                   IMPORTING result  = lv_result
                                                             message = lv_message ).
    cl_abap_unit_assert=>assert_false( lv_result ).
    cl_abap_unit_assert=>assert_char_cp( act = lv_message
                                         exp = `*/ZABAPUT/ENQUEUE_EZNONE*` ).
  ENDMETHOD.

ENDCLASS.


" the friendship is declared before the definition: the signature of
" interface( ) names the private type ty_t_fm_param, and a friendship
" declared after the definition does not reach the definition itself
CLASS ltcl_fm_wrappers DEFINITION DEFERRED.
CLASS zabaputil_cl_util_util_context DEFINITION LOCAL FRIENDS ltcl_fm_wrappers.

"! ================================================================
"! TERMINAL INFO, qRFC INBOUND QUEUES, USER PARAMETER (Standard ABAP)
"! ================================================================
CLASS ltcl_fm_wrappers DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.
    METHODS terminal_info_answers  FOR TESTING.
    METHODS ipv4_format            FOR TESTING.
    METHODS queue_overview_answers FOR TESTING.
    METHODS queue_restart_empty    FOR TESTING.
    METHODS queue_name_empty       FOR TESTING.
    METHODS queue_name_pattern     FOR TESTING.
    METHODS user_param_empty       FOR TESTING.
    METHODS param_ref_by_name      FOR TESTING.
    METHODS param_set_binds        FOR TESTING.
    METHODS param_set_unknown      FOR TESTING.
    METHODS param_set_too_long     FOR TESTING.
    METHODS subrc_zero             FOR TESTING.
    METHODS subrc_named            FOR TESTING.
    METHODS return_error_raises    FOR TESTING.
    METHODS return_success_passes  FOR TESTING.

    METHODS interface
      RETURNING
        VALUE(result) TYPE zabaputil_cl_util_util_context=>ty_t_fm_param.

ENDCLASS.


CLASS ltcl_fm_wrappers IMPLEMENTATION.

  METHOD interface.
    " one importing parameter of four characters
    DATA temp749 TYPE zabaputil_cl_util_util_context=>ty_t_fm_param.
    DATA temp750 LIKE LINE OF temp749.
    CLEAR temp749.
    temp750-paramclass = `I`.
    temp750-parameter = `QNAME`.
    temp750-exid = `C`.
    temp750-intlength = 4 * zabaputil_cl_util_util_context=>cv_char_util_charsize.
    INSERT temp750 INTO TABLE temp749.
    result = temp749.
  ENDMETHOD.

  METHOD terminal_info_answers.
    TRY.
        zabaputil_cl_util_util_context=>context_get_terminal_info( ).
        cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_abap_cloud( ) ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
        " ABAP Cloud, or a runtime without the module
    ENDTRY.
  ENDMETHOD.

  METHOD ipv4_format.
    DATA temp751 TYPE xstring.
    DATA temp752 TYPE xstring.
    DATA temp753 TYPE xstring.
    DATA temp754 TYPE xstring.
    DATA temp755 TYPE xstring.
    DATA temp756 TYPE xstring.
    temp751 = `0A00FF01`.
    cl_abap_unit_assert=>assert_equals( exp = `10.0.255.1`
                                        act = zabaputil_cl_util_util_context=>context_format_ipv4( temp751 ) ).
    temp752 = `C0A80011`.
    cl_abap_unit_assert=>assert_equals( exp = `192.168.0.17`
                                        act = zabaputil_cl_util_util_context=>context_format_ipv4( temp752 ) ).
    " no address: nothing, all zero, not four bytes
    temp753 = ``.
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>context_format_ipv4( temp753 ) ).
    temp754 = `00000000`.
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>context_format_ipv4( temp754 ) ).
    temp755 = `0A00FF`.
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>context_format_ipv4( temp755 ) ).
    temp756 = `0A00FF0102`.
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>context_format_ipv4( temp756 ) ).
  ENDMETHOD.

  METHOD queue_overview_answers.
    " a queue nobody has: no row
    TRY.
        cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>qrfc_in_get_overview(
                                                 qname = `ZABAPUTIL_NO_SUCH_QUEUE` ) ).
        cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_abap_cloud( ) ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
        " ABAP Cloud, or a runtime without the module
    ENDTRY.
  ENDMETHOD.

  METHOD queue_restart_empty.
        DATA lx TYPE REF TO zabaputil_cx_util_util_error.
    TRY.
        zabaputil_cl_util_util_context=>qrfc_in_restart( `` ).
        cl_abap_unit_assert=>fail( `no exception for an empty queue name` ).
      CATCH zabaputil_cx_util_util_error INTO lx.
        cl_abap_unit_assert=>assert_char_cp( act = lx->get_text( )
                                             exp = `qrfc_in_restart:*` ).
    ENDTRY.
  ENDMETHOD.

  METHOD queue_name_empty.
        DATA lx TYPE REF TO zabaputil_cx_util_util_error.
    TRY.
        zabaputil_cl_util_util_context=>qrfc_in_set_name( `  ` ).
        cl_abap_unit_assert=>fail( `no exception for an empty queue name` ).
      CATCH zabaputil_cx_util_util_error INTO lx.
        cl_abap_unit_assert=>assert_char_cp( act = lx->get_text( )
                                             exp = `qrfc_in_set_name:*` ).
    ENDTRY.
  ENDMETHOD.

  METHOD queue_name_pattern.
        DATA lx TYPE REF TO zabaputil_cx_util_util_error.
    TRY.
        zabaputil_cl_util_util_context=>qrfc_in_set_name( `ZABAPUTIL*` ).
        cl_abap_unit_assert=>fail( `no exception for a pattern` ).
      CATCH zabaputil_cx_util_util_error INTO lx.
        cl_abap_unit_assert=>assert_char_cp( act = lx->get_text( )
                                             exp = `qrfc_in_set_name:*` ).
    ENDTRY.
  ENDMETHOD.

  METHOD user_param_empty.
        DATA lx TYPE REF TO zabaputil_cx_util_util_error.
    " refused before any module is called - with and without a commit
    TRY.
        zabaputil_cl_util_util_context=>param_set_user_default( val   = ``
                                                           value = `X` ).
        cl_abap_unit_assert=>fail( `no exception for an empty parameter id` ).
      CATCH zabaputil_cx_util_util_error INTO lx.
        cl_abap_unit_assert=>assert_char_cp( act = lx->get_text( )
                                             exp = `param_set_user_default:*` ).
    ENDTRY.
    TRY.
        zabaputil_cl_util_util_context=>param_set_user_default( val         = ` `
                                                           value       = `X`
                                                           uname       = `ZABAPUTIL_NONE`
                                                           with_commit = abap_false ).
        cl_abap_unit_assert=>fail( `no exception for an empty parameter id` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
  ENDMETHOD.

  METHOD param_ref_by_name.
    cl_abap_unit_assert=>assert_bound( zabaputil_cl_util_util_context=>sys_fm_param_ref( t_interface = interface( )
                                                                                    name        = `qname` ) ).
    cl_abap_unit_assert=>assert_not_bound( zabaputil_cl_util_util_context=>sys_fm_param_ref( t_interface = interface( )
                                                                                        name        = `CLIENT` ) ).
  ENDMETHOD.

  METHOD param_set_binds.
    DATA lt_param TYPE abap_func_parmbind_tab.
    FIELD-SYMBOLS <value> TYPE any.
    DATA ls_param LIKE LINE OF lt_param.
      DATA temp757 TYPE string.

    zabaputil_cl_util_util_context=>sys_fm_param_set( EXPORTING function    = `ZABAPUTIL_FM`
                                                           t_interface = interface( )
                                                           name        = `qname`
                                                           value       = `AB*`
                                                 CHANGING  t_param     = lt_param ).
    cl_abap_unit_assert=>assert_equals( exp = 1
                                        act = lines( lt_param ) ).
    LOOP AT lt_param INTO ls_param.
      cl_abap_unit_assert=>assert_equals( exp = `QNAME`
                                          act = ls_param-name ).
      cl_abap_unit_assert=>assert_equals( exp = abap_func_exporting
                                          act = ls_param-kind ).
      ASSIGN ls_param-value->* TO <value>.
      temp757 = <value>.
      cl_abap_unit_assert=>assert_equals( exp = `AB*`
                                          act = temp757 ).
    ENDLOOP.
  ENDMETHOD.

  METHOD param_set_unknown.
    DATA lt_param TYPE abap_func_parmbind_tab.
        DATA lx TYPE REF TO zabaputil_cx_util_util_error.

    TRY.
        zabaputil_cl_util_util_context=>sys_fm_param_set( EXPORTING function    = `ZABAPUTIL_FM`
                                                               t_interface = interface( )
                                                               name        = `CLIENT`
                                                               value       = `000`
                                                     CHANGING  t_param     = lt_param ).
        cl_abap_unit_assert=>fail( `no exception for a parameter the module does not have` ).
      CATCH zabaputil_cx_util_util_error INTO lx.
        cl_abap_unit_assert=>assert_char_cp( act = lx->get_text( )
                                             exp = `ZABAPUTIL_FM*CLIENT*` ).
    ENDTRY.
    cl_abap_unit_assert=>assert_initial( lt_param ).
  ENDMETHOD.

  METHOD param_set_too_long.
    DATA lt_param TYPE abap_func_parmbind_tab.
        DATA lx TYPE REF TO zabaputil_cx_util_util_error.

    " a value that does not fit is refused, not cut
    TRY.
        zabaputil_cl_util_util_context=>sys_fm_param_set( EXPORTING function    = `ZABAPUTIL_FM`
                                                               t_interface = interface( )
                                                               name        = `QNAME`
                                                               value       = `ABCDE`
                                                     CHANGING  t_param     = lt_param ).
        cl_abap_unit_assert=>fail( `no exception for a value longer than the parameter` ).
      CATCH zabaputil_cx_util_util_error INTO lx.
        cl_abap_unit_assert=>assert_char_cp( act = lx->get_text( )
                                             exp = `ZABAPUTIL_FM*ABCDE*QNAME*` ).
    ENDTRY.
    cl_abap_unit_assert=>assert_initial( lt_param ).
  ENDMETHOD.

  METHOD subrc_zero.
    DATA temp758 TYPE abap_func_excpbind_tab.
    DATA temp759 LIKE LINE OF temp758.
    CLEAR temp758.
    temp759-name = `OTHERS`.
    temp759-value = 1.
    INSERT temp759 INTO TABLE temp758.
    zabaputil_cl_util_util_context=>sys_fm_raise_subrc(
        function    = `ZABAPUTIL_FM`
        subrc       = 0
        t_exception = temp758 ).
  ENDMETHOD.

  METHOD subrc_named.
    DATA temp760 TYPE abap_func_excpbind_tab.
    DATA temp761 LIKE LINE OF temp760.
    DATA lt_exception LIKE temp760.
        DATA lx TYPE REF TO zabaputil_cx_util_util_error.
    CLEAR temp760.
    temp761-name = `INVALID_PARAMETER`.
    temp761-value = 1.
    INSERT temp761 INTO TABLE temp760.
    temp761-name = `SYSTEM_FAILED`.
    temp761-value = 2.
    INSERT temp761 INTO TABLE temp760.
    lt_exception = temp760.
    TRY.
        zabaputil_cl_util_util_context=>sys_fm_raise_subrc( function    = `ZABAPUTIL_FM`
                                                       subrc       = 2
                                                       t_exception = lt_exception ).
        cl_abap_unit_assert=>fail( `no exception for sy-subrc 2` ).
      CATCH zabaputil_cx_util_util_error INTO lx.
        cl_abap_unit_assert=>assert_char_cp( act = lx->get_text( )
                                             exp = `ZABAPUTIL_FM raised SYSTEM_FAILED*` ).
    ENDTRY.
    " a value no exception has
    TRY.
        zabaputil_cl_util_util_context=>sys_fm_raise_subrc( function    = `ZABAPUTIL_FM`
                                                       subrc       = 9
                                                       t_exception = lt_exception ).
        cl_abap_unit_assert=>fail( `no exception for sy-subrc 9` ).
      CATCH zabaputil_cx_util_util_error INTO lx.
        cl_abap_unit_assert=>assert_char_cp( act = lx->get_text( )
                                             exp = `ZABAPUTIL_FM raised OTHERS*` ).
    ENDTRY.
  ENDMETHOD.

  METHOD return_error_raises.
    DATA temp762 TYPE zabaputil_cl_util_util_context=>ty_t_msg.
    DATA temp763 LIKE LINE OF temp762.
    DATA lt_return LIKE temp762.
        DATA lx TYPE REF TO zabaputil_cx_util_util_error.
    CLEAR temp762.
    temp763-type = `S`.
    temp763-text = `saved`.
    INSERT temp763 INTO TABLE temp762.
    temp763-type = `E`.
    temp763-text = `user is locked`.
    INSERT temp763 INTO TABLE temp762.
    lt_return = temp762.
    TRY.
        zabaputil_cl_util_util_context=>sys_fm_raise_return( function = `ZABAPUTIL_FM`
                                                        t_return = lt_return ).
        cl_abap_unit_assert=>fail( `no exception for a message of type E` ).
      CATCH zabaputil_cx_util_util_error INTO lx.
        cl_abap_unit_assert=>assert_char_cp( act = lx->get_text( )
                                             exp = `ZABAPUTIL_FM:*user is locked*` ).
    ENDTRY.
  ENDMETHOD.

  METHOD return_success_passes.
    DATA temp764 TYPE zabaputil_cl_util_util_context=>ty_t_msg.
    DATA temp765 LIKE LINE OF temp764.
    DATA lt_return LIKE temp764.
    DATA temp766 TYPE zabaputil_cl_util_util_context=>ty_t_msg.
    CLEAR temp764.
    temp765-type = `S`.
    temp765-text = `saved`.
    INSERT temp765 INTO TABLE temp764.
    temp765-type = `W`.
    temp765-text = `check the value`.
    INSERT temp765 INTO TABLE temp764.
    lt_return = temp764.
    zabaputil_cl_util_util_context=>sys_fm_raise_return( function = `ZABAPUTIL_FM`
                                                    t_return = lt_return ).
    CLEAR temp766.
    zabaputil_cl_util_util_context=>sys_fm_raise_return( function = `ZABAPUTIL_FM`
                                                    t_return = temp766 ).
  ENDMETHOD.

ENDCLASS.


"! ================================================================
"! BUSINESS DOCUMENT SERVICE (BDS)
"! Without a system: how a signature and its components become the
"! document list, how one document is cut out of them, and that every
"! public method answers a missing BDS (ABAP Cloud, the runtime here)
"! with zabaputil_cx_util_util_error.
"! ================================================================
CLASS ltcl_bds DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.
    " the lines of SBDST_SIGNATURE (BAPISIGNAT) and SBDST_COMPONENTS
    " (BAPICOMPON) as far as the methods read them
    TYPES:
      BEGIN OF ty_s_signature,
        doc_count  TYPE i,
        doc_id     TYPE c LENGTH 42,
        comp_count TYPE i,
        prop_name  TYPE c LENGTH 32,
        prop_value TYPE c LENGTH 255,
      END OF ty_s_signature.
    TYPES ty_t_signature TYPE STANDARD TABLE OF ty_s_signature WITH DEFAULT KEY.
    TYPES:
      BEGIN OF ty_s_component,
        doc_count  TYPE i,
        comp_count TYPE i,
        comp_id    TYPE c LENGTH 255,
        mimetype   TYPE c LENGTH 128,
        comp_size  TYPE i,
      END OF ty_s_component.
    TYPES ty_t_component TYPE STANDARD TABLE OF ty_s_component WITH DEFAULT KEY.

    METHODS sample
      EXPORTING
        signature  TYPE ty_t_signature
        components TYPE ty_t_component.

    METHODS docs_from_signature  FOR TESTING RAISING cx_static_check.
    METHODS docs_empty           FOR TESTING RAISING cx_static_check.
    METHODS doc_rows_one         FOR TESTING RAISING cx_static_check.
    METHODS doc_rows_unknown     FOR TESTING RAISING cx_static_check.
    METHODS comp_missing         FOR TESTING RAISING cx_static_check.
    METHODS without_bds_raises   FOR TESTING RAISING cx_static_check.
    METHODS save_without_file    FOR TESTING RAISING cx_static_check.

ENDCLASS.


CLASS zabaputil_cl_util_util_context DEFINITION LOCAL FRIENDS ltcl_bds.


CLASS ltcl_bds IMPLEMENTATION.

  METHOD sample.
    " two documents: a signature image and a PDF without a MIME type
    DATA temp767 TYPE ltcl_bds=>ty_t_signature.
    DATA temp768 LIKE LINE OF temp767.
    DATA temp769 TYPE ltcl_bds=>ty_t_component.
    DATA temp770 LIKE LINE OF temp769.
    CLEAR temp767.
    temp768-doc_count = 1.
    temp768-doc_id = `DOC_A`.
    temp768-comp_count = 1.
    temp768-prop_name = `DESCRIPTION`.
    temp768-prop_value = `Signature`.
    INSERT temp768 INTO TABLE temp767.
    temp768-doc_count = 1.
    temp768-doc_id = `DOC_A`.
    temp768-comp_count = 1.
    temp768-prop_name = `BDS_DOCUMENTCLASS`.
    temp768-prop_value = `PNG`.
    INSERT temp768 INTO TABLE temp767.
    temp768-doc_count = 1.
    temp768-doc_id = `DOC_A`.
    temp768-comp_count = 1.
    temp768-prop_name = `BDS_DOCUMENTTYPE`.
    temp768-prop_value = `BDS_IMAGE`.
    INSERT temp768 INTO TABLE temp767.
    temp768-doc_count = 1.
    temp768-doc_id = `DOC_A`.
    temp768-comp_count = 1.
    temp768-prop_name = `CREATED_BY`.
    temp768-prop_value = `DEVELOPER`.
    INSERT temp768 INTO TABLE temp767.
    temp768-doc_count = 1.
    temp768-doc_id = `DOC_A`.
    temp768-comp_count = 1.
    temp768-prop_name = `CREATED_AT`.
    temp768-prop_value = `20261130101500`.
    INSERT temp768 INTO TABLE temp767.
    temp768-doc_count = 2.
    temp768-doc_id = `DOC_B`.
    temp768-comp_count = 1.
    temp768-prop_name = `DESCRIPTION`.
    temp768-prop_value = `Offer`.
    INSERT temp768 INTO TABLE temp767.
    temp768-doc_count = 2.
    temp768-doc_id = `DOC_B`.
    temp768-comp_count = 1.
    temp768-prop_name = `LAST_CHANGED_BY`.
    temp768-prop_value = `OTHER`.
    INSERT temp768 INTO TABLE temp767.
    signature = temp767.
    CLEAR temp769.
    CLEAR temp770.
    temp770-doc_count = 1.
    temp770-comp_count = 1.
    temp770-comp_id = `SIGNATURE_4711.png`.
    temp770-mimetype = `image/png`.
    temp770-comp_size = 1234.
    INSERT temp770 INTO TABLE temp769.
    CLEAR temp770.
    temp770-doc_count = 2.
    temp770-comp_count = 1.
    temp770-comp_id = `offer.pdf`.
    temp770-comp_size = 50.
    INSERT temp770 INTO TABLE temp769.
    CLEAR temp770.
    temp770-doc_count = 2.
    temp770-comp_count = 2.
    temp770-comp_id = `offer_part2.pdf`.
    temp770-comp_size = 25.
    INSERT temp770 INTO TABLE temp769.
    components = temp769.
  ENDMETHOD.

  METHOD docs_from_signature.
    DATA lt_signature TYPE ltcl_bds=>ty_t_signature.
    DATA lt_components TYPE ltcl_bds=>ty_t_component.
    DATA lt_doc TYPE zabaputil_cl_util_util_context=>ty_t_bds.
    DATA ls_a LIKE LINE OF lt_doc.
    FIELD-SYMBOLS <temp166> LIKE LINE OF lt_doc.
    DATA temp167 LIKE sy-tabix.
    DATA ls_b LIKE LINE OF lt_doc.
    FIELD-SYMBOLS <temp168> LIKE LINE OF lt_doc.
    DATA temp169 LIKE sy-tabix.
    sample( IMPORTING signature  = lt_signature
                      components = lt_components ).

    lt_doc = zabaputil_cl_util_util_context=>bds_docs( signature  = lt_signature
                                                        components = lt_components ).

    cl_abap_unit_assert=>assert_equals( exp = 2
                                        act = lines( lt_doc ) ).
    temp167 = sy-tabix.
    READ TABLE lt_doc INDEX 1 ASSIGNING <temp166>.
    sy-tabix = temp167.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    ls_a = <temp166>.
    cl_abap_unit_assert=>assert_equals( exp = `DOC_A`
                                        act = ls_a-doc_id ).
    cl_abap_unit_assert=>assert_equals( exp = `SIGNATURE_4711.png`
                                        act = ls_a-file_name ).
    cl_abap_unit_assert=>assert_equals( exp = `PNG`
                                        act = ls_a-file_ext ).
    cl_abap_unit_assert=>assert_equals( exp = `image/png`
                                        act = ls_a-mime_type ).
    cl_abap_unit_assert=>assert_equals( exp = `Signature`
                                        act = ls_a-description ).
    cl_abap_unit_assert=>assert_equals( exp = `PNG`
                                        act = ls_a-doc_class ).
    cl_abap_unit_assert=>assert_equals( exp = `BDS_IMAGE`
                                        act = ls_a-doc_type ).
    cl_abap_unit_assert=>assert_equals( exp = 1234
                                        act = ls_a-size ).
    cl_abap_unit_assert=>assert_equals( exp = `DEVELOPER`
                                        act = ls_a-created_by ).
    cl_abap_unit_assert=>assert_equals( exp = `20261130101500`
                                        act = ls_a-created_at ).

    " two components: the first one names the document, the sizes add up,
    " the MIME type comes from the extension
    temp169 = sy-tabix.
    READ TABLE lt_doc INDEX 2 ASSIGNING <temp168>.
    sy-tabix = temp169.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    ls_b = <temp168>.
    cl_abap_unit_assert=>assert_equals( exp = `offer.pdf`
                                        act = ls_b-file_name ).
    cl_abap_unit_assert=>assert_equals( exp = 75
                                        act = ls_b-size ).
    cl_abap_unit_assert=>assert_equals( exp = `application/pdf`
                                        act = ls_b-mime_type ).
    cl_abap_unit_assert=>assert_equals( exp = `OTHER`
                                        act = ls_b-changed_by ).
  ENDMETHOD.

  METHOD docs_empty.
    DATA lt_signature  TYPE ty_t_signature.
    DATA lt_components TYPE ty_t_component.
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>bds_docs( signature  = lt_signature
                                                                              components = lt_components ) ).
  ENDMETHOD.

  METHOD doc_rows_one.
    DATA lv_found TYPE abap_bool.
    DATA lt_signature TYPE ltcl_bds=>ty_t_signature.
    DATA lt_components TYPE ltcl_bds=>ty_t_component.
    DATA ls_signature LIKE LINE OF lt_signature.
      DATA temp771 TYPE string.
    DATA ls_component LIKE LINE OF lt_components.
    DATA temp772 TYPE string.
    FIELD-SYMBOLS <temp170> LIKE LINE OF lt_components.
    DATA temp171 LIKE sy-tabix.
    sample( IMPORTING signature  = lt_signature
                      components = lt_components ).

    " the second document, numbered as the only one
    zabaputil_cl_util_util_context=>bds_doc_rows( EXPORTING doc_id     = ` DOC_B `
                                             IMPORTING found      = lv_found
                                             CHANGING  signature  = lt_signature
                                                       components = lt_components ).

    cl_abap_unit_assert=>assert_equals( exp = abap_true
                                        act = lv_found ).
    cl_abap_unit_assert=>assert_equals( exp = 2
                                        act = lines( lt_signature ) ).
    cl_abap_unit_assert=>assert_equals( exp = 2
                                        act = lines( lt_components ) ).
    LOOP AT lt_signature INTO ls_signature.
      cl_abap_unit_assert=>assert_equals( exp = 1
                                          act = ls_signature-doc_count ).
      temp771 = ls_signature-doc_id.
      cl_abap_unit_assert=>assert_equals( exp = `DOC_B`
                                          act = temp771 ).
    ENDLOOP.
    LOOP AT lt_components INTO ls_component.
      cl_abap_unit_assert=>assert_equals( exp = 1
                                          act = ls_component-doc_count ).
    ENDLOOP.
    temp171 = sy-tabix.
    READ TABLE lt_components INDEX 1 ASSIGNING <temp170>.
    sy-tabix = temp171.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    temp772 = <temp170>-comp_id.
    cl_abap_unit_assert=>assert_equals( exp = `offer.pdf`
                                        act = temp772 ).
  ENDMETHOD.

  METHOD doc_rows_unknown.
    DATA lv_found TYPE abap_bool.
    DATA lt_signature TYPE ltcl_bds=>ty_t_signature.
    DATA lt_components TYPE ltcl_bds=>ty_t_component.
    sample( IMPORTING signature  = lt_signature
                      components = lt_components ).

    " a doc_id of another object, or none: nothing found, nothing cut
    zabaputil_cl_util_util_context=>bds_doc_rows( EXPORTING doc_id     = `DOC_OF_SOMEBODY_ELSE`
                                             IMPORTING found      = lv_found
                                             CHANGING  signature  = lt_signature
                                                       components = lt_components ).
    cl_abap_unit_assert=>assert_equals( exp = abap_false
                                        act = lv_found ).
    cl_abap_unit_assert=>assert_equals( exp = 7
                                        act = lines( lt_signature ) ).

    zabaputil_cl_util_util_context=>bds_doc_rows( EXPORTING doc_id     = ``
                                             IMPORTING found      = lv_found
                                             CHANGING  signature  = lt_signature
                                                       components = lt_components ).
    cl_abap_unit_assert=>assert_equals( exp = abap_false
                                        act = lv_found ).
    cl_abap_unit_assert=>assert_equals( exp = 3
                                        act = lines( lt_components ) ).
  ENDMETHOD.

  METHOD comp_missing.
    DATA temp773 TYPE ty_s_component.
    DATA ls_component LIKE temp773.
    CLEAR temp773.
    temp773-comp_id = ` a.png `.
    temp773-comp_size = 7.
    ls_component = temp773.
    cl_abap_unit_assert=>assert_equals( exp = `a.png`
                                        act = zabaputil_cl_util_util_context=>bds_comp( line = ls_component
                                                                                   name = `COMP_ID` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `7`
                                        act = zabaputil_cl_util_util_context=>bds_comp( line = ls_component
                                                                                   name = `COMP_SIZE` ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>bds_comp( line = ls_component
                                                                              name = `NO_SUCH_FIELD` ) ).
  ENDMETHOD.

  METHOD without_bds_raises.
        DATA lx TYPE REF TO zabaputil_cx_util_util_error.
    " no CL_BDS_DOCUMENT_SET here (ABAP Cloud or this runtime): every method
    " raises the one exception - never a dump, never an empty answer that
    " reads as "no documents"
    TRY.
        zabaputil_cl_util_util_context=>bds_list( classname  = `ZMY_SIGNATURES`
                                             object_key = `4711` ).
        cl_abap_unit_assert=>fail( `bds_list without BDS must raise` ).
      CATCH zabaputil_cx_util_util_error INTO lx.
        cl_abap_unit_assert=>assert_not_initial( lx->get_text( ) ).
    ENDTRY.
    TRY.
        zabaputil_cl_util_util_context=>bds_read( classname  = `ZMY_SIGNATURES`
                                             object_key = `4711`
                                             doc_id     = `DOC_A` ).
        cl_abap_unit_assert=>fail( `bds_read without BDS must raise` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
    TRY.
        zabaputil_cl_util_util_context=>bds_delete( classname  = `ZMY_SIGNATURES`
                                               object_key = `4711`
                                               doc_id     = `DOC_A` ).
        cl_abap_unit_assert=>fail( `bds_delete without BDS must raise` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
    TRY.
        zabaputil_cl_util_util_context=>bds_list_classes( ).
        cl_abap_unit_assert=>fail( `bds_list_classes without BDS must raise` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
    TRY.
        zabaputil_cl_util_util_context=>bds_list_keys( `ZMY_SIGNATURES` ).
        cl_abap_unit_assert=>fail( `bds_list_keys without BDS must raise` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
  ENDMETHOD.

  METHOD save_without_file.
        DATA temp774 TYPE xstring.
        DATA temp775 TYPE xstring.
    TRY.
        temp774 = `00`.
        zabaputil_cl_util_util_context=>bds_save( classname  = `ZMY_SIGNATURES`
                                             object_key = `4711`
                                             file_name  = `  `
                                             content    = temp774 ).
        cl_abap_unit_assert=>fail( `bds_save without a file name must raise` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
    TRY.
        temp775 = `00`.
        zabaputil_cl_util_util_context=>bds_save( classname  = `ZMY_SIGNATURES`
                                             object_key = `4711`
                                             file_name  = `signature.png`
                                             content    = temp775 ).
        cl_abap_unit_assert=>fail( `bds_save without BDS must raise` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
  ENDMETHOD.

ENDCLASS.

" the report runtime helpers, synced back from abap-cloud-gui (2026-11) with their tests
CLASS ltcl_report_attri DEFINITION FINAL CREATE PUBLIC.

  PUBLIC SECTION.
    DATA mv_text  TYPE string.
    TYPES temp42_3ea4044d0f TYPE RANGE OF i.
DATA mt_range TYPE temp42_3ea4044d0f.

ENDCLASS.


CLASS ltcl_report_ops DEFINITION FINAL FOR TESTING
  DURATION SHORT
  RISK LEVEL HARMLESS.

  PRIVATE SECTION.
    TYPES ty_t_range_i TYPE RANGE OF i.

    METHODS range_alpha_in FOR TESTING.

    METHODS range_empty_selects_all FOR TESTING.
    METHODS range_include_eq FOR TESTING.
    METHODS range_include_bt FOR TESTING.
    METHODS range_exclude FOR TESTING.
    METHODS range_only_exclude FOR TESTING.
    METHODS range_pattern FOR TESTING.
    METHODS range_to_text FOR TESTING.
    METHODS range_to_text_more_lines FOR TESTING.
    METHODS conv_to_text FOR TESTING.
    METHODS base64_round_trip FOR TESTING.
    METHODS escape_xml FOR TESTING.
    METHODS url_unescape_x FOR TESTING.
    METHODS mimetype_by_name FOR TESTING.
    METHODS check_boolean FOR TESTING.
    METHODS t_comp FOR TESTING.
    METHODS attri_name_by_ref FOR TESTING.
    METHODS fixed_values FOR TESTING.
    METHODS fixed_values_of_range FOR TESTING.
    METHODS no_value_help FOR TESTING.
    METHODS value_check_fixed_values FOR TESTING.
    METHODS dtel_name_and_docu FOR TESTING.
    METHODS binding_date_time FOR TESTING.
    METHODS binding_numbers FOR TESTING.
    METHODS binding_currency_unit FOR TESTING.
    METHODS binding_plain FOR TESTING.
    METHODS binding_comp FOR TESTING.
    METHODS like_of_a_pattern FOR TESTING.

ENDCLASS.


CLASS ltcl_report_attri IMPLEMENTATION.
ENDCLASS.


CLASS ltcl_report_ops IMPLEMENTATION.

  METHOD like_of_a_pattern.

    " the wildcards of SAP GUI as those of LIKE, LIKE's own escaped
    cl_abap_unit_assert=>assert_equals(
        exp = `KUNNR LIKE '47%' ESCAPE '#'`
        act = zabaputil_cl_util_util_context=>sql_like( column  = `kunnr`
                                                pattern = `47*` ) ).
    cl_abap_unit_assert=>assert_equals(
        exp = `NAME LIKE 'A#_B_#%''%' ESCAPE '#'`
        act = zabaputil_cl_util_util_context=>sql_like( column  = `NAME`
                                                pattern = `A_B+%'*` ) ).
    " no wildcard - no restriction
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>sql_like( column  = `KUNNR`
                                                                           pattern = `4711` ) ).

  ENDMETHOD.

  METHOD range_alpha_in.

    DATA temp776 TYPE zabaputil_cl_util_util_context=>ty_t_range.
    DATA temp777 LIKE LINE OF temp776.
    DATA lt_range TYPE zabaputil_cl_util_util_context=>ty_t_range.
    FIELD-SYMBOLS <temp778> LIKE LINE OF lt_range.
    DATA temp779 LIKE sy-tabix.
    FIELD-SYMBOLS <temp780> LIKE LINE OF lt_range.
    DATA temp781 LIKE sy-tabix.
    FIELD-SYMBOLS <temp782> LIKE LINE OF lt_range.
    DATA temp783 LIKE sy-tabix.
    FIELD-SYMBOLS <temp784> LIKE LINE OF lt_range.
    DATA temp785 LIKE sy-tabix.
    FIELD-SYMBOLS <temp786> LIKE LINE OF lt_range.
    DATA temp787 LIKE sy-tabix.
    CLEAR temp776.
    CLEAR temp777.
    temp777-sign = `I`.
    temp777-option = `EQ`.
    temp777-low = `4711`.
    INSERT temp777 INTO TABLE temp776.
    CLEAR temp777.
    temp777-sign = `I`.
    temp777-option = `BT`.
    temp777-low = `1`.
    temp777-high = `99`.
    INSERT temp777 INTO TABLE temp776.
    CLEAR temp777.
    temp777-sign = `I`.
    temp777-option = `CP`.
    temp777-low = `47*`.
    INSERT temp777 INTO TABLE temp776.
    CLEAR temp777.
    temp777-sign = `E`.
    temp777-option = `EQ`.
    temp777-low = `MAT-1`.
    INSERT temp777 INTO TABLE temp776.
    lt_range = zabaputil_cl_util_util_context=>range_alpha_in(
        temp776 ).

    temp779 = sy-tabix.
    READ TABLE lt_range INDEX 1 ASSIGNING <temp778>.
    sy-tabix = temp779.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `0000004711`
                                        act = <temp778>-low ).
    temp781 = sy-tabix.
    READ TABLE lt_range INDEX 2 ASSIGNING <temp780>.
    sy-tabix = temp781.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `0000000099`
                                        act = <temp780>-high ).
    temp783 = sy-tabix.
    READ TABLE lt_range INDEX 3 ASSIGNING <temp782>.
    sy-tabix = temp783.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `47*`
                                        act = <temp782>-low ).
    temp785 = sy-tabix.
    READ TABLE lt_range INDEX 4 ASSIGNING <temp784>.
    sy-tabix = temp785.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `MAT-1`
                                        act = <temp784>-low ).
    temp787 = sy-tabix.
    READ TABLE lt_range INDEX 1 ASSIGNING <temp786>.
    sy-tabix = temp787.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_initial( <temp786>-high ).

  ENDMETHOD.

  METHOD range_empty_selects_all.

    DATA lt_range TYPE ty_t_range_i.

    cl_abap_unit_assert=>assert_equals( exp = abap_true
                                        act = zabaputil_cl_util_util_context=>range_check( val   = 5
                                                                                  range = lt_range ) ).

  ENDMETHOD.

  METHOD range_include_eq.

    DATA temp788 TYPE ty_t_range_i.
    DATA temp789 LIKE LINE OF temp788.
    DATA lt_range LIKE temp788.
    CLEAR temp788.
    temp789-sign = `I`.
    temp789-option = `EQ`.
    temp789-low = 5.
    INSERT temp789 INTO TABLE temp788.
    lt_range = temp788.

    cl_abap_unit_assert=>assert_equals( exp = abap_true
                                        act = zabaputil_cl_util_util_context=>range_check( val   = 5
                                                                                  range = lt_range ) ).
    cl_abap_unit_assert=>assert_equals( exp = abap_false
                                        act = zabaputil_cl_util_util_context=>range_check( val   = 6
                                                                                  range = lt_range ) ).

  ENDMETHOD.

  METHOD range_include_bt.

    DATA temp790 TYPE ty_t_range_i.
    DATA temp791 LIKE LINE OF temp790.
    DATA lt_range LIKE temp790.
    CLEAR temp790.
    temp791-sign = `I`.
    temp791-option = `BT`.
    temp791-low = 10.
    temp791-high = 20.
    INSERT temp791 INTO TABLE temp790.
    lt_range = temp790.

    cl_abap_unit_assert=>assert_equals( exp = abap_true
                                        act = zabaputil_cl_util_util_context=>range_check( val   = 10
                                                                                  range = lt_range ) ).
    cl_abap_unit_assert=>assert_equals( exp = abap_true
                                        act = zabaputil_cl_util_util_context=>range_check( val   = 20
                                                                                  range = lt_range ) ).
    cl_abap_unit_assert=>assert_equals( exp = abap_false
                                        act = zabaputil_cl_util_util_context=>range_check( val   = 21
                                                                                  range = lt_range ) ).

  ENDMETHOD.

  METHOD range_exclude.

    DATA temp792 TYPE ty_t_range_i.
    DATA temp793 LIKE LINE OF temp792.
    DATA lt_range LIKE temp792.
    CLEAR temp792.
    CLEAR temp793.
    temp793-sign = `I`.
    temp793-option = `BT`.
    temp793-low = 10.
    temp793-high = 20.
    INSERT temp793 INTO TABLE temp792.
    CLEAR temp793.
    temp793-sign = `E`.
    temp793-option = `EQ`.
    temp793-low = 15.
    INSERT temp793 INTO TABLE temp792.
    lt_range = temp792.

    cl_abap_unit_assert=>assert_equals( exp = abap_true
                                        act = zabaputil_cl_util_util_context=>range_check( val   = 14
                                                                                  range = lt_range ) ).
    cl_abap_unit_assert=>assert_equals( exp = abap_false
                                        act = zabaputil_cl_util_util_context=>range_check( val   = 15
                                                                                  range = lt_range ) ).

  ENDMETHOD.

  METHOD range_only_exclude.

    DATA temp794 TYPE ty_t_range_i.
    DATA temp795 LIKE LINE OF temp794.
    DATA lt_range LIKE temp794.
    CLEAR temp794.
    temp795-sign = `E`.
    temp795-option = `GT`.
    temp795-low = 100.
    INSERT temp795 INTO TABLE temp794.
    lt_range = temp794.

    cl_abap_unit_assert=>assert_equals( exp = abap_true
                                        act = zabaputil_cl_util_util_context=>range_check( val   = 50
                                                                                  range = lt_range ) ).
    cl_abap_unit_assert=>assert_equals( exp = abap_false
                                        act = zabaputil_cl_util_util_context=>range_check( val   = 150
                                                                                  range = lt_range ) ).

  ENDMETHOD.

  METHOD range_pattern.

    TYPES ty_t_range_c TYPE RANGE OF string.
    DATA temp796 TYPE ty_t_range_c.
    DATA temp797 LIKE LINE OF temp796.
    DATA lt_range LIKE temp796.
    CLEAR temp796.
    temp797-sign = `I`.
    temp797-option = `CP`.
    temp797-low = `L*`.
    INSERT temp797 INTO TABLE temp796.
    lt_range = temp796.

    cl_abap_unit_assert=>assert_equals( exp = abap_true
                                        act = zabaputil_cl_util_util_context=>range_check( val   = `LH`
                                                                                  range = lt_range ) ).
    cl_abap_unit_assert=>assert_equals( exp = abap_false
                                        act = zabaputil_cl_util_util_context=>range_check( val   = `AA`
                                                                                  range = lt_range ) ).

  ENDMETHOD.

  METHOD range_to_text.

    DATA temp798 TYPE ty_t_range_i.
    DATA temp799 LIKE LINE OF temp798.
    DATA lt_range LIKE temp798.
    CLEAR temp798.
    CLEAR temp799.
    temp799-sign = `I`.
    temp799-option = `EQ`.
    temp799-low = 5.
    INSERT temp799 INTO TABLE temp798.
    CLEAR temp799.
    temp799-sign = `I`.
    temp799-option = `BT`.
    temp799-low = 10.
    temp799-high = 20.
    INSERT temp799 INTO TABLE temp798.
    CLEAR temp799.
    temp799-sign = `E`.
    temp799-option = `EQ`.
    temp799-low = 15.
    INSERT temp799 INTO TABLE temp798.
    lt_range = temp798.

    cl_abap_unit_assert=>assert_equals( exp = `5; 10...20; !15`
                                        act = zabaputil_cl_util_util_context=>range_to_text( lt_range ) ).

  ENDMETHOD.

  METHOD range_to_text_more_lines.

    DATA temp800 TYPE ty_t_range_i.
    DATA temp801 LIKE LINE OF temp800.
    DATA lt_range LIKE temp800.
    CLEAR temp800.
    temp801-sign = `I`.
    temp801-option = `EQ`.
    temp801-low = 1.
    INSERT temp801 INTO TABLE temp800.
    temp801-sign = `I`.
    temp801-option = `EQ`.
    temp801-low = 2.
    INSERT temp801 INTO TABLE temp800.
    temp801-sign = `I`.
    temp801-option = `EQ`.
    temp801-low = 3.
    INSERT temp801 INTO TABLE temp800.
    temp801-sign = `I`.
    temp801-option = `EQ`.
    temp801-low = 4.
    INSERT temp801 INTO TABLE temp800.
    temp801-sign = `I`.
    temp801-option = `EQ`.
    temp801-low = 5.
    INSERT temp801 INTO TABLE temp800.
    lt_range = temp800.

    cl_abap_unit_assert=>assert_equals( exp = `1; 2; 3 (+2)`
                                        act = zabaputil_cl_util_util_context=>range_to_text( lt_range ) ).

  ENDMETHOD.

  METHOD conv_to_text.

    DATA lv_date TYPE d.

    cl_abap_unit_assert=>assert_equals( exp = `text`
                                        act = zabaputil_cl_util_util_context=>conv_to_text( `text` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `42`
                                        act = zabaputil_cl_util_util_context=>conv_to_text( 42 ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>conv_to_text( lv_date ) ).

  ENDMETHOD.

  METHOD base64_round_trip.

    " one, two and three bytes of the last group - the padding of each
    DATA temp802 TYPE xstring.
    DATA lv_x LIKE temp802.
      DATA lv_part TYPE xstring.
      DATA lv_b64 TYPE string.
    temp802 = `48656C6C6F2C20E282AC21`.
    lv_x = temp802.
    DO 3 TIMES.
      lv_part = lv_x(sy-index).
      lv_b64 = zabaputil_cl_util_util_context=>conv_encode_x_base64( lv_part ).
      cl_abap_unit_assert=>assert_equals( exp = lv_part
                                          act = zabaputil_cl_util_util_context=>conv_decode_x_base64( lv_b64 ) ).
    ENDDO.
    cl_abap_unit_assert=>assert_equals( exp = `SGVsbG8sIOKCrCE=`
                                        act = zabaputil_cl_util_util_context=>conv_encode_x_base64( lv_x ) ).
    cl_abap_unit_assert=>assert_equals( exp = lv_x
                                        act = zabaputil_cl_util_util_context=>conv_decode_x_base64( `SGVsbG8sIOKCrCE=` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `Hello, €!`
                                        act = zabaputil_cl_util_util_context=>conv_get_string_by_xstring(
                                                  zabaputil_cl_util_util_context=>conv_decode_x_base64( `SGVsbG8s` && |\n| && `IOKCrCE=` ) ) ).

  ENDMETHOD.

  METHOD escape_xml.
    DATA temp803 TYPE xstring.

    cl_abap_unit_assert=>assert_equals( exp = `plain text`
                                        act = zabaputil_cl_util_util_context=>c_escape_xml( `plain text` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `a &amp; b &lt;c&gt; &quot;d&quot;`
                                        act = zabaputil_cl_util_util_context=>c_escape_xml( `a & b <c> "d"` ) ).
    " A, form feed, B, tab, C, line feed: the form feed is no character of
    " XML 1.0 and goes, tab and line feed are character references
    temp803 = `410C4209430A`.
    cl_abap_unit_assert=>assert_equals( exp = `AB&#x9;C&#xA;`
                                        act = zabaputil_cl_util_util_context=>c_escape_xml(
                                                  zabaputil_cl_util_util_context=>conv_get_string_by_xstring( temp803 ) ) ).

  ENDMETHOD.

  METHOD url_unescape_x.

    " %XX a byte, a + stays, the rest UTF-8
    DATA temp804 TYPE xstring.
    DATA temp805 TYPE xstring.
    temp804 = `6120622B63E282AC`.
    cl_abap_unit_assert=>assert_equals( exp = temp804
                                        act = zabaputil_cl_util_util_context=>url_unescape_x( `a%20b+c%e2%82%AC` ) ).
    " no escape without two hex digits
    temp805 = `255A5A2534`.
    cl_abap_unit_assert=>assert_equals( exp = temp805
                                        act = zabaputil_cl_util_util_context=>url_unescape_x( `%ZZ%4` ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>url_unescape_x( `` ) ).

  ENDMETHOD.

  METHOD mimetype_by_name.

    cl_abap_unit_assert=>assert_equals( exp = `application/vnd.openxmlformats-officedocument.spreadsheetml.sheet`
                                        act = zabaputil_cl_util_util_context=>file_get_mimetype( `Report.XLSX` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `text/plain`
                                        act = zabaputil_cl_util_util_context=>file_get_mimetype( ` notes.txt ` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `application/octet-stream`
                                        act = zabaputil_cl_util_util_context=>file_get_mimetype( `archive.tar.gz` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `application/octet-stream`
                                        act = zabaputil_cl_util_util_context=>file_get_mimetype( `` ) ).

  ENDMETHOD.

  METHOD check_boolean.

    DATA lv_flag TYPE abap_bool.
    DATA lv_text TYPE string.

    cl_abap_unit_assert=>assert_equals( exp = abap_true
                                        act = zabaputil_cl_util_util_context=>rtti_check_boolean( lv_flag ) ).
    cl_abap_unit_assert=>assert_equals( exp = abap_false
                                        act = zabaputil_cl_util_util_context=>rtti_check_boolean( lv_text ) ).

  ENDMETHOD.

  METHOD t_comp.

    TYPES:
      BEGIN OF ty_s_row,
        id   TYPE i,
        name TYPE string,
      END OF ty_s_row.
    TYPES temp43 TYPE STANDARD TABLE OF ty_s_row WITH DEFAULT KEY.
DATA lt_row TYPE temp43.

    DATA lt_comp TYPE zabaputil_cl_util_util_context=>ty_t_comp.
    FIELD-SYMBOLS <temp806> LIKE LINE OF lt_comp.
    DATA temp807 LIKE sy-tabix.
    FIELD-SYMBOLS <temp808> LIKE LINE OF lt_comp.
    DATA temp809 LIKE sy-tabix.
    lt_comp = zabaputil_cl_util_util_context=>rtti_get_t_comp( lt_row ).

    cl_abap_unit_assert=>assert_equals( exp = 2
                                        act = lines( lt_comp ) ).
    temp807 = sy-tabix.
    READ TABLE lt_comp INDEX 1 ASSIGNING <temp806>.
    sy-tabix = temp807.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `ID`
                                        act = <temp806>-name ).
    temp809 = sy-tabix.
    READ TABLE lt_comp INDEX 2 ASSIGNING <temp808>.
    sy-tabix = temp809.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `NAME`
                                        act = <temp808>-label ).

  ENDMETHOD.

  METHOD attri_name_by_ref.

    DATA lo_app TYPE REF TO ltcl_report_attri.
    DATA lv_copy LIKE lo_app->mv_text.
    CREATE OBJECT lo_app TYPE ltcl_report_attri.
    lv_copy = lo_app->mv_text.

    cl_abap_unit_assert=>assert_equals( exp = `MV_TEXT`
                                        act = zabaputil_cl_util_util_context=>attri_name_by_ref( app = lo_app
                                                                                        val = lo_app->mv_text ) ).
    cl_abap_unit_assert=>assert_equals( exp = `MT_RANGE`
                                        act = zabaputil_cl_util_util_context=>attri_name_by_ref( app = lo_app
                                                                                        val = lo_app->mt_range ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>attri_name_by_ref( app = lo_app
                                                                                   val = lv_copy ) ).

  ENDMETHOD.

  METHOD fixed_values.

    DATA lv_flag TYPE xsdboolean.

    DATA lt_fix TYPE zabaputil_cl_util_util_context=>ty_t_fix_value.
    DATA temp46 TYPE xsdboolean.
    DATA temp29 LIKE sy-subrc.
    lt_fix = zabaputil_cl_util_util_context=>rtti_get_fixed_values( cl_abap_typedescr=>describe_by_data( lv_flag ) ).

    cl_abap_unit_assert=>assert_equals( exp = 2
                                        act = lines( lt_fix ) ).
    READ TABLE lt_fix WITH KEY low = `X` TRANSPORTING NO FIELDS.
    temp29 = sy-subrc.
    temp46 = boolc( temp29 = 0 ).
    cl_abap_unit_assert=>assert_true( temp46 ).

  ENDMETHOD.

  METHOD fixed_values_of_range.

    TYPES temp44 TYPE RANGE OF xsdboolean.
DATA lt_range TYPE temp44.

    DATA lo_descr TYPE REF TO cl_abap_typedescr.
    lo_descr = zabaputil_cl_util_util_context=>rtti_get_value_descr( lt_range ).

    cl_abap_unit_assert=>assert_equals( exp = cl_abap_typedescr=>kind_elem
                                        act = lo_descr->kind ).
    cl_abap_unit_assert=>assert_equals( exp = abap_true
                                        act = zabaputil_cl_util_util_context=>rtti_check_value_help( lo_descr ) ).

  ENDMETHOD.

  METHOD no_value_help.

    DATA lv_text TYPE string.
    DATA lv_char TYPE c LENGTH 10.

    cl_abap_unit_assert=>assert_equals( exp = abap_false
                                        act = zabaputil_cl_util_util_context=>rtti_check_value_help( cl_abap_typedescr=>describe_by_data( lv_text ) ) ).
    cl_abap_unit_assert=>assert_equals( exp = abap_false
                                        act = zabaputil_cl_util_util_context=>rtti_check_value_help( cl_abap_typedescr=>describe_by_data( lv_char ) ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>rtti_get_value_table( cl_abap_typedescr=>describe_by_data( lv_char ) ) ).

  ENDMETHOD.

  METHOD value_check_fixed_values.

    DATA lv_flag  TYPE xsdboolean.
    DATA lv_plain TYPE c LENGTH 1.

    lv_flag = `Q`.
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>value_check( lv_flag ) ).
    lv_flag = `X`.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>value_check( lv_flag ) ).
    " nothing to check against - and an initial value is no error
    lv_plain = `Q`.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>value_check( lv_plain ) ).
    CLEAR lv_flag.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>value_check( lv_flag ) ).

  ENDMETHOD.

  METHOD dtel_name_and_docu.

    DATA lv_carrid TYPE land1.
    TYPES temp45 TYPE RANGE OF land1.
DATA lt_range  TYPE temp45.
    DATA lv_local  TYPE c LENGTH 3.

    cl_abap_unit_assert=>assert_equals( act = zabaputil_cl_util_util_context=>rtti_get_dtel_name( lv_carrid )
                                        exp = `LAND1` ).
    cl_abap_unit_assert=>assert_equals( act = zabaputil_cl_util_util_context=>rtti_get_dtel_name( lt_range )
                                        exp = `LAND1` ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>rtti_get_dtel_name( lv_local ) ).
    " a data element with documentation has paragraphs, one without none
    IF zabaputil_cl_util_util_context=>dtel_docu_check( `LAND1` ) = abap_true.
      cl_abap_unit_assert=>assert_not_initial( zabaputil_cl_util_util_context=>dtel_docu_read( `LAND1` ) ).
    ENDIF.
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>dtel_docu_check( `ZZ_NO_SUCH_DTEL_42` ) ).

  ENDMETHOD.

  METHOD binding_date_time.

    DATA lv_date TYPE d.
    DATA lv_time TYPE t.

    cl_abap_unit_assert=>assert_equals(
        exp = `{path: '/DATE', type: 'DateType', formatOptions: {source: {pattern: 'yyyy-MM-dd'}}}`
        act = zabaputil_cl_util_util_context=>ui5_binding_typed( path = `/DATE`
                                                        val  = lv_date ) ).
    cl_abap_unit_assert=>assert_equals(
        exp = `{path: 'TIME', type: 'TimeType', formatOptions: {source: {pattern: 'HH:mm:ss'}}}`
        act = zabaputil_cl_util_util_context=>ui5_binding_typed( path = `TIME`
                                                        val  = lv_time ) ).

  ENDMETHOD.

  METHOD binding_numbers.

    DATA lv_int    TYPE i.
    DATA lv_packed TYPE p LENGTH 10 DECIMALS 3.
    DATA lv_float  TYPE f.

    cl_abap_unit_assert=>assert_equals(
        exp = `{path: 'N', type: 'IntType', formatOptions: {groupingEnabled: true}}`
        act = zabaputil_cl_util_util_context=>ui5_binding_typed( path = `N`
                                                        val  = lv_int ) ).
    cl_abap_unit_assert=>assert_equals(
        exp = `{path: 'P', type: 'FloatType', formatOptions: {minFractionDigits: 3, maxFractionDigits: 3, groupingEnabled: true}}`
        act = zabaputil_cl_util_util_context=>ui5_binding_typed( path = `P`
                                                        val  = lv_packed ) ).
    cl_abap_unit_assert=>assert_equals(
        exp = `{path: 'F', type: 'FloatType', formatOptions: {groupingEnabled: true}}`
        act = zabaputil_cl_util_util_context=>ui5_binding_typed( path = `F`
                                                        val  = lv_float ) ).

  ENDMETHOD.

  METHOD binding_currency_unit.

    DATA lv_amount TYPE p LENGTH 10 DECIMALS 2.

    cl_abap_unit_assert=>assert_equals(
        exp = `{parts: [{path: 'PRICE'}, {path: 'CURRENCY'}], type: 'CurrType', formatOptions: {showMeasure: false}}`
        act = zabaputil_cl_util_util_context=>ui5_binding_typed( path          = `PRICE`
                                                        val           = lv_amount
                                                        currency_path = `CURRENCY` ) ).
    cl_abap_unit_assert=>assert_equals(
        exp = `{parts: [{path: 'MENGE'}, {path: 'MEINS'}], type: 'UnitType', formatOptions: {showMeasure: false}}`
        act = zabaputil_cl_util_util_context=>ui5_binding_typed( path      = `MENGE`
                                                        val       = lv_amount
                                                        unit_path = `MEINS` ) ).

  ENDMETHOD.

  METHOD binding_plain.

    DATA lv_text TYPE string.
    DATA lv_char TYPE c LENGTH 10.
    DATA lv_flag TYPE abap_bool.

    cl_abap_unit_assert=>assert_equals( exp = `{TEXT}`
                                        act = zabaputil_cl_util_util_context=>ui5_binding_typed( path = `TEXT`
                                                                                        val  = lv_text ) ).
    cl_abap_unit_assert=>assert_equals( exp = `{/CHAR}`
                                        act = zabaputil_cl_util_util_context=>ui5_binding_typed( path = `/CHAR`
                                                                                        val  = lv_char ) ).
    cl_abap_unit_assert=>assert_equals( exp = `{FLAG}`
                                        act = zabaputil_cl_util_util_context=>ui5_binding_typed( path = `FLAG`
                                                                                        val  = lv_flag ) ).
    cl_abap_unit_assert=>assert_char_cp( exp = `*CurrType: 'sap/ui/model/type/Currency'*`
                                         act = zabaputil_cl_util_util_context=>ui5_get_type_require( ) ).

  ENDMETHOD.

  METHOD binding_comp.

    TYPES:
      BEGIN OF ty_s_row,
        fldate TYPE d,
        price  TYPE p LENGTH 8 DECIMALS 2,
        text   TYPE string,
      END OF ty_s_row.
    DATA ls_row TYPE ty_s_row.

    cl_abap_unit_assert=>assert_equals(
        exp = `{path: 'FLDATE', type: 'DateType', formatOptions: {source: {pattern: 'yyyy-MM-dd'}}}`
        act = zabaputil_cl_util_util_context=>ui5_binding_typed_comp( struc = ls_row
                                                             comp  = `fldate` ) ).
    " a local type has no DDIC reference field - the amount is a number
    cl_abap_unit_assert=>assert_equals(
        exp = `{path: 'PRICE', type: 'FloatType', formatOptions: {minFractionDigits: 2, maxFractionDigits: 2, groupingEnabled: true}}`
        act = zabaputil_cl_util_util_context=>ui5_binding_typed_comp( struc = ls_row
                                                             comp  = `PRICE` ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>rtti_get_ref_field( struc = ls_row
                                                                                   comp  = `PRICE` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `{TEXT}`
                                        act = zabaputil_cl_util_util_context=>ui5_binding_typed_comp( struc = ls_row
                                                                                             comp  = `TEXT` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `{MISSING}`
                                        act = zabaputil_cl_util_util_context=>ui5_binding_typed_comp( struc = ls_row
                                                                                             comp  = `MISSING` ) ).

  ENDMETHOD.

ENDCLASS.


CLASS ltcl_input_checks DEFINITION FINAL FOR TESTING
  RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.
    METHODS number_text_plain        FOR TESTING.
    METHODS number_text_separators   FOR TESTING.
    METHODS number_text_no_number    FOR TESTING.
    METHODS number_text_as_converted FOR TESTING.
    METHODS user_date_pattern        FOR TESTING.

ENDCLASS.


CLASS ltcl_input_checks IMPLEMENTATION.

  METHOD number_text_plain.

    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_is_number_text( `42` ) ).
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_is_number_text( `-7` ) ).
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_is_number_text( `123-` ) ).
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_is_number_text( `  3,14  ` ) ).
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_is_number_text( `3.14` ) ).

  ENDMETHOD.

  METHOD number_text_separators.

    " what conv_string_to_number reads, check_is_numeric_string refuses
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_is_number_text( `1.234,56` ) ).
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_is_number_text( `1,234,567.89` ) ).
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_is_number_text( `1.234.567` ) ).
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_is_number_text( `1 234,5` ) ).
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_is_number_text( `1'234.5` ) ).

  ENDMETHOD.

  METHOD number_text_no_number.

    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_is_number_text( `` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_is_number_text( `abc` ) ).
    " conv_string_to_number skips the letters and answers 12
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_is_number_text( `12abc` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_is_number_text( `-` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_is_number_text( `.` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_is_number_text( `1-2` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_is_number_text( `-1-` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_is_number_text( `1,234.5.6` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_is_number_text( `1e3` ) ).

  ENDMETHOD.

  METHOD number_text_as_converted.

    " a text the check lets through is the number conv_string_to_number reads
    DATA lv_number TYPE decfloat34.

    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_is_number_text( `1.234,56-` ) ).
    lv_number = `-1234.56`.
    cl_abap_unit_assert=>assert_equals( exp = lv_number
                                        act = zabaputil_cl_util_util_context=>conv_string_to_number( `1.234,56-` ) ).

  ENDMETHOD.

  METHOD user_date_pattern.

    DATA lv_date TYPE d VALUE '20240305'.

    DATA lv_pattern TYPE string.
    DATA temp47 TYPE xsdboolean.
    DATA lv_text TYPE string.
    lv_pattern = zabaputil_cl_util_util_context=>user_format_date_pattern( ).

    " one of the six patterns, whatever the user of the test has
    temp47 = boolc( lv_pattern = `DD.MM.YYYY` OR lv_pattern = `MM/DD/YYYY` OR lv_pattern = `MM-DD-YYYY` OR lv_pattern = `YYYY.MM.DD` OR lv_pattern = `YYYY/MM/DD` OR lv_pattern = `YYYY-MM-DD` ).
    cl_abap_unit_assert=>assert_true( temp47 ).
    " and a date written with it is read back with it
    lv_text = zabaputil_cl_util_util_context=>conv_date_to_string( val    = lv_date
                                                                    format = lv_pattern ).
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_is_date_valid( val    = lv_text
                                                                                     format = lv_pattern ) ).
    cl_abap_unit_assert=>assert_equals( exp = lv_date
                                        act = zabaputil_cl_util_util_context=>conv_string_to_date( val    = lv_text
                                                                                              format = lv_pattern ) ).

  ENDMETHOD.

ENDCLASS.


CLASS ltcl_bal_map DEFINITION DEFERRED.
CLASS zabaputil_cl_util_util_context DEFINITION LOCAL FRIENDS ltcl_bal_map.

CLASS ltcl_bal_map DEFINITION FINAL FOR TESTING
  RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.
    TYPES:
      " the fields of BAL_S_MSG the mapping reads
      BEGIN OF ty_s_bal_msg,
        msgty     TYPE c LENGTH 1,
        msgid     TYPE c LENGTH 20,
        msgno     TYPE n LENGTH 3,
        msgv1     TYPE c LENGTH 50,
        probclass TYPE c LENGTH 1,
      END OF ty_s_bal_msg.

    METHODS problem_class_in_meta    FOR TESTING.
    METHODS no_problem_class_field   FOR TESTING.

ENDCLASS.


CLASS ltcl_bal_map IMPLEMENTATION.

  METHOD problem_class_in_meta.

    DATA ls_bal TYPE ty_s_bal_msg.
    DATA ls_msg TYPE zabaputil_cl_util_util_context=>ty_s_msg.
    FIELD-SYMBOLS <temp810> LIKE LINE OF ls_msg-t_meta.
    DATA temp811 LIKE sy-tabix.
    FIELD-SYMBOLS <temp812> LIKE LINE OF ls_msg-t_meta.
    DATA temp813 LIKE sy-tabix.
    FIELD-SYMBOLS <temp814> LIKE LINE OF ls_msg-t_meta.
    DATA temp815 LIKE sy-tabix.

    " a free text: no message class, the text is the first variable
    ls_bal-msgty     = `E`.
    ls_bal-msgv1     = `Something failed`.
    ls_bal-probclass = `2`.
    ls_msg = zabaputil_cl_util_util_context=>bal_std_map_msg( ls_bal ).

    cl_abap_unit_assert=>assert_equals( exp = `Something failed`
                                        act = ls_msg-text ).
    cl_abap_unit_assert=>assert_equals( exp = 1
                                        act = lines( ls_msg-t_meta ) ).
    temp811 = sy-tabix.
    READ TABLE ls_msg-t_meta INDEX 1 ASSIGNING <temp810>.
    sy-tabix = temp811.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `PROBCLASS`
                                        act = <temp810>-n ).
    temp813 = sy-tabix.
    READ TABLE ls_msg-t_meta INDEX 1 ASSIGNING <temp812>.
    sy-tabix = temp813.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `2`
                                        act = <temp812>-v ).

    " a message without a class given still says so: the entry is there, empty
    CLEAR ls_bal-probclass.
    ls_msg = zabaputil_cl_util_util_context=>bal_std_map_msg( ls_bal ).
    cl_abap_unit_assert=>assert_equals( exp = 1
                                        act = lines( ls_msg-t_meta ) ).
    temp815 = sy-tabix.
    READ TABLE ls_msg-t_meta INDEX 1 ASSIGNING <temp814>.
    sy-tabix = temp815.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_initial( <temp814>-v ).

  ENDMETHOD.

  METHOD no_problem_class_field.

    TYPES:
      BEGIN OF ty_s_plain,
        msgty TYPE c LENGTH 1,
        msgv1 TYPE c LENGTH 50,
      END OF ty_s_plain.
    DATA ls_plain TYPE ty_s_plain.
    DATA ls_msg TYPE zabaputil_cl_util_util_context=>ty_s_msg.

    ls_plain-msgty = `I`.
    ls_plain-msgv1 = `Done`.
    ls_msg = zabaputil_cl_util_util_context=>bal_std_map_msg( ls_plain ).

    cl_abap_unit_assert=>assert_initial( ls_msg-t_meta ).

  ENDMETHOD.

ENDCLASS.

CLASS ltcl_report_helpers DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.
    TYPES:
      BEGIN OF ty_s_row,
        name   TYPE string,
        amount TYPE i,
        day    TYPE d,
      END OF ty_s_row.
    TYPES ty_t_row TYPE STANDARD TABLE OF ty_s_row WITH DEFAULT KEY.

    METHODS rows
      RETURNING
        VALUE(result) TYPE ty_t_row.

    METHODS sort_by_order_two_fields FOR TESTING.
    METHODS sort_by_order_stable     FOR TESTING.
    METHODS sort_by_order_typed      FOR TESTING.
    METHODS sort_by_order_unknown    FOR TESTING.
    METHODS sort_index_subset        FOR TESTING.
    METHODS sort_index_nothing       FOR TESTING.
    METHODS csv_escape_cell          FOR TESTING.
    METHODS string_to_time           FOR TESTING.
    METHODS string_to_time_12h       FOR TESTING.
    METHODS string_to_time_invalid   FOR TESTING.
    METHODS edit_mask_left           FOR TESTING.
    METHODS edit_mask_right          FOR TESTING.
    METHODS edit_mask_exit           FOR TESTING.
    METHODS html_to_text             FOR TESTING.
    METHODS html_to_text_open_tag    FOR TESTING.
    METHODS currency_iso_fallback    FOR TESTING.

ENDCLASS.


CLASS ltcl_report_helpers IMPLEMENTATION.

  METHOD rows.

    DATA temp816 TYPE ltcl_report_helpers=>ty_t_row.
    DATA temp817 LIKE LINE OF temp816.
    CLEAR temp816.
    temp817-name = `B`.
    temp817-amount = 10.
    temp817-day = '20240105'.
    INSERT temp817 INTO TABLE temp816.
    temp817-name = `A`.
    temp817-amount = 2.
    temp817-day = '20240103'.
    INSERT temp817 INTO TABLE temp816.
    temp817-name = `B`.
    temp817-amount = 2.
    temp817-day = '20240101'.
    INSERT temp817 INTO TABLE temp816.
    temp817-name = `A`.
    temp817-amount = 10.
    temp817-day = '20240102'.
    INSERT temp817 INTO TABLE temp816.
    result = temp816.

  ENDMETHOD.

  METHOD sort_by_order_two_fields.

    DATA lt_row TYPE ltcl_report_helpers=>ty_t_row.
    DATA temp818 TYPE abap_sortorder_tab.
    DATA temp819 LIKE LINE OF temp818.
    DATA temp820 TYPE ty_t_row.
    DATA temp821 LIKE LINE OF temp820.
    lt_row = rows( ).
    CLEAR temp818.
    CLEAR temp819.
    temp819-name = `NAME`.
    INSERT temp819 INTO TABLE temp818.
    CLEAR temp819.
    temp819-name = `AMOUNT`.
    temp819-descending = abap_true.
    INSERT temp819 INTO TABLE temp818.
    zabaputil_cl_util_util_context=>itab_sort_by_order(
      EXPORTING order = temp818
      CHANGING  tab   = lt_row ).

    CLEAR temp820.
    temp821-name = `A`.
    temp821-amount = 10.
    temp821-day = '20240102'.
    INSERT temp821 INTO TABLE temp820.
    temp821-name = `A`.
    temp821-amount = 2.
    temp821-day = '20240103'.
    INSERT temp821 INTO TABLE temp820.
    temp821-name = `B`.
    temp821-amount = 10.
    temp821-day = '20240105'.
    INSERT temp821 INTO TABLE temp820.
    temp821-name = `B`.
    temp821-amount = 2.
    temp821-day = '20240101'.
    INSERT temp821 INTO TABLE temp820.
    cl_abap_unit_assert=>assert_equals( exp = temp820
                                        act = lt_row ).

  ENDMETHOD.

  METHOD sort_by_order_stable.

    " rows that are equal in the sort field keep their order, both ways
    DATA lt_row TYPE ltcl_report_helpers=>ty_t_row.
    DATA temp822 TYPE abap_sortorder_tab.
    DATA temp823 LIKE LINE OF temp822.
    FIELD-SYMBOLS <temp824> LIKE LINE OF lt_row.
    DATA temp825 LIKE sy-tabix.
    FIELD-SYMBOLS <temp826> LIKE LINE OF lt_row.
    DATA temp827 LIKE sy-tabix.
    DATA temp828 TYPE abap_sortorder_tab.
    DATA temp829 LIKE LINE OF temp828.
    FIELD-SYMBOLS <temp830> LIKE LINE OF lt_row.
    DATA temp831 LIKE sy-tabix.
    FIELD-SYMBOLS <temp832> LIKE LINE OF lt_row.
    DATA temp833 LIKE sy-tabix.
    lt_row = rows( ).
    CLEAR temp822.
    temp823-name = `name`.
    INSERT temp823 INTO TABLE temp822.
    zabaputil_cl_util_util_context=>itab_sort_by_order(
      EXPORTING order = temp822
      CHANGING  tab   = lt_row ).
    temp825 = sy-tabix.
    READ TABLE lt_row INDEX 1 ASSIGNING <temp824>.
    sy-tabix = temp825.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = '20240103'
                                        act = <temp824>-day ).
    temp827 = sy-tabix.
    READ TABLE lt_row INDEX 2 ASSIGNING <temp826>.
    sy-tabix = temp827.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = '20240102'
                                        act = <temp826>-day ).

    lt_row = rows( ).
    CLEAR temp828.
    temp829-name = `NAME`.
    temp829-descending = abap_true.
    INSERT temp829 INTO TABLE temp828.
    zabaputil_cl_util_util_context=>itab_sort_by_order(
      EXPORTING order = temp828
      CHANGING  tab   = lt_row ).
    temp831 = sy-tabix.
    READ TABLE lt_row INDEX 1 ASSIGNING <temp830>.
    sy-tabix = temp831.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = '20240105'
                                        act = <temp830>-day ).
    temp833 = sy-tabix.
    READ TABLE lt_row INDEX 2 ASSIGNING <temp832>.
    sy-tabix = temp833.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = '20240101'
                                        act = <temp832>-day ).

  ENDMETHOD.

  METHOD sort_by_order_typed.

    " a number is compared as a number (2 before 10), a date as a date
    DATA lt_row TYPE ltcl_report_helpers=>ty_t_row.
    DATA temp834 TYPE abap_sortorder_tab.
    DATA temp835 LIKE LINE OF temp834.
    FIELD-SYMBOLS <temp836> LIKE LINE OF lt_row.
    DATA temp837 LIKE sy-tabix.
    FIELD-SYMBOLS <temp838> LIKE LINE OF lt_row.
    DATA temp839 LIKE sy-tabix.
    FIELD-SYMBOLS <temp840> LIKE LINE OF lt_row.
    DATA temp841 LIKE sy-tabix.
    FIELD-SYMBOLS <temp842> LIKE LINE OF lt_row.
    DATA temp843 LIKE sy-tabix.
    lt_row = rows( ).
    CLEAR temp834.
    CLEAR temp835.
    temp835-name = `AMOUNT`.
    INSERT temp835 INTO TABLE temp834.
    CLEAR temp835.
    temp835-name = `DAY`.
    temp835-descending = abap_true.
    INSERT temp835 INTO TABLE temp834.
    zabaputil_cl_util_util_context=>itab_sort_by_order(
      EXPORTING order = temp834
      CHANGING  tab   = lt_row ).
    temp837 = sy-tabix.
    READ TABLE lt_row INDEX 1 ASSIGNING <temp836>.
    sy-tabix = temp837.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = '20240103'
                                        act = <temp836>-day ).
    temp839 = sy-tabix.
    READ TABLE lt_row INDEX 2 ASSIGNING <temp838>.
    sy-tabix = temp839.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = '20240101'
                                        act = <temp838>-day ).
    temp841 = sy-tabix.
    READ TABLE lt_row INDEX 3 ASSIGNING <temp840>.
    sy-tabix = temp841.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = '20240105'
                                        act = <temp840>-day ).
    temp843 = sy-tabix.
    READ TABLE lt_row INDEX 4 ASSIGNING <temp842>.
    sy-tabix = temp843.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = '20240102'
                                        act = <temp842>-day ).

  ENDMETHOD.

  METHOD sort_by_order_unknown.

    " a field the rows do not have is skipped, no order leaves the table
    DATA lt_row TYPE ltcl_report_helpers=>ty_t_row.
    DATA temp844 TYPE abap_sortorder_tab.
    DATA temp845 LIKE LINE OF temp844.
    FIELD-SYMBOLS <temp846> LIKE LINE OF lt_row.
    DATA temp847 LIKE sy-tabix.
    FIELD-SYMBOLS <temp848> LIKE LINE OF lt_row.
    DATA temp849 LIKE sy-tabix.
    DATA temp850 TYPE abap_sortorder_tab.
    lt_row = rows( ).
    CLEAR temp844.
    temp845-name = `NO_SUCH_FIELD`.
    INSERT temp845 INTO TABLE temp844.
    temp845-name = `DAY`.
    INSERT temp845 INTO TABLE temp844.
    zabaputil_cl_util_util_context=>itab_sort_by_order(
      EXPORTING order = temp844
      CHANGING  tab   = lt_row ).
    temp847 = sy-tabix.
    READ TABLE lt_row INDEX 1 ASSIGNING <temp846>.
    sy-tabix = temp847.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = '20240101'
                                        act = <temp846>-day ).
    temp849 = sy-tabix.
    READ TABLE lt_row INDEX 4 ASSIGNING <temp848>.
    sy-tabix = temp849.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = '20240105'
                                        act = <temp848>-day ).

    lt_row = rows( ).
    CLEAR temp850.
    zabaputil_cl_util_util_context=>itab_sort_by_order(
      EXPORTING order = temp850
      CHANGING  tab   = lt_row ).
    cl_abap_unit_assert=>assert_equals( exp = rows( )
                                        act = lt_row ).

  ENDMETHOD.

  METHOD sort_index_subset.

    " only the numbers handed in are sorted - the table stays as it is
    DATA lt_row TYPE ltcl_report_helpers=>ty_t_row.
    DATA temp851 TYPE zabaputil_cl_util_util_context=>ty_t_index.
    DATA lt_index LIKE temp851.
    DATA temp853 TYPE abap_sortorder_tab.
    DATA temp854 LIKE LINE OF temp853.
    DATA temp855 TYPE zabaputil_cl_util_util_context=>ty_t_index.
    lt_row = rows( ).
    CLEAR temp851.
    INSERT 1 INTO TABLE temp851.
    INSERT 3 INTO TABLE temp851.
    INSERT 4 INTO TABLE temp851.
    lt_index = temp851.
    CLEAR temp853.
    temp854-name = `DAY`.
    INSERT temp854 INTO TABLE temp853.
    zabaputil_cl_util_util_context=>itab_sort_index(
      EXPORTING tab   = lt_row
                order = temp853
      CHANGING  index = lt_index ).

    CLEAR temp855.
    INSERT 3 INTO TABLE temp855.
    INSERT 4 INTO TABLE temp855.
    INSERT 1 INTO TABLE temp855.
    cl_abap_unit_assert=>assert_equals( exp = temp855
                                        act = lt_index ).
    cl_abap_unit_assert=>assert_equals( exp = rows( )
                                        act = lt_row ).

  ENDMETHOD.

  METHOD sort_index_nothing.

    DATA lt_row TYPE ltcl_report_helpers=>ty_t_row.
    DATA temp857 TYPE zabaputil_cl_util_util_context=>ty_t_index.
    DATA lt_index LIKE temp857.
    DATA temp859 TYPE abap_sortorder_tab.
    DATA temp860 LIKE LINE OF temp859.
    DATA temp861 TYPE zabaputil_cl_util_util_context=>ty_t_index.
    DATA temp863 TYPE zabaputil_cl_util_util_context=>ty_t_index.
    DATA temp865 TYPE abap_sortorder_tab.
    DATA temp866 LIKE LINE OF temp865.
    lt_row = rows( ).
    CLEAR temp857.
    INSERT 2 INTO TABLE temp857.
    lt_index = temp857.
    CLEAR temp859.
    temp860-name = `DAY`.
    INSERT temp860 INTO TABLE temp859.
    zabaputil_cl_util_util_context=>itab_sort_index(
      EXPORTING tab   = lt_row
                order = temp859
      CHANGING  index = lt_index ).
    CLEAR temp861.
    INSERT 2 INTO TABLE temp861.
    cl_abap_unit_assert=>assert_equals( exp = temp861
                                        act = lt_index ).

    " a number that points at no row stays where it is
    CLEAR temp863.
    INSERT 9 INTO TABLE temp863.
    INSERT 1 INTO TABLE temp863.
    lt_index = temp863.
    CLEAR temp865.
    temp866-name = `DAY`.
    INSERT temp866 INTO TABLE temp865.
    zabaputil_cl_util_util_context=>itab_sort_index(
      EXPORTING tab   = lt_row
                order = temp865
      CHANGING  index = lt_index ).
    cl_abap_unit_assert=>assert_equals( exp = 2
                                        act = lines( lt_index ) ).

  ENDMETHOD.

  METHOD csv_escape_cell.

    cl_abap_unit_assert=>assert_equals( exp = `plain`
                                        act = zabaputil_cl_util_util_context=>csv_escape_cell( `plain` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `"a;b"`
                                        act = zabaputil_cl_util_util_context=>csv_escape_cell( `a;b` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `a;b`
                                        act = zabaputil_cl_util_util_context=>csv_escape_cell( val       = `a;b`
                                                                                               separator = `,` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `"say ""hi"""`
                                        act = zabaputil_cl_util_util_context=>csv_escape_cell( `say "hi"` ) ).
    cl_abap_unit_assert=>assert_equals( exp = |"a\nb"|
                                        act = zabaputil_cl_util_util_context=>csv_escape_cell( |a\nb| ) ).

  ENDMETHOD.

  METHOD string_to_time.

    DATA lv_exp TYPE t.

    lv_exp = '143005'.
    cl_abap_unit_assert=>assert_equals( exp = lv_exp
                                        act = zabaputil_cl_util_util_context=>conv_string_to_time( `14:30:05` ) ).
    cl_abap_unit_assert=>assert_equals( exp = lv_exp
                                        act = zabaputil_cl_util_util_context=>conv_string_to_time( `143005` ) ).
    lv_exp = '090700'.
    cl_abap_unit_assert=>assert_equals( exp = lv_exp
                                        act = zabaputil_cl_util_util_context=>conv_string_to_time( `9:07` ) ).
    cl_abap_unit_assert=>assert_equals( exp = lv_exp
                                        act = zabaputil_cl_util_util_context=>conv_string_to_time( ` 09.07.00 ` ) ).

  ENDMETHOD.

  METHOD string_to_time_12h.

    DATA lv_exp TYPE t.

    lv_exp = '143000'.
    cl_abap_unit_assert=>assert_equals( exp = lv_exp
                                        act = zabaputil_cl_util_util_context=>conv_string_to_time( `2:30 PM` ) ).
    lv_exp = '001500'.
    cl_abap_unit_assert=>assert_equals( exp = lv_exp
                                        act = zabaputil_cl_util_util_context=>conv_string_to_time( `12:15:00 am` ) ).
    lv_exp = '121500'.
    cl_abap_unit_assert=>assert_equals( exp = lv_exp
                                        act = zabaputil_cl_util_util_context=>conv_string_to_time( `12:15 PM` ) ).

  ENDMETHOD.

  METHOD string_to_time_invalid.

    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>conv_string_to_time( `` ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>conv_string_to_time( `noon` ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>conv_string_to_time( `25:00` ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>conv_string_to_time( `12:60` ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>conv_string_to_time( `1430` ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>conv_string_to_time( `123:00` ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>conv_string_to_time( `1:2:3:4` ) ).

  ENDMETHOD.

  METHOD edit_mask_left.

    cl_abap_unit_assert=>assert_equals( exp = `12-34-56`
                                        act = zabaputil_cl_util_util_context=>text_edit_mask( val  = `123456`
                                                                                              mask = `__-__-__` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `12-34-56`
                                        act = zabaputil_cl_util_util_context=>text_edit_mask( val  = `123456`
                                                                                              mask = `LL__-__-__` ) ).
    " a value shorter than the mask leaves blanks, cut at the end
    cl_abap_unit_assert=>assert_equals( exp = `12-3 -`
                                        act = zabaputil_cl_util_util_context=>text_edit_mask( val  = `123`
                                                                                              mask = `__-__-__` ) ).
    " a longer one is cut
    cl_abap_unit_assert=>assert_equals( exp = `AB/C`
                                        act = zabaputil_cl_util_util_context=>text_edit_mask( val  = `ABCDEF`
                                                                                              mask = `__/_` ) ).

  ENDMETHOD.

  METHOD edit_mask_right.

    cl_abap_unit_assert=>assert_equals( exp = `1-23-45`
                                        act = zabaputil_cl_util_util_context=>text_edit_mask( val  = `12345`
                                                                                              mask = `RR__-__-__` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `-  -12`
                                        act = zabaputil_cl_util_util_context=>text_edit_mask( val  = `12`
                                                                                              mask = `rr_-__-__` ) ).

  ENDMETHOD.

  METHOD edit_mask_exit.

    cl_abap_unit_assert=>assert_equals( exp = `4711`
                                        act = zabaputil_cl_util_util_context=>text_edit_mask( val  = `0000004711`
                                                                                              mask = `==ALPHA` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `0000004711`
                                        act = zabaputil_cl_util_util_context=>text_edit_mask( val  = `0000004711`
                                                                                              mask = `==MATN1` ) ).

  ENDMETHOD.

  METHOD html_to_text.

    cl_abap_unit_assert=>assert_equals( exp = `plain`
                                        act = zabaputil_cl_util_util_context=>c_html_to_text( `plain` ) ).
    cl_abap_unit_assert=>assert_equals( exp = | one\n two\n|
                                        act = zabaputil_cl_util_util_context=>c_html_to_text( `<p>one</p><p class="x">two</P>` ) ).
    cl_abap_unit_assert=>assert_equals( exp = |a\nb c|
                                        act = zabaputil_cl_util_util_context=>c_html_to_text( `a<br>b&nbsp;c` ) ).
    cl_abap_unit_assert=>assert_equals( exp = |  Head\n  x\n \n|
                                        act = zabaputil_cl_util_util_context=>c_html_to_text( `<div><h1>Head</h1><ul><li>x</li></ul></div>` ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>c_html_to_text( `` ) ).

  ENDMETHOD.

  METHOD html_to_text_open_tag.

    " a tag that never closes ends the text
    cl_abap_unit_assert=>assert_equals( exp = `before `
                                        act = zabaputil_cl_util_util_context=>c_html_to_text( `before <b unfinished` ) ).

  ENDMETHOD.

  METHOD currency_iso_fallback.

    " where the currency table cannot be read (the transpiled runtime) ISO
    " 4217 answers; a system answers the same from its table
    cl_abap_unit_assert=>assert_equals( exp = 0
                                        act = zabaputil_cl_util_util_context=>currency_get_decimals( `JPY` ) ).
    cl_abap_unit_assert=>assert_equals( exp = 3
                                        act = zabaputil_cl_util_util_context=>currency_get_decimals( `kwd` ) ).
    cl_abap_unit_assert=>assert_equals( exp = 2
                                        act = zabaputil_cl_util_util_context=>currency_get_decimals( `EUR` ) ).

  ENDMETHOD.

ENDCLASS.


"! ================================================================
"! APPLICATION JOBS, INTERFACE MONITORING, WORKFLOW INBOX
"! the parts that need no system: the request of an application job,
"! the status helpers, the row mappings and the text helpers
"! ================================================================
CLASS ltcl_job_monitor_wf DEFINITION DEFERRED.
CLASS zabaputil_cl_util_util_context DEFINITION LOCAL FRIENDS ltcl_job_monitor_wf.

CLASS ltcl_job_monitor_wf DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.
    METHODS request
      IMPORTING
        template        TYPE string DEFAULT `ZMY_TEMPLATE`
        start_immediate TYPE abap_bool DEFAULT abap_true
        start_date      TYPE d OPTIONAL
        start_time      TYPE t OPTIONAL
        period_minutes  TYPE i DEFAULT 0
        period_days     TYPE i DEFAULT 0
        period_weeks    TYPE i DEFAULT 0
        period_months   TYPE i DEFAULT 0
      RETURNING
        VALUE(result)   TYPE zabaputil_cl_util_util_context=>ty_s_apj_request.

    METHODS cloud_no_template      FOR TESTING RAISING cx_static_check.
    METHODS cloud_immediate        FOR TESTING RAISING cx_static_check.
    METHODS cloud_start_timestamp  FOR TESTING RAISING cx_static_check.
    METHODS cloud_no_start         FOR TESTING RAISING cx_static_check.
    METHODS cloud_period_days      FOR TESTING RAISING cx_static_check.
    METHODS cloud_period_weeks     FOR TESTING RAISING cx_static_check.
    METHODS cloud_period_refused   FOR TESTING RAISING cx_static_check.
    METHODS cloud_params           FOR TESTING RAISING cx_static_check.
    METHODS cloud_params_refused   FOR TESTING RAISING cx_static_check.
    METHODS status_final           FOR TESTING RAISING cx_static_check.
    METHODS cancel_action          FOR TESTING RAISING cx_static_check.
    METHODS cancel_empty           FOR TESTING RAISING cx_static_check.
    METHODS status_and_runtime     FOR TESTING RAISING cx_static_check.
    METHODS sql_dates              FOR TESTING RAISING cx_static_check.
    METHODS row_text               FOR TESTING RAISING cx_static_check.
    METHODS queue_row              FOR TESTING RAISING cx_static_check.
    METHODS trfc_row               FOR TESTING RAISING cx_static_check.
    METHODS idoc_docnum            FOR TESTING RAISING cx_static_check.
    METHODS idoc_row               FOR TESTING RAISING cx_static_check.
    METHODS idoc_text              FOR TESTING RAISING cx_static_check.
    METHODS idoc_status_row        FOR TESTING RAISING cx_static_check.
    METHODS dump_flist             FOR TESTING RAISING cx_static_check.
    METHODS dump_row               FOR TESTING RAISING cx_static_check.
    METHODS searches_answer        FOR TESTING RAISING cx_static_check.
    METHODS wf_id                  FOR TESTING RAISING cx_static_check.
    METHODS wf_messages            FOR TESTING RAISING cx_static_check.
    METHODS wf_item_row            FOR TESTING RAISING cx_static_check.
    METHODS wf_commit              FOR TESTING RAISING cx_static_check.
    METHODS wf_calls_refuse        FOR TESTING RAISING cx_static_check.

ENDCLASS.


CLASS ltcl_job_monitor_wf IMPLEMENTATION.

  METHOD request.
    DATA temp867 TYPE zabaputil_cl_util_util_context=>ty_t_job_param.
    CLEAR temp867.
    result = zabaputil_cl_util_util_context=>job_cloud_request(
                 template        = template
                 job_text        = ``
                 start_immediate = start_immediate
                 start_date      = start_date
                 start_time      = start_time
                 period_minutes  = period_minutes
                 period_hours    = 0
                 period_days     = period_days
                 period_weeks    = period_weeks
                 period_months   = period_months
                 t_param         = temp867
                 today           = '20270111'
                 tz              = `UTC` ).
  ENDMETHOD.

  METHOD cloud_no_template.
        DATA lx TYPE REF TO zabaputil_cx_util_util_error.
    TRY.
        request( template = `` ).
        cl_abap_unit_assert=>fail( `no exception without a template` ).
      CATCH zabaputil_cx_util_util_error INTO lx.
        cl_abap_unit_assert=>assert_char_cp( act = lx->get_text( )
                                             exp = `job_submit:*template*` ).
    ENDTRY.
    TRY.
        request( template = `ZABAPUTIL_A_TEMPLATE_NAME_OF_MORE_THAN_40_CHARACTERS` ).
        cl_abap_unit_assert=>fail( `no exception for a name that is too long` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
  ENDMETHOD.

  METHOD cloud_immediate.
    DATA ls_request TYPE zabaputil_cl_util_util_context=>ty_s_apj_request.
    ls_request = request( template = ` zmy_template ` ).
    cl_abap_unit_assert=>assert_equals( exp = `ZMY_TEMPLATE`
                                        act = ls_request-template ).
    " without a text the job is described by its template
    cl_abap_unit_assert=>assert_equals( exp = `ZMY_TEMPLATE`
                                        act = ls_request-job_text ).
    cl_abap_unit_assert=>assert_true( ls_request-start-start_immediately ).
    cl_abap_unit_assert=>assert_initial( ls_request-start-timestamp ).
    cl_abap_unit_assert=>assert_false( ls_request-periodic ).
    cl_abap_unit_assert=>assert_initial( ls_request-scheduling ).
  ENDMETHOD.

  METHOD cloud_start_timestamp.
    DATA lv_stamp TYPE p LENGTH 8 DECIMALS 0.

    " a start wins over start_immediate
    DATA ls_request TYPE zabaputil_cl_util_util_context=>ty_s_apj_request.
    ls_request = request( start_date = '20270115'
                                start_time = '220000' ).
    lv_stamp = '20270115220000'.
    cl_abap_unit_assert=>assert_false( ls_request-start-start_immediately ).
    cl_abap_unit_assert=>assert_equals( exp = lv_stamp
                                        act = ls_request-start-timestamp ).
    " a time alone is a time of today
    ls_request = request( start_time = '063000' ).
    lv_stamp = '20270111063000'.
    cl_abap_unit_assert=>assert_equals( exp = lv_stamp
                                        act = ls_request-start-timestamp ).
  ENDMETHOD.

  METHOD cloud_no_start.
        DATA lx TYPE REF TO zabaputil_cx_util_util_error.
    TRY.
        request( start_immediate = abap_false ).
        cl_abap_unit_assert=>fail( `no exception for a job without a start` ).
      CATCH zabaputil_cx_util_util_error INTO lx.
        cl_abap_unit_assert=>assert_char_cp( act = lx->get_text( )
                                             exp = `job_submit:*start*` ).
    ENDTRY.
  ENDMETHOD.

  METHOD cloud_period_days.
    DATA ls_request TYPE zabaputil_cl_util_util_context=>ty_s_apj_request.
    DATA temp868 TYPE string.
    DATA temp869 TYPE i.
    DATA temp870 TYPE string.
    ls_request = request( period_days = 2 ).
    cl_abap_unit_assert=>assert_true( ls_request-periodic ).
    temp868 = ls_request-scheduling-periodic_granularity.
    cl_abap_unit_assert=>assert_equals( exp = `D`
                                        act = temp868 ).
    temp869 = ls_request-scheduling-periodic_value.
    cl_abap_unit_assert=>assert_equals( exp = 2
                                        act = temp869 ).
    temp870 = ls_request-scheduling-timezone.
    cl_abap_unit_assert=>assert_equals( exp = `UTC`
                                        act = temp870 ).
    cl_abap_unit_assert=>assert_initial( ls_request-scheduling-weekday_info ).
  ENDMETHOD.

  METHOD cloud_period_weeks.
    " 2027-01-15 is a Friday
    DATA ls_request TYPE zabaputil_cl_util_util_context=>ty_s_apj_request.
    DATA temp871 TYPE string.
    DATA temp872 TYPE i.
    ls_request = request( start_date   = '20270115'
                                period_weeks = 1 ).
    temp871 = ls_request-scheduling-periodic_granularity.
    cl_abap_unit_assert=>assert_equals( exp = `W`
                                        act = temp871 ).
    temp872 = ls_request-scheduling-periodic_value.
    cl_abap_unit_assert=>assert_equals( exp = 1
                                        act = temp872 ).
    cl_abap_unit_assert=>assert_true( ls_request-scheduling-weekday_info-on_friday ).
    cl_abap_unit_assert=>assert_false( ls_request-scheduling-weekday_info-on_monday ).
    cl_abap_unit_assert=>assert_false( ls_request-scheduling-weekday_info-on_saturday ).
    " started at once: the weekday of today, a Monday
    ls_request = request( period_weeks = 2 ).
    cl_abap_unit_assert=>assert_true( ls_request-scheduling-weekday_info-on_monday ).
    cl_abap_unit_assert=>assert_false( ls_request-scheduling-weekday_info-on_friday ).
  ENDMETHOD.

  METHOD cloud_period_refused.
        DATA lx TYPE REF TO zabaputil_cx_util_util_error.
    TRY.
        request( period_minutes = 30 ).
        cl_abap_unit_assert=>fail( `no exception for a period in minutes` ).
      CATCH zabaputil_cx_util_util_error INTO lx.
        cl_abap_unit_assert=>assert_char_cp( act = lx->get_text( )
                                             exp = `job_submit:*days or weeks*` ).
    ENDTRY.
    TRY.
        request( period_months = 1 ).
        cl_abap_unit_assert=>fail( `no exception for a period in months` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
    TRY.
        request( period_days  = 1
                 period_weeks = 1 ).
        cl_abap_unit_assert=>fail( `no exception for two units` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
    TRY.
        request( period_days = 1000 ).
        cl_abap_unit_assert=>fail( `no exception for a period of four digits` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
  ENDMETHOD.

  METHOD cloud_params.
    DATA temp873 TYPE zabaputil_cl_util_util_context=>ty_t_job_param.
    DATA temp874 LIKE LINE OF temp873.
    DATA temp172 TYPE zabaputil_cl_util_util_context=>ty_t_range.
    DATA temp173 LIKE LINE OF temp172.
    DATA temp174 TYPE zabaputil_cl_util_util_context=>ty_t_range.
    DATA temp175 LIKE LINE OF temp174.
    DATA lt_param TYPE zabaputil_cl_util_util_context=>ty_t_job_param.
    FIELD-SYMBOLS <temp875> LIKE LINE OF lt_param.
    DATA temp876 LIKE sy-tabix.
    DATA temp877 TYPE string.
    FIELD-SYMBOLS <temp176> LIKE LINE OF lt_param.
    DATA temp177 LIKE sy-tabix.
    FIELD-SYMBOLS <temp1> LIKE LINE OF <temp176>-t_range.
    DATA temp2 LIKE sy-tabix.
    DATA temp878 TYPE string.
    FIELD-SYMBOLS <temp178> LIKE LINE OF lt_param.
    DATA temp179 LIKE sy-tabix.
    FIELD-SYMBOLS <temp3> LIKE LINE OF <temp178>-t_range.
    DATA temp4 LIKE sy-tabix.
    FIELD-SYMBOLS <temp879> LIKE LINE OF lt_param.
    DATA temp880 LIKE sy-tabix.
    FIELD-SYMBOLS <temp180> LIKE LINE OF <temp879>-t_range.
    DATA temp181 LIKE sy-tabix.
    DATA temp881 TYPE string.
    FIELD-SYMBOLS <temp182> LIKE LINE OF lt_param.
    DATA temp183 LIKE sy-tabix.
    FIELD-SYMBOLS <temp5> LIKE LINE OF <temp182>-t_range.
    DATA temp6 LIKE sy-tabix.
    DATA temp882 TYPE string.
    FIELD-SYMBOLS <temp184> LIKE LINE OF lt_param.
    DATA temp185 LIKE sy-tabix.
    FIELD-SYMBOLS <temp7> LIKE LINE OF <temp184>-t_range.
    DATA temp8 LIKE sy-tabix.
    FIELD-SYMBOLS <temp883> LIKE LINE OF lt_param.
    DATA temp884 LIKE sy-tabix.
    FIELD-SYMBOLS <temp186> LIKE LINE OF <temp883>-t_range.
    DATA temp187 LIKE sy-tabix.
    FIELD-SYMBOLS <temp885> LIKE LINE OF lt_param.
    DATA temp886 LIKE sy-tabix.
    CLEAR temp873.
    CLEAR temp874.
    temp874-name = ` p_bukrs `.
    CLEAR temp172.
    temp173-low = `1000`.
    INSERT temp173 INTO TABLE temp172.
    temp874-t_range = temp172.
    INSERT temp874 INTO TABLE temp873.
    CLEAR temp874.
    temp874-name = `S_DATE`.
    CLEAR temp174.
    temp175-sign = `E`.
    temp175-option = `BT`.
    temp175-low = `20270101`.
    temp175-high = `20270131`.
    INSERT temp175 INTO TABLE temp174.
    temp874-t_range = temp174.
    INSERT temp874 INTO TABLE temp873.
    CLEAR temp874.
    temp874-name = `P_TEST`.
    INSERT temp874 INTO TABLE temp873.
    lt_param = zabaputil_cl_util_util_context=>job_cloud_params(
                         temp873 ).
    cl_abap_unit_assert=>assert_equals( exp = 3
                                        act = lines( lt_param ) ).
    temp876 = sy-tabix.
    READ TABLE lt_param INDEX 1 ASSIGNING <temp875>.
    sy-tabix = temp876.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `P_BUKRS`
                                        act = <temp875>-name ).
    temp177 = sy-tabix.
    READ TABLE lt_param INDEX 1 ASSIGNING <temp176>.
    sy-tabix = temp177.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    temp2 = sy-tabix.
    READ TABLE <temp176>-t_range INDEX 1 ASSIGNING <temp1>.
    sy-tabix = temp2.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    temp877 = <temp1>-sign.
    cl_abap_unit_assert=>assert_equals( exp = `I`
                                        act = temp877 ).
    temp179 = sy-tabix.
    READ TABLE lt_param INDEX 1 ASSIGNING <temp178>.
    sy-tabix = temp179.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    temp4 = sy-tabix.
    READ TABLE <temp178>-t_range INDEX 1 ASSIGNING <temp3>.
    sy-tabix = temp4.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    temp878 = <temp3>-option.
    cl_abap_unit_assert=>assert_equals( exp = `EQ`
                                        act = temp878 ).
    temp880 = sy-tabix.
    READ TABLE lt_param INDEX 1 ASSIGNING <temp879>.
    sy-tabix = temp880.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    temp181 = sy-tabix.
    READ TABLE <temp879>-t_range INDEX 1 ASSIGNING <temp180>.
    sy-tabix = temp181.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `1000`
                                        act = <temp180>-low ).
    temp183 = sy-tabix.
    READ TABLE lt_param INDEX 2 ASSIGNING <temp182>.
    sy-tabix = temp183.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    temp6 = sy-tabix.
    READ TABLE <temp182>-t_range INDEX 1 ASSIGNING <temp5>.
    sy-tabix = temp6.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    temp881 = <temp5>-sign.
    cl_abap_unit_assert=>assert_equals( exp = `E`
                                        act = temp881 ).
    temp185 = sy-tabix.
    READ TABLE lt_param INDEX 2 ASSIGNING <temp184>.
    sy-tabix = temp185.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    temp8 = sy-tabix.
    READ TABLE <temp184>-t_range INDEX 1 ASSIGNING <temp7>.
    sy-tabix = temp8.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    temp882 = <temp7>-option.
    cl_abap_unit_assert=>assert_equals( exp = `BT`
                                        act = temp882 ).
    temp884 = sy-tabix.
    READ TABLE lt_param INDEX 2 ASSIGNING <temp883>.
    sy-tabix = temp884.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    temp187 = sy-tabix.
    READ TABLE <temp883>-t_range INDEX 1 ASSIGNING <temp186>.
    sy-tabix = temp187.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `20270131`
                                        act = <temp186>-high ).
    temp886 = sy-tabix.
    READ TABLE lt_param INDEX 3 ASSIGNING <temp885>.
    sy-tabix = temp886.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_initial( <temp885>-t_range ).
  ENDMETHOD.

  METHOD cloud_params_refused.
        DATA temp887 TYPE zabaputil_cl_util_util_context=>ty_t_job_param.
        DATA temp888 LIKE LINE OF temp887.
        DATA temp889 TYPE zabaputil_cl_util_util_context=>ty_t_job_param.
        DATA temp890 LIKE LINE OF temp889.
        DATA temp188 TYPE zabaputil_cl_util_util_context=>ty_t_range.
        DATA temp189 LIKE LINE OF temp188.
        DATA lx TYPE REF TO zabaputil_cx_util_util_error.
    TRY.
        CLEAR temp887.
        temp888-name = ` `.
        INSERT temp888 INTO TABLE temp887.
        zabaputil_cl_util_util_context=>job_cloud_params( temp887 ).
        cl_abap_unit_assert=>fail( `no exception for a row without a name` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
    TRY.
        CLEAR temp889.
        temp890-name = `P_TEXT`.
        CLEAR temp188.
        temp189-low = repeat( val = `x`
occ = 256 ).
        INSERT temp189 INTO TABLE temp188.
        temp890-t_range = temp188.
        INSERT temp890 INTO TABLE temp889.
        zabaputil_cl_util_util_context=>job_cloud_params(
            temp889 ).
        cl_abap_unit_assert=>fail( `no exception for a value of 256 characters` ).
      CATCH zabaputil_cx_util_util_error INTO lx.
        cl_abap_unit_assert=>assert_char_cp( act = lx->get_text( )
                                             exp = `*P_TEXT*255*` ).
    ENDTRY.
  ENDMETHOD.

  METHOD status_final.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>job_status_is_final( `F` ) ).
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>job_status_is_final( `A` ) ).
    " a letter that is none of a waiting or running job
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>job_status_is_final( `C` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>job_status_is_final( `R` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>job_status_is_final( `P` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>job_status_is_final( `S` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>job_status_is_final( `Y` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>job_status_is_final( `Z` ) ).
    " no such job
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>job_status_is_final( `` ) ).
  ENDMETHOD.

  METHOD cancel_action.
    cl_abap_unit_assert=>assert_equals( exp = `ABORT`
                                        act = zabaputil_cl_util_util_context=>job_cancel_action( `R` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `DELETE`
                                        act = zabaputil_cl_util_util_context=>job_cancel_action( `P` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `DELETE`
                                        act = zabaputil_cl_util_util_context=>job_cancel_action( `S` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `DELETE`
                                        act = zabaputil_cl_util_util_context=>job_cancel_action( `Y` ) ).
    " finished, cancelled: the job and its log stay
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>job_cancel_action( `F` ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>job_cancel_action( `A` ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>job_cancel_action( `` ) ).
  ENDMETHOD.

  METHOD cancel_empty.
        DATA lx TYPE REF TO zabaputil_cx_util_util_error.
    TRY.
        zabaputil_cl_util_util_context=>job_cancel( jobname  = ``
                                                    jobcount = `` ).
        cl_abap_unit_assert=>fail( `no exception for an empty job` ).
      CATCH zabaputil_cx_util_util_error INTO lx.
        cl_abap_unit_assert=>assert_char_cp( act = lx->get_text( )
                                             exp = `job_cancel:*` ).
    ENDTRY.
    " a job nobody has
    TRY.
        zabaputil_cl_util_util_context=>job_cancel( jobname  = `ZABAPUTIL_NO_SUCH_JOB`
                                                    jobcount = `99999999` ).
        cl_abap_unit_assert=>fail( `no exception for a job that does not exist` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
  ENDMETHOD.

  METHOD status_and_runtime.
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>job_get_status( jobname  = ``
                                                                                         jobcount = `` ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>job_get_status(
                                             jobname  = `ZABAPUTIL_NO_SUCH_JOB`
                                             jobcount = `99999999` ) ).
    " a unit test does not run in a background job
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>job_get_runtime_info( ) ).
  ENDMETHOD.

  METHOD sql_dates.
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>filter_sql_add_dates(
                                             where     = ``
                                             column    = `CREDAT`
                                             date_from = '00000000'
                                             date_to   = '00000000' ) ).
    cl_abap_unit_assert=>assert_equals( exp = `CREDAT >= '20270101'`
                                        act = zabaputil_cl_util_util_context=>filter_sql_add_dates(
                                                  where     = ``
                                                  column    = `CREDAT`
                                                  date_from = '20270101'
                                                  date_to   = '00000000' ) ).
    cl_abap_unit_assert=>assert_equals( exp = `( ( STATUS = '51' ) AND CREDAT >= '20270101' ) AND CREDAT <= '20270131'`
                                        act = zabaputil_cl_util_util_context=>filter_sql_add_dates(
                                                  where     = `STATUS = '51'`
                                                  column    = `CREDAT`
                                                  date_from = '20270101'
                                                  date_to   = '20270131' ) ).
  ENDMETHOD.

  METHOD row_text.
    DATA:
      BEGIN OF ls_row,
        name  TYPE c LENGTH 10 VALUE ` ab `,
        count TYPE i VALUE 12,
      END OF ls_row.
    cl_abap_unit_assert=>assert_equals( exp = `ab`
                                        act = zabaputil_cl_util_util_context=>row_get_text( row  = ls_row
                                                                                            name = `name` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `12`
                                        act = zabaputil_cl_util_util_context=>row_get_text( row  = ls_row
                                                                                            name = `COUNT` ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>row_get_text( row  = ls_row
                                                                                       name = `NO_SUCH` ) ).
  ENDMETHOD.

  METHOD queue_row.
    DATA:
      BEGIN OF ls_row,
        mandt   TYPE c LENGTH 3 VALUE `100`,
        qname   TYPE c LENGTH 24 VALUE `ZQUEUE`,
        dest    TYPE c LENGTH 32 VALUE `ZDEST`,
        qstate  TYPE c LENGTH 8 VALUE `SYSFAIL`,
        qdeep   TYPE i VALUE 7,
        errmess TYPE c LENGTH 73 VALUE `no connection`,
      END OF ls_row.
    DATA ls_queue TYPE zabaputil_cl_util_util_context=>ty_s_qrfc_queue.
    ls_queue = zabaputil_cl_util_util_context=>qrfc_map_queue( ls_row ).
    cl_abap_unit_assert=>assert_equals( exp = `100`
                                        act = ls_queue-client ).
    cl_abap_unit_assert=>assert_equals( exp = `ZQUEUE`
                                        act = ls_queue-qname ).
    cl_abap_unit_assert=>assert_equals( exp = `ZDEST`
                                        act = ls_queue-dest ).
    cl_abap_unit_assert=>assert_equals( exp = `SYSFAIL`
                                        act = ls_queue-qstate ).
    cl_abap_unit_assert=>assert_equals( exp = 7
                                        act = ls_queue-qdeep ).
    cl_abap_unit_assert=>assert_equals( exp = `no connection`
                                        act = ls_queue-errmess ).
  ENDMETHOD.

  METHOD trfc_row.
    DATA:
      BEGIN OF ls_row,
        arfcipid   TYPE c LENGTH 8 VALUE `0A0B0C0D`,
        arfcpid    TYPE c LENGTH 4 VALUE `1234`,
        arfctime   TYPE c LENGTH 8 VALUE `65A1B2C3`,
        arfctidcnt TYPE c LENGTH 4 VALUE `0001`,
        arfcdest   TYPE c LENGTH 32 VALUE `ZDEST`,
        arfcluwcnt TYPE c LENGTH 8 VALUE `00000002`,
        arfcstate  TYPE c LENGTH 8 VALUE `CPICERR`,
        arfcfnam   TYPE c LENGTH 30 VALUE `Z_MY_FUNCTION`,
        arfcuzeit  TYPE t VALUE '101112',
        arfcdatum  TYPE d VALUE '20270115',
        arfcuser   TYPE c LENGTH 12 VALUE `DEVELOPER`,
        arfcretrys TYPE n LENGTH 4 VALUE `0003`,
        arfctcode  TYPE c LENGTH 20 VALUE `VA01`,
        arfcrhost  TYPE c LENGTH 20 VALUE `host01`,
        arfcmsg    TYPE c LENGTH 50 VALUE `partner not reached`,
      END OF ls_row.
    DATA ls_trfc TYPE zabaputil_cl_util_util_context=>ty_s_trfc.
    DATA temp891 TYPE d.
    DATA temp892 TYPE t.
    ls_trfc = zabaputil_cl_util_util_context=>trfc_map_row( ls_row ).
    cl_abap_unit_assert=>assert_equals( exp = `0A0B0C0D123465A1B2C30001`
                                        act = ls_trfc-tid ).
    cl_abap_unit_assert=>assert_equals( exp = `00000002`
                                        act = ls_trfc-luw_count ).
    cl_abap_unit_assert=>assert_equals( exp = `ZDEST`
                                        act = ls_trfc-dest ).
    cl_abap_unit_assert=>assert_equals( exp = `Z_MY_FUNCTION`
                                        act = ls_trfc-function ).
    cl_abap_unit_assert=>assert_equals( exp = `CPICERR`
                                        act = ls_trfc-status ).
    cl_abap_unit_assert=>assert_equals( exp = `partner not reached`
                                        act = ls_trfc-error_text ).
    cl_abap_unit_assert=>assert_equals( exp = `DEVELOPER`
                                        act = ls_trfc-user ).
    temp891 = '20270115'.
    cl_abap_unit_assert=>assert_equals( exp = temp891
                                        act = ls_trfc-date ).
    temp892 = '101112'.
    cl_abap_unit_assert=>assert_equals( exp = temp892
                                        act = ls_trfc-time ).
    cl_abap_unit_assert=>assert_equals( exp = 3
                                        act = ls_trfc-retries ).
    cl_abap_unit_assert=>assert_equals( exp = `VA01`
                                        act = ls_trfc-tcode ).
    cl_abap_unit_assert=>assert_equals( exp = `host01`
                                        act = ls_trfc-host ).
  ENDMETHOD.

  METHOD idoc_docnum.
    cl_abap_unit_assert=>assert_equals( exp = `0000000000004711`
                                        act = zabaputil_cl_util_util_context=>idoc_docnum_in( ` 4711 ` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `0000000000004711`
                                        act = zabaputil_cl_util_util_context=>idoc_docnum_in( `0000000000004711` ) ).
    " a pattern stays what it is
    cl_abap_unit_assert=>assert_equals( exp = `*4711`
                                        act = zabaputil_cl_util_util_context=>idoc_docnum_in( `*4711` ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>idoc_docnum_in( `` ) ).
  ENDMETHOD.

  METHOD idoc_row.
    DATA:
      BEGIN OF ls_row,
        docnum TYPE n LENGTH 16 VALUE `0000000000004711`,
        status TYPE c LENGTH 2 VALUE `51`,
        direct TYPE c LENGTH 1 VALUE `2`,
        mestyp TYPE c LENGTH 30 VALUE `ORDERS`,
        idoctp TYPE c LENGTH 30 VALUE `ORDERS05`,
        cimtyp TYPE c LENGTH 30 VALUE `ZORDERS05`,
        sndpor TYPE c LENGTH 10 VALUE `SAPABC`,
        sndprt TYPE c LENGTH 2 VALUE `LS`,
        sndprn TYPE c LENGTH 10 VALUE `ABCCLNT100`,
        rcvpor TYPE c LENGTH 10 VALUE `SAPXYZ`,
        rcvprt TYPE c LENGTH 2 VALUE `KU`,
        rcvprn TYPE c LENGTH 10 VALUE `0000001000`,
        credat TYPE d VALUE '20270115',
        cretim TYPE t VALUE '101112',
        upddat TYPE d VALUE '20270116',
        updtim TYPE t VALUE '111213',
      END OF ls_row.
    DATA ls_idoc TYPE zabaputil_cl_util_util_context=>ty_s_idoc.
    DATA temp893 TYPE d.
    DATA temp894 TYPE t.
    DATA temp895 TYPE d.
    DATA temp896 TYPE t.
    ls_idoc = zabaputil_cl_util_util_context=>idoc_map_row( ls_row ).
    cl_abap_unit_assert=>assert_equals( exp = `0000000000004711`
                                        act = ls_idoc-docnum ).
    cl_abap_unit_assert=>assert_equals( exp = `51`
                                        act = ls_idoc-status ).
    cl_abap_unit_assert=>assert_equals( exp = `2`
                                        act = ls_idoc-direction ).
    cl_abap_unit_assert=>assert_equals( exp = `ORDERS`
                                        act = ls_idoc-message_type ).
    cl_abap_unit_assert=>assert_equals( exp = `ORDERS05`
                                        act = ls_idoc-basic_type ).
    cl_abap_unit_assert=>assert_equals( exp = `ZORDERS05`
                                        act = ls_idoc-extension ).
    cl_abap_unit_assert=>assert_equals( exp = `SAPABC`
                                        act = ls_idoc-sender_port ).
    cl_abap_unit_assert=>assert_equals( exp = `LS`
                                        act = ls_idoc-sender_type ).
    cl_abap_unit_assert=>assert_equals( exp = `ABCCLNT100`
                                        act = ls_idoc-sender_partner ).
    cl_abap_unit_assert=>assert_equals( exp = `SAPXYZ`
                                        act = ls_idoc-receiver_port ).
    cl_abap_unit_assert=>assert_equals( exp = `KU`
                                        act = ls_idoc-receiver_type ).
    cl_abap_unit_assert=>assert_equals( exp = `0000001000`
                                        act = ls_idoc-receiver_partner ).
    temp893 = '20270115'.
    cl_abap_unit_assert=>assert_equals( exp = temp893
                                        act = ls_idoc-created_date ).
    temp894 = '101112'.
    cl_abap_unit_assert=>assert_equals( exp = temp894
                                        act = ls_idoc-created_time ).
    temp895 = '20270116'.
    cl_abap_unit_assert=>assert_equals( exp = temp895
                                        act = ls_idoc-changed_date ).
    temp896 = '111213'.
    cl_abap_unit_assert=>assert_equals( exp = temp896
                                        act = ls_idoc-changed_time ).
  ENDMETHOD.

  METHOD idoc_text.
    cl_abap_unit_assert=>assert_equals( exp = `Partner 1000 of type KU not found`
                                        act = zabaputil_cl_util_util_context=>idoc_status_text(
                                                  text = `Partner & of type & not found`
                                                  v1   = `1000`
                                                  v2   = `KU` ) ).
    " by number, in any order
    cl_abap_unit_assert=>assert_equals( exp = `KU 1000`
                                        act = zabaputil_cl_util_util_context=>idoc_status_text(
                                                  text = `&2 &1`
                                                  v1   = `1000`
                                                  v2   = `KU` ) ).
    " a value that holds the placeholder is not read again
    cl_abap_unit_assert=>assert_equals( exp = `A&B and C`
                                        act = zabaputil_cl_util_util_context=>idoc_status_text(
                                                  text = `& and &`
                                                  v1   = `A&B`
                                                  v2   = `C` ) ).
    " more placeholders than values
    cl_abap_unit_assert=>assert_equals( exp = `a b c d`
                                        act = zabaputil_cl_util_util_context=>idoc_status_text(
                                                  text = `& & & & &`
                                                  v1   = `a`
                                                  v2   = `b`
                                                  v3   = `c`
                                                  v4   = `d` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `no placeholder`
                                        act = zabaputil_cl_util_util_context=>idoc_status_text( `no placeholder` ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>idoc_status_text( `` ) ).
  ENDMETHOD.

  METHOD idoc_status_row.
    DATA:
      BEGIN OF ls_row,
        docnum TYPE n LENGTH 16 VALUE `0000000000004711`,
        logdat TYPE d VALUE '20270115',
        logtim TYPE t VALUE '101112',
        countr TYPE n LENGTH 16 VALUE `0000000000000002`,
        status TYPE c LENGTH 2 VALUE `51`,
        uname  TYPE c LENGTH 12 VALUE `DEVELOPER`,
        repid  TYPE c LENGTH 30 VALUE `SAPLZORDERS`,
        statxt TYPE c LENGTH 70 VALUE `Material & does not exist in plant &`,
        segnum TYPE n LENGTH 6 VALUE `000003`,
        segfld TYPE c LENGTH 30 VALUE `MATNR`,
        stapa1 TYPE c LENGTH 50 VALUE `M-01`,
        stapa2 TYPE c LENGTH 50 VALUE `1000`,
        stapa3 TYPE c LENGTH 50,
        stapa4 TYPE c LENGTH 50,
        statyp TYPE c LENGTH 1 VALUE `E`,
        stamid TYPE c LENGTH 20 VALUE `ZMSG`,
        stamno TYPE n LENGTH 3 VALUE `017`,
      END OF ls_row.
    DATA ls_status TYPE zabaputil_cl_util_util_context=>ty_s_idoc_status.
    DATA temp897 TYPE d.
    DATA temp898 TYPE t.
    ls_status = zabaputil_cl_util_util_context=>idoc_map_status( ls_row ).
    cl_abap_unit_assert=>assert_equals( exp = `0000000000000002`
                                        act = ls_status-counter ).
    temp897 = '20270115'.
    cl_abap_unit_assert=>assert_equals( exp = temp897
                                        act = ls_status-date ).
    temp898 = '101112'.
    cl_abap_unit_assert=>assert_equals( exp = temp898
                                        act = ls_status-time ).
    cl_abap_unit_assert=>assert_equals( exp = `51`
                                        act = ls_status-status ).
    cl_abap_unit_assert=>assert_equals( exp = `Material M-01 does not exist in plant 1000`
                                        act = ls_status-text ).
    cl_abap_unit_assert=>assert_equals( exp = `E`
                                        act = ls_status-msgtype ).
    cl_abap_unit_assert=>assert_equals( exp = `ZMSG`
                                        act = ls_status-msgid ).
    cl_abap_unit_assert=>assert_equals( exp = `017`
                                        act = ls_status-msgno ).
    cl_abap_unit_assert=>assert_equals( exp = `DEVELOPER`
                                        act = ls_status-user ).
    cl_abap_unit_assert=>assert_equals( exp = `SAPLZORDERS`
                                        act = ls_status-program ).
    cl_abap_unit_assert=>assert_equals( exp = `000003`
                                        act = ls_status-segment ).
    cl_abap_unit_assert=>assert_equals( exp = `MATNR`
                                        act = ls_status-field ).
  ENDMETHOD.

  METHOD dump_flist.
    DATA lt_field TYPE zabaputil_cl_util_util_context=>ty_t_name_value.
    FIELD-SYMBOLS <temp899> LIKE LINE OF lt_field.
    DATA temp900 LIKE sy-tabix.
    FIELD-SYMBOLS <temp901> LIKE LINE OF lt_field.
    DATA temp902 LIKE sy-tabix.
    FIELD-SYMBOLS <temp903> LIKE LINE OF lt_field.
    DATA temp904 LIKE sy-tabix.
    FIELD-SYMBOLS <temp905> LIKE LINE OF lt_field.
    DATA temp906 LIKE sy-tabix.
    FIELD-SYMBOLS <temp907> LIKE LINE OF lt_field.
    DATA temp908 LIKE sy-tabix.
    FIELD-SYMBOLS <temp909> LIKE LINE OF lt_field.
    DATA temp910 LIKE sy-tabix.
    lt_field = zabaputil_cl_util_util_context=>dump_parse_flist( `FC014MESSAGE_TYPE_XAP008SAPLZFOOAI004ZINC` ).
    cl_abap_unit_assert=>assert_equals( exp = 3
                                        act = lines( lt_field ) ).
    temp900 = sy-tabix.
    READ TABLE lt_field INDEX 1 ASSIGNING <temp899>.
    sy-tabix = temp900.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `FC`
                                        act = <temp899>-n ).
    temp902 = sy-tabix.
    READ TABLE lt_field INDEX 1 ASSIGNING <temp901>.
    sy-tabix = temp902.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `MESSAGE_TYPE_X`
                                        act = <temp901>-v ).
    temp904 = sy-tabix.
    READ TABLE lt_field INDEX 2 ASSIGNING <temp903>.
    sy-tabix = temp904.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `AP`
                                        act = <temp903>-n ).
    temp906 = sy-tabix.
    READ TABLE lt_field INDEX 2 ASSIGNING <temp905>.
    sy-tabix = temp906.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `SAPLZFOO`
                                        act = <temp905>-v ).
    temp908 = sy-tabix.
    READ TABLE lt_field INDEX 3 ASSIGNING <temp907>.
    sy-tabix = temp908.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `ZINC`
                                        act = <temp907>-v ).
    " a value cut off at the end of the row, and what is no field list
    lt_field = zabaputil_cl_util_util_context=>dump_parse_flist( `FC020TIME_OUT` ).
    temp910 = sy-tabix.
    READ TABLE lt_field INDEX 1 ASSIGNING <temp909>.
    sy-tabix = temp910.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `TIME_OUT`
                                        act = <temp909>-v ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>dump_parse_flist( `` ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>dump_parse_flist( `no field list` ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>dump_parse_flist( `FC` ) ).
  ENDMETHOD.

  METHOD dump_row.
    DATA:
      BEGIN OF ls_row,
        datum TYPE d VALUE '20270115',
        uzeit TYPE t VALUE '101112',
        ahost TYPE c LENGTH 32 VALUE `host01_ABC_00`,
        uname TYPE c LENGTH 12 VALUE `DEVELOPER`,
        mandt TYPE c LENGTH 3 VALUE `100`,
        modno TYPE c LENGTH 3 VALUE `007`,
        seqno TYPE c LENGTH 3 VALUE `000`,
        flist TYPE c LENGTH 200 VALUE `FC014MESSAGE_TYPE_XAP008SAPLZFOO`,
      END OF ls_row.
    DATA ls_dump TYPE zabaputil_cl_util_util_context=>ty_s_dump.
    DATA temp911 TYPE d.
    DATA temp912 TYPE t.
    ls_dump = zabaputil_cl_util_util_context=>dump_map_row( ls_row ).
    temp911 = '20270115'.
    cl_abap_unit_assert=>assert_equals( exp = temp911
                                        act = ls_dump-date ).
    temp912 = '101112'.
    cl_abap_unit_assert=>assert_equals( exp = temp912
                                        act = ls_dump-time ).
    cl_abap_unit_assert=>assert_equals( exp = `host01_ABC_00`
                                        act = ls_dump-host ).
    cl_abap_unit_assert=>assert_equals( exp = `DEVELOPER`
                                        act = ls_dump-user ).
    cl_abap_unit_assert=>assert_equals( exp = `100`
                                        act = ls_dump-client ).
    cl_abap_unit_assert=>assert_equals( exp = `007`
                                        act = ls_dump-modno ).
    cl_abap_unit_assert=>assert_equals( exp = `MESSAGE_TYPE_X`
                                        act = ls_dump-runtime_error ).
    cl_abap_unit_assert=>assert_equals( exp = `SAPLZFOO`
                                        act = ls_dump-program ).
  ENDMETHOD.

  METHOD searches_answer.
    " nothing that matches: no row - or the method raises, on ABAP Cloud
    " and in a runtime without the tables and modules
    DATA temp913 TYPE zabaputil_cl_util_util_context=>ty_t_range.
    DATA temp914 LIKE LINE OF temp913.
    DATA lt_none LIKE temp913.
    CLEAR temp913.
    temp914-sign = `I`.
    temp914-option = `EQ`.
    temp914-low = `ZABAPUTIL_NONE`.
    INSERT temp914 INTO TABLE temp913.
    lt_none = temp913.
    TRY.
        cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>trfc_search( t_dest = lt_none ) ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
    TRY.
        cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>qrfc_out_get_overview(
                                                 qname = `ZABAPUTIL_NO_SUCH_QUEUE` ) ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
    TRY.
        cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>idoc_search(
                                                 t_message_type = lt_none
                                                 t_partner      = lt_none
                                                 date_from      = '20270101' ) ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
    TRY.
        cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>idoc_get_status( `` ) ).
        cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>idoc_get_status( `9999999999999999` ) ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
    TRY.
        cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>dump_search( t_user = lt_none ) ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
  ENDMETHOD.

  METHOD wf_id.
    DATA temp915 TYPE string_table.
    DATA lt_bad LIKE temp915.
    DATA lv_bad LIKE LINE OF lt_bad.
          DATA lx TYPE REF TO zabaputil_cx_util_util_error.
    cl_abap_unit_assert=>assert_equals( exp = `000000004711`
                                        act = zabaputil_cl_util_util_context=>wf_workitem_id( val    = ` 4711 `
                                                                                              method = `test` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `123456789012`
                                        act = zabaputil_cl_util_util_context=>wf_workitem_id( val    = `123456789012`
                                                                                              method = `test` ) ).
    CLEAR temp915.
    INSERT `` INTO TABLE temp915.
    INSERT `0` INTO TABLE temp915.
    INSERT `47a1` INTO TABLE temp915.
    INSERT `1234567890123` INTO TABLE temp915.
    INSERT `4711' OR '1` INTO TABLE temp915.
    lt_bad = temp915.
    LOOP AT lt_bad INTO lv_bad.
      TRY.
          zabaputil_cl_util_util_context=>wf_workitem_id( val    = lv_bad
                                                          method = `test` ).
          cl_abap_unit_assert=>fail( |no exception for { lv_bad }| ).
        CATCH zabaputil_cx_util_util_error INTO lx.
          cl_abap_unit_assert=>assert_char_cp( act = lx->get_text( )
                                               exp = `test:*` ).
      ENDTRY.
    ENDLOOP.
  ENDMETHOD.

  METHOD wf_messages.
    TYPES:
      BEGIN OF ty_s_line,
        msg_type TYPE c LENGTH 1,
        line     TYPE c LENGTH 132,
      END OF ty_s_line.
    TYPES temp46 TYPE STANDARD TABLE OF ty_s_line WITH DEFAULT KEY.
DATA lt_line TYPE temp46.
    DATA temp917 LIKE lt_line.
    DATA temp918 LIKE LINE OF temp917.
    DATA temp919 TYPE ty_s_line.
    DATA temp920 TYPE ty_s_line.

    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>wf_message_text( lt_line ) ).
    CLEAR temp917.
    temp918-msg_type = `S`.
    temp918-line = `Work item read`.
    INSERT temp918 INTO TABLE temp917.
    temp918-msg_type = `I`.
    temp918-line = ``.
    INSERT temp918 INTO TABLE temp917.
    temp918-msg_type = `W`.
    temp918-line = `Deadline missed`.
    INSERT temp918 INTO TABLE temp917.
    lt_line = temp917.
    cl_abap_unit_assert=>assert_equals( exp = `Work item read; Deadline missed`
                                        act = zabaputil_cl_util_util_context=>wf_message_text( lt_line ) ).
    " the errors alone where there are any
    CLEAR temp919.
    temp919-msg_type = `E`.
    temp919-line = `Work item is locked`.
    INSERT temp919 INTO TABLE lt_line.
    CLEAR temp920.
    temp920-msg_type = `A`.
    temp920-line = `No authorization`.
    INSERT temp920 INTO TABLE lt_line.
    cl_abap_unit_assert=>assert_equals( exp = `Work item is locked; No authorization`
                                        act = zabaputil_cl_util_util_context=>wf_message_text( lt_line ) ).
  ENDMETHOD.

  METHOD wf_item_row.
    DATA:
      BEGIN OF ls_row,
        wi_id      TYPE n LENGTH 12 VALUE `000000004711`,
        wi_text    TYPE c LENGTH 120 VALUE `Release purchase order 4500000001`,
        wi_cd      TYPE d VALUE '20270115',
        wi_ct      TYPE t VALUE '101112',
        wi_stat    TYPE c LENGTH 12 VALUE `READY`,
        wi_prio    TYPE n LENGTH 1 VALUE `5`,
        wi_rh_task TYPE c LENGTH 14 VALUE `TS00008267`,
        wi_creator TYPE c LENGTH 14 VALUE `WF-BATCH`,
        wi_forw_by TYPE c LENGTH 12 VALUE `MANAGER`,
        wi_led     TYPE d VALUE '20270120',
        wi_let     TYPE t VALUE '180000',
      END OF ls_row.
    DATA ls_item TYPE zabaputil_cl_util_util_context=>ty_s_wf_item.
    DATA temp921 TYPE d.
    DATA temp922 TYPE t.
    DATA temp923 TYPE d.
    DATA temp924 TYPE t.
    ls_item = zabaputil_cl_util_util_context=>wf_map_item( ls_row ).
    cl_abap_unit_assert=>assert_equals( exp = `000000004711`
                                        act = ls_item-workitem_id ).
    cl_abap_unit_assert=>assert_equals( exp = `TS00008267`
                                        act = ls_item-task_id ).
    cl_abap_unit_assert=>assert_equals( exp = `Release purchase order 4500000001`
                                        act = ls_item-text ).
    cl_abap_unit_assert=>assert_equals( exp = `READY`
                                        act = ls_item-status ).
    cl_abap_unit_assert=>assert_equals( exp = `5`
                                        act = ls_item-priority ).
    temp921 = '20270115'.
    cl_abap_unit_assert=>assert_equals( exp = temp921
                                        act = ls_item-created_date ).
    temp922 = '101112'.
    cl_abap_unit_assert=>assert_equals( exp = temp922
                                        act = ls_item-created_time ).
    temp923 = '20270120'.
    cl_abap_unit_assert=>assert_equals( exp = temp923
                                        act = ls_item-due_date ).
    temp924 = '180000'.
    cl_abap_unit_assert=>assert_equals( exp = temp924
                                        act = ls_item-due_time ).
    cl_abap_unit_assert=>assert_equals( exp = `WF-BATCH`
                                        act = ls_item-creator ).
    cl_abap_unit_assert=>assert_equals( exp = `MANAGER`
                                        act = ls_item-forwarded_by ).
    cl_abap_unit_assert=>assert_true( ls_item-is_decision ).
    " another task is no user decision
    ls_row-wi_rh_task = `TS20000166`.
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>wf_map_item( ls_row )-is_decision ).
  ENDMETHOD.

  METHOD wf_commit.
    DATA lt_param TYPE zabaputil_cl_util_util_context=>ty_t_name_value.
    FIELD-SYMBOLS <temp925> LIKE LINE OF lt_param.
    DATA temp926 LIKE sy-tabix.
    FIELD-SYMBOLS <temp927> LIKE LINE OF lt_param.
    DATA temp928 LIKE sy-tabix.
    FIELD-SYMBOLS <temp929> LIKE LINE OF lt_param.
    DATA temp930 LIKE sy-tabix.
    FIELD-SYMBOLS <temp931> LIKE LINE OF lt_param.
    DATA temp932 LIKE sy-tabix.
    lt_param = zabaputil_cl_util_util_context=>wf_commit_param( abap_true ).
    cl_abap_unit_assert=>assert_equals( exp = 1
                                        act = lines( lt_param ) ).
    temp926 = sy-tabix.
    READ TABLE lt_param INDEX 1 ASSIGNING <temp925>.
    sy-tabix = temp926.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `DO_COMMIT`
                                        act = <temp925>-n ).
    temp928 = sy-tabix.
    READ TABLE lt_param INDEX 1 ASSIGNING <temp927>.
    sy-tabix = temp928.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `X`
                                        act = <temp927>-v ).
    lt_param = zabaputil_cl_util_util_context=>wf_commit_param( abap_false ).
    temp930 = sy-tabix.
    READ TABLE lt_param INDEX 1 ASSIGNING <temp929>.
    sy-tabix = temp930.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `DO_COMMIT`
                                        act = <temp929>-n ).
    temp932 = sy-tabix.
    READ TABLE lt_param INDEX 1 ASSIGNING <temp931>.
    sy-tabix = temp932.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_initial( condense( <temp931>-v ) ).
  ENDMETHOD.

  METHOD wf_calls_refuse.
    " an id that is no work item id, no decision, no user: refused before
    " any module is called (on ABAP Cloud the method itself is refused)
    TRY.
        zabaputil_cl_util_util_context=>wf_get_detail( `abc` ).
        cl_abap_unit_assert=>fail( `wf_get_detail: no exception` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
    TRY.
        zabaputil_cl_util_util_context=>wf_decide( workitem_id  = `4711`
                                                   decision_key = `` ).
        cl_abap_unit_assert=>fail( `wf_decide: no exception` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
    TRY.
        zabaputil_cl_util_util_context=>wf_complete( `` ).
        cl_abap_unit_assert=>fail( `wf_complete: no exception` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
    TRY.
        zabaputil_cl_util_util_context=>wf_reserve( `x` ).
        cl_abap_unit_assert=>fail( `wf_reserve: no exception` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
    TRY.
        zabaputil_cl_util_util_context=>wf_release( `x` ).
        cl_abap_unit_assert=>fail( `wf_release: no exception` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
    TRY.
        zabaputil_cl_util_util_context=>wf_forward( workitem_id = `4711`
                                                    user        = `` ).
        cl_abap_unit_assert=>fail( `wf_forward: no exception` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
    TRY.
        zabaputil_cl_util_util_context=>wf_get_worklist( user = `ZABAPUTIL_NO` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
  ENDMETHOD.

ENDCLASS.


CLASS ltcl_text_struct_ops DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.

    TYPES:
      BEGIN OF ty_s_key,
        plant TYPE c LENGTH 4,
        item  TYPE n LENGTH 3,
      END OF ty_s_key.
    TYPES:
      BEGIN OF ty_s_record,
        id   TYPE c LENGTH 5,
        key  TYPE ty_s_key,
        date TYPE d,
        text TYPE c LENGTH 6,
      END OF ty_s_record.
    TYPES:
      BEGIN OF ty_s_mixed,
        id     TYPE c LENGTH 5,
        amount TYPE i,
      END OF ty_s_mixed.
    TYPES:
      BEGIN OF ty_s_flight,
        carrid TYPE string,
        price  TYPE i,
      END OF ty_s_flight.
    TYPES ty_t_flight TYPE STANDARD TABLE OF ty_s_flight WITH DEFAULT KEY.

    METHODS wrap_words                FOR TESTING RAISING cx_static_check.
    METHODS wrap_long_word            FOR TESTING RAISING cx_static_check.
    METHODS wrap_line_feeds           FOR TESTING RAISING cx_static_check.
    METHODS wrap_edge_cases           FOR TESTING RAISING cx_static_check.
    METHODS split_by_length           FOR TESTING RAISING cx_static_check.
    METHODS reverse                   FOR TESTING RAISING cx_static_check.
    METHODS contains_component        FOR TESTING RAISING cx_static_check.
    METHODS contains_table_line       FOR TESTING RAISING cx_static_check.
    METHODS struct_contains_value     FOR TESTING RAISING cx_static_check.
    METHODS struct_to_text            FOR TESTING RAISING cx_static_check.
    METHODS text_to_struct            FOR TESTING RAISING cx_static_check.
    METHODS text_to_struct_short      FOR TESTING RAISING cx_static_check.
    METHODS struct_text_not_charlike  FOR TESTING RAISING cx_static_check.
    METHODS class_inherits            FOR TESTING RAISING cx_static_check.
    METHODS fm_exists                 FOR TESTING RAISING cx_static_check.
    METHODS fm_text                   FOR TESTING RAISING cx_static_check.
    METHODS tvarvc_unknown            FOR TESTING RAISING cx_static_check.
    METHODS work_process              FOR TESTING RAISING cx_static_check.

ENDCLASS.


CLASS ltcl_text_struct_ops IMPLEMENTATION.

  METHOD wrap_words.
    DATA lt_lines TYPE string_table.
    DATA temp933 TYPE string_table.
    DATA temp935 TYPE string_table.
    lt_lines = zabaputil_cl_util_util_context=>c_wrap( val   = `The quick brown fox jumps`
                                                             width = 10 ).
    CLEAR temp933.
    INSERT `The quick` INTO TABLE temp933.
    INSERT `brown fox` INTO TABLE temp933.
    INSERT `jumps` INTO TABLE temp933.
    cl_abap_unit_assert=>assert_equals( exp = temp933
                                        act = lt_lines ).
    " several blanks in a row count as one
    lt_lines = zabaputil_cl_util_util_context=>c_wrap( val   = `one   two`
                                                       width = 20 ).
    CLEAR temp935.
    INSERT `one two` INTO TABLE temp935.
    cl_abap_unit_assert=>assert_equals( exp = temp935
                                        act = lt_lines ).
  ENDMETHOD.

  METHOD wrap_long_word.
    DATA lt_lines TYPE string_table.
    DATA temp937 TYPE string_table.
    lt_lines = zabaputil_cl_util_util_context=>c_wrap( val   = `ab abcdefghij c`
                                                             width = 4 ).
    CLEAR temp937.
    INSERT `ab` INTO TABLE temp937.
    INSERT `abcd` INTO TABLE temp937.
    INSERT `efgh` INTO TABLE temp937.
    INSERT `ij c` INTO TABLE temp937.
    cl_abap_unit_assert=>assert_equals( exp = temp937
                                        act = lt_lines ).
  ENDMETHOD.

  METHOD wrap_line_feeds.
    DATA lv_text TYPE string.
    DATA lt_lines TYPE string_table.
    DATA temp939 TYPE string_table.
    lv_text = |first line{ cl_abap_char_utilities=>cr_lf }{ cl_abap_char_utilities=>newline }second|.
    lt_lines = zabaputil_cl_util_util_context=>c_wrap( val   = lv_text
                                                             width = 6 ).
    CLEAR temp939.
    INSERT `first` INTO TABLE temp939.
    INSERT `line` INTO TABLE temp939.
    INSERT `` INTO TABLE temp939.
    INSERT `second` INTO TABLE temp939.
    cl_abap_unit_assert=>assert_equals( exp = temp939
                                        act = lt_lines ).
  ENDMETHOD.

  METHOD wrap_edge_cases.
    DATA temp941 TYPE string_table.
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>c_wrap( val   = ``
                                                                                 width = 10 ) ).
    CLEAR temp941.
    INSERT `a b c` INTO TABLE temp941.
    cl_abap_unit_assert=>assert_equals( exp = temp941
                                        act = zabaputil_cl_util_util_context=>c_wrap( val   = `a b c`
                                                                                      width = 0 ) ).
  ENDMETHOD.

  METHOD split_by_length.
    DATA temp943 TYPE string_table.
    DATA temp945 TYPE string_table.
    DATA temp947 TYPE string_table.
    CLEAR temp943.
    INSERT `abc` INTO TABLE temp943.
    INSERT `def` INTO TABLE temp943.
    INSERT `g` INTO TABLE temp943.
    cl_abap_unit_assert=>assert_equals( exp = temp943
                                        act = zabaputil_cl_util_util_context=>c_split_by_length( val = `abcdefg`
                                                                                                 len = 3 ) ).
    CLEAR temp945.
    INSERT `abc` INTO TABLE temp945.
    INSERT `def` INTO TABLE temp945.
    cl_abap_unit_assert=>assert_equals( exp = temp945
                                        act = zabaputil_cl_util_util_context=>c_split_by_length( val = `abcdef`
                                                                                                 len = 3 ) ).
    CLEAR temp947.
    INSERT `abc` INTO TABLE temp947.
    cl_abap_unit_assert=>assert_equals( exp = temp947
                                        act = zabaputil_cl_util_util_context=>c_split_by_length( val = `abc`
                                                                                                 len = 0 ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>c_split_by_length( val = ``
                                                                                            len = 3 ) ).
  ENDMETHOD.

  METHOD reverse.
    DATA temp949 TYPE string_table.
    DATA lt_tab LIKE temp949.
    DATA temp951 TYPE string_table.
    DATA lt_empty TYPE string_table.
    CLEAR temp949.
    INSERT `a` INTO TABLE temp949.
    INSERT `b` INTO TABLE temp949.
    INSERT `c` INTO TABLE temp949.
    lt_tab = temp949.
    zabaputil_cl_util_util_context=>itab_reverse( CHANGING tab = lt_tab ).
    CLEAR temp951.
    INSERT `c` INTO TABLE temp951.
    INSERT `b` INTO TABLE temp951.
    INSERT `a` INTO TABLE temp951.
    cl_abap_unit_assert=>assert_equals( exp = temp951
                                        act = lt_tab ).

    zabaputil_cl_util_util_context=>itab_reverse( CHANGING tab = lt_empty ).
    cl_abap_unit_assert=>assert_initial( lt_empty ).
  ENDMETHOD.

  METHOD contains_component.
    DATA temp953 TYPE ty_t_flight.
    DATA temp954 LIKE LINE OF temp953.
    DATA lt_flights LIKE temp953.
    CLEAR temp953.
    temp954-carrid = `LH`.
    temp954-price = 100.
    INSERT temp954 INTO TABLE temp953.
    temp954-carrid = `AA`.
    temp954-price = 200.
    INSERT temp954 INTO TABLE temp953.
    lt_flights = temp953.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>itab_contains( tab       = lt_flights
                                                                                     fieldname = `carrid`
                                                                                     val       = `AA` ) ).
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>itab_contains( tab       = lt_flights
                                                                                     fieldname = `PRICE`
                                                                                     val       = 200 ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>itab_contains( tab       = lt_flights
                                                                                      fieldname = `CARRID`
                                                                                      val       = `UA` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>itab_contains( tab       = lt_flights
                                                                                      fieldname = `NO_SUCH_FIELD`
                                                                                      val       = `AA` ) ).
  ENDMETHOD.

  METHOD contains_table_line.
    DATA temp955 TYPE string_table.
    DATA lt_tab LIKE temp955.
    CLEAR temp955.
    INSERT `a` INTO TABLE temp955.
    INSERT `b` INTO TABLE temp955.
    lt_tab = temp955.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>itab_contains( tab = lt_tab
                                                                                     val = `b` ) ).
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>itab_contains( tab       = lt_tab
                                                                                     fieldname = `table_line`
                                                                                     val       = `a` ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>itab_contains( tab = lt_tab
                                                                                      val = `c` ) ).
  ENDMETHOD.

  METHOD struct_contains_value.
    DATA temp957 TYPE ty_s_flight.
    DATA ls_flight LIKE temp957.
    CLEAR temp957.
    temp957-carrid = `LH`.
    temp957-price = 100.
    ls_flight = temp957.
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>data_contains_value( struct = ls_flight
                                                                                           val    = `LH` ) ).
    cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>data_contains_value( struct = ls_flight
                                                                                           val    = 100 ) ).
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>data_contains_value( struct = ls_flight
                                                                                            val    = `AA` ) ).
    " no structure - nothing to search
    cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>data_contains_value( struct = `LH`
                                                                                            val    = `LH` ) ).
  ENDMETHOD.

  METHOD struct_to_text.
    DATA ls_record TYPE ty_s_record.
    ls_record-id        = `AB`.
    ls_record-key-plant = `1000`.
    ls_record-key-item  = `7`.
    ls_record-date      = `20240229`.
    ls_record-text      = `xy`.
    cl_abap_unit_assert=>assert_equals( exp = `AB   100000720240229xy    `
                                        act = zabaputil_cl_util_util_context=>conv_struct_to_text( ls_record ) ).
  ENDMETHOD.

  METHOD text_to_struct.
    DATA ls_record TYPE ty_s_record.
    zabaputil_cl_util_util_context=>conv_text_to_struct( EXPORTING val    = `AB   100000720240229xy    ignored`
                                                         IMPORTING result = ls_record ).
    cl_abap_unit_assert=>assert_equals( exp = `AB`
                                        act = ls_record-id ).
    cl_abap_unit_assert=>assert_equals( exp = `1000`
                                        act = ls_record-key-plant ).
    cl_abap_unit_assert=>assert_equals( exp = `007`
                                        act = ls_record-key-item ).
    cl_abap_unit_assert=>assert_equals( exp = `20240229`
                                        act = ls_record-date ).
    cl_abap_unit_assert=>assert_equals( exp = `xy`
                                        act = ls_record-text ).
  ENDMETHOD.

  METHOD text_to_struct_short.
    DATA ls_record TYPE ty_s_record.
    ls_record-text = `old`.
    " the text ends inside the key: the item and what follows stay initial
    zabaputil_cl_util_util_context=>conv_text_to_struct( EXPORTING val    = `AB   10`
                                                         IMPORTING result = ls_record ).
    cl_abap_unit_assert=>assert_equals( exp = `10`
                                        act = ls_record-key-plant ).
    cl_abap_unit_assert=>assert_initial( ls_record-key-item ).
    cl_abap_unit_assert=>assert_initial( ls_record-date ).
    cl_abap_unit_assert=>assert_initial( ls_record-text ).

    " blanks are no date
    zabaputil_cl_util_util_context=>conv_text_to_struct( EXPORTING val    = `AB   1000007        xy`
                                                         IMPORTING result = ls_record ).
    cl_abap_unit_assert=>assert_initial( ls_record-date ).
    cl_abap_unit_assert=>assert_equals( exp = `xy`
                                        act = ls_record-text ).
  ENDMETHOD.

  METHOD struct_text_not_charlike.
    DATA ls_mixed TYPE ty_s_mixed.
        DATA lx_to_text TYPE REF TO zabaputil_cx_util_util_error.
        DATA lx_to_struct TYPE REF TO zabaputil_cx_util_util_error.
    TRY.
        zabaputil_cl_util_util_context=>conv_struct_to_text( ls_mixed ).
        cl_abap_unit_assert=>fail( `a numeric component must raise` ).
      CATCH zabaputil_cx_util_util_error INTO lx_to_text.
        cl_abap_unit_assert=>assert_not_initial( lx_to_text->get_text( ) ).
    ENDTRY.
    TRY.
        zabaputil_cl_util_util_context=>conv_text_to_struct( EXPORTING val    = `AB   1`
                                                             IMPORTING result = ls_mixed ).
        cl_abap_unit_assert=>fail( `a numeric component must raise` ).
      CATCH zabaputil_cx_util_util_error INTO lx_to_struct.
        cl_abap_unit_assert=>assert_not_initial( lx_to_struct->get_text( ) ).
    ENDTRY.
  ENDMETHOD.

  METHOD class_inherits.
    cl_abap_unit_assert=>assert_true(
        zabaputil_cl_util_util_context=>rtti_check_class_inherits( class      = `zabaputil_cx_util_util_error`
                                                                   superclass = `CX_NO_CHECK` ) ).
    cl_abap_unit_assert=>assert_true(
        zabaputil_cl_util_util_context=>rtti_check_class_inherits( class      = `ZABAPUTIL_CX_UTIL_UTIL_ERROR`
                                                                   superclass = `CX_ROOT` ) ).
    " a class is castable to itself
    cl_abap_unit_assert=>assert_true(
        zabaputil_cl_util_util_context=>rtti_check_class_inherits( class      = `ZABAPUTIL_CX_UTIL_UTIL_ERROR`
                                                                   superclass = `ZABAPUTIL_CX_UTIL_UTIL_ERROR` ) ).
    cl_abap_unit_assert=>assert_false(
        zabaputil_cl_util_util_context=>rtti_check_class_inherits( class      = `CX_ROOT`
                                                                   superclass = `ZABAPUTIL_CX_UTIL_UTIL_ERROR` ) ).
    cl_abap_unit_assert=>assert_false(
        zabaputil_cl_util_util_context=>rtti_check_class_inherits( class      = `ZCL_THIS_CLASS_DOES_NOT_EXIST`
                                                                   superclass = `CX_ROOT` ) ).
    " an interface is no class
    cl_abap_unit_assert=>assert_false(
        zabaputil_cl_util_util_context=>rtti_check_class_inherits( class      = `ZABAPUTIL_IF_UTIL_AJS`
                                                                   superclass = `ZABAPUTIL_IF_UTIL_AJS` ) ).
    cl_abap_unit_assert=>assert_false(
        zabaputil_cl_util_util_context=>rtti_check_class_inherits( class      = ``
                                                                   superclass = `CX_ROOT` ) ).
  ENDMETHOD.

  METHOD fm_exists.
        DATA lx TYPE REF TO zabaputil_cx_util_util_error.
    TRY.
        cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>sys_fm_check_exists( `` ) ).
        cl_abap_unit_assert=>assert_false(
            zabaputil_cl_util_util_context=>sys_fm_check_exists( `ZABAPUTIL_NO_SUCH_FUNCTION` ) ).
      CATCH zabaputil_cx_util_util_error INTO lx.
        " ABAP Cloud, or a runtime without the function directory
        cl_abap_unit_assert=>assert_not_initial( lx->get_text( ) ).
    ENDTRY.
  ENDMETHOD.

  METHOD fm_text.
        DATA lx TYPE REF TO zabaputil_cx_util_util_error.
    TRY.
        cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>sys_fm_get_text( `` ) ).
        cl_abap_unit_assert=>assert_initial(
            zabaputil_cl_util_util_context=>sys_fm_get_text( function = `ZABAPUTIL_NO_SUCH_FUNCTION`
                                                             langu    = `E` ) ).
      CATCH zabaputil_cx_util_util_error INTO lx.
        cl_abap_unit_assert=>assert_not_initial( lx->get_text( ) ).
    ENDTRY.
  ENDMETHOD.

  METHOD tvarvc_unknown.
        DATA lx TYPE REF TO zabaputil_cx_util_util_error.
    TRY.
        cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>param_get_tvarvc( `` ) ).
        cl_abap_unit_assert=>assert_initial(
            zabaputil_cl_util_util_context=>param_get_tvarvc( `ZABAPUTIL_NO_SUCH_VARIABLE` ) ).
        cl_abap_unit_assert=>assert_initial(
            zabaputil_cl_util_util_context=>param_get_tvarvc_range( `ZABAPUTIL_NO_SUCH_VARIABLE` ) ).
      CATCH zabaputil_cx_util_util_error INTO lx.
        cl_abap_unit_assert=>assert_not_initial( lx->get_text( ) ).
    ENDTRY.
  ENDMETHOD.

  METHOD work_process.
        DATA ls_work_process TYPE zabaputil_cl_util_util_context=>ty_s_work_process.
        DATA temp48 TYPE xsdboolean.
        DATA lx TYPE REF TO zabaputil_cx_util_util_error.
    TRY.
        ls_work_process = zabaputil_cl_util_util_context=>context_get_work_process( ).
        temp48 = boolc( ls_work_process-number >= 0 ).
        cl_abap_unit_assert=>assert_true( temp48 ).
      CATCH zabaputil_cx_util_util_error INTO lx.
        cl_abap_unit_assert=>assert_not_initial( lx->get_text( ) ).
    ENDTRY.
  ENDMETHOD.

ENDCLASS.


"! ================================================================
"! DICTIONARY, CLIENT, LOG HEADER AND TRANSPORT KEY READS
"! ================================================================
CLASS ltcl_system_reads DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.
    METHODS ddic_name_no_ddic    FOR TESTING RAISING cx_static_check.
    METHODS table_info_no_name   FOR TESTING RAISING cx_static_check.
    METHODS table_info_name      FOR TESTING RAISING cx_static_check.
    METHODS find_tables_empty    FOR TESTING RAISING cx_static_check.
    METHODS client_no_client     FOR TESTING RAISING cx_static_check.
    METHODS client_current       FOR TESTING RAISING cx_static_check.
    METHODS bal_headers_empty    FOR TESTING RAISING cx_static_check.
    METHODS bal_headers_unknown  FOR TESTING RAISING cx_static_check.
    METHODS bal_refresh_answers  FOR TESTING RAISING cx_static_check.
    METHODS tr_keys_empty        FOR TESTING RAISING cx_static_check.
    METHODS lock_owner_empty     FOR TESTING RAISING cx_static_check.

ENDCLASS.


CLASS ltcl_system_reads IMPLEMENTATION.

  METHOD ddic_name_no_ddic.
    DATA lo_none TYPE REF TO cl_abap_typedescr.
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>rtti_get_ddic_name( lo_none ) ).
    " a type of the language is no dictionary type
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>rtti_get_ddic_name(
                                             zabaputil_cl_util_util_context=>rtti_get_typedescr_by_data( `text` ) ) ).
  ENDMETHOD.

  METHOD table_info_no_name.
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>ddic_get_table_info( `` ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>ddic_get_table_info(
                                             `ZABAPUTIL_A_NAME_LONGER_THAN_THIRTY` ) ).
  ENDMETHOD.

  METHOD table_info_name.
    " never raises: the name comes back, the fields where the dictionary
    " of the runtime answers - and nothing is read without a row
    DATA ls_info TYPE zabaputil_cl_util_util_context=>ty_s_ddic_table_info.
    ls_info = zabaputil_cl_util_util_context=>ddic_get_table_info( ` zabaputil_none ` ).
    cl_abap_unit_assert=>assert_equals( exp = `ZABAPUTIL_NONE`
                                        act = ls_info-tabname ).
    cl_abap_unit_assert=>assert_false( ls_info-found ).
    cl_abap_unit_assert=>assert_initial( ls_info-tabclass ).
    cl_abap_unit_assert=>assert_initial( ls_info-contflag ).
    cl_abap_unit_assert=>assert_false( ls_info-clidep ).
    cl_abap_unit_assert=>assert_initial( ls_info-auth_group ).
    cl_abap_unit_assert=>assert_initial( ls_info-srcsystem ).
  ENDMETHOD.

  METHOD find_tables_empty.
        DATA temp958 TYPE zabaputil_cl_util_util_context=>ty_t_range.
    " an empty selection finds nothing, it does not read every table
    TRY.
        CLEAR temp958.
        cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>ddic_find_tables( temp958 ) ).
        cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_abap_cloud( ) ).
      CATCH zabaputil_cx_util_util_error.
        cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_abap_cloud( ) ).
    ENDTRY.
  ENDMETHOD.

  METHOD client_no_client.
    " the client goes into a condition: anything but three digits reads nothing
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>sys_get_client_settings( `` ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>sys_get_client_settings( `1234` ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>sys_get_client_settings( `0' ` ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>sys_get_client_settings( `A00` ) ).
  ENDMETHOD.

  METHOD client_current.
      DATA temp959 TYPE string.
    " never raises - T000 may not be there
    cl_abap_unit_assert=>assert_equals( exp = `999`
                                        act = zabaputil_cl_util_util_context=>sys_get_client_settings( `999` )-client ).
    IF sy-mandt IS NOT INITIAL.
      temp959 = sy-mandt.
      cl_abap_unit_assert=>assert_equals( exp = temp959
                                          act = zabaputil_cl_util_util_context=>sys_get_client_settings( )-client ).
    ENDIF.
  ENDMETHOD.

  METHOD bal_headers_empty.
        DATA temp960 TYPE string_table.
    " no handle reads nothing - FOR ALL ENTRIES of an empty table would read all
    TRY.
        CLEAR temp960.
        cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>bal_get_headers( temp960 ) ).
        cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_abap_cloud( ) ).
      CATCH zabaputil_cx_util_util_error.
        cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_abap_cloud( ) ).
    ENDTRY.
  ENDMETHOD.

  METHOD bal_headers_unknown.
        DATA temp961 TYPE string_table.
    TRY.
        CLEAR temp961.
        INSERT `ZABAPUTILNOSUCHHANDLE0` INTO TABLE temp961.
        cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>bal_get_headers(
                                                 temp961 ) ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
        " ABAP Cloud, or a runtime without the table
    ENDTRY.
  ENDMETHOD.

  METHOD bal_refresh_answers.
    " never raises: no handle, and a log that is not in memory
    DATA temp963 TYPE string_table.
    DATA temp964 TYPE string_table.
    CLEAR temp963.
    zabaputil_cl_util_util_context=>bal_refresh( temp963 ).
    CLEAR temp964.
    INSERT `ZABAPUTILNOSUCHHANDLE0` INTO TABLE temp964.
    zabaputil_cl_util_util_context=>bal_refresh( temp964 ).
  ENDMETHOD.

  METHOD tr_keys_empty.
        DATA temp966 TYPE zabaputil_cl_util_util_context=>ty_t_tr_table_key.
    " no row records nothing, whatever the task
    TRY.
        CLEAR temp966.
        zabaputil_cl_util_util_context=>tr_add_table_keys( task  = `ZZZK900000`
                                                           t_key = temp966 ).
        cl_abap_unit_assert=>assert_false( zabaputil_cl_util_util_context=>check_abap_cloud( ) ).
      CATCH zabaputil_cx_util_util_error.
        cl_abap_unit_assert=>assert_true( zabaputil_cl_util_util_context=>check_abap_cloud( ) ).
    ENDTRY.
  ENDMETHOD.

  METHOD lock_owner_empty.
    " the owner is the user holding a foreign lock - no lock, no owner
    DATA lv_owner TYPE string.
    DATA lv_result TYPE abap_bool.
    lv_owner = `before`.
    zabaputil_cl_util_util_context=>lock_call_function( EXPORTING val    = `ENQUEUE_EZABAPUTIL0`
                                                        IMPORTING result = lv_result
                                                                  owner  = lv_owner ).
    cl_abap_unit_assert=>assert_false( lv_result ).
    cl_abap_unit_assert=>assert_initial( lv_owner ).
  ENDMETHOD.

ENDCLASS.

CLASS ltcl_bus_search_help DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.
    METHODS default_quoted_literal     FOR TESTING.
    METHODS default_quoted_blank       FOR TESTING.
    METHODS default_system_field       FOR TESTING.
    METHODS default_system_field_lower FOR TESTING.
    METHODS default_system_field_unkn  FOR TESTING.
    METHODS default_empty              FOR TESTING.

ENDCLASS.

CLASS ltcl_bus_search_help IMPLEMENTATION.

  METHOD default_quoted_literal.

    cl_abap_unit_assert=>assert_equals( exp = `E`
                                        act = zabaputil_cl_util_util_context=>bus_search_help_default( `'E'` ) ).

  ENDMETHOD.

  METHOD default_quoted_blank.

    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>bus_search_help_default( `''` ) ).

  ENDMETHOD.

  METHOD default_system_field.

    DATA lv_exp TYPE string.

    lv_exp = sy-uname.
    cl_abap_unit_assert=>assert_equals( exp = lv_exp
                                        act = zabaputil_cl_util_util_context=>bus_search_help_default( `SY-UNAME` ) ).

  ENDMETHOD.

  METHOD default_system_field_lower.

    DATA lv_exp TYPE string.

    lv_exp = sy-uname.
    cl_abap_unit_assert=>assert_equals( exp = lv_exp
                                        act = zabaputil_cl_util_util_context=>bus_search_help_default( `sy-uname` ) ).

  ENDMETHOD.

  METHOD default_system_field_unkn.

    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>bus_search_help_default( `SY-NO_SUCH_FIELD` ) ).

  ENDMETHOD.

  METHOD default_empty.

    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>bus_search_help_default( `` ) ).

  ENDMETHOD.

ENDCLASS.

" helpers written for cloud-erp (2026-12), which kept private copies of
" them: German number format, statistics of a list of numbers, the last
" periods before a date, the number of a GS1 measure AI, a split at several
" separators, the one class of an interface and the worst message type
CLASS ltcl_cloud_erp_helpers DEFINITION DEFERRED.
CLASS zabaputil_cl_util_util_context DEFINITION LOCAL FRIENDS ltcl_cloud_erp_helpers.

CLASS ltcl_cloud_erp_helpers DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.
    METHODS number_decimal_comma     FOR TESTING.
    METHODS number_decimal_default   FOR TESTING.
    METHODS statistics_population    FOR TESTING.
    METHODS statistics_sample        FOR TESTING.
    METHODS statistics_empty         FOR TESTING.
    METHODS periods_before_date      FOR TESTING.
    METHODS periods_with_current     FOR TESTING.
    METHODS gs1_number               FOR TESTING.
    METHODS split_any_default        FOR TESTING.
    METHODS split_any_custom         FOR TESTING.
    METHODS class_single             FOR TESTING.
    METHODS class_single_ambiguous   FOR TESTING.
    METHODS create_impl_intf         FOR TESTING.
    METHODS create_impl_intf_wrong   FOR TESTING.
    METHODS create_by_intf           FOR TESTING.
    METHODS msg_type_rank            FOR TESTING.
    METHODS msg_type_worst           FOR TESTING.
    METHODS msg_worst_type_of_data   FOR TESTING.

ENDCLASS.

CLASS ltcl_cloud_erp_helpers IMPLEMENTATION.

  METHOD number_decimal_comma.

    DATA temp967 TYPE decfloat34.
    DATA temp968 TYPE decfloat34.
    DATA temp969 TYPE decfloat34.
    temp967 = '1234.5'.
    cl_abap_unit_assert=>assert_equals( exp = `1.234,5`
                                        act = zabaputil_cl_util_util_context=>conv_number_to_string(
                                                  val           = temp967
                                                  decimals      = 1
                                                  sep_thousands = '.'
                                                  sep_decimal   = ',' ) ).
    temp968 = '-1234567.891'.
    cl_abap_unit_assert=>assert_equals( exp = `-1.234.567,89`
                                        act = zabaputil_cl_util_util_context=>conv_number_to_string(
                                                  val           = temp968
                                                  decimals      = 2
                                                  sep_thousands = '.'
                                                  sep_decimal   = ',' ) ).
    temp969 = '3.14'.
    cl_abap_unit_assert=>assert_equals( exp = `3,14`
                                        act = zabaputil_cl_util_util_context=>conv_number_to_string(
                                                  val         = temp969
                                                  decimals    = 2
                                                  sep_decimal = ',' ) ).
    cl_abap_unit_assert=>assert_equals( exp = `1.000`
                                        act = zabaputil_cl_util_util_context=>conv_number_to_string(
                                                  val           = 1000
                                                  sep_thousands = '.'
                                                  sep_decimal   = ',' ) ).

  ENDMETHOD.

  METHOD number_decimal_default.

    " without sep_decimal, and with an initial one, the dot stays
    DATA temp970 TYPE decfloat34.
    DATA temp971 TYPE decfloat34.
    temp970 = '1234.5'.
    cl_abap_unit_assert=>assert_equals( exp = `1,234.5`
                                        act = zabaputil_cl_util_util_context=>conv_number_to_string(
                                                  val           = temp970
                                                  decimals      = 1
                                                  sep_thousands = ',' ) ).
    temp971 = '3.14'.
    cl_abap_unit_assert=>assert_equals( exp = `3.14`
                                        act = zabaputil_cl_util_util_context=>conv_number_to_string(
                                                  val         = temp971
                                                  decimals    = 2
                                                  sep_decimal = ' ' ) ).

  ENDMETHOD.

  METHOD statistics_population.

    TYPES temp47 TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
DATA lt_value TYPE temp47.

    DATA temp972 LIKE lt_value.
    DATA ls_stat TYPE zabaputil_cl_util_util_context=>ty_s_num_statistics.
    DATA temp974 TYPE decfloat34.
    DATA temp975 TYPE decfloat34.
    DATA temp976 TYPE decfloat34.
    DATA temp977 TYPE decfloat34.
    DATA temp978 TYPE decfloat34.
    DATA temp979 TYPE decfloat34.
    CLEAR temp972.
    INSERT 2 INTO TABLE temp972.
    INSERT 4 INTO TABLE temp972.
    INSERT 4 INTO TABLE temp972.
    INSERT 4 INTO TABLE temp972.
    INSERT 5 INTO TABLE temp972.
    INSERT 5 INTO TABLE temp972.
    INSERT 7 INTO TABLE temp972.
    INSERT 9 INTO TABLE temp972.
    lt_value = temp972.
    ls_stat = zabaputil_cl_util_util_context=>num_get_statistics( lt_value ).

    cl_abap_unit_assert=>assert_equals( exp = 8
                                        act = ls_stat-count ).
    temp974 = 40.
    cl_abap_unit_assert=>assert_equals( exp = temp974
                                        act = ls_stat-sum ).
    temp975 = 2.
    cl_abap_unit_assert=>assert_equals( exp = temp975
                                        act = ls_stat-min ).
    temp976 = 9.
    cl_abap_unit_assert=>assert_equals( exp = temp976
                                        act = ls_stat-max ).
    temp977 = 5.
    cl_abap_unit_assert=>assert_equals( exp = temp977
                                        act = ls_stat-mean ).
    temp978 = 2.
    cl_abap_unit_assert=>assert_equals( exp = temp978
                                        act = ls_stat-deviation ).
    temp979 = '0.4'.
    cl_abap_unit_assert=>assert_equals( exp = temp979
                                        act = ls_stat-variation ).

  ENDMETHOD.

  METHOD statistics_sample.

    TYPES ty_number TYPE p LENGTH 15 DECIMALS 3.
    TYPES temp48 TYPE STANDARD TABLE OF ty_number WITH DEFAULT KEY.
DATA lt_value TYPE temp48.

    DATA temp980 LIKE lt_value.
    DATA temp190 LIKE LINE OF temp980.
    DATA temp191 LIKE LINE OF temp980.
    DATA temp192 LIKE LINE OF temp980.
    DATA ls_stat TYPE zabaputil_cl_util_util_context=>ty_s_num_statistics.
    DATA temp982 TYPE decfloat34.
    DATA temp983 TYPE decfloat34.
    DATA temp984 TYPE decfloat34.
    DATA temp985 LIKE lt_value.
    DATA temp193 LIKE LINE OF temp985.
    DATA lv_value TYPE ty_number.
    DATA temp987 TYPE decfloat34.
    DATA temp988 LIKE lt_value.
    DATA temp194 LIKE LINE OF temp988.
    DATA temp195 LIKE LINE OF temp988.
    DATA temp990 TYPE decfloat34.
    DATA temp991 TYPE decfloat34.
    CLEAR temp980.
    temp190 = 0.
    INSERT temp190 INTO TABLE temp980.
    temp191 = 2.
    INSERT temp191 INTO TABLE temp980.
    temp192 = 4.
    INSERT temp192 INTO TABLE temp980.
    lt_value = temp980.
    ls_stat = zabaputil_cl_util_util_context=>num_get_statistics( val    = lt_value
                                                                        sample = abap_true ).
    temp982 = 2.
    cl_abap_unit_assert=>assert_equals( exp = temp982
                                        act = ls_stat-mean ).
    temp983 = 2.
    cl_abap_unit_assert=>assert_equals( exp = temp983
                                        act = ls_stat-deviation ).
    temp984 = 1.
    cl_abap_unit_assert=>assert_equals( exp = temp984
                                        act = ls_stat-variation ).

    " one value has no sample deviation; a mean of zero no variation
    CLEAR temp985.
    temp193 = 7.
    INSERT temp193 INTO TABLE temp985.
    lt_value = temp985.
    ls_stat = zabaputil_cl_util_util_context=>num_get_statistics( val    = lt_value
                                                                  sample = abap_true ).
    cl_abap_unit_assert=>assert_initial( ls_stat-deviation ).
    CLEAR lt_value.
    lv_value = '-1.5'.
    INSERT lv_value INTO TABLE lt_value.
    lv_value = '1.5'.
    INSERT lv_value INTO TABLE lt_value.
    ls_stat = zabaputil_cl_util_util_context=>num_get_statistics( lt_value ).
    temp987 = '1.5'.
    cl_abap_unit_assert=>assert_equals( exp = temp987
                                        act = ls_stat-deviation ).
    cl_abap_unit_assert=>assert_initial( ls_stat-variation ).

    " a mean that is no integer
    CLEAR temp988.
    temp194 = 1.
    INSERT temp194 INTO TABLE temp988.
    temp195 = 2.
    INSERT temp195 INTO TABLE temp988.
    lt_value = temp988.
    ls_stat = zabaputil_cl_util_util_context=>num_get_statistics( lt_value ).
    temp990 = '1.5'.
    cl_abap_unit_assert=>assert_equals( exp = temp990
                                        act = ls_stat-mean ).
    temp991 = '0.5'.
    cl_abap_unit_assert=>assert_equals( exp = temp991
                                        act = ls_stat-deviation ).

  ENDMETHOD.

  METHOD statistics_empty.

    TYPES temp49 TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
DATA lt_value TYPE temp49.

    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>num_get_statistics( lt_value ) ).

  ENDMETHOD.

  METHOD periods_before_date.

    DATA lt_period TYPE string_table.
    DATA temp992 TYPE string_table.
    DATA temp994 TYPE string_table.
    lt_period = zabaputil_cl_util_util_context=>cal_get_periods( date   = '20240315'
                                                                       months = 3 ).
    CLEAR temp992.
    INSERT `202312` INTO TABLE temp992.
    INSERT `202401` INTO TABLE temp992.
    INSERT `202402` INTO TABLE temp992.
    cl_abap_unit_assert=>assert_equals( exp = temp992
                                        act = lt_period ).

    lt_period = zabaputil_cl_util_util_context=>cal_get_periods( date   = '20240131'
                                                                 months = 1 ).
    CLEAR temp994.
    INSERT `202312` INTO TABLE temp994.
    cl_abap_unit_assert=>assert_equals( exp = temp994
                                        act = lt_period ).

    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>cal_get_periods( date   = '20240315'
                                                                                          months = 0 ) ).

  ENDMETHOD.

  METHOD periods_with_current.

    DATA lt_period TYPE string_table.
    DATA temp996 TYPE string_table.
    lt_period = zabaputil_cl_util_util_context=>cal_get_periods( date         = '20240131'
                                                                       months       = 2
                                                                       with_current = abap_true ).
    CLEAR temp996.
    INSERT `202312` INTO TABLE temp996.
    INSERT `202401` INTO TABLE temp996.
    cl_abap_unit_assert=>assert_equals( exp = temp996
                                        act = lt_period ).

  ENDMETHOD.

  METHOD gs1_number.

    cl_abap_unit_assert=>assert_equals( exp = `1.250`
                                        act = zabaputil_cl_util_util_context=>barcode_gs1_get_number(
                                                  value    = `001250`
                                                  decimals = 3 ) ).
    cl_abap_unit_assert=>assert_equals( exp = `1250`
                                        act = zabaputil_cl_util_util_context=>barcode_gs1_get_number( `001250` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `0.123456`
                                        act = zabaputil_cl_util_util_context=>barcode_gs1_get_number(
                                                  value    = `123456`
                                                  decimals = 6 ) ).
    cl_abap_unit_assert=>assert_equals( exp = `0.00125`
                                        act = zabaputil_cl_util_util_context=>barcode_gs1_get_number(
                                                  value    = `125`
                                                  decimals = 5 ) ).
    cl_abap_unit_assert=>assert_equals( exp = `0.00`
                                        act = zabaputil_cl_util_util_context=>barcode_gs1_get_number(
                                                  value    = `000000`
                                                  decimals = 2 ) ).

  ENDMETHOD.

  METHOD split_any_default.

    DATA lv_text TYPE string.
    DATA temp998 TYPE string_table.
    lv_text = |A1, A2;A3\r\nA4\tA5  A6\n\n;|.
    CLEAR temp998.
    INSERT `A1` INTO TABLE temp998.
    INSERT `A2` INTO TABLE temp998.
    INSERT `A3` INTO TABLE temp998.
    INSERT `A4` INTO TABLE temp998.
    INSERT `A5` INTO TABLE temp998.
    INSERT `A6` INTO TABLE temp998.
    cl_abap_unit_assert=>assert_equals(
        exp = temp998
        act = zabaputil_cl_util_util_context=>c_split_any( lv_text ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>c_split_any( `` ) ).
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>c_split_any( ` ,; ` ) ).

  ENDMETHOD.

  METHOD split_any_custom.

    " the longer separator wins at the same place
    DATA temp1000 TYPE string_table.
    DATA temp196 TYPE string_table.
    DATA temp1002 TYPE string_table.
    DATA temp198 TYPE string_table.
    CLEAR temp1000.
    INSERT `a` INTO TABLE temp1000.
    INSERT `b` INTO TABLE temp1000.
    INSERT `c` INTO TABLE temp1000.
    CLEAR temp196.
    INSERT `:` INTO TABLE temp196.
    INSERT `::` INTO TABLE temp196.
    cl_abap_unit_assert=>assert_equals(
        exp = temp1000
        act = zabaputil_cl_util_util_context=>c_split_any( val   = `a::b:c`
                                                           t_sep = temp196 ) ).
    " parts are trimmed, a blank is no separator here
    CLEAR temp1002.
    INSERT `a b` INTO TABLE temp1002.
    INSERT `c` INTO TABLE temp1002.
    CLEAR temp198.
    INSERT `|` INTO TABLE temp198.
    cl_abap_unit_assert=>assert_equals(
        exp = temp1002
        act = zabaputil_cl_util_util_context=>c_split_any( val   = ` a b ||c `
                                                           t_sep = temp198 ) ).

  ENDMETHOD.

  METHOD class_single.

    DATA temp1004 TYPE zabaputil_cl_util_util_context=>ty_t_classes.
    DATA temp1005 TYPE zabaputil_cl_util_util_context=>ty_t_classes.
    DATA temp1006 LIKE LINE OF temp1005.
    CLEAR temp1004.
    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>rtti_get_class_single(
                                             t_class = temp1004
                                             intf    = `ZIF_ANY` ) ).
    CLEAR temp1005.
    temp1006-classname = `zcl_one`.
    INSERT temp1006 INTO TABLE temp1005.
    temp1006-classname = `ZCL_ONE`.
    INSERT temp1006 INTO TABLE temp1005.
    cl_abap_unit_assert=>assert_equals( exp = `ZCL_ONE`
                                        act = zabaputil_cl_util_util_context=>rtti_get_class_single(
                                                  t_class = temp1005
                                                  intf    = `ZIF_ANY` ) ).

  ENDMETHOD.

  METHOD class_single_ambiguous.
        DATA temp1007 TYPE zabaputil_cl_util_util_context=>ty_t_classes.
        DATA temp1008 LIKE LINE OF temp1007.
        DATA lx_error TYPE REF TO zabaputil_cx_util_util_error.

    TRY.
        CLEAR temp1007.
        temp1008-classname = `ZCL_B`.
        INSERT temp1008 INTO TABLE temp1007.
        temp1008-classname = `ZCL_A`.
        INSERT temp1008 INTO TABLE temp1007.
        zabaputil_cl_util_util_context=>rtti_get_class_single( t_class = temp1007
                                                               intf    = `ZIF_ANY` ).
        cl_abap_unit_assert=>fail( `two classes must raise` ).
      CATCH zabaputil_cx_util_util_error INTO lx_error.
        cl_abap_unit_assert=>assert_char_cp( exp = `*ZIF_ANY*ZCL_A, ZCL_B*`
                                             act = lx_error->get_text( ) ).
    ENDTRY.

  ENDMETHOD.

  METHOD create_impl_intf.

    DATA li_ajs TYPE REF TO zabaputil_if_util_ajs.

    DATA lo_object TYPE REF TO object.
    lo_object = zabaputil_cl_util_util_context=>rtti_create_impl_intf( class = `zabaputil_cl_util_ajs`
                                                                             intf  = `ZABAPUTIL_IF_UTIL_AJS` ).
    cl_abap_unit_assert=>assert_bound( lo_object ).
    li_ajs ?= lo_object.
    cl_abap_unit_assert=>assert_bound( li_ajs ).

  ENDMETHOD.

  METHOD create_impl_intf_wrong.

    TRY.
        zabaputil_cl_util_util_context=>rtti_create_impl_intf( class = `ZABAPUTIL_CL_UTIL_AJS`
                                                               intf  = `IF_SERIALIZABLE_OBJECT` ).
        cl_abap_unit_assert=>fail( `a class without the interface must raise` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.

  ENDMETHOD.

  METHOD create_by_intf.

    " the repository lookup is the environment's: where it answers, the one
    " class of the ajson interface in this catalog is instantiated
    DATA li_ajs TYPE REF TO zabaputil_if_util_ajs.
    DATA lo_object TYPE REF TO object.

    TRY.
        lo_object = zabaputil_cl_util_util_context=>rtti_create_by_intf( `ZABAPUTIL_IF_UTIL_AJS` ).
      CATCH cx_root.
        RETURN.
    ENDTRY.
    IF lo_object IS BOUND.
      li_ajs ?= lo_object.
      cl_abap_unit_assert=>assert_bound( li_ajs ).
    ENDIF.

  ENDMETHOD.

  METHOD msg_type_rank.

    cl_abap_unit_assert=>assert_equals( exp = 4
                                        act = zabaputil_cl_util_util_context=>msg_get_type_rank( `E` ) ).
    cl_abap_unit_assert=>assert_equals( exp = 4
                                        act = zabaputil_cl_util_util_context=>msg_get_type_rank( `x` ) ).
    cl_abap_unit_assert=>assert_equals( exp = 3
                                        act = zabaputil_cl_util_util_context=>msg_get_type_rank( `W` ) ).
    cl_abap_unit_assert=>assert_equals( exp = 2
                                        act = zabaputil_cl_util_util_context=>msg_get_type_rank( `S` ) ).
    cl_abap_unit_assert=>assert_equals( exp = 1
                                        act = zabaputil_cl_util_util_context=>msg_get_type_rank( `I` ) ).
    cl_abap_unit_assert=>assert_equals( exp = 0
                                        act = zabaputil_cl_util_util_context=>msg_get_type_rank( `` ) ).

  ENDMETHOD.

  METHOD msg_type_worst.

    cl_abap_unit_assert=>assert_equals( exp = `E`
                                        act = zabaputil_cl_util_util_context=>msg_get_type_worst( type1 = `W`
                                                                                                  type2 = `E` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `W`
                                        act = zabaputil_cl_util_util_context=>msg_get_type_worst( type1 = `w`
                                                                                                  type2 = `S` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `E`
                                        act = zabaputil_cl_util_util_context=>msg_get_type_worst( type1 = `S`
                                                                                                  type2 = `A` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `I`
                                        act = zabaputil_cl_util_util_context=>msg_get_type_worst( type1 = ``
                                                                                                  type2 = `I` ) ).

  ENDMETHOD.

  METHOD msg_worst_type_of_data.

    TYPES temp50 TYPE STANDARD TABLE OF bapiret2 WITH DEFAULT KEY.
DATA lt_bapiret TYPE temp50.
    DATA ls_bapiret TYPE bapiret2.

    cl_abap_unit_assert=>assert_initial( zabaputil_cl_util_util_context=>msg_get_worst_type( lt_bapiret ) ).

    ls_bapiret-type    = `S`.
    ls_bapiret-message = `saved`.
    INSERT ls_bapiret INTO TABLE lt_bapiret.
    ls_bapiret-type    = `W`.
    ls_bapiret-message = `look`.
    INSERT ls_bapiret INTO TABLE lt_bapiret.
    ls_bapiret-type    = `I`.
    ls_bapiret-message = `note`.
    INSERT ls_bapiret INTO TABLE lt_bapiret.
    cl_abap_unit_assert=>assert_equals( exp = `W`
                                        act = zabaputil_cl_util_util_context=>msg_get_worst_type( lt_bapiret ) ).

    ls_bapiret-type    = `A`.
    ls_bapiret-message = `abort`.
    INSERT ls_bapiret INTO TABLE lt_bapiret.
    cl_abap_unit_assert=>assert_equals( exp = `E`
                                        act = zabaputil_cl_util_util_context=>msg_get_worst_type( lt_bapiret ) ).

  ENDMETHOD.

ENDCLASS.
