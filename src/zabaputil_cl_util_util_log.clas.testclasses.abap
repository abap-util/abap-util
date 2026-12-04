CLASS ltcl_unit_test DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.
    METHODS test_info              FOR TESTING RAISING cx_static_check.
    METHODS test_error             FOR TESTING RAISING cx_static_check.
    METHODS test_warning           FOR TESTING RAISING cx_static_check.
    METHODS test_success           FOR TESTING RAISING cx_static_check.
    METHODS test_chaining          FOR TESTING RAISING cx_static_check.
    METHODS test_has_error         FOR TESTING RAISING cx_static_check.
    METHODS test_has_no_error      FOR TESTING RAISING cx_static_check.
    METHODS test_count             FOR TESTING RAISING cx_static_check.
    METHODS test_clear             FOR TESTING RAISING cx_static_check.
    METHODS test_to_msg            FOR TESTING RAISING cx_static_check.
    METHODS test_to_string         FOR TESTING RAISING cx_static_check.
    METHODS test_to_xlsx           FOR TESTING RAISING cx_static_check.
    METHODS test_add_cx            FOR TESTING RAISING cx_static_check.
    METHODS test_has_warning       FOR TESTING RAISING cx_static_check.
    METHODS test_has_message       FOR TESTING RAISING cx_static_check.
    METHODS test_merge             FOR TESTING RAISING cx_static_check.
    METHODS test_to_bapiret        FOR TESTING RAISING cx_static_check.

ENDCLASS.


CLASS ltcl_unit_test IMPLEMENTATION.

  METHOD test_has_warning.

    DATA lo_log TYPE REF TO zabaputil_cl_util_util_log.
    DATA temp1 TYPE REF TO zabaputil_cl_util_util_log.
    CREATE OBJECT lo_log TYPE zabaputil_cl_util_util_log.
    lo_log->info( `OK` )->success( `Done` ).
    cl_abap_unit_assert=>assert_false( lo_log->has_warning( ) ).
    lo_log->warning( `Careful` ).
    cl_abap_unit_assert=>assert_true( lo_log->has_warning( ) ).
    cl_abap_unit_assert=>assert_false( lo_log->has_error( ) ).
    " an error is worse than a warning
    CREATE OBJECT temp1 TYPE zabaputil_cl_util_util_log.
    cl_abap_unit_assert=>assert_true( temp1->error( `Fail` )->has_warning( ) ).

  ENDMETHOD.

  METHOD test_has_message.

    DATA lo_log TYPE REF TO zabaputil_cl_util_util_log.
    DATA temp2 TYPE zabaputil_cl_util_util_context=>ty_s_msg.
    CREATE OBJECT lo_log TYPE zabaputil_cl_util_util_log.
    CLEAR temp2.
    temp2-type = `E`.
    temp2-id = `ZTEST`.
    temp2-no = `001`.
    temp2-text = `x`.
    lo_log->add( temp2 ).
    cl_abap_unit_assert=>assert_true( lo_log->has_message( id = `ztest`
                                                           no = `1` ) ).
    cl_abap_unit_assert=>assert_false( lo_log->has_message( id = `ZTEST`
                                                            no = `002` ) ).

  ENDMETHOD.

  METHOD test_merge.

    DATA lo_a TYPE REF TO zabaputil_cl_util_util_log.
    DATA lo_b TYPE REF TO zabaputil_cl_util_util_log.
    CREATE OBJECT lo_a TYPE zabaputil_cl_util_util_log.
    lo_a->info( `a` ).
    CREATE OBJECT lo_b TYPE zabaputil_cl_util_util_log.
    lo_b->error( `b` )->warning( `c` ).
    lo_a->merge( lo_b )->merge( lo_a ).
    cl_abap_unit_assert=>assert_equals( exp = 3
                                        act = lo_a->count( ) ).
    cl_abap_unit_assert=>assert_true( lo_a->has_error( ) ).

  ENDMETHOD.

  METHOD test_to_bapiret.

    DATA lo_log TYPE REF TO zabaputil_cl_util_util_log.
    DATA temp3 TYPE zabaputil_cl_util_util_context=>ty_s_msg.
    DATA lt_ret TYPE zabaputil_cl_util_util_log=>ty_t_bapiret.
    FIELD-SYMBOLS <temp4> LIKE LINE OF lt_ret.
    DATA temp5 LIKE sy-tabix.
    FIELD-SYMBOLS <temp6> LIKE LINE OF lt_ret.
    DATA temp7 LIKE sy-tabix.
    FIELD-SYMBOLS <temp8> LIKE LINE OF lt_ret.
    DATA temp9 LIKE sy-tabix.
    FIELD-SYMBOLS <temp10> LIKE LINE OF lt_ret.
    DATA temp11 LIKE sy-tabix.
    CREATE OBJECT lo_log TYPE zabaputil_cl_util_util_log.
    CLEAR temp3.
    temp3-type = `E`.
    temp3-id = `ZTEST`.
    temp3-no = `7`.
    temp3-text = `Seven`.
    temp3-v1 = `A`.
    lo_log->add( temp3 ).
    lo_log->info( `free` ).
    lt_ret = lo_log->to_bapiret( ).
    cl_abap_unit_assert=>assert_equals( exp = 2
                                        act = lines( lt_ret ) ).
    temp5 = sy-tabix.
    READ TABLE lt_ret INDEX 1 ASSIGNING <temp4>.
    sy-tabix = temp5.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `007`
                                        act = <temp4>-number ).
    temp7 = sy-tabix.
    READ TABLE lt_ret INDEX 1 ASSIGNING <temp6>.
    sy-tabix = temp7.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `ZTEST`
                                        act = <temp6>-id ).
    temp9 = sy-tabix.
    READ TABLE lt_ret INDEX 1 ASSIGNING <temp8>.
    sy-tabix = temp9.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `A`
                                        act = <temp8>-message_v1 ).
    temp11 = sy-tabix.
    READ TABLE lt_ret INDEX 2 ASSIGNING <temp10>.
    sy-tabix = temp11.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `free`
                                        act = <temp10>-message ).

  ENDMETHOD.

  METHOD test_info.

    DATA lo_log TYPE REF TO zabaputil_cl_util_util_log.
    DATA lt_msg TYPE zabaputil_cl_util_util_context=>ty_t_msg.
    FIELD-SYMBOLS <temp12> LIKE LINE OF lt_msg.
    DATA temp13 LIKE sy-tabix.
    FIELD-SYMBOLS <temp14> LIKE LINE OF lt_msg.
    DATA temp15 LIKE sy-tabix.
    CREATE OBJECT lo_log TYPE zabaputil_cl_util_util_log.
    lo_log->info( `Test info` ).

    lt_msg = lo_log->to_msg( ).

    cl_abap_unit_assert=>assert_equals( exp = 1 act = lines( lt_msg ) ).
    temp13 = sy-tabix.
    READ TABLE lt_msg INDEX 1 ASSIGNING <temp12>.
    sy-tabix = temp13.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `I` act = <temp12>-type ).
    temp15 = sy-tabix.
    READ TABLE lt_msg INDEX 1 ASSIGNING <temp14>.
    sy-tabix = temp15.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `Test info` act = <temp14>-text ).

  ENDMETHOD.

  METHOD test_error.

    DATA lo_log TYPE REF TO zabaputil_cl_util_util_log.
    DATA lt_msg TYPE zabaputil_cl_util_util_context=>ty_t_msg.
    FIELD-SYMBOLS <temp16> LIKE LINE OF lt_msg.
    DATA temp17 LIKE sy-tabix.
    CREATE OBJECT lo_log TYPE zabaputil_cl_util_util_log.
    lo_log->error( `Something failed` ).

    lt_msg = lo_log->to_msg( ).

    temp17 = sy-tabix.
    READ TABLE lt_msg INDEX 1 ASSIGNING <temp16>.
    sy-tabix = temp17.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `E` act = <temp16>-type ).

  ENDMETHOD.

  METHOD test_warning.

    DATA lo_log TYPE REF TO zabaputil_cl_util_util_log.
    DATA lt_msg TYPE zabaputil_cl_util_util_context=>ty_t_msg.
    FIELD-SYMBOLS <temp18> LIKE LINE OF lt_msg.
    DATA temp19 LIKE sy-tabix.
    CREATE OBJECT lo_log TYPE zabaputil_cl_util_util_log.
    lo_log->warning( `Be careful` ).

    lt_msg = lo_log->to_msg( ).

    temp19 = sy-tabix.
    READ TABLE lt_msg INDEX 1 ASSIGNING <temp18>.
    sy-tabix = temp19.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `W` act = <temp18>-type ).

  ENDMETHOD.

  METHOD test_success.

    DATA lo_log TYPE REF TO zabaputil_cl_util_util_log.
    DATA lt_msg TYPE zabaputil_cl_util_util_context=>ty_t_msg.
    FIELD-SYMBOLS <temp20> LIKE LINE OF lt_msg.
    DATA temp21 LIKE sy-tabix.
    CREATE OBJECT lo_log TYPE zabaputil_cl_util_util_log.
    lo_log->success( `All good` ).

    lt_msg = lo_log->to_msg( ).

    temp21 = sy-tabix.
    READ TABLE lt_msg INDEX 1 ASSIGNING <temp20>.
    sy-tabix = temp21.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `S` act = <temp20>-type ).

  ENDMETHOD.

  METHOD test_chaining.

    DATA lo_log TYPE REF TO zabaputil_cl_util_util_log.
    CREATE OBJECT lo_log TYPE zabaputil_cl_util_util_log.
    lo_log->info( `Step 1`
      )->info( `Step 2`
      )->error( `Step 3` ).

    cl_abap_unit_assert=>assert_equals( exp = 3 act = lo_log->count( ) ).

  ENDMETHOD.

  METHOD test_has_error.

    DATA lo_log TYPE REF TO zabaputil_cl_util_util_log.
    DATA lo_abort TYPE REF TO zabaputil_cl_util_util_log.
    DATA temp22 TYPE zabaputil_cl_util_util_context=>ty_s_msg.
    DATA lo_exit TYPE REF TO zabaputil_cl_util_util_log.
    DATA temp23 TYPE zabaputil_cl_util_util_context=>ty_s_msg.
    CREATE OBJECT lo_log TYPE zabaputil_cl_util_util_log.
    lo_log->info( `OK` )->error( `Fail` ).

    cl_abap_unit_assert=>assert_true( lo_log->has_error( ) ).

    " an abort or exit message is an error too
    CREATE OBJECT lo_abort TYPE zabaputil_cl_util_util_log.
    CLEAR temp22.
    temp22-type = `A`.
    temp22-text = `Abort`.
    lo_abort->add( temp22 ).
    cl_abap_unit_assert=>assert_true( lo_abort->has_error( ) ).
    CREATE OBJECT lo_exit TYPE zabaputil_cl_util_util_log.
    CLEAR temp23.
    temp23-type = `X`.
    temp23-text = `Exit`.
    lo_exit->add( temp23 ).
    cl_abap_unit_assert=>assert_true( lo_exit->has_error( ) ).

  ENDMETHOD.

  METHOD test_has_no_error.

    DATA lo_log TYPE REF TO zabaputil_cl_util_util_log.
    CREATE OBJECT lo_log TYPE zabaputil_cl_util_util_log.
    lo_log->info( `OK` )->success( `Done` ).

    cl_abap_unit_assert=>assert_false( lo_log->has_error( ) ).

  ENDMETHOD.

  METHOD test_count.

    DATA lo_log TYPE REF TO zabaputil_cl_util_util_log.
    CREATE OBJECT lo_log TYPE zabaputil_cl_util_util_log.

    cl_abap_unit_assert=>assert_equals( exp = 0 act = lo_log->count( ) ).

    lo_log->info( `One` )->info( `Two` ).

    cl_abap_unit_assert=>assert_equals( exp = 2 act = lo_log->count( ) ).

  ENDMETHOD.

  METHOD test_clear.

    DATA lo_log TYPE REF TO zabaputil_cl_util_util_log.
    CREATE OBJECT lo_log TYPE zabaputil_cl_util_util_log.
    lo_log->info( `One` )->info( `Two` )->clear( ).

    cl_abap_unit_assert=>assert_equals( exp = 0 act = lo_log->count( ) ).

  ENDMETHOD.

  METHOD test_to_msg.

    DATA lo_log TYPE REF TO zabaputil_cl_util_util_log.
    DATA lt_msg TYPE zabaputil_cl_util_util_context=>ty_t_msg.
    FIELD-SYMBOLS <temp24> LIKE LINE OF lt_msg.
    DATA temp25 LIKE sy-tabix.
    FIELD-SYMBOLS <temp26> LIKE LINE OF lt_msg.
    DATA temp27 LIKE sy-tabix.
    CREATE OBJECT lo_log TYPE zabaputil_cl_util_util_log.
    lo_log->info( `A` )->error( `B` ).

    lt_msg = lo_log->to_msg( ).

    cl_abap_unit_assert=>assert_equals( exp = 2 act = lines( lt_msg ) ).
    temp25 = sy-tabix.
    READ TABLE lt_msg INDEX 1 ASSIGNING <temp24>.
    sy-tabix = temp25.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `A` act = <temp24>-text ).
    temp27 = sy-tabix.
    READ TABLE lt_msg INDEX 2 ASSIGNING <temp26>.
    sy-tabix = temp27.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `B` act = <temp26>-text ).

  ENDMETHOD.

  METHOD test_to_string.

    DATA lo_log TYPE REF TO zabaputil_cl_util_util_log.
    DATA lv_str TYPE string.
    DATA temp1 TYPE xsdboolean.
    DATA temp2 TYPE xsdboolean.
    CREATE OBJECT lo_log TYPE zabaputil_cl_util_util_log.
    lo_log->info( `Hello` )->error( `World` ).

    lv_str = lo_log->to_string( ).

    temp1 = boolc( lv_str CS `[I] Hello` ).
    cl_abap_unit_assert=>assert_true( temp1 ).
    temp2 = boolc( lv_str CS `[E] World` ).
    cl_abap_unit_assert=>assert_true( temp2 ).

  ENDMETHOD.

  METHOD test_to_xlsx.

    DATA lo_log TYPE REF TO zabaputil_cl_util_util_log.
    DATA lt_files TYPE zabaputil_cl_util_util_context=>ty_t_zip_file.
    DATA lv_sheet TYPE string.
    FIELD-SYMBOLS <temp1> LIKE LINE OF lt_files.
    DATA temp2 LIKE sy-tabix.
    DATA temp3 TYPE xsdboolean.
    DATA temp4 TYPE xsdboolean.
    CREATE OBJECT lo_log TYPE zabaputil_cl_util_util_log.
    lo_log->info( `Hello` )->error( `World` ).

    lt_files = zabaputil_cl_util_util_context=>zip_unpack( lo_log->to_xlsx( ) ).
    temp2 = sy-tabix.
    READ TABLE lt_files WITH KEY name = `xl/worksheets/sheet1.xml` ASSIGNING <temp1>.
    sy-tabix = temp2.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    lv_sheet = zabaputil_cl_util_util_context=>conv_get_string_by_xstring(
                         <temp1>-content ).

    temp3 = boolc( lv_sheet CS `>Hello<` ).
    cl_abap_unit_assert=>assert_true( temp3 ).
    temp4 = boolc( lv_sheet CS `>World<` ).
    cl_abap_unit_assert=>assert_true( temp4 ).

  ENDMETHOD.

  METHOD test_add_cx.
        DATA lv_val TYPE i.
        DATA lx TYPE REF TO cx_root.
        DATA lo_log TYPE REF TO zabaputil_cl_util_util_log.

    TRY.
        lv_val = 1 / 0.
      CATCH cx_root INTO lx.
        CREATE OBJECT lo_log TYPE zabaputil_cl_util_util_log.
        lo_log->add( lx ).
    ENDTRY.

    cl_abap_unit_assert=>assert_equals( exp = 1 act = lo_log->count( ) ).
    cl_abap_unit_assert=>assert_true( lo_log->has_error( ) ).

  ENDMETHOD.

ENDCLASS.
