" client_target( ) is PRIVATE - the URL arithmetic it does is what the
" tests below assert on, so the test class needs friendship
CLASS ltcl_test DEFINITION DEFERRED.
CLASS zabaputil_cl_util_util_http DEFINITION LOCAL FRIENDS ltcl_test.

CLASS ltcl_fake_request DEFINITION FINAL.
  PUBLIC SECTION.
    DATA mv_cdata  TYPE string.
    DATA mt_header TYPE zabaputil_cl_util_util_context=>ty_t_name_value.

    METHODS get_cdata
      RETURNING
        VALUE(data) TYPE string.

    METHODS get_header_field
      IMPORTING
        !name        TYPE clike
      RETURNING
        VALUE(value) TYPE string.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS ltcl_fake_request IMPLEMENTATION.

  METHOD get_cdata.

    data = mv_cdata.

  ENDMETHOD.

  METHOD get_header_field.
        FIELD-SYMBOLS <temp1> LIKE LINE OF mt_header.
        DATA temp2 LIKE sy-tabix.

    TRY.
        temp2 = sy-tabix.
        READ TABLE mt_header WITH KEY n = name ASSIGNING <temp1>.
        sy-tabix = temp2.
        IF sy-subrc <> 0.
          ASSERT 1 = 0.
        ENDIF.
        value = <temp1>-v.
      CATCH cx_root ##NO_HANDLER.
    ENDTRY.

  ENDMETHOD.

ENDCLASS.


CLASS ltcl_fake_response DEFINITION FINAL.
  PUBLIC SECTION.
    DATA mv_cdata          TYPE string.
    DATA mt_header         TYPE zabaputil_cl_util_util_context=>ty_t_name_value.
    DATA mt_cookie         TYPE zabaputil_cl_util_util_context=>ty_t_name_value.
    DATA mv_cookie_deleted TYPE string.

    METHODS set_cdata
      IMPORTING
        !data TYPE clike.

    METHODS set_header_field
      IMPORTING
        !name  TYPE clike
        !value TYPE clike.

    METHODS get_cookie
      IMPORTING
        !name  TYPE clike
      EXPORTING
        !value TYPE string.

    METHODS delete_cookie
      IMPORTING
        !name TYPE clike.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS ltcl_fake_response IMPLEMENTATION.

  METHOD set_cdata.

    mv_cdata = data.

  ENDMETHOD.

  METHOD set_header_field.

    DATA temp3 TYPE zabaputil_cl_util_util_context=>ty_s_name_value.
    CLEAR temp3.
    temp3-n = name.
    temp3-v = value.
    INSERT temp3 INTO TABLE mt_header.

  ENDMETHOD.

  METHOD get_cookie.
        FIELD-SYMBOLS <temp4> LIKE LINE OF mt_cookie.
        DATA temp5 LIKE sy-tabix.

    CLEAR value.
    TRY.
        temp5 = sy-tabix.
        READ TABLE mt_cookie WITH KEY n = name ASSIGNING <temp4>.
        sy-tabix = temp5.
        IF sy-subrc <> 0.
          ASSERT 1 = 0.
        ENDIF.
        value = <temp4>-v.
      CATCH cx_root ##NO_HANDLER.
    ENDTRY.

  ENDMETHOD.

  METHOD delete_cookie.

    mv_cookie_deleted = name.

  ENDMETHOD.

ENDCLASS.


CLASS ltcl_fake_server DEFINITION FINAL.
  PUBLIC SECTION.
    DATA request     TYPE REF TO ltcl_fake_request.
    DATA response    TYPE REF TO ltcl_fake_response.
    DATA mv_stateful TYPE i VALUE -1.

    METHODS constructor.

    METHODS set_session_stateful
      IMPORTING
        stateful TYPE i.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS ltcl_fake_server IMPLEMENTATION.

  METHOD constructor.

    CREATE OBJECT request.
    CREATE OBJECT response.

  ENDMETHOD.

  METHOD set_session_stateful.

    mv_stateful = stateful.

  ENDMETHOD.

ENDCLASS.


CLASS ltcl_test DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.
    DATA mo_server TYPE REF TO ltcl_fake_server.
    DATA mo_cut    TYPE REF TO zabaputil_cl_util_util_http.

    METHODS setup.

    METHODS test_factory              FOR TESTING RAISING cx_static_check.
    METHODS test_factory_cloud        FOR TESTING RAISING cx_static_check.
    METHODS test_get_cdata            FOR TESTING RAISING cx_static_check.
    METHODS test_get_header_field     FOR TESTING RAISING cx_static_check.
    METHODS test_set_cdata            FOR TESTING RAISING cx_static_check.
    METHODS test_set_header_field     FOR TESTING RAISING cx_static_check.
    METHODS test_set_header_crlf_val  FOR TESTING RAISING cx_static_check.
    METHODS test_set_header_crlf_name FOR TESTING RAISING cx_static_check.
    METHODS test_set_header_lf_only   FOR TESTING RAISING cx_static_check.
    METHODS test_get_response_cookie  FOR TESTING RAISING cx_static_check.
    METHODS test_delete_resp_cookie   FOR TESTING RAISING cx_static_check.
    METHODS test_set_session_stateful FOR TESTING RAISING cx_static_check.
    METHODS test_onprem_getter_cache  FOR TESTING RAISING cx_static_check.
    METHODS test_target_no_query      FOR TESTING RAISING cx_static_check.
    METHODS test_target_destination   FOR TESTING RAISING cx_static_check.
    METHODS test_target_url_query     FOR TESTING RAISING cx_static_check.
    METHODS test_target_url_has_query FOR TESTING RAISING cx_static_check.
    METHODS test_target_none_is_url   FOR TESTING RAISING cx_static_check.
    METHODS test_get_query            FOR TESTING RAISING cx_static_check.
    METHODS test_get_query_none       FOR TESTING RAISING cx_static_check.
    METHODS test_client_create_url    FOR TESTING RAISING cx_static_check.

ENDCLASS.


CLASS ltcl_test IMPLEMENTATION.

  METHOD setup.

    CREATE OBJECT mo_server.
    mo_cut = zabaputil_cl_util_util_http=>factory( mo_server ).

  ENDMETHOD.

  METHOD test_factory.

    cl_abap_unit_assert=>assert_bound( mo_cut ).
    cl_abap_unit_assert=>assert_bound( mo_cut->mo_server_onprem ).

  ENDMETHOD.

  METHOD test_factory_cloud.

    DATA lo_cut TYPE REF TO zabaputil_cl_util_util_http.
    DATA temp1 TYPE REF TO ltcl_fake_request.
    DATA temp2 TYPE REF TO ltcl_fake_response.
    CREATE OBJECT temp1 TYPE ltcl_fake_request.
    CREATE OBJECT temp2 TYPE ltcl_fake_response.
    lo_cut = zabaputil_cl_util_util_http=>factory_cloud( req = temp1
                                                      res = temp2 ).

    cl_abap_unit_assert=>assert_bound( lo_cut->mo_request_cloud ).
    cl_abap_unit_assert=>assert_bound( lo_cut->mo_response_cloud ).
    cl_abap_unit_assert=>assert_initial( lo_cut->mo_server_onprem ).

  ENDMETHOD.

  METHOD test_get_cdata.

    mo_server->request->mv_cdata = `{"value":"payload"}`.

    cl_abap_unit_assert=>assert_equals( exp = `{"value":"payload"}`
                                        act = mo_cut->get_cdata( ) ).

  ENDMETHOD.

  METHOD test_get_header_field.

    DATA temp6 TYPE zabaputil_cl_util_util_context=>ty_s_name_value.
    CLEAR temp6.
    temp6-n = `~path`.
    temp6-v = `/sap/bc/z2ui5`.
    INSERT temp6 INTO TABLE mo_server->request->mt_header.

    cl_abap_unit_assert=>assert_equals( exp = `/sap/bc/z2ui5`
                                        act = mo_cut->get_header_field( `~path` ) ).

  ENDMETHOD.

  METHOD test_set_cdata.

    mo_cut->set_cdata( `<html>hello</html>` ).

    cl_abap_unit_assert=>assert_equals( exp = `<html>hello</html>`
                                        act = mo_server->response->mv_cdata ).

  ENDMETHOD.

  METHOD test_set_header_field.
    FIELD-SYMBOLS <temp7> LIKE LINE OF mo_server->response->mt_header.
    DATA temp8 LIKE sy-tabix.

    mo_cut->set_header_field( n = `content-type`
                              v = `application/json` ).

    temp8 = sy-tabix.
    READ TABLE mo_server->response->mt_header WITH KEY n = `content-type` ASSIGNING <temp7>.
    sy-tabix = temp8.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals(
        exp = `application/json`
        act = <temp7>-v ).

  ENDMETHOD.

  METHOD test_set_header_crlf_val.

    " response splitting: the CRLF and everything a caller could append
    " behind it must not survive into the header value
    DATA lv_nl LIKE zabaputil_cl_util_util_context=>cv_char_util_cr_lf.
    FIELD-SYMBOLS <temp9> LIKE LINE OF mo_server->response->mt_header.
    DATA temp10 LIKE sy-tabix.
    lv_nl = zabaputil_cl_util_util_context=>cv_char_util_cr_lf.

    mo_cut->set_header_field( n = `x-app`
                              v = |first{ lv_nl }Set-Cookie: injected=1| ).

    temp10 = sy-tabix.
    READ TABLE mo_server->response->mt_header WITH KEY n = `x-app` ASSIGNING <temp9>.
    sy-tabix = temp10.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals(
        exp = `firstSet-Cookie: injected=1`
        act = <temp9>-v ).

  ENDMETHOD.

  METHOD test_set_header_crlf_name.

    DATA lv_nl LIKE zabaputil_cl_util_util_context=>cv_char_util_cr_lf.
    FIELD-SYMBOLS <temp11> LIKE LINE OF mo_server->response->mt_header.
    DATA temp12 LIKE sy-tabix.
    lv_nl = zabaputil_cl_util_util_context=>cv_char_util_cr_lf.

    mo_cut->set_header_field( n = |x-app{ lv_nl }x-second: 1|
                              v = `value` ).

    temp12 = sy-tabix.
    READ TABLE mo_server->response->mt_header WITH KEY n = `x-appx-second: 1` ASSIGNING <temp11>.
    sy-tabix = temp12.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals(
        exp = `value`
        act = <temp11>-v ).

  ENDMETHOD.

  METHOD test_set_header_lf_only.

    " a bare LF splits a header just as well as a full CRLF pair
    DATA lv_lf TYPE c LENGTH 1.
    FIELD-SYMBOLS <temp13> LIKE LINE OF mo_server->response->mt_header.
    DATA temp14 LIKE sy-tabix.
    lv_lf = zabaputil_cl_util_util_context=>cv_char_util_cr_lf+1(1).

    mo_cut->set_header_field( n = `x-app`
                              v = |first{ lv_lf }second| ).

    temp14 = sy-tabix.
    READ TABLE mo_server->response->mt_header WITH KEY n = `x-app` ASSIGNING <temp13>.
    sy-tabix = temp14.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals(
        exp = `firstsecond`
        act = <temp13>-v ).

  ENDMETHOD.

  METHOD test_get_response_cookie.

    DATA temp15 TYPE zabaputil_cl_util_util_context=>ty_s_name_value.
    CLEAR temp15.
    temp15-n = `sap-sessionid`.
    temp15-v = `ABC123`.
    INSERT temp15 INTO TABLE mo_server->response->mt_cookie.

    cl_abap_unit_assert=>assert_equals( exp = `ABC123`
                                        act = mo_cut->get_response_cookie( `sap-sessionid` ) ).

  ENDMETHOD.

  METHOD test_delete_resp_cookie.

    mo_cut->delete_response_cookie( `sap-contextid` ).

    cl_abap_unit_assert=>assert_equals( exp = `sap-contextid`
                                        act = mo_server->response->mv_cookie_deleted ).

  ENDMETHOD.

  METHOD test_set_session_stateful.

    mo_cut->set_session_stateful( 1 ).

    cl_abap_unit_assert=>assert_equals( exp = 1
                                        act = mo_server->mv_stateful ).

  ENDMETHOD.

  METHOD test_onprem_getter_cache.
    DATA lo_response_old LIKE mo_server->response.

    mo_server->request->mv_cdata = `first`.
    mo_cut->set_cdata( `first` ).

    cl_abap_unit_assert=>assert_equals( exp = `first`
                                        act = mo_cut->get_cdata( ) ).

    " request/response references are resolved once and then cached -
    " swapping the objects on the server must not affect the cut anymore
    lo_response_old = mo_server->response.
    CREATE OBJECT mo_server->request.
    CREATE OBJECT mo_server->response.
    mo_server->request->mv_cdata = `second`.

    cl_abap_unit_assert=>assert_equals( exp = `first`
                                        act = mo_cut->get_cdata( ) ).

    mo_cut->set_cdata( `second` ).

    cl_abap_unit_assert=>assert_equals( exp = `second`
                                        act = lo_response_old->mv_cdata ).
    cl_abap_unit_assert=>assert_initial( mo_server->response->mv_cdata ).

  ENDMETHOD.

  METHOD test_target_no_query.

    " no query: the url as given, no request_uri to override
    DATA ls_target TYPE zabaputil_cl_util_util_http=>ty_s_client_target.
    ls_target = zabaputil_cl_util_util_http=>client_target( destination = ``
                                                           url           = `https://host/path`
                                                           query         = `` ).

    cl_abap_unit_assert=>assert_equals( exp = `https://host/path`
                                        act = ls_target-url ).
    cl_abap_unit_assert=>assert_initial( ls_target-request_uri ).

  ENDMETHOD.

  METHOD test_target_destination.

    " through an RFC destination the url is the destination's: the query
    " travels as the ~request_uri header, with the leading ? the caller may
    " or may not have written
    DATA ls_target TYPE zabaputil_cl_util_util_http=>ty_s_client_target.
    ls_target = zabaputil_cl_util_util_http=>client_target( destination = `MY_DEST`
                                                           url           = ``
                                                           query         = `?a=1&b=2` ).

    cl_abap_unit_assert=>assert_initial( ls_target-url ).
    cl_abap_unit_assert=>assert_equals( exp = `?a=1&b=2`
                                        act = ls_target-request_uri ).

    ls_target = zabaputil_cl_util_util_http=>client_target( destination = `MY_DEST`
                                                     url           = ``
                                                     query         = `a=1` ).

    cl_abap_unit_assert=>assert_equals( exp = `?a=1`
                                        act = ls_target-request_uri ).

  ENDMETHOD.

  METHOD test_target_url_query.

    " by url the query is appended to the url itself
    DATA ls_target TYPE zabaputil_cl_util_util_http=>ty_s_client_target.
    ls_target = zabaputil_cl_util_util_http=>client_target( destination = ``
                                                           url           = `https://host/path`
                                                           query         = `?a=1` ).

    cl_abap_unit_assert=>assert_equals( exp = `https://host/path?a=1`
                                        act = ls_target-url ).
    cl_abap_unit_assert=>assert_initial( ls_target-request_uri ).

  ENDMETHOD.

  METHOD test_target_url_has_query.

    " a url that already carries a query takes the next one with &
    DATA ls_target TYPE zabaputil_cl_util_util_http=>ty_s_client_target.
    ls_target = zabaputil_cl_util_util_http=>client_target( destination = ``
                                                           url           = `https://host/path?x=0`
                                                           query         = `a=1` ).

    cl_abap_unit_assert=>assert_equals( exp = `https://host/path?x=0&a=1`
                                        act = ls_target-url ).

  ENDMETHOD.

  METHOD test_target_none_is_url.

    " the destination NONE means "by url", like no destination at all
    DATA ls_target TYPE zabaputil_cl_util_util_http=>ty_s_client_target.
    ls_target = zabaputil_cl_util_util_http=>client_target( destination = `NONE`
                                                           url           = `https://host/path`
                                                           query         = `a=1` ).

    cl_abap_unit_assert=>assert_equals( exp = `https://host/path?a=1`
                                        act = ls_target-url ).
    cl_abap_unit_assert=>assert_initial( ls_target-request_uri ).

  ENDMETHOD.

  METHOD test_get_query.

    " cut at the FIRST `?` and left encoded - a later `?` is part of a value,
    " and sap-startup-params keeps its %26 / %3D exactly as they came
    DATA temp16 TYPE zabaputil_cl_util_util_context=>ty_s_name_value.
    CLEAR temp16.
    temp16-n = `~request_uri`.
    temp16-v = `/sap/bc/z2ui5?app_start=z&title=why?&sap-startup-params=a%3D1%26b%3D2`.
    INSERT temp16
           INTO TABLE mo_server->request->mt_header.

    cl_abap_unit_assert=>assert_equals( exp = `app_start=z&title=why?&sap-startup-params=a%3D1%26b%3D2`
                                        act = mo_cut->get_query( ) ).

  ENDMETHOD.

  METHOD test_get_query_none.

    DATA temp17 TYPE zabaputil_cl_util_util_context=>ty_s_name_value.
    CLEAR temp17.
    temp17-n = `~request_uri`.
    temp17-v = `/sap/bc/z2ui5`.
    INSERT temp17 INTO TABLE mo_server->request->mt_header.

    cl_abap_unit_assert=>assert_initial( mo_cut->get_query( ) ).

  ENDMETHOD.

  METHOD test_client_create_url.
    DATA lo_client TYPE REF TO object.
    FIELD-SYMBOLS <popup> TYPE any.

    " client_create is the Standard half (client_request decides between the
    " two): ABAP Cloud has no CL_HTTP_CLIENT, so there the method can only
    " raise, and a unit run reported that as an error of this test
    IF zabaputil_cl_util_util_context=>check_abap_cloud( ) = abap_true.
      RETURN.
    ENDIF.

    " by url: a client comes back without the call going anywhere - the
    " dynamic CL_HTTP_CLIENT=>create_by_url only builds the object
    lo_client = zabaputil_cl_util_util_http=>client_create( url = `https://localhost/never-called` ).

    cl_abap_unit_assert=>assert_bound( lo_client ).

    " and without a logon popup (0 = IF_HTTP_CLIENT=>CO_DISABLED): a 401 of
    " the remote has to come back as a 401, not as a communication error of
    " a work process that has no dialog to show the popup in
    ASSIGN lo_client->(`PROPERTYTYPE_LOGON_POPUP`) TO <popup>.
    IF <popup> IS NOT ASSIGNED.
      ASSIGN lo_client->(`IF_HTTP_CLIENT~PROPERTYTYPE_LOGON_POPUP`) TO <popup>.
    ENDIF.
    IF <popup> IS ASSIGNED.
      cl_abap_unit_assert=>assert_equals( exp = 0
                                          act = <popup> ).
    ENDIF.

  ENDMETHOD.

ENDCLASS.
