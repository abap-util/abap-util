"! What runs without a model: the request bodies and headers of both HTTP
"! formats, reading their answers, and the checks before a call.
CLASS ltcl_ai DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.
    METHODS defaults_anthropic        FOR TESTING RAISING cx_static_check.
    METHODS body_anthropic            FOR TESTING RAISING cx_static_check.
    METHODS body_anthropic_plain      FOR TESTING RAISING cx_static_check.
    METHODS header_anthropic          FOR TESTING RAISING cx_static_check.
    METHODS body_openai               FOR TESTING RAISING cx_static_check.
    METHODS header_openai_override    FOR TESTING RAISING cx_static_check.
    METHODS answer_anthropic          FOR TESTING RAISING cx_static_check.
    METHODS answer_anthropic_refusal  FOR TESTING RAISING cx_static_check.
    METHODS answer_openai             FOR TESTING RAISING cx_static_check.
    METHODS answer_not_json           FOR TESTING RAISING cx_static_check.
    METHODS chat_unknown_provider     FOR TESTING RAISING cx_static_check.
    METHODS chat_no_endpoint          FOR TESTING RAISING cx_static_check.
    METHODS islm_without_scenario     FOR TESTING RAISING cx_static_check.
    METHODS islm_without_sdk          FOR TESTING RAISING cx_static_check.

    METHODS conversation
      RETURNING
        VALUE(result) TYPE zabaputil_cl_util_util_ai=>ty_t_message.

ENDCLASS.


CLASS ltcl_ai IMPLEMENTATION.

  METHOD conversation.

    DATA temp1 TYPE zabaputil_cl_util_util_ai=>ty_s_message.
    DATA temp2 TYPE zabaputil_cl_util_util_ai=>ty_s_message.
    DATA temp3 TYPE zabaputil_cl_util_util_ai=>ty_s_message.
    DATA temp4 TYPE zabaputil_cl_util_util_ai=>ty_s_message.
    CLEAR temp1.
    temp1-role = zabaputil_cl_util_util_ai=>cs_role-system.
    temp1-content = `Be brief.`.
    INSERT temp1 INTO TABLE result.
    CLEAR temp2.
    temp2-role = zabaputil_cl_util_util_ai=>cs_role-user.
    temp2-content = `Hi "there"`.
    INSERT temp2 INTO TABLE result.
    CLEAR temp3.
    temp3-role = zabaputil_cl_util_util_ai=>cs_role-assistant.
    temp3-content = `Hello.`.
    INSERT temp3 INTO TABLE result.
    CLEAR temp4.
    temp4-role = zabaputil_cl_util_util_ai=>cs_role-user.
    temp4-content = `Why?`.
    INSERT temp4 INTO TABLE result.

  ENDMETHOD.

  METHOD defaults_anthropic.

    DATA ls_config TYPE zabaputil_cl_util_util_ai=>ty_s_config.
    ls_config = zabaputil_cl_util_util_ai=>config_default( `anthropic` ).
    cl_abap_unit_assert=>assert_equals( exp = `ANTHROPIC`
                                        act = ls_config-provider ).
    cl_abap_unit_assert=>assert_equals( exp = `claude-opus-5-5`
                                        act = ls_config-model ).
    cl_abap_unit_assert=>assert_equals( exp = `https://api.anthropic.com/v1/messages`
                                        act = ls_config-url ).
    cl_abap_unit_assert=>assert_equals( exp = 16000
                                        act = ls_config-max_tokens ).
    cl_abap_unit_assert=>assert_true( ls_config-fallback ).

  ENDMETHOD.

  METHOD body_anthropic.

    " the system texts go into the field system, the turns keep their order,
    " the quote in a message is escaped, no temperature on this API version
    DATA ls_config TYPE zabaputil_cl_util_util_ai=>ty_s_config.
    DATA lv_body TYPE string.
    DATA li_json TYPE REF TO zabaputil_cl_util_ajs.
    ls_config = zabaputil_cl_util_util_ai=>config_default( zabaputil_cl_util_util_ai=>cs_provider-anthropic ).
    ls_config-system      = `You help.`.
    ls_config-effort      = `LOW`.
    ls_config-temperature = `0.5`.
    ls_config-json        = abap_true.

    lv_body = zabaputil_cl_util_util_ai=>request_body( messages = conversation( )
                                                        config   = ls_config ).
    li_json = zabaputil_cl_util_ajs=>parse( lv_body ).

    cl_abap_unit_assert=>assert_equals( exp = `claude-opus-5-5`
                                        act = li_json->get_string( `/model` ) ).
    cl_abap_unit_assert=>assert_equals( exp = 16000
                                        act = li_json->get_integer( `/max_tokens` ) ).
    cl_abap_unit_assert=>assert_equals( exp = |You help.\n\nBe brief.\n\nAnswer with one JSON object and nothing else.|
                                        act = li_json->get_string( `/system` ) ).
    cl_abap_unit_assert=>assert_equals( exp = 3
                                        act = lines( li_json->members( `/messages` ) ) ).
    cl_abap_unit_assert=>assert_equals( exp = `user`
                                        act = li_json->get_string( `/messages/1/role` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `Hi "there"`
                                        act = li_json->get_string( `/messages/1/content` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `assistant`
                                        act = li_json->get_string( `/messages/2/role` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `Why?`
                                        act = li_json->get_string( `/messages/3/content` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `low`
                                        act = li_json->get_string( `/output_config/effort` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `default`
                                        act = li_json->get_string( `/fallbacks` ) ).
    cl_abap_unit_assert=>assert_false( li_json->exists( `/temperature` ) ).
    cl_abap_unit_assert=>assert_char_cp( act = lv_body
                                         exp = `*Hi \"there\"*` ).

  ENDMETHOD.

  METHOD body_anthropic_plain.

    " without system text, effort and fallback the fields are not there
    DATA ls_config TYPE zabaputil_cl_util_util_ai=>ty_s_config.
    DATA temp5 TYPE zabaputil_cl_util_util_ai=>ty_t_message.
    DATA temp6 LIKE LINE OF temp5.
    DATA li_json TYPE REF TO zabaputil_cl_util_ajs.
    ls_config = zabaputil_cl_util_util_ai=>config_default( zabaputil_cl_util_util_ai=>cs_provider-anthropic ).
    ls_config-fallback = abap_false.

    CLEAR temp5.
    temp6-role = `user`.
    temp6-content = `Hi`.
    INSERT temp6 INTO TABLE temp5.
    li_json = zabaputil_cl_util_ajs=>parse( zabaputil_cl_util_util_ai=>request_body(
                                                   messages = temp5
                                                   config   = ls_config ) ).

    cl_abap_unit_assert=>assert_false( li_json->exists( `/system` ) ).
    cl_abap_unit_assert=>assert_false( li_json->exists( `/output_config` ) ).
    cl_abap_unit_assert=>assert_false( li_json->exists( `/fallbacks` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `Hi`
                                        act = li_json->get_string( `/messages/1/content` ) ).

  ENDMETHOD.

  METHOD header_anthropic.

    DATA ls_config TYPE zabaputil_cl_util_util_ai=>ty_s_config.
    DATA lt_header TYPE zabaputil_cl_util_util_context=>ty_t_name_value.
    FIELD-SYMBOLS <temp7> LIKE LINE OF lt_header.
    DATA temp8 LIKE sy-tabix.
    FIELD-SYMBOLS <temp9> LIKE LINE OF lt_header.
    DATA temp10 LIKE sy-tabix.
    FIELD-SYMBOLS <temp11> LIKE LINE OF lt_header.
    DATA temp12 LIKE sy-tabix.
    FIELD-SYMBOLS <temp13> LIKE LINE OF lt_header.
    DATA temp14 LIKE sy-tabix.
    DATA temp1 TYPE xsdboolean.
    DATA temp3 LIKE sy-subrc.
    DATA temp2 TYPE xsdboolean.
    DATA temp4 LIKE sy-subrc.
    ls_config = zabaputil_cl_util_util_ai=>config_default( zabaputil_cl_util_util_ai=>cs_provider-anthropic ).
    ls_config-api_key = `secret`.

    lt_header = zabaputil_cl_util_util_ai=>request_header( ls_config ).

    temp8 = sy-tabix.
    READ TABLE lt_header WITH KEY n = `anthropic-version` ASSIGNING <temp7>.
    sy-tabix = temp8.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `2026-10-21`
                                        act = <temp7>-v ).
    temp10 = sy-tabix.
    READ TABLE lt_header WITH KEY n = `anthropic-beta` ASSIGNING <temp9>.
    sy-tabix = temp10.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `server-side-fallback-2026-07-01`
                                        act = <temp9>-v ).
    temp12 = sy-tabix.
    READ TABLE lt_header WITH KEY n = `x-api-key` ASSIGNING <temp11>.
    sy-tabix = temp12.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `secret`
                                        act = <temp11>-v ).
    temp14 = sy-tabix.
    READ TABLE lt_header WITH KEY n = `content-type` ASSIGNING <temp13>.
    sy-tabix = temp14.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `application/json`
                                        act = <temp13>-v ).

    " without fallback no beta header; without key no key header
    ls_config-fallback = abap_false.
    CLEAR ls_config-api_key.
    lt_header = zabaputil_cl_util_util_ai=>request_header( ls_config ).
    READ TABLE lt_header WITH KEY n = `anthropic-beta` TRANSPORTING NO FIELDS.
    temp3 = sy-subrc.
    temp1 = boolc( temp3 = 0 ).
    cl_abap_unit_assert=>assert_false( temp1 ).
    READ TABLE lt_header WITH KEY n = `x-api-key` TRANSPORTING NO FIELDS.
    temp4 = sy-subrc.
    temp2 = boolc( temp4 = 0 ).
    cl_abap_unit_assert=>assert_false( temp2 ).

  ENDMETHOD.

  METHOD body_openai.

    " the system text is the first message, temperature and JSON as asked
    DATA ls_config TYPE zabaputil_cl_util_util_ai=>ty_s_config.
    DATA lv_body TYPE string.
    DATA li_json TYPE REF TO zabaputil_cl_util_ajs.
    ls_config = zabaputil_cl_util_util_ai=>config_default( zabaputil_cl_util_util_ai=>cs_provider-openai ).
    ls_config-model       = `gpt-model`.
    ls_config-temperature = `0.2`.
    ls_config-json        = abap_true.

    lv_body = zabaputil_cl_util_util_ai=>request_body( messages = conversation( )
                                                        config   = ls_config ).
    li_json = zabaputil_cl_util_ajs=>parse( lv_body ).

    cl_abap_unit_assert=>assert_equals( exp = `gpt-model`
                                        act = li_json->get_string( `/model` ) ).
    cl_abap_unit_assert=>assert_equals( exp = 4
                                        act = lines( li_json->members( `/messages` ) ) ).
    cl_abap_unit_assert=>assert_equals( exp = `system`
                                        act = li_json->get_string( `/messages/1/role` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `Be brief.`
                                        act = li_json->get_string( `/messages/1/content` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `user`
                                        act = li_json->get_string( `/messages/2/role` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `json_object`
                                        act = li_json->get_string( `/response_format/type` ) ).
    cl_abap_unit_assert=>assert_char_cp( act = lv_body
                                         exp = `*"temperature":0.2*` ).
    cl_abap_unit_assert=>assert_false( li_json->exists( `/system` ) ).

  ENDMETHOD.

  METHOD header_openai_override.

    " the key as bearer token; a field of the caller replaces one of the same name
    DATA ls_config TYPE zabaputil_cl_util_util_ai=>ty_s_config.
    DATA temp15 TYPE zabaputil_cl_util_util_context=>ty_t_name_value.
    DATA temp16 LIKE LINE OF temp15.
    DATA lt_header TYPE zabaputil_cl_util_util_context=>ty_t_name_value.
    FIELD-SYMBOLS <temp17> LIKE LINE OF lt_header.
    DATA temp18 LIKE sy-tabix.
    FIELD-SYMBOLS <temp19> LIKE LINE OF lt_header.
    DATA temp20 LIKE sy-tabix.
    FIELD-SYMBOLS <temp21> LIKE LINE OF lt_header.
    DATA temp22 LIKE sy-tabix.
    ls_config = zabaputil_cl_util_util_ai=>config_default( zabaputil_cl_util_util_ai=>cs_provider-openai ).
    ls_config-api_key  = `k`.
    CLEAR temp15.
    temp16-n = `Content-Type`.
    temp16-v = `application/json; charset=utf-8`.
    INSERT temp16 INTO TABLE temp15.
    temp16-n = `AI-Resource-Group`.
    temp16-v = `default`.
    INSERT temp16 INTO TABLE temp15.
    ls_config-t_header = temp15.

    lt_header = zabaputil_cl_util_util_ai=>request_header( ls_config ).

    temp18 = sy-tabix.
    READ TABLE lt_header WITH KEY n = `authorization` ASSIGNING <temp17>.
    sy-tabix = temp18.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `Bearer k`
                                        act = <temp17>-v ).
    temp20 = sy-tabix.
    READ TABLE lt_header WITH KEY n = `content-type` ASSIGNING <temp19>.
    sy-tabix = temp20.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `application/json; charset=utf-8`
                                        act = <temp19>-v ).
    temp22 = sy-tabix.
    READ TABLE lt_header WITH KEY n = `ai-resource-group` ASSIGNING <temp21>.
    sy-tabix = temp22.
    IF sy-subrc <> 0.
      ASSERT 1 = 0.
    ENDIF.
    cl_abap_unit_assert=>assert_equals( exp = `default`
                                        act = <temp21>-v ).
    cl_abap_unit_assert=>assert_equals( exp = 3
                                        act = lines( lt_header ) ).

  ENDMETHOD.

  METHOD answer_anthropic.

    " a thinking block before the text is left out, two text blocks are joined
    DATA ls_answer TYPE zabaputil_cl_util_util_ai=>ty_s_answer.
    ls_answer = zabaputil_cl_util_util_ai=>answer_parse(
        provider = `ANTHROPIC`
        body     = `{"id":"msg_1","type":"message","role":"assistant","model":"claude-opus-5-5",`
                && `"content":[{"type":"thinking","thinking":""},{"type":"text","text":"Hello "},`
                && `{"type":"text","text":"world"}],"stop_reason":"end_turn",`
                && `"usage":{"input_tokens":12,"output_tokens":5}}` ).

    cl_abap_unit_assert=>assert_equals( exp = `Hello world`
                                        act = ls_answer-text ).
    cl_abap_unit_assert=>assert_equals( exp = `end_turn`
                                        act = ls_answer-stop_reason ).
    cl_abap_unit_assert=>assert_false( ls_answer-refused ).
    cl_abap_unit_assert=>assert_equals( exp = `claude-opus-5-5`
                                        act = ls_answer-model ).
    cl_abap_unit_assert=>assert_equals( exp = 12
                                        act = ls_answer-input_tokens ).
    cl_abap_unit_assert=>assert_equals( exp = 5
                                        act = ls_answer-output_tokens ).

  ENDMETHOD.

  METHOD answer_anthropic_refusal.

    DATA ls_answer TYPE zabaputil_cl_util_util_ai=>ty_s_answer.
    ls_answer = zabaputil_cl_util_util_ai=>answer_parse(
        provider = `ANTHROPIC`
        body     = `{"model":"claude-opus-5-5","content":[],"stop_reason":"refusal",`
                && `"stop_details":{"type":"refusal","category":null},"usage":{"input_tokens":3,"output_tokens":0}}` ).

    cl_abap_unit_assert=>assert_true( ls_answer-refused ).
    cl_abap_unit_assert=>assert_initial( ls_answer-text ).

  ENDMETHOD.

  METHOD answer_openai.

    DATA ls_answer TYPE zabaputil_cl_util_util_ai=>ty_s_answer.
    ls_answer = zabaputil_cl_util_util_ai=>answer_parse(
        provider = `OPENAI`
        body     = `{"model":"m","choices":[{"index":0,"message":{"role":"assistant","content":"Fine."},`
                && `"finish_reason":"stop"}],"usage":{"prompt_tokens":7,"completion_tokens":2}}` ).

    cl_abap_unit_assert=>assert_equals( exp = `Fine.`
                                        act = ls_answer-text ).
    cl_abap_unit_assert=>assert_equals( exp = `stop`
                                        act = ls_answer-stop_reason ).
    cl_abap_unit_assert=>assert_equals( exp = 7
                                        act = ls_answer-input_tokens ).
    cl_abap_unit_assert=>assert_equals( exp = 2
                                        act = ls_answer-output_tokens ).

  ENDMETHOD.

  METHOD answer_not_json.

    TRY.
        zabaputil_cl_util_util_ai=>answer_parse( provider = `OPENAI`
                                            body     = `<html>Bad Gateway</html>` ).
        cl_abap_unit_assert=>fail( `no exception for a body that is no JSON` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.

  ENDMETHOD.

  METHOD chat_unknown_provider.
        DATA temp23 TYPE zabaputil_cl_util_util_ai=>ty_s_config.
        DATA lx TYPE REF TO zabaputil_cx_util_util_error.

    TRY.
        CLEAR temp23.
        temp23-provider = `NONE`.
        temp23-url = `https://example.invalid`.
        zabaputil_cl_util_util_ai=>complete( prompt = `Hi`
                                        config = temp23 ).
        cl_abap_unit_assert=>fail( `no exception for an unknown provider` ).
      CATCH zabaputil_cx_util_util_error INTO lx.
        cl_abap_unit_assert=>assert_char_cp( act = lx->get_text( )
                                             exp = `*NONE*` ).
    ENDTRY.

  ENDMETHOD.

  METHOD chat_no_endpoint.

    DATA ls_config TYPE zabaputil_cl_util_util_ai=>ty_s_config.
    ls_config = zabaputil_cl_util_util_ai=>config_default( zabaputil_cl_util_util_ai=>cs_provider-openai ).
    TRY.
        zabaputil_cl_util_util_ai=>complete( prompt = `Hi`
                                        config = ls_config ).
        cl_abap_unit_assert=>fail( `no exception without url and destination` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.

  ENDMETHOD.

  METHOD islm_without_scenario.
        DATA lx TYPE REF TO zabaputil_cx_util_util_error.

    TRY.
        zabaputil_cl_util_util_ai=>complete( prompt = `Hi`
                                        config = zabaputil_cl_util_util_ai=>config_default( `ISLM` ) ).
        cl_abap_unit_assert=>fail( `no exception without a scenario` ).
      CATCH zabaputil_cx_util_util_error INTO lx.
        cl_abap_unit_assert=>assert_char_cp( act = lx->get_text( )
                                             exp = `*islm_scenario*` ).
    ENDTRY.

  ENDMETHOD.

  METHOD islm_without_sdk.

    " where the ABAP AI SDK is not installed: an exception, never a dump
    DATA ls_config TYPE zabaputil_cl_util_util_ai=>ty_s_config.
    ls_config = zabaputil_cl_util_util_ai=>config_default( `ISLM` ).
    ls_config-islm_scenario = `ZABAPUTIL_NONE`.
    TRY.
        zabaputil_cl_util_util_ai=>complete( prompt = `Hi`
                                        config = ls_config ).
        cl_abap_unit_assert=>fail( `no exception for a scenario no system has` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.

  ENDMETHOD.

ENDCLASS.
