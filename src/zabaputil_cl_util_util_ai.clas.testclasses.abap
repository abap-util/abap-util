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

    INSERT VALUE #( role    = zabaputil_cl_util_util_ai=>cs_role-system
                    content = `Be brief.` ) INTO TABLE result.
    INSERT VALUE #( role    = zabaputil_cl_util_util_ai=>cs_role-user
                    content = `Hi "there"` ) INTO TABLE result.
    INSERT VALUE #( role    = zabaputil_cl_util_util_ai=>cs_role-assistant
                    content = `Hello.` ) INTO TABLE result.
    INSERT VALUE #( role    = zabaputil_cl_util_util_ai=>cs_role-user
                    content = `Why?` ) INTO TABLE result.

  ENDMETHOD.

  METHOD defaults_anthropic.

    DATA(ls_config) = zabaputil_cl_util_util_ai=>config_default( `anthropic` ).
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
    DATA(ls_config) = zabaputil_cl_util_util_ai=>config_default( zabaputil_cl_util_util_ai=>cs_provider-anthropic ).
    ls_config-system      = `You help.`.
    ls_config-effort      = `LOW`.
    ls_config-temperature = `0.5`.
    ls_config-json        = abap_true.

    DATA(lv_body) = zabaputil_cl_util_util_ai=>request_body( messages = conversation( )
                                                        config   = ls_config ).
    DATA(li_json) = zabaputil_cl_util_ajs=>parse( lv_body ).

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
    DATA(ls_config) = zabaputil_cl_util_util_ai=>config_default( zabaputil_cl_util_util_ai=>cs_provider-anthropic ).
    ls_config-fallback = abap_false.

    DATA(li_json) = zabaputil_cl_util_ajs=>parse( zabaputil_cl_util_util_ai=>request_body(
                                                   messages = VALUE #( ( role = `user` content = `Hi` ) )
                                                   config   = ls_config ) ).

    cl_abap_unit_assert=>assert_false( li_json->exists( `/system` ) ).
    cl_abap_unit_assert=>assert_false( li_json->exists( `/output_config` ) ).
    cl_abap_unit_assert=>assert_false( li_json->exists( `/fallbacks` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `Hi`
                                        act = li_json->get_string( `/messages/1/content` ) ).

  ENDMETHOD.

  METHOD header_anthropic.

    DATA(ls_config) = zabaputil_cl_util_util_ai=>config_default( zabaputil_cl_util_util_ai=>cs_provider-anthropic ).
    ls_config-api_key = `secret`.

    DATA(lt_header) = zabaputil_cl_util_util_ai=>request_header( ls_config ).

    cl_abap_unit_assert=>assert_equals( exp = `2026-10-21`
                                        act = lt_header[ n = `anthropic-version` ]-v ).
    cl_abap_unit_assert=>assert_equals( exp = `server-side-fallback-2026-07-01`
                                        act = lt_header[ n = `anthropic-beta` ]-v ).
    cl_abap_unit_assert=>assert_equals( exp = `secret`
                                        act = lt_header[ n = `x-api-key` ]-v ).
    cl_abap_unit_assert=>assert_equals( exp = `application/json`
                                        act = lt_header[ n = `content-type` ]-v ).

    " without fallback no beta header; without key no key header
    ls_config-fallback = abap_false.
    CLEAR ls_config-api_key.
    lt_header = zabaputil_cl_util_util_ai=>request_header( ls_config ).
    cl_abap_unit_assert=>assert_false( xsdbool( line_exists( lt_header[ n = `anthropic-beta` ] ) ) ).
    cl_abap_unit_assert=>assert_false( xsdbool( line_exists( lt_header[ n = `x-api-key` ] ) ) ).

  ENDMETHOD.

  METHOD body_openai.

    " the system text is the first message, temperature and JSON as asked
    DATA(ls_config) = zabaputil_cl_util_util_ai=>config_default( zabaputil_cl_util_util_ai=>cs_provider-openai ).
    ls_config-model       = `gpt-model`.
    ls_config-temperature = `0.2`.
    ls_config-json        = abap_true.

    DATA(lv_body) = zabaputil_cl_util_util_ai=>request_body( messages = conversation( )
                                                        config   = ls_config ).
    DATA(li_json) = zabaputil_cl_util_ajs=>parse( lv_body ).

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
    DATA(ls_config) = zabaputil_cl_util_util_ai=>config_default( zabaputil_cl_util_util_ai=>cs_provider-openai ).
    ls_config-api_key  = `k`.
    ls_config-t_header = VALUE #( ( n = `Content-Type` v = `application/json; charset=utf-8` )
                                  ( n = `AI-Resource-Group` v = `default` ) ).

    DATA(lt_header) = zabaputil_cl_util_util_ai=>request_header( ls_config ).

    cl_abap_unit_assert=>assert_equals( exp = `Bearer k`
                                        act = lt_header[ n = `authorization` ]-v ).
    cl_abap_unit_assert=>assert_equals( exp = `application/json; charset=utf-8`
                                        act = lt_header[ n = `content-type` ]-v ).
    cl_abap_unit_assert=>assert_equals( exp = `default`
                                        act = lt_header[ n = `ai-resource-group` ]-v ).
    cl_abap_unit_assert=>assert_equals( exp = 3
                                        act = lines( lt_header ) ).

  ENDMETHOD.

  METHOD answer_anthropic.

    " a thinking block before the text is left out, two text blocks are joined
    DATA(ls_answer) = zabaputil_cl_util_util_ai=>answer_parse(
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

    DATA(ls_answer) = zabaputil_cl_util_util_ai=>answer_parse(
        provider = `ANTHROPIC`
        body     = `{"model":"claude-opus-5-5","content":[],"stop_reason":"refusal",`
                && `"stop_details":{"type":"refusal","category":null},"usage":{"input_tokens":3,"output_tokens":0}}` ).

    cl_abap_unit_assert=>assert_true( ls_answer-refused ).
    cl_abap_unit_assert=>assert_initial( ls_answer-text ).

  ENDMETHOD.

  METHOD answer_openai.

    DATA(ls_answer) = zabaputil_cl_util_util_ai=>answer_parse(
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

    TRY.
        zabaputil_cl_util_util_ai=>complete( prompt = `Hi`
                                        config = VALUE #( provider = `NONE`
                                                          url      = `https://example.invalid` ) ).
        cl_abap_unit_assert=>fail( `no exception for an unknown provider` ).
      CATCH zabaputil_cx_util_util_error INTO DATA(lx).
        cl_abap_unit_assert=>assert_char_cp( act = lx->get_text( )
                                             exp = `*NONE*` ).
    ENDTRY.

  ENDMETHOD.

  METHOD chat_no_endpoint.

    DATA(ls_config) = zabaputil_cl_util_util_ai=>config_default( zabaputil_cl_util_util_ai=>cs_provider-openai ).
    TRY.
        zabaputil_cl_util_util_ai=>complete( prompt = `Hi`
                                        config = ls_config ).
        cl_abap_unit_assert=>fail( `no exception without url and destination` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.

  ENDMETHOD.

  METHOD islm_without_scenario.

    TRY.
        zabaputil_cl_util_util_ai=>complete( prompt = `Hi`
                                        config = zabaputil_cl_util_util_ai=>config_default( `ISLM` ) ).
        cl_abap_unit_assert=>fail( `no exception without a scenario` ).
      CATCH zabaputil_cx_util_util_error INTO DATA(lx).
        cl_abap_unit_assert=>assert_char_cp( act = lx->get_text( )
                                             exp = `*islm_scenario*` ).
    ENDTRY.

  ENDMETHOD.

  METHOD islm_without_sdk.

    " where the ABAP AI SDK is not installed: an exception, never a dump
    DATA(ls_config) = zabaputil_cl_util_util_ai=>config_default( `ISLM` ).
    ls_config-islm_scenario = `ZABAPUTIL_NONE`.
    TRY.
        zabaputil_cl_util_util_ai=>complete( prompt = `Hi`
                                        config = ls_config ).
        cl_abap_unit_assert=>fail( `no exception for a scenario no system has` ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.

  ENDMETHOD.

ENDCLASS.
