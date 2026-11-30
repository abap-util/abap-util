"! A language model behind one call: messages in, an answer out.
"!
"!   DATA(ls_config) = zabaputil_cl_util_util_ai=>config_default( zabaputil_cl_util_util_ai=>cs_provider-anthropic ).
"!   ls_config-destination = `ZANTHROPIC`.   " the key in the destination, not in the code
"!   DATA(ls_answer) = zabaputil_cl_util_util_ai=>complete( prompt = `Summarize: ...`
"!                                                     config = ls_config ).
"!
"! Three ways to a model, chosen by config-provider:
"! - ANTHROPIC: the Claude Messages API (POST /v1/messages)
"! - OPENAI: any endpoint that speaks the OpenAI chat completions format -
"!   the Generative AI Hub of SAP AI Core, Azure OpenAI, Ollama, ...
"! - ISLM: the ABAP AI SDK (Intelligent Scenario Lifecycle Management) with
"!   a scenario set up in the system; called dynamically, so the class
"!   activates where the SDK is not there
"! The HTTP providers go through zabaputil_cl_util_util_http=>client_request:
"! a URL, an SM59 destination (Standard ABAP), or a communication
"! arrangement or BTP destination (ABAP Cloud).
"!
"! The answer of a model is text and nothing else: a caller shows it
"! escaped and checks what it takes from it - it never runs it.
CLASS zabaputil_cl_util_util_ai DEFINITION PUBLIC FINAL CREATE PUBLIC.

  PUBLIC SECTION.

    CONSTANTS:
      BEGIN OF cs_provider,
        anthropic TYPE string VALUE `ANTHROPIC`,
        openai    TYPE string VALUE `OPENAI`,
        islm      TYPE string VALUE `ISLM`,
      END OF cs_provider.

    CONSTANTS:
      BEGIN OF cs_role,
        system    TYPE string VALUE `system`,
        user      TYPE string VALUE `user`,
        assistant TYPE string VALUE `assistant`,
      END OF cs_role.

    TYPES:
      BEGIN OF ty_s_message,
        "! system, user or assistant (cs_role)
        role    TYPE string,
        content TYPE string,
      END OF ty_s_message.
    TYPES ty_t_message TYPE STANDARD TABLE OF ty_s_message WITH EMPTY KEY.

    TYPES:
      BEGIN OF ty_s_config,
        "! cs_provider
        provider      TYPE string,
        "! the full URL of the endpoint - or, with destination, the path below it
        url           TYPE string,
        "! SM59 destination, communication arrangement or BTP destination
        destination   TYPE string,
        model         TYPE string,
        "! a system text in front of the messages
        system        TYPE string,
        max_tokens    TYPE i,
        "! ANTHROPIC: low, medium, high, xhigh, max - empty is the model's default
        effort        TYPE string,
        "! OPENAI only, as text (`0.2`); empty is not sent. The current Claude
        "! API version refuses it
        temperature   TYPE string,
        "! seconds, 0 for the client's default
        timeout       TYPE i,
        "! the answer is JSON: OPENAI asks for a JSON object, the others are
        "! told so in the system text
        json          TYPE abap_bool,
        "! ANTHROPIC: when the model declines, the API answers with another
        "! model in the same call (server-side fallback)
        fallback      TYPE abap_bool,
        "! sent as x-api-key (ANTHROPIC) or as bearer token (OPENAI) - keep it
        "! in the destination where the platform allows it
        api_key       TYPE string,
        "! ISLM: the intelligent scenario
        islm_scenario TYPE string,
        "! more header fields of the request
        t_header      TYPE zabaputil_cl_util_util_context=>ty_t_name_value,
      END OF ty_s_config.

    TYPES:
      BEGIN OF ty_s_answer,
        text          TYPE string,
        "! as the provider names it: end_turn, max_tokens, refusal, stop, length, ...
        stop_reason   TYPE string,
        "! the model declined to answer (ANTHROPIC refusal, OPENAI content_filter)
        refused       TYPE abap_bool,
        "! the model that answered - after a fallback another than asked for
        model         TYPE string,
        input_tokens  TYPE i,
        output_tokens TYPE i,
        status_code   TYPE i,
        "! the body of the response as it came
        raw           TYPE string,
      END OF ty_s_answer.

    "! The defaults of a provider: endpoint, model, max_tokens, timeout and
    "! the version header. ANTHROPIC: claude-opus-5-5, api.anthropic.com,
    "! fallback on. OPENAI: no URL and no model - they are the caller's.
    CLASS-METHODS config_default
      IMPORTING
        provider      TYPE clike
      RETURNING
        VALUE(result) TYPE ty_s_config.

    "! Sends the conversation and returns the answer. Raises
    "! zabaputil_cx_util_util_error when the call fails or the endpoint answers
    "! with an error (status and message of the provider in the text). A
    "! model that declines is no error: answer-refused.
    CLASS-METHODS chat
      IMPORTING
        messages      TYPE ty_t_message
        config        TYPE ty_s_config
      RETURNING
        VALUE(result) TYPE ty_s_answer.

    "! chat( ) with one user message
    CLASS-METHODS complete
      IMPORTING
        prompt        TYPE clike
        config        TYPE ty_s_config
      RETURNING
        VALUE(result) TYPE ty_s_answer.

    "! The JSON body chat( ) sends to an HTTP provider
    CLASS-METHODS request_body
      IMPORTING
        messages      TYPE ty_t_message
        config        TYPE ty_s_config
      RETURNING
        VALUE(result) TYPE string.

    "! The header fields chat( ) sends to an HTTP provider
    CLASS-METHODS request_header
      IMPORTING
        config        TYPE ty_s_config
      RETURNING
        VALUE(result) TYPE zabaputil_cl_util_util_context=>ty_t_name_value.

    "! The answer in the body of a response of an HTTP provider. The text is
    "! the text blocks joined - thinking and other blocks are left out.
    CLASS-METHODS answer_parse
      IMPORTING
        provider      TYPE clike
        body          TYPE clike
      RETURNING
        VALUE(result) TYPE ty_s_answer.

  PROTECTED SECTION.

  PRIVATE SECTION.

    CONSTANTS cv_anthropic_url     TYPE string VALUE `https://api.anthropic.com/v1/messages`.
    CONSTANTS cv_anthropic_version TYPE string VALUE `2026-10-21`.
    CONSTANTS cv_anthropic_model   TYPE string VALUE `claude-opus-5-5`.
    CONSTANTS cv_anthropic_beta    TYPE string VALUE `server-side-fallback-2026-07-01`.
    CONSTANTS cv_json_hint         TYPE string VALUE `Answer with one JSON object and nothing else.`.

    " the system text of the request: the config's, the system messages
    " and the JSON hint, one paragraph each
    CLASS-METHODS system_text
      IMPORTING
        messages      TYPE ty_t_message
        config        TYPE ty_s_config
        json_hint     TYPE abap_bool
      RETURNING
        VALUE(result) TYPE string.

    CLASS-METHODS chat_islm
      IMPORTING
        messages      TYPE ty_t_message
        config        TYPE ty_s_config
      RETURNING
        VALUE(result) TYPE ty_s_answer.

    " a method by name - of the object, or a static one of class_name - with
    " at most one importing argument, its returning value as a reference.
    " An interface method is found by its name after the ~ as well
    CLASS-METHODS dyn
      IMPORTING
        obj           TYPE REF TO object OPTIONAL
        class_name    TYPE clike OPTIONAL
        name          TYPE clike
        arg           TYPE any OPTIONAL
      RETURNING
        VALUE(result) TYPE REF TO data.

    CLASS-METHODS dyn_obj
      IMPORTING
        obj           TYPE REF TO object OPTIONAL
        class_name    TYPE clike OPTIONAL
        name          TYPE clike
        arg           TYPE any OPTIONAL
      RETURNING
        VALUE(result) TYPE REF TO object.

ENDCLASS.


CLASS zabaputil_cl_util_util_ai IMPLEMENTATION.

  METHOD config_default.

    result-provider = to_upper( provider ).
    result-timeout  = 300.
    CASE result-provider.
      WHEN cs_provider-anthropic.
        result-url        = cv_anthropic_url.
        result-model      = cv_anthropic_model.
        result-max_tokens = 16000.
        result-fallback   = abap_true.
      WHEN cs_provider-openai.
        result-max_tokens = 4096.
      WHEN cs_provider-islm.
        result-max_tokens = 4096.
    ENDCASE.

  ENDMETHOD.

  METHOD complete.

    DATA lt_message TYPE ty_t_message.

    INSERT VALUE #( role    = cs_role-user
                    content = prompt ) INTO TABLE lt_message.
    result = chat( messages = lt_message
                   config   = config ).

  ENDMETHOD.

  METHOD chat.

    DATA(lv_provider) = to_upper( config-provider ).
    IF lv_provider = cs_provider-islm.
      result = chat_islm( messages = messages
                          config   = config ).
      RETURN.
    ENDIF.
    IF lv_provider <> cs_provider-anthropic AND lv_provider <> cs_provider-openai.
      RAISE EXCEPTION TYPE zabaputil_cx_util_util_error
        EXPORTING
          val = |ai chat: unknown provider { config-provider }|.
    ENDIF.
    IF config-url IS INITIAL AND config-destination IS INITIAL.
      RAISE EXCEPTION TYPE zabaputil_cx_util_util_error
        EXPORTING
          val = `ai chat: neither url nor destination`.
    ENDIF.

    DATA(ls_req) = VALUE zabaputil_cl_util_util_http=>ty_s_client_req( method      = `POST`
                                                                  url         = config-url
                                                                  destination = config-destination
                                                                  timeout     = config-timeout ).
    ls_req-body     = request_body( messages = messages
                                    config   = config ).
    ls_req-t_header = request_header( config ).

    DATA(ls_res) = zabaputil_cl_util_util_http=>client_request( ls_req ).

    IF ls_res-status_code < 200 OR ls_res-status_code >= 300.
      " the provider's own message where it sent one: error.message in both formats
      DATA(lv_message) = ``.
      TRY.
          lv_message = zabaputil_cl_util_ajs=>parse( ls_res-body )->get_string( `/error/message` ).
        CATCH cx_root ##NO_HANDLER.
      ENDTRY.
      IF lv_message IS INITIAL.
        lv_message = ls_res-status_reason.
      ENDIF.
      RAISE EXCEPTION TYPE zabaputil_cx_util_util_error
        EXPORTING
          val = |ai chat: HTTP { ls_res-status_code } { lv_message }|.
    ENDIF.

    result = answer_parse( provider = lv_provider
                           body     = ls_res-body ).
    result-status_code = ls_res-status_code.

  ENDMETHOD.

  METHOD system_text.

    IF config-system IS NOT INITIAL.
      result = config-system.
    ENDIF.
    LOOP AT messages INTO DATA(ls_message) WHERE role = cs_role-system.
      result = COND #( WHEN result IS INITIAL THEN ls_message-content
                       ELSE |{ result }\n\n{ ls_message-content }| ).
    ENDLOOP.
    IF json_hint = abap_true.
      result = COND #( WHEN result IS INITIAL THEN cv_json_hint
                       ELSE |{ result }\n\n{ cv_json_hint }| ).
    ENDIF.

  ENDMETHOD.

  METHOD request_body.

    DATA lv_index TYPE i.

    DATA(lv_provider) = to_upper( config-provider ).

    TRY.
        DATA(li_json) = zabaputil_cl_util_ajs=>new( iv_keep_item_order = abap_true ).

        IF config-model IS NOT INITIAL.
          li_json->set_string( iv_path = `/model`
                               iv_val  = config-model ).
        ENDIF.
        IF config-max_tokens > 0.
          li_json->set_integer( iv_path = `/max_tokens`
                                iv_val  = config-max_tokens ).
        ENDIF.

        IF lv_provider = cs_provider-anthropic.

          " the system text is a field of its own, not a message
          DATA(lv_system) = system_text( messages  = messages
                                         config    = config
                                         json_hint = config-json ).
          IF lv_system IS NOT INITIAL.
            li_json->set_string( iv_path = `/system`
                                 iv_val  = lv_system ).
          ENDIF.
          li_json->touch_array( `/messages` ).
          LOOP AT messages INTO DATA(ls_message) WHERE role <> cs_role-system.
            lv_index = lv_index + 1.
            li_json->set_string( iv_path = |/messages/{ lv_index }/role|
                                 iv_val  = ls_message-role ).
            li_json->set_string( iv_path = |/messages/{ lv_index }/content|
                                 iv_val  = ls_message-content ).
          ENDLOOP.
          IF config-effort IS NOT INITIAL.
            li_json->set_string( iv_path = `/output_config/effort`
                                 iv_val  = to_lower( config-effort ) ).
          ENDIF.
          IF config-fallback = abap_true.
            li_json->set_string( iv_path = `/fallbacks`
                                 iv_val  = `default` ).
          ENDIF.

        ELSE.

          " OPENAI: the system text is the first message
          lv_system = system_text( messages  = messages
                                   config    = config
                                   json_hint = abap_false ).
          li_json->touch_array( `/messages` ).
          IF lv_system IS NOT INITIAL.
            lv_index = 1.
            li_json->set_string( iv_path = `/messages/1/role`
                                 iv_val  = cs_role-system ).
            li_json->set_string( iv_path = `/messages/1/content`
                                 iv_val  = lv_system ).
          ENDIF.
          LOOP AT messages INTO ls_message WHERE role <> cs_role-system.
            lv_index = lv_index + 1.
            li_json->set_string( iv_path = |/messages/{ lv_index }/role|
                                 iv_val  = ls_message-role ).
            li_json->set_string( iv_path = |/messages/{ lv_index }/content|
                                 iv_val  = ls_message-content ).
          ENDLOOP.
          IF config-temperature IS NOT INITIAL.
            DATA lv_temperature TYPE p LENGTH 4 DECIMALS 2.
            lv_temperature = config-temperature.
            li_json->set( iv_path = `/temperature`
                          iv_val  = lv_temperature ).
          ENDIF.
          IF config-json = abap_true.
            li_json->set_string( iv_path = `/response_format/type`
                                 iv_val  = `json_object` ).
          ENDIF.

        ENDIF.

        result = li_json->stringify( ).

      CATCH cx_root INTO DATA(x).
        RAISE EXCEPTION TYPE zabaputil_cx_util_util_error
          EXPORTING
            val = x.
    ENDTRY.

  ENDMETHOD.

  METHOD request_header.

    INSERT VALUE #( n = `content-type`
                    v = `application/json` ) INTO TABLE result.
    " a variable, not to_upper( ) in the CASE - 7.02 takes no function there
    DATA(lv_provider) = to_upper( config-provider ).
    CASE lv_provider.
      WHEN cs_provider-anthropic.
        INSERT VALUE #( n = `anthropic-version`
                        v = cv_anthropic_version ) INTO TABLE result.
        IF config-fallback = abap_true.
          INSERT VALUE #( n = `anthropic-beta`
                          v = cv_anthropic_beta ) INTO TABLE result.
        ENDIF.
        IF config-api_key IS NOT INITIAL.
          INSERT VALUE #( n = `x-api-key`
                          v = config-api_key ) INTO TABLE result.
        ENDIF.
      WHEN cs_provider-openai.
        IF config-api_key IS NOT INITIAL.
          INSERT VALUE #( n = `authorization`
                          v = |Bearer { config-api_key }| ) INTO TABLE result.
        ENDIF.
    ENDCASE.
    " the caller's fields last: one of the same name replaces the default
    LOOP AT config-t_header INTO DATA(ls_header).
      DELETE result WHERE n = to_lower( ls_header-n ).
      INSERT VALUE #( n = to_lower( ls_header-n )
                      v = ls_header-v ) INTO TABLE result.
    ENDLOOP.

  ENDMETHOD.

  METHOD answer_parse.

    result-raw = body.
    TRY.
        DATA(li_json) = zabaputil_cl_util_ajs=>parse( body ).
        result-model = li_json->get_string( `/model` ).

        IF to_upper( provider ) = cs_provider-anthropic.
          " content is a list of blocks: text, thinking, fallback, ... -
          " the answer is the text blocks, in their order
          LOOP AT li_json->members( `/content` ) INTO DATA(lv_member).
            IF li_json->get_string( |/content/{ lv_member }/type| ) = `text`.
              DATA(lv_text) = li_json->get_string( |/content/{ lv_member }/text| ).
              result-text = COND #( WHEN result-text IS INITIAL THEN lv_text
                                    ELSE |{ result-text }{ lv_text }| ).
            ENDIF.
          ENDLOOP.
          result-stop_reason   = li_json->get_string( `/stop_reason` ).
          result-refused       = xsdbool( result-stop_reason = `refusal` ).
          result-input_tokens  = li_json->get_integer( `/usage/input_tokens` ).
          result-output_tokens = li_json->get_integer( `/usage/output_tokens` ).
        ELSE.
          result-text          = li_json->get_string( `/choices/1/message/content` ).
          result-stop_reason   = li_json->get_string( `/choices/1/finish_reason` ).
          result-refused       = xsdbool( result-stop_reason = `content_filter` ).
          result-input_tokens  = li_json->get_integer( `/usage/prompt_tokens` ).
          result-output_tokens = li_json->get_integer( `/usage/completion_tokens` ).
        ENDIF.

      CATCH cx_root INTO DATA(x).
        RAISE EXCEPTION TYPE zabaputil_cx_util_util_error
          EXPORTING
            val = x.
    ENDTRY.

  ENDMETHOD.

  METHOD chat_islm.

    " The ABAP AI SDK, as its tutorials use it: the factory gives the
    " completion API of a scenario, the API a message container, the
    " container takes the system text and the turns, the API runs it and
    " the result has the completion. All by name - the classes exist only
    " where the SDK is installed.
    " Not run on a system yet: the names are from SAP's tutorials.
    DATA lv_max_tokens TYPE i.
    FIELD-SYMBOLS <text> TYPE any.

    IF config-islm_scenario IS INITIAL.
      RAISE EXCEPTION TYPE zabaputil_cx_util_util_error
        EXPORTING
          val = `ai chat: ISLM needs islm_scenario`.
    ENDIF.

    TRY.
        DATA(lo_factory) = dyn_obj( class_name = `CL_AIC_ISLM_COMPL_API_FACTORY`
                                    name       = `GET` ).
        DATA lv_scenario TYPE c LENGTH 30.
        lv_scenario = to_upper( config-islm_scenario ).
        DATA(lo_api) = dyn_obj( obj  = lo_factory
                                name = `CREATE_INSTANCE`
                                arg  = lv_scenario ).

        IF config-max_tokens > 0.
          lv_max_tokens = config-max_tokens.
          TRY.
              dyn( obj  = dyn_obj( obj  = lo_api
                                   name = `GET_PARAMETER_SETTER` )
                   name = `SET_MAXIMUM_TOKENS`
                   arg  = lv_max_tokens ).
            CATCH cx_root ##NO_HANDLER.
              " an SDK without the setter answers at its own length
          ENDTRY.
        ENDIF.

        DATA(lo_container) = dyn_obj( obj  = lo_api
                                      name = `CREATE_MESSAGE_CONTAINER` ).
        DATA(lv_system) = system_text( messages  = messages
                                       config    = config
                                       json_hint = config-json ).
        IF lv_system IS NOT INITIAL.
          dyn( obj  = lo_container
               name = `SET_SYSTEM_ROLE`
               arg  = lv_system ).
        ENDIF.
        LOOP AT messages INTO DATA(ls_message) WHERE role <> cs_role-system.
          dyn( obj  = lo_container
               name = COND #( WHEN ls_message-role = cs_role-assistant THEN `ADD_ASSISTANT_MESSAGE`
                              ELSE `ADD_USER_MESSAGE` )
               arg  = ls_message-content ).
        ENDLOOP.

        DATA(lo_result) = dyn_obj( obj  = lo_api
                                   name = `EXECUTE_FOR_MESSAGES`
                                   arg  = lo_container ).
        DATA(lr_text) = dyn( obj  = lo_result
                             name = `GET_COMPLETION` ).
        ASSIGN lr_text->* TO <text>.
        result-text = <text>.
        result-model = config-islm_scenario.

      CATCH zabaputil_cx_util_util_error INTO DATA(lx_known).
        RAISE EXCEPTION lx_known.
      CATCH cx_root INTO DATA(x).
        RAISE EXCEPTION TYPE zabaputil_cx_util_util_error
          EXPORTING
            val = x.
    ENDTRY.

  ENDMETHOD.

  METHOD dyn_obj.

    FIELD-SYMBOLS <obj> TYPE any.

    DATA(lr_value) = dyn( obj        = obj
                          class_name = class_name
                          name       = name
                          arg        = arg ).
    IF lr_value IS NOT BOUND.
      RAISE EXCEPTION TYPE zabaputil_cx_util_util_error
        EXPORTING
          val = |{ name } returns nothing|.
    ENDIF.
    ASSIGN lr_value->* TO <obj>.
    result ?= <obj>.

  ENDMETHOD.

  METHOD dyn.

    DATA lo_descr  TYPE REF TO cl_abap_objectdescr.
    DATA lt_param  TYPE abap_parmbind_tab.
    DATA lr_arg    TYPE REF TO data.
    FIELD-SYMBOLS <arg> TYPE any.

    DATA(lv_name) = to_upper( name ).
    IF obj IS BOUND.
      lo_descr ?= cl_abap_typedescr=>describe_by_object_ref( obj ).
    ELSE.
      " a class that is not there raises here - describe_by_name would end
      " the program with TYPE_NOT_FOUND, which no CATCH sees
      lo_descr ?= zabaputil_cl_util_util_context=>rtti_describe_by_name( to_upper( class_name ) ).
    ENDIF.

    " the method itself, or an interface method of that name
    DATA(lv_method) = ``.
    LOOP AT lo_descr->methods INTO DATA(ls_method).
      IF ls_method-name = lv_name.
        lv_method = ls_method-name.
        EXIT.
      ENDIF.
      DATA(lv_tilde) = find( val = ls_method-name
                             sub = `~` ).
      IF lv_tilde >= 0 AND substring( val = ls_method-name
                                      off = lv_tilde + 1 ) = lv_name.
        lv_method = ls_method-name.
      ENDIF.
    ENDLOOP.
    IF lv_method IS INITIAL.
      RAISE EXCEPTION TYPE zabaputil_cx_util_util_error
        EXPORTING
          val = |{ lv_name } not found|.
    ENDIF.

    LOOP AT lo_descr->methods INTO ls_method WHERE name = lv_method.
      LOOP AT ls_method-parameters INTO DATA(ls_parameter).
        CASE ls_parameter-parm_kind.
          WHEN cl_abap_objectdescr=>returning.
            " the returning value in a field of its own type
            DATA(lo_type) = lo_descr->get_method_parameter_type( p_method_name    = lv_method
                                                                 p_parameter_name = ls_parameter-name ).
            CREATE DATA result TYPE HANDLE lo_type.
            INSERT VALUE #( name  = ls_parameter-name
                            kind  = cl_abap_objectdescr=>receiving
                            value = result ) INTO TABLE lt_param.
          WHEN cl_abap_objectdescr=>importing.
            " the one argument goes to the first importing parameter, in its type
            IF arg IS SUPPLIED AND lr_arg IS NOT BOUND.
              lo_type = lo_descr->get_method_parameter_type( p_method_name    = lv_method
                                                             p_parameter_name = ls_parameter-name ).
              CREATE DATA lr_arg TYPE HANDLE lo_type.
              ASSIGN lr_arg->* TO <arg>.
              <arg> = arg.
              INSERT VALUE #( name  = ls_parameter-name
                              kind  = cl_abap_objectdescr=>exporting
                              value = lr_arg ) INTO TABLE lt_param.
            ENDIF.
        ENDCASE.
      ENDLOOP.
    ENDLOOP.

    IF obj IS BOUND.
      CALL METHOD obj->(lv_method)
        PARAMETER-TABLE lt_param.
    ELSE.
      DATA(lv_class) = to_upper( class_name ).
      CALL METHOD (lv_class)=>(lv_method)
        PARAMETER-TABLE lt_param.
    ENDIF.

  ENDMETHOD.

ENDCLASS.
