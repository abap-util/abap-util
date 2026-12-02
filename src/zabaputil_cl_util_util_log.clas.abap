CLASS zabaputil_cl_util_util_log DEFINITION
  PUBLIC
  FINAL
  CREATE PUBLIC .

  PUBLIC SECTION.

    "! Adds the messages found in any data (exception, BAPIRET, sy, text, ...) to the log
    METHODS add
      IMPORTING
        val           TYPE any
      RETURNING
        VALUE(result) TYPE REF TO zabaputil_cl_util_util_log.

    "! Adds a text as information
    METHODS info
      IMPORTING
        val           TYPE clike
      RETURNING
        VALUE(result) TYPE REF TO zabaputil_cl_util_util_log.

    "! Adds a text as error
    METHODS error
      IMPORTING
        val           TYPE clike
      RETURNING
        VALUE(result) TYPE REF TO zabaputil_cl_util_util_log.

    "! Adds a text as warning
    METHODS warning
      IMPORTING
        val           TYPE clike
      RETURNING
        VALUE(result) TYPE REF TO zabaputil_cl_util_util_log.

    "! Adds a text as success message
    METHODS success
      IMPORTING
        val           TYPE clike
      RETURNING
        VALUE(result) TYPE REF TO zabaputil_cl_util_util_log.

    "! Removes all messages from the log
    METHODS clear
      RETURNING
        VALUE(result) TYPE REF TO zabaputil_cl_util_util_log.

    "! True if the log holds a message of type E, A or X
    METHODS has_error
      RETURNING
        VALUE(result) TYPE abap_bool.

    "! A warning or worse (W, E, A, X).
    METHODS has_warning
      RETURNING
        VALUE(result) TYPE abap_bool.

    "! A message of class id with number no in the log (no compared as a
    "! number: `1` and `001` are the same).
    METHODS has_message
      IMPORTING
        id            TYPE clike
        !no           TYPE clike
      RETURNING
        VALUE(result) TYPE abap_bool.

    "! The messages of the other log appended to this one.
    METHODS merge
      IMPORTING
        !log          TYPE REF TO zabaputil_cl_util_util_log
      RETURNING
        VALUE(result) TYPE REF TO zabaputil_cl_util_util_log.

    "! Number of messages in the log
    METHODS count
      RETURNING
        VALUE(result) TYPE i.

    "! Writes the messages as a new application log - each call one more
    "! log with all messages. with_commit, second_db_connection,
    "! assign_to_job, expiry_date and keep_until_expiry as in
    "! zabaputil_cl_util_util_context=>bal_create. result: the log's handle.
    METHODS bal_save
      IMPORTING
        object               TYPE clike
        subobject            TYPE clike
        id                   TYPE clike
        with_commit          TYPE abap_bool DEFAULT abap_true
        second_db_connection TYPE abap_bool DEFAULT abap_false
        assign_to_job        TYPE abap_bool DEFAULT abap_false
        expiry_date          TYPE d OPTIONAL
        keep_until_expiry    TYPE abap_bool DEFAULT abap_false
      RETURNING
        VALUE(result)        TYPE string.

    "! Adds the messages of an application log (BAL) to the log
    METHODS bal_read
      IMPORTING
        object    TYPE clike
        subobject TYPE clike
        id        TYPE clike.

    "! The log as CSV
    METHODS to_csv
      RETURNING
        VALUE(result) TYPE string.

    " the log as an Excel workbook (conv_get_xlsx_by_itab). An xstring
    " since 2026-11: it was declared as a string while the method always
    " raised "not implemented", so no caller can have used its value
    "! The log as XLSX workbook
    METHODS to_xlsx
      RETURNING
        VALUE(result) TYPE xstring.

    "! The log as message table
    METHODS to_msg
      RETURNING
        VALUE(result) TYPE zabaputil_cl_util_util_context=>ty_t_msg.

    TYPES:
      BEGIN OF ty_s_bapiret,
        type       TYPE c LENGTH 1,
        id         TYPE c LENGTH 20,
        number     TYPE n LENGTH 3,
        message    TYPE c LENGTH 220,
        message_v1 TYPE c LENGTH 50,
        message_v2 TYPE c LENGTH 50,
        message_v3 TYPE c LENGTH 50,
        message_v4 TYPE c LENGTH 50,
      END OF ty_s_bapiret,
      ty_t_bapiret TYPE STANDARD TABLE OF ty_s_bapiret WITH EMPTY KEY.

    "! The messages in the shape of BAPIRET2 (the fields of the same name) -
    "! MOVE-CORRESPONDING to a BAPIRET2 table.
    METHODS to_bapiret
      RETURNING
        VALUE(result) TYPE ty_t_bapiret.

    "! The log as text, one line per message
    METHODS to_string
      RETURNING
        VALUE(result) TYPE string.

  PROTECTED SECTION.
    DATA mt_log TYPE zabaputil_cl_util_util_context=>ty_t_msg.

  PRIVATE SECTION.
ENDCLASS.


CLASS zabaputil_cl_util_util_log IMPLEMENTATION.

  METHOD add.

    DATA(lt_msg) = zabaputil_cl_util_util_context=>msg_get_t( val ).
    INSERT LINES OF lt_msg INTO TABLE mt_log.
    result = me.

  ENDMETHOD.

  METHOD info.

    INSERT VALUE #( type = `I` text = val ) INTO TABLE mt_log.
    result = me.

  ENDMETHOD.

  METHOD error.

    INSERT VALUE #( type = `E` text = val ) INTO TABLE mt_log.
    result = me.

  ENDMETHOD.

  METHOD warning.

    INSERT VALUE #( type = `W` text = val ) INTO TABLE mt_log.
    result = me.

  ENDMETHOD.

  METHOD success.

    INSERT VALUE #( type = `S` text = val ) INTO TABLE mt_log.
    result = me.

  ENDMETHOD.

  METHOD clear.

    CLEAR mt_log.
    result = me.

  ENDMETHOD.

  METHOD has_error.

    " A (abort) and X (exit) are errors as well - a log that holds only
    " an abort message reported "no error"
    result = xsdbool( line_exists( mt_log[ type = `E` ] )
                   OR line_exists( mt_log[ type = `A` ] )
                   OR line_exists( mt_log[ type = `X` ] ) ).

  ENDMETHOD.

  METHOD has_warning.

    result = xsdbool( has_error( ) OR line_exists( mt_log[ type = `W` ] ) ).

  ENDMETHOD.

  METHOD has_message.

    DATA(lv_id) = to_upper( condense( CONV string( id ) ) ).
    DATA(lv_no) = condense( CONV string( no ) ).
    LOOP AT mt_log INTO DATA(ls_msg).
      IF to_upper( ls_msg-id ) <> lv_id.
        CONTINUE.
      ENDIF.
      IF ls_msg-no = lv_no
          OR ( ls_msg-no CO `0123456789` AND lv_no CO `0123456789`
               AND ls_msg-no IS NOT INITIAL AND lv_no IS NOT INITIAL
               AND CONV i( ls_msg-no ) = CONV i( lv_no ) ).
        result = abap_true.
        RETURN.
      ENDIF.
    ENDLOOP.

  ENDMETHOD.

  METHOD merge.

    IF log IS BOUND AND log <> me.
      INSERT LINES OF log->to_msg( ) INTO TABLE mt_log.
    ENDIF.
    result = me.

  ENDMETHOD.

  METHOD to_bapiret.

    LOOP AT mt_log INTO DATA(ls_msg).
      INSERT VALUE #( type       = ls_msg-type
                      id         = ls_msg-id
                      message    = ls_msg-text
                      message_v1 = ls_msg-v1
                      message_v2 = ls_msg-v2
                      message_v3 = ls_msg-v3
                      message_v4 = ls_msg-v4 ) INTO TABLE result ASSIGNING FIELD-SYMBOL(<ls_ret>).
      IF ls_msg-no CO `0123456789` AND ls_msg-no IS NOT INITIAL.
        <ls_ret>-number = ls_msg-no.
      ENDIF.
    ENDLOOP.

  ENDMETHOD.

  METHOD count.

    result = lines( mt_log ).

  ENDMETHOD.

  METHOD bal_read.

    DATA(lt_msg) = zabaputil_cl_util_util_context=>bal_read(
         object    = object
         subobject = subobject
         id        = id ).
    INSERT LINES OF lt_msg INTO TABLE mt_log.

  ENDMETHOD.

  METHOD bal_save.

    result = zabaputil_cl_util_util_context=>bal_create(
        object               = object
        subobject            = subobject
        id                   = id
        t_log                = mt_log
        with_commit          = with_commit
        second_db_connection = second_db_connection
        assign_to_job        = assign_to_job
        expiry_date          = expiry_date
        keep_until_expiry    = keep_until_expiry ).

  ENDMETHOD.

  METHOD to_csv.

    result = zabaputil_cl_util_util_context=>itab_get_csv_by_itab( mt_log ).

  ENDMETHOD.

  METHOD to_xlsx.

    result = zabaputil_cl_util_util_context=>conv_get_xlsx_by_itab( mt_log ).

  ENDMETHOD.

  METHOD to_msg.

    result = mt_log.

  ENDMETHOD.

  METHOD to_string.

    LOOP AT mt_log INTO DATA(ls_msg).
      IF result IS NOT INITIAL.
        result = |{ result }\n|.
      ENDIF.
      result = |{ result }[{ ls_msg-type }] { ls_msg-text }|.
    ENDLOOP.

  ENDMETHOD.

ENDCLASS.
