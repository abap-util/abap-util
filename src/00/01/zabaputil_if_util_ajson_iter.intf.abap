INTERFACE zabaputil_if_util_ajson_iter
  PUBLIC.

  METHODS has_next
    RETURNING
      VALUE(rv_yes) TYPE abap_bool.

  METHODS next
    RETURNING
      VALUE(ri_item) TYPE REF TO zabaputil_if_util_ajson.

ENDINTERFACE.
