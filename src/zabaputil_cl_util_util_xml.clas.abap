CLASS zabaputil_cl_util_util_xml DEFINITION
  PUBLIC FINAL
  CREATE PROTECTED.

  PUBLIC SECTION.

    "! Creates the root node of a new XML document
    CLASS-METHODS factory
      RETURNING
        VALUE(result) TYPE REF TO zabaputil_cl_util_util_xml.

    "! Creates a node; use factory for a document
    METHODS constructor.

    " One node below this one. Its attributes are p, then a = v; an
    " attribute name set twice (in p, by a, or by a later p( )) keeps the
    " last value - XML allows each name once per element. Attributes are
    " written in the order of their names, not in the order they were set,
    " and one with an empty value is left out. The value `X` (abap_true) is
    " written as `true`: the builder targets UI5 XML views, where a flag is
    " a boolean - a literal `X` cannot be written through it
    "! Adds a child element and returns the child
    METHODS __
      IMPORTING
        n             TYPE clike
        ns            TYPE clike                           OPTIONAL
        a             TYPE clike                           OPTIONAL
        v             TYPE clike                           OPTIONAL
        p             TYPE zabaputil_cl_util_util_context=>ty_t_name_value OPTIONAL
      RETURNING
        VALUE(result) TYPE REF TO zabaputil_cl_util_util_xml.

    "! Adds a child element and returns the current node
    METHODS _
      IMPORTING
        n             TYPE clike
        ns            TYPE clike                           OPTIONAL
        a             TYPE clike                           OPTIONAL
        v             TYPE clike                           OPTIONAL
        p             TYPE zabaputil_cl_util_util_context=>ty_t_name_value OPTIONAL
      RETURNING
        VALUE(result) TYPE REF TO zabaputil_cl_util_util_xml.

    "! Adds a child element if the condition is true and returns the current node
    METHODS _if
      IMPORTING
        when          TYPE abap_bool
        n             TYPE clike
        ns            TYPE clike                           OPTIONAL
        a             TYPE clike                           OPTIONAL
        v             TYPE clike                           OPTIONAL
        p             TYPE zabaputil_cl_util_util_context=>ty_t_name_value OPTIONAL
      RETURNING
        VALUE(result) TYPE REF TO zabaputil_cl_util_util_xml.

    "! Adds a child element if the condition is true and returns the child, else the current node
    METHODS __if
      IMPORTING
        when          TYPE abap_bool
        n             TYPE clike
        ns            TYPE clike                           OPTIONAL
        a             TYPE clike                           OPTIONAL
        v             TYPE clike                           OPTIONAL
        p             TYPE zabaputil_cl_util_util_context=>ty_t_name_value OPTIONAL
      RETURNING
        VALUE(result) TYPE REF TO zabaputil_cl_util_util_xml.

    "! Sets an attribute of the current node
    METHODS p
      IMPORTING
        n             TYPE clike
        v             TYPE clike
      RETURNING
        VALUE(result) TYPE REF TO zabaputil_cl_util_util_xml.

    "! Returns the parent node, or the ancestor with the name given
    METHODS n
      IMPORTING
        name          TYPE clike OPTIONAL
      RETURNING
        VALUE(result) TYPE REF TO zabaputil_cl_util_util_xml.

    "! Returns the node that was added last
    METHODS n_prev
      RETURNING
        VALUE(result) TYPE REF TO zabaputil_cl_util_util_xml.

    "! Returns the root node
    METHODS n_root
      RETURNING
        VALUE(result) TYPE REF TO zabaputil_cl_util_util_xml.

    "! Renders the node, or the whole document, as XML text
    METHODS stringify
      IMPORTING
        from_root     TYPE abap_bool DEFAULT abap_true
        indent        TYPE abap_bool DEFAULT abap_false
      RETURNING
        VALUE(result) TYPE string.

  PROTECTED SECTION.

    DATA mv_name   TYPE string.
    DATA mv_ns     TYPE string.
    DATA mt_prop   TYPE SORTED TABLE OF zabaputil_cl_util_util_context=>ty_s_name_value WITH NON-UNIQUE KEY n.

    DATA mo_root   TYPE REF TO zabaputil_cl_util_util_xml.
    DATA mo_previous TYPE REF TO zabaputil_cl_util_util_xml.
    DATA mo_parent TYPE REF TO zabaputil_cl_util_util_xml.
    DATA mt_child  TYPE STANDARD TABLE OF REF TO zabaputil_cl_util_util_xml WITH EMPTY KEY.

    METHODS xml_get_parts
      CHANGING
        ct_parts TYPE string_table.

    METHODS xml_get_parts_indent
      IMPORTING
        iv_depth TYPE i DEFAULT 0
      CHANGING
        ct_parts TYPE string_table.

  PRIVATE SECTION.

    " sets an attribute: a name that is there already gets the new value
    " instead of a second entry - two of them made the element invalid XML,
    " and the XMLView parser refused the whole view
    METHODS prop_set
      IMPORTING
        n TYPE clike
        v TYPE clike.

ENDCLASS.


CLASS zabaputil_cl_util_util_xml IMPLEMENTATION.

  METHOD constructor.

  ENDMETHOD.

  METHOD factory.

    result = NEW #( ).

    result->mo_root   = result.
    result->mo_parent = result.

  ENDMETHOD.

  METHOD __.

    DATA(lo_child) = NEW zabaputil_cl_util_util_xml( ).
    lo_child->mv_name   = n.
    lo_child->mv_ns     = ns.
    LOOP AT p REFERENCE INTO DATA(lr_prop).
      lo_child->prop_set( n = lr_prop->n
                          v = lr_prop->v ).
    ENDLOOP.
    IF a IS NOT INITIAL.
      lo_child->prop_set( n = a
                          v = v ).
    ENDIF.
    lo_child->mo_parent = me.
    lo_child->mo_root   = mo_root.
    INSERT lo_child INTO TABLE mt_child.

    mo_root->mo_previous = lo_child.
    result = lo_child.

  ENDMETHOD.

  METHOD _.

    result = me.
    __( n  = n
        ns = ns
        a  = a
        v  = v
        p  = p ).

  ENDMETHOD.

  METHOD _if.

    IF when = abap_true.
      __( n  = n
          ns = ns
          a  = a
          v  = v
          p  = p ).
    ENDIF.
    result = me.

  ENDMETHOD.

  METHOD __if.

    IF when = abap_true.
      result = __( n  = n
                   ns = ns
                   a  = a
                   v  = v
                   p  = p ).
    ELSE.
      result = me.
    ENDIF.

  ENDMETHOD.

  METHOD p.

    prop_set( n = n
              v = v ).
    result = me.

  ENDMETHOD.

  METHOD prop_set.

    " typed like the key component, so the DELETE uses the sorted key
    DATA(lv_n) = CONV string( n ).

    DELETE mt_prop WHERE n = lv_n.
    INSERT VALUE #( n = lv_n
                    v = v ) INTO TABLE mt_prop.

  ENDMETHOD.

  METHOD n.

    IF name IS INITIAL.
      result = mo_parent.
      RETURN.
    ENDIF.

    IF mo_parent->mv_name = name.
      result = mo_parent.
    ELSEIF me = mo_root.
      result = me.
    ELSE.
      result = mo_parent->n( name ).
    ENDIF.

  ENDMETHOD.

  METHOD n_prev.

    result = mo_root->mo_previous.

  ENDMETHOD.

  METHOD n_root.

    result = mo_root.

  ENDMETHOD.

  METHOD stringify.

    DATA lt_parts TYPE string_table.
    IF indent = abap_true.
      IF from_root = abap_true.
        mo_root->xml_get_parts_indent( CHANGING ct_parts = lt_parts ).
      ELSE.
        xml_get_parts_indent( CHANGING ct_parts = lt_parts ).
      ENDIF.
      result = concat_lines_of( table = lt_parts sep = |\n| ).
    ELSE.
      IF from_root = abap_true.
        mo_root->xml_get_parts( CHANGING ct_parts = lt_parts ).
      ELSE.
        xml_get_parts( CHANGING ct_parts = lt_parts ).
      ENDIF.
      result = concat_lines_of( lt_parts ).
    ENDIF.

  ENDMETHOD.

  METHOD xml_get_parts.

    IF mv_name IS INITIAL.
      LOOP AT mt_child INTO DATA(lr_root).
        CAST zabaputil_cl_util_util_xml( lr_root )->xml_get_parts( CHANGING ct_parts = ct_parts ).
      ENDLOOP.
      RETURN.
    ENDIF.

    DATA(lv_tmp2) = COND #( WHEN mv_ns <> `` THEN |{ mv_ns }:| ).
    DATA(lv_tmp3) = REDUCE string( INIT val = `` FOR row IN mt_prop WHERE ( v <> `` ) "#EC CI_SORTSEQ
                          NEXT val = |{ val } { row-n }="{ escape( val    = COND string( WHEN row-v = abap_true
                                                                                         THEN `true`
                                                                                         ELSE row-v )
                                                                   format = zabaputil_cl_util_util_context=>cv_format_e_xml_attr ) }"| ).

    IF mt_child IS INITIAL.
      INSERT | <{ lv_tmp2 }{ mv_name }{ lv_tmp3 }/>| INTO TABLE ct_parts.
      RETURN.
    ENDIF.

    INSERT | <{ lv_tmp2 }{ mv_name }{ lv_tmp3 }>| INTO TABLE ct_parts.

    LOOP AT mt_child INTO DATA(lr_child).
      CAST zabaputil_cl_util_util_xml( lr_child )->xml_get_parts( CHANGING ct_parts = ct_parts ).
    ENDLOOP.

    INSERT |</{ lv_tmp2 }{ mv_name }>| INTO TABLE ct_parts.

  ENDMETHOD.

  METHOD xml_get_parts_indent.

    IF mv_name IS INITIAL.
      LOOP AT mt_child INTO DATA(lr_root).
        CAST zabaputil_cl_util_util_xml( lr_root )->xml_get_parts_indent( EXPORTING iv_depth = iv_depth
                                                                  CHANGING ct_parts = ct_parts ).
      ENDLOOP.
      RETURN.
    ENDIF.

    DATA(lv_pad)  = repeat( val = ` ` occ = iv_depth * 2 ).
    DATA(lv_ns)   = COND #( WHEN mv_ns <> `` THEN |{ mv_ns }:| ).
    DATA(lv_attr) = REDUCE string( INIT val = `` FOR row IN mt_prop WHERE ( v <> `` ) "#EC CI_SORTSEQ
                          NEXT val = |{ val } { row-n }="{ escape( val    = COND string( WHEN row-v = abap_true
                                                                                         THEN `true`
                                                                                         ELSE row-v )
                                                                   format = zabaputil_cl_util_util_context=>cv_format_e_xml_attr ) }"| ).

    IF mt_child IS INITIAL.
      INSERT |{ lv_pad }<{ lv_ns }{ mv_name }{ lv_attr }/>| INTO TABLE ct_parts.
      RETURN.
    ENDIF.

    INSERT |{ lv_pad }<{ lv_ns }{ mv_name }{ lv_attr }>| INTO TABLE ct_parts.

    LOOP AT mt_child INTO DATA(lr_child).
      CAST zabaputil_cl_util_util_xml( lr_child )->xml_get_parts_indent( EXPORTING iv_depth = iv_depth + 1
                                                                 CHANGING ct_parts = ct_parts ).
    ENDLOOP.

    INSERT |{ lv_pad }</{ lv_ns }{ mv_name }>| INTO TABLE ct_parts.

  ENDMETHOD.

ENDCLASS.
