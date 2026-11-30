"! <p class="shorttext synchronized" lang="en">Serializable RTTI interface</p>
CLASS zabaputil_cl_util_srt_intf DEFINITION
  PUBLIC
  INHERITING FROM zabaputil_cl_util_srt_object
  CREATE PUBLIC.

  PUBLIC SECTION.

    DATA intf_kind LIKE cl_abap_intfdescr=>intf_kind.

    METHODS constructor
      IMPORTING
        !rtti TYPE REF TO cl_abap_intfdescr.
  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.


CLASS zabaputil_cl_util_srt_intf IMPLEMENTATION.
  METHOD constructor.
    super->constructor( rtti ).
    intf_kind = rtti->intf_kind.
  ENDMETHOD.
ENDCLASS.
