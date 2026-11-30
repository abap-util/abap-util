CLASS ltcl_crypt DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.

    " The vectors of the standards; a whole encrypted file was opened out
    " of band with qpdf and pypdf, with the user and the owner password

    METHODS aes_fips_197            FOR TESTING.
    METHODS aes_cbc_padding         FOR TESTING.
    METHODS rc4_vector              FOR TESTING.
    METHODS md5_raw                 FOR TESTING.
    METHODS literal_strings         FOR TESTING.
    METHODS dictionary              FOR TESTING.
    METHODS strings_of_an_object    FOR TESTING.
    METHODS encrypted_document      FOR TESTING.
    METHODS refused                 FOR TESTING.

ENDCLASS.

CLASS ltcl_crypt IMPLEMENTATION.

  METHOD aes_fips_197.
    " FIPS-197, appendix C.1
    cl_abap_unit_assert=>assert_equals(
        exp = CONV xstring( `69C4E0D86A7B0430D8CDB78070B4C55A` )
        act = zabaputil_cl_util_pdf_crypt=>aes_block( key = CONV xstring( `000102030405060708090A0B0C0D0E0F` )
                                                 val = CONV xstring( `00112233445566778899AABBCCDDEEFF` ) ) ).
  ENDMETHOD.

  METHOD aes_cbc_padding.
    " 16 bytes and a block of padding: two blocks; the first is the one of
    " ECB with an IV of zeros
    DATA(lv_cipher) = zabaputil_cl_util_pdf_crypt=>aes_cbc( key = CONV xstring( `000102030405060708090A0B0C0D0E0F` )
                                                       iv  = CONV xstring( `00000000000000000000000000000000` )
                                                       val = CONV xstring( `00112233445566778899AABBCCDDEEFF` ) ).
    cl_abap_unit_assert=>assert_equals( exp = 32 act = xstrlen( lv_cipher ) ).
    DATA(lv_first) = lv_cipher(16).
    cl_abap_unit_assert=>assert_equals( exp = CONV xstring( `69C4E0D86A7B0430D8CDB78070B4C55A` )
                                        act = lv_first ).
    " nothing: one block of padding
    cl_abap_unit_assert=>assert_equals(
        exp = 16
        act = xstrlen( zabaputil_cl_util_pdf_crypt=>aes_cbc( key = CONV xstring( `000102030405060708090A0B0C0D0E0F` )
                                                        iv  = CONV xstring( `00000000000000000000000000000000` )
                                                        val = CONV xstring( `` ) ) ) ).
  ENDMETHOD.

  METHOD rc4_vector.
    " Key / Plaintext
    cl_abap_unit_assert=>assert_equals(
        exp = CONV xstring( `BBF316E8D940AF0AD3` )
        act = zabaputil_cl_util_pdf_crypt=>rc4( key = CONV xstring( `4B6579` )
                                           val = CONV xstring( `506C61696E74657874` ) ) ).
  ENDMETHOD.

  METHOD md5_raw.
    cl_abap_unit_assert=>assert_equals(
        exp = CONV xstring( `900150983CD24FB0D6963F7D28E17F72` )
        act = zabaputil_cl_util_util_context=>hash_calculate_raw( val       = CONV xstring( `616263` )
                                                             algorithm = `MD5` ) ).
  ENDMETHOD.

  METHOD literal_strings.
    " escapes, an octal code, a bracket
    cl_abap_unit_assert=>assert_equals( exp = CONV xstring( `410A28295C0A42` )
                                        act = zabaputil_cl_util_pdf_crypt=>literal_bytes( `A\n\(\)\\\012B` ) ).
  ENDMETHOD.

  METHOD dictionary.
    DATA(lo_crypt) = NEW zabaputil_cl_util_pdf_crypt( owner       = `o`
                                                 permissions = zabaputil_cl_util_pdf_crypt=>cs_permission-print
                                                 id          = `00112233445566778899AABBCCDDEEFF` ).
    DATA(lv_dict) = lo_crypt->dict( ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_dict CS `/Filter /Standard /V 4 /R 4 /Length 128 ` ) ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_dict CS `/CFM /AESV2` ) ).
    " every bit above the twelve set, printing allowed
    cl_abap_unit_assert=>assert_true( xsdbool( lv_dict CS `/P -3900 ` ) ).
    " O and U: 32 bytes each
    cl_abap_unit_assert=>assert_true( xsdbool( lv_dict CP `*/O <++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++> /U <*` ) ).
  ENDMETHOD.

  METHOD strings_of_an_object.
    " both kinds of string become hex strings of an IV and whole blocks
    DATA(lo_crypt) = NEW zabaputil_cl_util_pdf_crypt( owner       = `o`
                                                 permissions = 0
                                                 id          = `00112233445566778899AABBCCDDEEFF` ).
    DATA(lv_text) = lo_crypt->encrypt_strings( num = 7
                                               val = `<< /Title (Hello) /Subject <414243> /N 5 >>` ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_text CP `<< /Title <*> /Subject <*> /N 5 >>` ) ).
    cl_abap_unit_assert=>assert_false( xsdbool( lv_text CS `Hello` ) ).
    cl_abap_unit_assert=>assert_false( xsdbool( lv_text CS `<414243>` ) ).
    " an IV of 16 bytes and one block: 64 hex digits each
    DATA(lt_token) = zabaputil_cl_util_pdf_reader=>tokens( lv_text ).
    DATA(lv_count) = 0.
    LOOP AT lt_token INTO DATA(ls_token) WHERE kind = `H`.
      cl_abap_unit_assert=>assert_equals( exp = 66 act = ls_token-len ).
      lv_count = lv_count + 1.
    ENDLOOP.
    cl_abap_unit_assert=>assert_equals( exp = 2 act = lv_count ).
  ENDMETHOD.

  METHOD encrypted_document.
    DATA lv_hex TYPE string.
    DATA(lo_pdf) = zabaputil_cl_util_pdf=>create( compress = abap_false ).
    lo_pdf->set_info( title = `Hidden title` ).
    DATA(lo_page) = lo_pdf->add_page( ).
    lo_page->set_font( lo_pdf->font( `Helvetica` ) ).
    lo_page->text( x   = 10
                   y   = 10
                   val = `Hidden text` ).
    lo_pdf->set_password( user  = `u`
                          owner = `o` ).
    lv_hex = lo_pdf->render( ).
    " the dictionary is object 1, the trailer points to it; nothing is readable
    cl_abap_unit_assert=>assert_true( xsdbool( lv_hex CS zabaputil_cl_util_pdf_writer=>hex( |1 0 obj\n<< /Filter /Standard| ) ) ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_hex CS zabaputil_cl_util_pdf_writer=>hex( ` /Encrypt 1 0 R >>` ) ) ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_hex CS zabaputil_cl_util_pdf_writer=>hex( `%PDF-1.6` ) ) ).
    cl_abap_unit_assert=>assert_false( xsdbool( lv_hex CS zabaputil_cl_util_pdf_writer=>hex( `Hidden title` ) ) ).
    cl_abap_unit_assert=>assert_false( xsdbool( lv_hex CS lo_pdf->font( `Helvetica` )->encode( `Hidden` ) ) ).
    cl_abap_unit_assert=>assert_false( xsdbool( lv_hex CS zabaputil_cl_util_pdf_writer=>hex( ` Tj ` ) ) ).
  ENDMETHOD.

  METHOD refused.
    " no owner password, PDF/A, a page of another file
    DATA(lo_pdf) = zabaputil_cl_util_pdf=>create( ).
    TRY.
        lo_pdf->set_password( `` ).
        cl_abap_unit_assert=>fail( ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
    lo_pdf->set_pdfa( )->set_password( `o` ).
    TRY.
        lo_pdf->render( ).
        cl_abap_unit_assert=>fail( ).
      CATCH zabaputil_cx_util_util_error INTO DATA(lx).
        cl_abap_unit_assert=>assert_true( xsdbool( lx->get_text( ) CS `PDF/A` ) ).
    ENDTRY.
    " a page whose font has to be copied
    DATA(lo_source) = zabaputil_cl_util_pdf=>create( ).
    lo_source->add_page( )->set_font( lo_source->font( `Helvetica` ) )->text( x   = 10
                                                                            y   = 10
                                                                            val = `x` ).
    lo_pdf = zabaputil_cl_util_pdf=>create( ).
    lo_pdf->add_page( )->background( lo_pdf->import_page( lo_source->render( ) ) ).
    lo_pdf->set_password( `o` ).
    TRY.
        lo_pdf->render( ).
        cl_abap_unit_assert=>fail( ).
      CATCH zabaputil_cx_util_util_error INTO lx.
        cl_abap_unit_assert=>assert_true( xsdbool( lx->get_text( ) CS `another file` ) ).
    ENDTRY.
  ENDMETHOD.

ENDCLASS.
