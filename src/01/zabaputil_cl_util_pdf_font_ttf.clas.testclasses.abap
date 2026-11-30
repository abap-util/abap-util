CLASS ltcl_font_ttf DEFINITION FINAL
  FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.

  PRIVATE SECTION.

    METHODS name_from_table         FOR TESTING.
    METHODS glyph_format_4          FOR TESTING.
    METHODS glyph_format_12         FOR TESTING.
    METHODS encode_glyphs           FOR TESTING.
    METHODS encode_missing          FOR TESTING.
    METHODS width_of_text           FOR TESTING.
    METHODS ascent_descent          FOR TESTING.
    METHODS write_objects           FOR TESTING.
    METHODS write_used_glyphs_only  FOR TESTING.
    METHODS write_astral            FOR TESTING.
    METHODS subset_used_glyphs      FOR TESTING.
    METHODS subset_name_and_file    FOR TESTING.
    METHODS fallback_of_std_font    FOR TESTING.
    METHODS missing_characters      FOR TESTING.
    METHODS pdfa_document           FOR TESTING.
    METHODS pdfa_refused            FOR TESTING.
    METHODS not_a_font              FOR TESTING.
    METHODS postscript_outlines     FOR TESTING.
    METHODS collection              FOR TESTING.
    METHODS collection_font         FOR TESTING.
    METHODS truncated               FOR TESTING.

    " two fonts built by hand for this test, 1000 units per em, ascender
    " 800, descender -200: the missing glyph (500 wide), A (600), B (700)
    " - the second one with U+1F600 (800) and a format 12 character map
    METHODS font_format_4
      RETURNING
        VALUE(result) TYPE xstring.
    METHODS font_format_12
      RETURNING
        VALUE(result) TYPE xstring.

    METHODS font
      IMPORTING
        content       TYPE xstring
        subset        TYPE abap_bool DEFAULT abap_false
      RETURNING
        VALUE(result) TYPE REF TO zabaputil_if_util_pdf_font.

    METHODS rendered
      IMPORTING
        font          TYPE REF TO zabaputil_if_util_pdf_font
      RETURNING
        VALUE(result) TYPE string.

    METHODS num
      IMPORTING
        val           TYPE f
      RETURNING
        VALUE(result) TYPE string.

ENDCLASS.

CLASS ltcl_font_ttf IMPLEMENTATION.

  METHOD font_format_4.

    DATA lv_hex TYPE string.

    lv_hex = `00010000000A0080000300204F532F32652660B7000000AC00000060636D6170000C00740000010C0000002C676C79660A09` &&
             `0940000001380000004468656164620C43A10000017C00000036686865610610028E000001B400000024686D747807080096` &&
             `000001D80000000C6C6F636100110022000001E4000000086D61787000050005000001EC000000206E616D65062715D20000` &&
             `020C0000006E706F7374FF9F00320000027C0000002000020258019000050000028A02BC0000008C028A02BC000001E00032` &&
             `00FA00000000000000000000000000000001000000000000000000000000544553540040004100420320FF38005A032000C8` &&
             `000000010000000001F402BC00000020000100000001000300010000000C00040020000000040002000000020042FFFF0000` &&
             `0041FFFFFFC0000100000000000100320000022602BC00030000010101010032000001F40000000002BC0000FD4400010032` &&
             `0000028A02BC00030000010101010032000002580000000002BC0000FD440001000000010000DD210C395F0F3CF5000B03E8` &&
             `000000000000000000000000000000000032000002BC02BC000000080002000000000000000100000320FF38000003200032` &&
             `003202BC00010000000000000000000000000000000301F400320258003202BC003200000000001100220001000000030004` &&
             `0001000000000001000000000000000000000000000000000000000400360003000104090001000800000003000104090002` &&
             `000E000800030001040900040012001600030001040900060010002800540065007300740052006500670075006C00610072` &&
             `005400650073007400200046006F006E007400540065007300740046006F006E007400000003000000000000FF9C00320000` &&
             `000000000000000000000000000000000000`.
    result = lv_hex.

  ENDMETHOD.

  METHOD font_format_12.

    DATA lv_hex TYPE string.

    lv_hex = `00010000000A0080000300204F532F32652660B7000000AC00000060636D6170001EED6C0000010C0000005C676C79660DC7` &&
             `1084000001680000006668656164620C43A1000001D000000036686865610610028F0000020800000024686D74780A2800C8` &&
             `0000022C000000106C6F6361004400220000023C0000000A6D6178700006000500000248000000206E616D65062715D20000` &&
             `02680000006E706F7374FF9F0032000002D80000002000020258019000050000028A02BC0000008C028A02BC000001E00032` &&
             `00FA00000000000000000000000000000001000000000000000000000000544553540040004100420320FF38005A032000C8` &&
             `000000010000000001F402BC0000002000010000000200030001000000140003000A00000034000400200000000400020000` &&
             `00020042FFFF00000041FFFFFFC0000100000000000C00000000002800000000000000020000004100000042000000010001` &&
             `F6000001F60000000003000100320000022602BC00030000010101010032000001F40000000002BC0000FD44000100320000` &&
             `028A02BC00030000010101010032000002580000000002BC0000FD4400010064006402BC0258000300000101010100640000` &&
             `02580000006401F40000FE0C00000001000000010000CED7206B5F0F3CF5000B03E800000000000000000000000000000000` &&
             `0032000002BC02BC000000080002000000000000000100000320FF38000003200032003202BC000100000000000000000000` &&
             `00000000000401F400320258003202BC00320320003200000000001100220033000000010000000400040001000000000001` &&
             `000000000000000000000000000000000000000400360003000104090001000800000003000104090002000E000800030001` &&
             `040900040012001600030001040900060010002800540065007300740052006500670075006C006100720054006500730074` &&
             `00200046006F006E007400540065007300740046006F006E007400000003000000000000FF9C003200000000000000000000` &&
             `00000000000000000000`.
    result = lv_hex.

  ENDMETHOD.

  METHOD font.
    result = NEW zabaputil_cl_util_pdf_font_ttf( content  = content
                                            resource = `F1`
                                            subset   = subset ).
  ENDMETHOD.

  METHOD rendered.
    " the file with the objects of the font, not deflated, in hex
    DATA(lo_writer) = NEW zabaputil_cl_util_pdf_writer( abap_false ).
    result = lo_writer->render( font->write( lo_writer ) ).
  ENDMETHOD.

  METHOD num.
    result = zabaputil_cl_util_pdf_writer=>num( val ).
  ENDMETHOD.

  METHOD name_from_table.
    DATA(lo_font) = NEW zabaputil_cl_util_pdf_font_ttf( content  = font_format_4( )
                                                   resource = `F3` ).
    cl_abap_unit_assert=>assert_equals( exp = `TestFont` act = lo_font->name( ) ).
    cl_abap_unit_assert=>assert_equals( exp = `F3` act = lo_font->zabaputil_if_util_pdf_font~resource( ) ).
  ENDMETHOD.

  METHOD glyph_format_4.
    DATA(lo_font) = NEW zabaputil_cl_util_pdf_font_ttf( content  = font_format_4( )
                                                   resource = `F1` ).
    cl_abap_unit_assert=>assert_equals( exp = 1 act = lo_font->glyph( 65 ) ).
    cl_abap_unit_assert=>assert_equals( exp = 2 act = lo_font->glyph( 66 ) ).
    cl_abap_unit_assert=>assert_equals( exp = 0 act = lo_font->glyph( 64 ) ).
    cl_abap_unit_assert=>assert_equals( exp = 0 act = lo_font->glyph( 67 ) ).
    cl_abap_unit_assert=>assert_equals( exp = 0 act = lo_font->glyph( 8364 ) ).
    " outside the Basic Multilingual Plane a format 4 map has nothing
    cl_abap_unit_assert=>assert_equals( exp = 0 act = lo_font->glyph( 128512 ) ).
  ENDMETHOD.

  METHOD glyph_format_12.
    DATA(lo_font) = NEW zabaputil_cl_util_pdf_font_ttf( content  = font_format_12( )
                                                   resource = `F1` ).
    cl_abap_unit_assert=>assert_equals( exp = 1 act = lo_font->glyph( 65 ) ).
    cl_abap_unit_assert=>assert_equals( exp = 2 act = lo_font->glyph( 66 ) ).
    cl_abap_unit_assert=>assert_equals( exp = 3 act = lo_font->glyph( 128512 ) ).
    cl_abap_unit_assert=>assert_equals( exp = 0 act = lo_font->glyph( 67 ) ).
    cl_abap_unit_assert=>assert_equals( exp = 0 act = lo_font->glyph( 128513 ) ).
    cl_abap_unit_assert=>assert_equals( exp = 0 act = lo_font->glyph( 32 ) ).
  ENDMETHOD.

  METHOD encode_glyphs.
    cl_abap_unit_assert=>assert_equals( exp = `<000100020001>` act = font( font_format_4( ) )->encode( `ABA` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `<>` act = font( font_format_4( ) )->encode( `` ) ).
  ENDMETHOD.

  METHOD encode_missing.
    " a character the font does not have is the missing glyph, number 0
    cl_abap_unit_assert=>assert_equals( exp = `<000100000002>` act = font( font_format_4( ) )->encode( `AxB` ) ).
  ENDMETHOD.

  METHOD width_of_text.
    " A 600 + B 700, and 500 for the missing glyph
    cl_abap_unit_assert=>assert_equals( exp = `13`
                                        act = num( font( font_format_4( ) )->width( val  = `AB`
                                                                                    size = 10 ) ) ).
    cl_abap_unit_assert=>assert_equals( exp = `11`
                                        act = num( font( font_format_4( ) )->width( val  = `Ax`
                                                                                    size = 10 ) ) ).
    DATA(lv_text) = zabaputil_cl_util_util_context=>conv_get_string_by_xstring( CONV xstring( `F09F9880` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `8`
                                        act = num( font( font_format_12( ) )->width( val  = lv_text
                                                                                     size = 10 ) ) ).
  ENDMETHOD.

  METHOD ascent_descent.
    cl_abap_unit_assert=>assert_equals( exp = `8` act = num( font( font_format_4( ) )->ascent( 10 ) ) ).
    cl_abap_unit_assert=>assert_equals( exp = `2` act = num( font( font_format_4( ) )->descent( 10 ) ) ).
  ENDMETHOD.

  METHOD write_objects.
    DATA(lo_font) = font( font_format_4( ) ).
    lo_font->encode( `AB` ).
    DATA(lv_hex) = rendered( lo_font ).

    " the file, its descriptor, the font of the glyphs, the map back to
    " Unicode and the composite font - the last one is the font dictionary
    DATA(lv_expect) = zabaputil_cl_util_pdf_writer=>hex( |1 0 obj\n<< /Length1 668 /Length 668 >>\nstream\n| ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_hex CS lv_expect ) ).
    lv_expect = zabaputil_cl_util_pdf_writer=>hex(
        `<< /Type /FontDescriptor /FontName /TestFont /Flags 4 /FontBBox [50 0 700 700] ` &&
        `/ItalicAngle 0 /Ascent 800 /Descent -200 /CapHeight 700 /StemV 80 /FontFile2 1 0 R >>` ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_hex CS lv_expect ) ).
    lv_expect = zabaputil_cl_util_pdf_writer=>hex(
        `/FontDescriptor 2 0 R /DW 1000 /W [ 1 [600] 2 [700] ] /CIDToGIDMap /Identity >>` ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_hex CS lv_expect ) ).
    lv_expect = zabaputil_cl_util_pdf_writer=>hex( |2 beginbfchar\n<0001> <0041>\n<0002> <0042>\nendbfchar\n| ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_hex CS lv_expect ) ).
    lv_expect = zabaputil_cl_util_pdf_writer=>hex(
        |5 0 obj\n<< /Type /Font /Subtype /Type0 /BaseFont /TestFont /Encoding /Identity-H | &&
        |/DescendantFonts [3 0 R] /ToUnicode 4 0 R >>| ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_hex CS lv_expect ) ).
    " the font file itself is in the PDF, byte for byte
    DATA lv_file TYPE string.
    lv_file = font_format_4( ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_hex CS lv_file ) ).
  ENDMETHOD.

  METHOD write_used_glyphs_only.
    " B twice, a missing character and no A: one width for B, one for
    " the missing glyph - and the missing glyph maps to no character
    DATA(lo_font) = font( font_format_4( ) ).
    lo_font->encode( `BxB` ).
    DATA(lv_hex) = rendered( lo_font ).
    DATA(lv_expect) = zabaputil_cl_util_pdf_writer=>hex( `/W [ 0 [500] 2 [700] ]` ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_hex CS lv_expect ) ).
    lv_expect = zabaputil_cl_util_pdf_writer=>hex( |1 beginbfchar\n<0002> <0042>\nendbfchar\n| ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_hex CS lv_expect ) ).
  ENDMETHOD.

  METHOD write_astral.
    DATA(lv_text) = zabaputil_cl_util_util_context=>conv_get_string_by_xstring( CONV xstring( `F09F9880` ) ).
    DATA(lo_font) = font( font_format_12( ) ).
    cl_abap_unit_assert=>assert_equals( exp = `<0003>` act = lo_font->encode( lv_text ) ).
    DATA(lv_hex) = rendered( lo_font ).
    DATA(lv_expect) = zabaputil_cl_util_pdf_writer=>hex( |<0003> <D83DDE00>\n| ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_hex CS lv_expect ) ).
    lv_expect = zabaputil_cl_util_pdf_writer=>hex( `/W [ 3 [800] ]` ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_hex CS lv_expect ) ).
  ENDMETHOD.

  METHOD subset_used_glyphs.
    " A only: the missing glyph and A are kept, B is empty - and the file
    " is a font that reads as the original did
    DATA lo_ttf TYPE REF TO zabaputil_cl_util_pdf_font_ttf.
    lo_ttf ?= font( content = font_format_4( )
                    subset  = abap_true ).
    lo_ttf->zabaputil_if_util_pdf_font~encode( `A` ).
    DATA(lv_file) = lo_ttf->file( ).
    cl_abap_unit_assert=>assert_true( xsdbool( xstrlen( lv_file ) < xstrlen( font_format_4( ) ) ) ).

    DATA(lo_again) = NEW zabaputil_cl_util_pdf_font_ttf( content  = lv_file
                                                    resource = `F2` ).
    cl_abap_unit_assert=>assert_equals( exp = `TestFont` act = lo_again->name( ) ).
    cl_abap_unit_assert=>assert_equals( exp = 1 act = lo_again->glyph( 65 ) ).
    cl_abap_unit_assert=>assert_equals( exp = 2 act = lo_again->glyph( 66 ) ).
    cl_abap_unit_assert=>assert_equals( exp = `6`
                                        act = num( lo_again->zabaputil_if_util_pdf_font~width( val  = `A`
                                                                                          size = 10 ) ) ).
    " B has its glyph number still, but nothing to draw: its subset is
    " the one of A without B
    lo_ttf ?= font( content = font_format_4( )
                    subset  = abap_true ).
    lo_ttf->zabaputil_if_util_pdf_font~encode( `AB` ).
    cl_abap_unit_assert=>assert_true( xsdbool( xstrlen( lo_ttf->file( ) ) > xstrlen( lv_file ) ) ).
    " the 4-byte aligned tables: the file is a multiple of four
    cl_abap_unit_assert=>assert_equals( exp = 0 act = xstrlen( lv_file ) MOD 4 ).
  ENDMETHOD.

  METHOD subset_name_and_file.
    " a subset has a name of its own: six capitals, a plus, the name
    DATA(lo_font) = font( content = font_format_4( )
                          subset  = abap_true ).
    lo_font->encode( `A` ).
    DATA(lv_hex) = rendered( lo_font ).
    cl_abap_unit_assert=>assert_true(
        xsdbool( lv_hex CS zabaputil_cl_util_pdf_writer=>hex( `+TestFont /Encoding /Identity-H` ) ) ).
    cl_abap_unit_assert=>assert_false(
        xsdbool( lv_hex CS zabaputil_cl_util_pdf_writer=>hex( `/BaseFont /TestFont` ) ) ).
    " without subsetting the file is embedded as it is
    DATA lo_ttf TYPE REF TO zabaputil_cl_util_pdf_font_ttf.
    lo_ttf ?= font( font_format_4( ) ).
    cl_abap_unit_assert=>assert_equals( exp = font_format_4( ) act = lo_ttf->file( ) ).
  ENDMETHOD.

  METHOD fallback_of_std_font.
    " Helvetica has no U+1F600: it is written in the embedded font, between
    " the pieces Helvetica writes
    DATA(lv_smiley) = zabaputil_cl_util_util_context=>conv_get_string_by_xstring( CONV xstring( `F09F9880` ) ).
    DATA(lo_pdf) = zabaputil_cl_util_pdf=>create( ).
    DATA(lo_ttf) = lo_pdf->font_ttf( font_format_12( ) ).
    DATA(lo_helvetica) = lo_pdf->font( `Helvetica` ).
    lo_pdf->set_fallback_font( lo_ttf ).
    DATA(lo_page) = lo_pdf->add_page( ).
    lo_page->set_font( font = lo_helvetica
                       size = 10 ).
    lo_page->text( x   = 100
                   y   = 100
                   val = |A{ lv_smiley }B| ).
    DATA(lv_content) = lo_page->content( ).
    cl_abap_unit_assert=>assert_equals( exp = 3 act = count( val = lv_content sub = `BT ` ) ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_content CS `BT /F2 10 Tf 100 741.89 Td <41> Tj ET` ) ).
    " A is 6.67 wide in Helvetica, the smiley 8 in the test font
    cl_abap_unit_assert=>assert_true( xsdbool( lv_content CS `BT /F1 10 Tf 106.67 741.89 Td <0003> Tj ET` ) ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_content CS `BT /F2 10 Tf 114.67 741.89 Td <42> Tj ET` ) ).
    cl_abap_unit_assert=>assert_equals( exp = `21.34`
                                        act = num( lo_helvetica->width( val  = |A{ lv_smiley }B|
                                                                        size = 10 ) ) ).
    cl_abap_unit_assert=>assert_initial( lo_pdf->missing_chars( ) ).
  ENDMETHOD.

  METHOD missing_characters.
    " a question mark of a standard font, the missing glyph of an
    " embedded one - each character once
    DATA(lv_omega) = zabaputil_cl_util_util_context=>conv_get_string_by_xstring( CONV xstring( `CEA9` ) ).
    DATA(lo_pdf) = zabaputil_cl_util_pdf=>create( ).
    DATA(lo_page) = lo_pdf->add_page( ).
    lo_page->set_font( lo_pdf->font( `Helvetica` ) ).
    lo_page->text( x   = 10
                   y   = 10
                   val = |{ lv_omega }€{ lv_omega }| ).
    lo_page->set_font( lo_pdf->font_ttf( font_format_4( ) ) ).
    lo_page->text( x   = 10
                   y   = 20
                   val = `AZ` ).
    cl_abap_unit_assert=>assert_equals( exp = VALUE string_table( ( lv_omega ) ( `Z` ) )
                                        act = lo_pdf->missing_chars( ) ).
    cl_abap_unit_assert=>assert_equals( exp = lv_omega
                                        act = zabaputil_cl_util_pdf_font_std=>char( 937 ) ).
  ENDMETHOD.

  METHOD pdfa_document.
    DATA lv_hex TYPE string.
    DATA(lo_pdf) = zabaputil_cl_util_pdf=>create( compress = abap_false ).
    lo_pdf->set_pdfa( )->set_info( title = `T & C` ).
    DATA(lo_page) = lo_pdf->add_page( ).
    lo_page->set_font( lo_pdf->font_ttf( font_format_4( ) ) ).
    lo_page->text( x   = 10
                   y   = 10
                   val = `AB` ).
    lo_page->link( x   = 10
                   y   = 10
                   w   = 10
                   h   = 10
                   url = `https://example.com` ).
    lv_hex = lo_pdf->render( ).
    " PDF 1.7, an identifier, metadata and an output intent with its profile
    cl_abap_unit_assert=>assert_equals( exp = zabaputil_cl_util_pdf_writer=>hex( `%PDF-1.7` )
                                        act = substring( val = lv_hex
                                                         len = 16 ) ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_hex CS zabaputil_cl_util_pdf_writer=>hex( ` /ID [<` ) ) ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_hex CS zabaputil_cl_util_pdf_writer=>hex( `/Type /Metadata /Subtype /XML` ) ) ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_hex CS zabaputil_cl_util_pdf_writer=>hex(
        `<< /Type /OutputIntent /S /GTS_PDFA1 /OutputConditionIdentifier (sRGB IEC61966-2.1)` ) ) ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_hex CS zabaputil_cl_util_pdf_writer=>hex(
        `<pdfaid:part>3</pdfaid:part><pdfaid:conformance>B</pdfaid:conformance>` ) ) ).
    " the title in the metadata as in the info dictionary, escaped
    cl_abap_unit_assert=>assert_true( xsdbool( lv_hex CS zabaputil_cl_util_pdf_writer=>hex(
        `<rdf:li xml:lang="x-default">T &amp; C</rdf:li>` ) ) ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_hex CS zabaputil_cl_util_pdf_writer=>hex( `<pdf:Producer>abap-util</pdf:Producer>` ) ) ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_hex CS zabaputil_cl_util_pdf_writer=>hex( ` /CreationDate (D:` ) ) ).
    " a link is printed
    cl_abap_unit_assert=>assert_true( xsdbool( lv_hex CS zabaputil_cl_util_pdf_writer=>hex( `/Subtype /Link /F 4 ` ) ) ).
  ENDMETHOD.

  METHOD pdfa_refused.
    " a standard font is not embedded
    DATA(lo_pdf) = zabaputil_cl_util_pdf=>create( ).
    lo_pdf->set_pdfa( ).
    lo_pdf->add_page( )->set_font( lo_pdf->font( `Helvetica` ) ).
    TRY.
        lo_pdf->render( ).
        cl_abap_unit_assert=>fail( ).
      CATCH zabaputil_cx_util_util_error INTO DATA(lx).
        cl_abap_unit_assert=>assert_true( xsdbool( lx->get_text( ) CS `Helvetica` ) ).
    ENDTRY.
    " the missing glyph is not shown
    lo_pdf = zabaputil_cl_util_pdf=>create( ).
    lo_pdf->set_pdfa( ).
    DATA(lo_page) = lo_pdf->add_page( ).
    lo_page->set_font( lo_pdf->font_ttf( font_format_4( ) ) ).
    lo_page->text( x   = 10
                   y   = 10
                   val = `AZ` ).
    TRY.
        lo_pdf->render( ).
        cl_abap_unit_assert=>fail( ).
      CATCH zabaputil_cx_util_util_error INTO lx.
        cl_abap_unit_assert=>assert_true( xsdbool( lx->get_text( ) CS `no glyph for Z` ) ).
    ENDTRY.
    " a PDF/A form needs a font to embed
    DATA(ls_form) = zabaputil_cl_util_pdf_form=>new_form( ).
    ls_form-pdfa = abap_true.
    TRY.
        zabaputil_cl_util_pdf_form=>build( ls_form ).
        cl_abap_unit_assert=>fail( ).
      CATCH zabaputil_cx_util_util_error INTO lx.
        cl_abap_unit_assert=>assert_true( xsdbool( lx->get_text( ) CS `fallback_font` ) ).
    ENDTRY.
    " with it, no standard font is asked for
    ls_form-fallback_font = font_format_4( ).
    ls_form-t_element = VALUE #( ( type = zabaputil_cl_util_pdf_form=>cs_type-text text = `AB` ) ).
    DATA lv_hex TYPE string.
    lv_hex = zabaputil_cl_util_pdf_form=>render( ls_form ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_hex CS zabaputil_cl_util_pdf_writer=>hex( `pdfaid:part` ) ) ).
  ENDMETHOD.

  METHOD not_a_font.
    TRY.
        font( CONV xstring( `255044462D312E340A25E2E3CFD30A00` ) ).
        cl_abap_unit_assert=>fail( ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
    TRY.
        font( CONV xstring( `0001` ) ).
        cl_abap_unit_assert=>fail( ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
  ENDMETHOD.

  METHOD postscript_outlines.
    " OTTO: an OpenType font with CFF outlines - here the test font under
    " that name. It is embedded whole, as an OpenType font program
    DATA lv_hex TYPE string.
    lv_hex = font_format_4( ).
    lv_hex = `4F54544F` && substring( val = lv_hex
                                      off = 8 ).
    DATA lv_otf TYPE xstring.
    lv_otf = lv_hex.
    DATA lo_ttf TYPE REF TO zabaputil_cl_util_pdf_font_ttf.
    lo_ttf ?= font( content = lv_otf
                    subset  = abap_true ).
    lo_ttf->zabaputil_if_util_pdf_font~encode( `A` ).
    cl_abap_unit_assert=>assert_equals( exp = lv_otf act = lo_ttf->file( ) ).
    DATA(lv_rendered) = rendered( lo_ttf ).
    cl_abap_unit_assert=>assert_true(
        xsdbool( lv_rendered CS zabaputil_cl_util_pdf_writer=>hex( `<< /Subtype /OpenType /Length` ) ) ).
    cl_abap_unit_assert=>assert_true(
        xsdbool( lv_rendered CS zabaputil_cl_util_pdf_writer=>hex( `/StemV 80 /FontFile3 1 0 R >>` ) ) ).
    cl_abap_unit_assert=>assert_true(
        xsdbool( lv_rendered CS zabaputil_cl_util_pdf_writer=>hex( `/Subtype /CIDFontType0 /BaseFont /TestFont ` ) ) ).
    cl_abap_unit_assert=>assert_false(
        xsdbool( lv_rendered CS zabaputil_cl_util_pdf_writer=>hex( `CIDToGIDMap` ) ) ).
  ENDMETHOD.

  METHOD collection_font.
    " a collection of one font: the header, then the font, every table
    " offset 16 bytes further
    DATA lv_font TYPE string.
    DATA lv_x4   TYPE x LENGTH 4.
    DATA lv_off  TYPE i.
    DATA lv_value TYPE i.
    lv_font = font_format_4( ).
    DATA(lv_tables) = 10.
    DO lv_tables TIMES.
      lv_off = ( 12 + ( sy-index - 1 ) * 16 + 8 ) * 2.
      lv_x4 = substring( val = lv_font
                         off = lv_off
                         len = 8 ).
      lv_value = lv_x4.
      lv_value = lv_value + 16.
      lv_x4 = lv_value.
      lv_font = substring( val = lv_font
                           len = lv_off ) && lv_x4 && substring( val = lv_font
                                                                 off = lv_off + 8 ).
    ENDDO.
    DATA lv_ttc TYPE xstring.
    lv_ttc = `7474636600010000` && `00000001` && `00000010` && lv_font.

    DATA lo_ttf TYPE REF TO zabaputil_cl_util_pdf_font_ttf.
    lo_ttf ?= font( lv_ttc ).
    cl_abap_unit_assert=>assert_equals( exp = `TestFont` act = lo_ttf->name( ) ).
    cl_abap_unit_assert=>assert_equals( exp = 2 act = lo_ttf->glyph( 66 ) ).
    " embedded: a TrueType file of its own, also without subsetting
    DATA(lv_file) = lo_ttf->file( ).
    cl_abap_unit_assert=>assert_equals( exp = `00010000` act = CONV string( lv_file(4) ) ).
    DATA(lo_again) = NEW zabaputil_cl_util_pdf_font_ttf( content  = lv_file
                                                    resource = `F2` ).
    cl_abap_unit_assert=>assert_equals( exp = 1 act = lo_again->glyph( 65 ) ).

    " a font the collection does not have
    DATA lo_none TYPE REF TO zabaputil_cl_util_pdf_font_ttf.
    TRY.
        lo_none = NEW #( content  = lv_ttc
                         resource = `F1`
                         index    = 1 ).
        cl_abap_unit_assert=>fail( ).
      CATCH zabaputil_cx_util_util_error INTO DATA(lx).
        cl_abap_unit_assert=>assert_true( xsdbool( lx->get_text( ) CS `no font 1` ) ).
    ENDTRY.
  ENDMETHOD.

  METHOD collection.
    TRY.
        font( CONV xstring( `74746366000200000000000200000014` ) ).
        cl_abap_unit_assert=>fail( ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
  ENDMETHOD.

  METHOD truncated.
    " the directory is there, the tables behind it are not
    DATA(lv_font) = font_format_4( ).
    DATA(lv_head) = lv_font(200).
    TRY.
        font( lv_head ).
        cl_abap_unit_assert=>fail( ).
      CATCH zabaputil_cx_util_util_error ##NO_HANDLER.
    ENDTRY.
  ENDMETHOD.

ENDCLASS.
