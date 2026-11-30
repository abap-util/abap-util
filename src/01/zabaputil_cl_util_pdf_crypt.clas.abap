CLASS zabaputil_cl_util_pdf_crypt DEFINITION
  PUBLIC
  FINAL
  CREATE PUBLIC.

  PUBLIC SECTION.

    " The standard security handler of PDF, revision 4 with AES-128
    " (AESV2): a user password to open the file - empty for none - and an
    " owner password for what the permissions forbid. Every string and
    " every stream of an object is encrypted with a key of its own; RC4,
    " AES-128 and the CBC mode are plain ABAP here, MD5 comes from the
    " context class.

    CONSTANTS:
      BEGIN OF cs_permission ##NEEDED,
        print       TYPE i VALUE 4,
        modify      TYPE i VALUE 8,
        copy        TYPE i VALUE 16,
        annotate    TYPE i VALUE 32,
        fill_forms  TYPE i VALUE 256,
        extract     TYPE i VALUE 512,
        assemble    TYPE i VALUE 1024,
        print_high  TYPE i VALUE 2048,
      END OF cs_permission.

    "! @parameter user        | the password that opens the file; empty for none
    "! @parameter owner       | the password that lifts the permissions
    "! @parameter permissions | the sum of cs_permission for what is allowed
    "! @parameter id          | the identifier of the file, 32 hex digits
    METHODS constructor
      IMPORTING
        user        TYPE clike OPTIONAL
        owner       TYPE clike
        permissions TYPE i
        id          TYPE clike.

    "! The encryption dictionary
    METHODS dict
      RETURNING
        VALUE(result) TYPE string.

    "! The bytes of a string or a stream of an object, encrypted: a random
    "! initialisation vector of 16 bytes, then the AES-128-CBC text
    METHODS encrypt
      IMPORTING
        num           TYPE i
        val           TYPE xstring
      RETURNING
        VALUE(result) TYPE xstring.

    "! A dictionary or an array with its strings encrypted, as hex strings
    METHODS encrypt_strings
      IMPORTING
        num           TYPE i
        val           TYPE string
      RETURNING
        VALUE(result) TYPE string.

    CLASS-METHODS rc4
      IMPORTING
        key           TYPE xstring
        val           TYPE xstring
      RETURNING
        VALUE(result) TYPE xstring.

    "! AES-128 of one block of 16 bytes
    CLASS-METHODS aes_block
      IMPORTING
        key           TYPE xstring
        val           TYPE xstring
      RETURNING
        VALUE(result) TYPE xstring.

    "! AES-128 in CBC mode with PKCS#5 padding
    CLASS-METHODS aes_cbc
      IMPORTING
        key           TYPE xstring
        iv            TYPE xstring
        val           TYPE xstring
      RETURNING
        VALUE(result) TYPE xstring.

    "! The bytes of a literal string as PDF writes it, without the brackets
    CLASS-METHODS literal_bytes
      IMPORTING
        val           TYPE string
      RETURNING
        VALUE(result) TYPE xstring.

  PROTECTED SECTION.

  PRIVATE SECTION.

    TYPES ty_t_int TYPE STANDARD TABLE OF i WITH EMPTY KEY.

    DATA mv_key TYPE xstring.
    DATA mv_o   TYPE xstring.
    DATA mv_u   TYPE xstring.
    DATA mv_p   TYPE i.

    " a ^ b for all bytes, the S-box, and doubling in GF(2^8)
    CLASS-DATA gt_xor  TYPE ty_t_int.
    CLASS-DATA gt_sbox TYPE ty_t_int.
    CLASS-DATA gt_mul2 TYPE ty_t_int.

    CLASS-METHODS init.

    CLASS-METHODS xor
      IMPORTING
        a             TYPE i
        b             TYPE i
      RETURNING
        VALUE(result) TYPE i.

    CLASS-METHODS bytes
      IMPORTING
        val           TYPE xstring
      RETURNING
        VALUE(result) TYPE ty_t_int.

    CLASS-METHODS xstring_of
      IMPORTING
        val           TYPE ty_t_int
      RETURNING
        VALUE(result) TYPE xstring.

    "! Bytes after bytes
    CLASS-METHODS join
      IMPORTING
        a             TYPE xstring
        b             TYPE xstring
        c             TYPE xstring OPTIONAL
        d             TYPE xstring OPTIONAL
      RETURNING
        VALUE(result) TYPE xstring.

    CLASS-METHODS md5
      IMPORTING
        val           TYPE xstring
      RETURNING
        VALUE(result) TYPE xstring.

    "! A password, cut or padded to 32 bytes with the padding of the standard
    CLASS-METHODS padded
      IMPORTING
        val           TYPE clike
      RETURNING
        VALUE(result) TYPE xstring.

    "! An integer as four bytes, the low one first
    CLASS-METHODS le32
      IMPORTING
        val           TYPE i
      RETURNING
        VALUE(result) TYPE xstring.

ENDCLASS.


CLASS zabaputil_cl_util_pdf_crypt IMPLEMENTATION.

  METHOD init.

    DATA lv_a TYPE x LENGTH 1.
    DATA lv_b TYPE x LENGTH 1.
    DATA lv_c TYPE x LENGTH 1.
    DATA lv_i TYPE i.
    DATA lv_j TYPE i.
    DATA lv_hex TYPE string.

    IF gt_xor IS NOT INITIAL.
      RETURN.
    ENDIF.
    WHILE lv_i < 256.
      lv_a = lv_i.
      lv_j = 0.
      WHILE lv_j < 256.
        lv_b = lv_j.
        lv_c = lv_a BIT-XOR lv_b.
        INSERT CONV i( lv_c ) INTO TABLE gt_xor.
        lv_j = lv_j + 1.
      ENDWHILE.
      lv_i = lv_i + 1.
    ENDWHILE.

    lv_hex = `637C777BF26B6FC53001672BFED7AB76CA82C97DFA5947F0ADD4A2AF9CA472C0B7FD9326363FF7CC34A5E5F171D83115` &&
                `04C723C31896059A071280E2EB27B27509832C1A1B6E5AA0523BD6B329E32F8453D100ED20FCB15B6ACBBE394A4C58CF` &&
                `D0EFAAFB434D338545F9027F503C9FA851A3408F929D38F5BCB6DA2110FFF3D2CD0C13EC5F974417C4A77E3D645D1973` &&
                `60814FDC222A908846EEB814DE5E0BDBE0323A0A4906245CC2D3AC629195E479E7C8376D8DD54EA96C56F4EA657AAE08` &&
                `BA78252E1CA6B4C6E8DD741F4BBD8B8A703EB5664803F60E613557B986C11D9EE1F8981169D98E949B1E87E9CE5528DF` &&
                `8CA1890DBFE6426841992D0FB054BB16`.
    DATA lv_sbox TYPE xstring.
    lv_sbox = lv_hex.
    gt_sbox = bytes( lv_sbox ).

    lv_i = 0.
    WHILE lv_i < 256.
      lv_j = lv_i * 2.
      IF lv_j >= 256.
        lv_j = gt_xor[ ( lv_j - 256 ) * 256 + 27 + 1 ].
      ENDIF.
      INSERT lv_j INTO TABLE gt_mul2.
      lv_i = lv_i + 1.
    ENDWHILE.

  ENDMETHOD.

  METHOD xor.

    result = gt_xor[ a * 256 + b + 1 ].

  ENDMETHOD.

  METHOD bytes.

    DATA lv_x TYPE x LENGTH 1.

    DATA(lv_off) = 0.
    DATA(lv_length) = xstrlen( val ).
    WHILE lv_off < lv_length.
      lv_x = val+lv_off(1).
      INSERT CONV i( lv_x ) INTO TABLE result.
      lv_off = lv_off + 1.
    ENDWHILE.

  ENDMETHOD.

  METHOD xstring_of.

    DATA lv_x  TYPE x LENGTH 1.
    DATA lt_hex TYPE string_table.
    DATA lv_hex TYPE string.

    LOOP AT val INTO DATA(lv_byte).
      lv_x = lv_byte.
      lv_hex = lv_x.
      INSERT lv_hex INTO TABLE lt_hex.
    ENDLOOP.
    lv_hex = concat_lines_of( lt_hex ).
    result = lv_hex.

  ENDMETHOD.

  METHOD join.

    DATA lv_a TYPE string.
    DATA lv_b TYPE string.
    DATA lv_c TYPE string.
    DATA lv_d TYPE string.
    DATA lv_hex TYPE string.

    lv_a = a.
    lv_b = b.
    lv_c = c.
    lv_d = d.
    lv_hex = lv_a && lv_b && lv_c && lv_d.
    result = lv_hex.

  ENDMETHOD.

  METHOD md5.

    result = zabaputil_cl_util_util_context=>hash_calculate_raw( val       = val
                                                           algorithm = `MD5` ).

  ENDMETHOD.

  METHOD le32.

    DATA lv_x TYPE x LENGTH 4.
    DATA lv_hex TYPE string.

    lv_x = val.
    lv_hex = lv_x.
    " big-endian from the conversion, reversed
    result = |{ lv_hex+6(2) }{ lv_hex+4(2) }{ lv_hex+2(2) }{ lv_hex(2) }|.

  ENDMETHOD.

  METHOD padded.

    DATA lv_pad TYPE xstring.

    lv_pad = `28BF4E5E4E758A4164004E56FFFA01082E2E00B6D0683E802F0CA9FE6453697A`.
    DATA(lv_bytes) = zabaputil_cl_util_util_context=>conv_get_xstring_by_string( CONV string( val ) ).
    IF xstrlen( lv_bytes ) > 32.
      lv_bytes = lv_bytes(32).
    ENDIF.
    DATA(lv_rest) = 32 - xstrlen( lv_bytes ).
    IF lv_rest > 0.
      DATA(lv_tail) = lv_pad(lv_rest).
      result = join( a = lv_bytes
                     b = lv_tail ).
    ELSE.
      result = lv_bytes.
    ENDIF.

  ENDMETHOD.

  METHOD rc4.

    DATA lt_s TYPE ty_t_int.
    DATA lv_i TYPE i.
    DATA lv_j TYPE i.
    DATA lv_t TYPE i.

    init( ).
    DATA(lt_key) = bytes( key ).
    DATA(lv_length) = lines( lt_key ).
    WHILE lv_i < 256.
      INSERT lv_i INTO TABLE lt_s.
      lv_i = lv_i + 1.
    ENDWHILE.
    lv_i = 0.
    WHILE lv_i < 256.
      lv_j = ( lv_j + lt_s[ lv_i + 1 ] + lt_key[ lv_i MOD lv_length + 1 ] ) MOD 256.
      lv_t = lt_s[ lv_i + 1 ].
      lt_s[ lv_i + 1 ] = lt_s[ lv_j + 1 ].
      lt_s[ lv_j + 1 ] = lv_t.
      lv_i = lv_i + 1.
    ENDWHILE.

    DATA(lt_data) = bytes( val ).
    lv_i = 0.
    lv_j = 0.
    LOOP AT lt_data ASSIGNING FIELD-SYMBOL(<byte>).
      lv_i = ( lv_i + 1 ) MOD 256.
      lv_j = ( lv_j + lt_s[ lv_i + 1 ] ) MOD 256.
      lv_t = lt_s[ lv_i + 1 ].
      lt_s[ lv_i + 1 ] = lt_s[ lv_j + 1 ].
      lt_s[ lv_j + 1 ] = lv_t.
      <byte> = xor( a = <byte>
                    b = lt_s[ ( lt_s[ lv_i + 1 ] + lt_s[ lv_j + 1 ] ) MOD 256 + 1 ] ).
    ENDLOOP.
    result = xstring_of( lt_data ).

  ENDMETHOD.

  METHOD aes_block.

    DATA lt_w     TYPE ty_t_int.
    DATA lt_state TYPE ty_t_int.
    DATA lt_new   TYPE ty_t_int.
    DATA lv_i     TYPE i.
    DATA lv_round TYPE i.
    DATA lv_c     TYPE i.
    DATA lv_r     TYPE i.
    DATA lv_rcon  TYPE i VALUE 1.

    init( ).

    " the key schedule: 44 words of 4 bytes, here 176 bytes
    lt_w = bytes( key ).
    lv_i = 4.
    WHILE lv_i < 44.
      DATA(lv_b0) = lt_w[ ( lv_i - 1 ) * 4 + 1 ].
      DATA(lv_b1) = lt_w[ ( lv_i - 1 ) * 4 + 2 ].
      DATA(lv_b2) = lt_w[ ( lv_i - 1 ) * 4 + 3 ].
      DATA(lv_b3) = lt_w[ ( lv_i - 1 ) * 4 + 4 ].
      IF lv_i MOD 4 = 0.
        " rotate, substitute, the round constant
        DATA(lv_t) = lv_b0.
        lv_b0 = xor( a = gt_sbox[ lv_b1 + 1 ]
                     b = lv_rcon ).
        lv_b1 = gt_sbox[ lv_b2 + 1 ].
        lv_b2 = gt_sbox[ lv_b3 + 1 ].
        lv_b3 = gt_sbox[ lv_t + 1 ].
        lv_rcon = gt_mul2[ lv_rcon + 1 ].
      ENDIF.
      INSERT xor( a = lt_w[ ( lv_i - 4 ) * 4 + 1 ] b = lv_b0 ) INTO TABLE lt_w.
      INSERT xor( a = lt_w[ ( lv_i - 4 ) * 4 + 2 ] b = lv_b1 ) INTO TABLE lt_w.
      INSERT xor( a = lt_w[ ( lv_i - 4 ) * 4 + 3 ] b = lv_b2 ) INTO TABLE lt_w.
      INSERT xor( a = lt_w[ ( lv_i - 4 ) * 4 + 4 ] b = lv_b3 ) INTO TABLE lt_w.
      lv_i = lv_i + 1.
    ENDWHILE.

    " the state is the block, column by column; the first round key
    lt_state = bytes( val ).
    lv_i = 1.
    WHILE lv_i <= 16.
      lt_state[ lv_i ] = xor( a = lt_state[ lv_i ]
                              b = lt_w[ lv_i ] ).
      lv_i = lv_i + 1.
    ENDWHILE.

    lv_round = 1.
    WHILE lv_round <= 10.
      " substitute, and shift row r by r to the left
      CLEAR lt_new.
      DO 16 TIMES.
        INSERT 0 INTO TABLE lt_new.
      ENDDO.
      lv_c = 0.
      WHILE lv_c < 4.
        lv_r = 0.
        WHILE lv_r < 4.
          lt_new[ lv_r + 4 * lv_c + 1 ] = gt_sbox[ lt_state[ lv_r + 4 * ( ( lv_c + lv_r ) MOD 4 ) + 1 ] + 1 ].
          lv_r = lv_r + 1.
        ENDWHILE.
        lv_c = lv_c + 1.
      ENDWHILE.
      lt_state = lt_new.

      " mix the columns - not in the last round
      IF lv_round < 10.
        lv_c = 0.
        WHILE lv_c < 4.
          DATA(lv_a0) = lt_state[ 4 * lv_c + 1 ].
          DATA(lv_a1) = lt_state[ 4 * lv_c + 2 ].
          DATA(lv_a2) = lt_state[ 4 * lv_c + 3 ].
          DATA(lv_a3) = lt_state[ 4 * lv_c + 4 ].
          DATA(lv_all) = xor( a = xor( a = lv_a0 b = lv_a1 ) b = xor( a = lv_a2 b = lv_a3 ) ).
          " a_i ^ all ^ 2 (a_i ^ a_i+1)
          lt_state[ 4 * lv_c + 1 ] = xor( a = xor( a = lv_a0 b = lv_all ) b = gt_mul2[ xor( a = lv_a0 b = lv_a1 ) + 1 ] ).
          lt_state[ 4 * lv_c + 2 ] = xor( a = xor( a = lv_a1 b = lv_all ) b = gt_mul2[ xor( a = lv_a1 b = lv_a2 ) + 1 ] ).
          lt_state[ 4 * lv_c + 3 ] = xor( a = xor( a = lv_a2 b = lv_all ) b = gt_mul2[ xor( a = lv_a2 b = lv_a3 ) + 1 ] ).
          lt_state[ 4 * lv_c + 4 ] = xor( a = xor( a = lv_a3 b = lv_all ) b = gt_mul2[ xor( a = lv_a3 b = lv_a0 ) + 1 ] ).
          lv_c = lv_c + 1.
        ENDWHILE.
      ENDIF.

      " the round key
      lv_i = 1.
      WHILE lv_i <= 16.
        lt_state[ lv_i ] = xor( a = lt_state[ lv_i ]
                                b = lt_w[ lv_round * 16 + lv_i ] ).
        lv_i = lv_i + 1.
      ENDWHILE.
      lv_round = lv_round + 1.
    ENDWHILE.

    result = xstring_of( lt_state ).

  ENDMETHOD.

  METHOD aes_cbc.

    DATA lv_data  TYPE xstring.
    DATA lv_prev  TYPE xstring.
    DATA lv_block TYPE xstring.
    DATA lt_out   TYPE string_table.
    DATA lv_hex   TYPE string.
    DATA lv_pad   TYPE x LENGTH 1.

    init( ).
    " PKCS#5: n bytes of the value n, 1 to 16
    lv_data = val.
    DATA(lv_count) = 16 - xstrlen( lv_data ) MOD 16.
    lv_pad = lv_count.
    DATA lv_tail_hex TYPE string.
    DATA lv_pad_hex  TYPE string.
    lv_pad_hex = lv_pad.
    DO lv_count TIMES.
      lv_tail_hex = lv_tail_hex && lv_pad_hex.
    ENDDO.
    DATA lv_tail_x TYPE xstring.
    lv_tail_x = lv_tail_hex.
    lv_data = join( a = lv_data
                    b = lv_tail_x ).

    lv_prev = iv.
    DATA(lv_off) = 0.
    WHILE lv_off < xstrlen( lv_data ).
      lv_block = lv_data+lv_off(16).
      DATA(lt_a) = bytes( lv_block ).
      DATA(lt_b) = bytes( lv_prev ).
      LOOP AT lt_a ASSIGNING FIELD-SYMBOL(<a>).
        <a> = xor( a = <a>
                   b = lt_b[ sy-tabix ] ).
      ENDLOOP.
      lv_prev = aes_block( key = key
                           val = xstring_of( lt_a ) ).
      lv_hex = lv_prev.
      INSERT lv_hex INTO TABLE lt_out.
      lv_off = lv_off + 16.
    ENDWHILE.
    lv_hex = concat_lines_of( lt_out ).
    result = lv_hex.

  ENDMETHOD.

  METHOD constructor.

    DATA lv_hash TYPE xstring.
    DATA lv_data TYPE xstring.
    DATA lv_id   TYPE xstring.
    DATA lv_key  TYPE xstring.
    DATA lt_key  TYPE ty_t_int.

    init( ).
    lv_id = id.
    " every bit above the twelve of the permissions is set
    mv_p = -3904 + permissions.

    " O: the owner password, hashed 51 times, encrypts the user password
    " 20 times with RC4
    lv_hash = md5( padded( COND string( WHEN owner IS INITIAL THEN user ELSE owner ) ) ).
    DO 50 TIMES.
      lv_hash = md5( lv_hash ).
    ENDDO.
    mv_o = padded( user ).
    DO 20 TIMES.
      DATA(lv_round) = sy-index - 1.
      lt_key = bytes( lv_hash ).
      LOOP AT lt_key ASSIGNING FIELD-SYMBOL(<k>).
        <k> = xor( a = <k>
                   b = lv_round ).
      ENDLOOP.
      mv_o = rc4( key = xstring_of( lt_key )
                  val = mv_o ).
    ENDDO.

    " the key of the file: the user password, O, P and the identifier
    DATA(lv_p) = le32( mv_p ).
    lv_data = join( a = padded( user )
                    b = mv_o
                    c = lv_p
                    d = lv_id ).
    lv_key = md5( lv_data ).
    DO 50 TIMES.
      lv_key = md5( lv_key ).
    ENDDO.
    mv_key = lv_key.

    " U: the padding and the identifier, hashed and encrypted 20 times,
    " then 16 bytes of anything
    DATA lv_pad TYPE xstring.
    lv_pad = `28BF4E5E4E758A4164004E56FFFA01082E2E00B6D0683E802F0CA9FE6453697A`.
    lv_data = join( a = lv_pad
                    b = lv_id ).
    mv_u = md5( lv_data ).
    DO 20 TIMES.
      lv_round = sy-index - 1.
      lt_key = bytes( mv_key ).
      LOOP AT lt_key ASSIGNING <k>.
        <k> = xor( a = <k>
                   b = lv_round ).
      ENDLOOP.
      mv_u = rc4( key = xstring_of( lt_key )
                  val = mv_u ).
    ENDDO.
    DATA lv_zero TYPE xstring.
    lv_zero = `00000000000000000000000000000000`.
    mv_u = join( a = mv_u
                 b = lv_zero ).

  ENDMETHOD.

  METHOD dict.

    DATA lv_o TYPE string.
    DATA lv_u TYPE string.

    lv_o = mv_o.
    lv_u = mv_u.
    result = |<< /Filter /Standard /V 4 /R 4 /Length 128 | &&
             |/CF << /StdCF << /AuthEvent /DocOpen /CFM /AESV2 /Length 16 >> >> /StmF /StdCF /StrF /StdCF | &&
             |/O <{ lv_o }> /U <{ lv_u }> /P { mv_p } /EncryptMetadata true >>|.

  ENDMETHOD.

  METHOD encrypt.

    DATA lv_data TYPE xstring.
    DATA lv_iv   TYPE xstring.

    " the key of the object: the key of the file, its number (3 bytes,
    " the low first), its generation 0 (2 bytes) and sAlT
    DATA(lv_num) = le32( num ).
    DATA(lv_low) = lv_num(3).
    DATA lv_salt TYPE xstring.
    lv_salt = `000073416C54`.
    lv_data = join( a = mv_key
                    b = lv_low
                    c = lv_salt ).
    DATA(lv_key) = md5( lv_data ).
    lv_iv = zabaputil_cl_util_util_context=>uuid_get_c32( ).
    DATA(lv_cipher) = aes_cbc( key = lv_key
                               iv  = lv_iv
                               val = val ).
    result = join( a = lv_iv
                   b = lv_cipher ).

  ENDMETHOD.

  METHOD literal_bytes.

    DATA lt_hex  TYPE string_table.
    DATA lv_x    TYPE x LENGTH 1.
    DATA lv_hex  TYPE string.
    DATA lv_char TYPE string.

    DATA(lv_length) = strlen( val ).
    DATA(lv_off) = 0.
    WHILE lv_off < lv_length.
      lv_char = val+lv_off(1).
      IF lv_char = `\` AND lv_off + 1 < lv_length.
        lv_off = lv_off + 1.
        lv_char = val+lv_off(1).
        CASE lv_char.
          WHEN `n`.
            lv_char = |\n|.
          WHEN `r`.
            lv_char = |\r|.
          WHEN `t`.
            lv_char = |\t|.
          WHEN `b` OR `f`.
            " backspace and form feed: their codes
            lv_x = COND #( WHEN lv_char = `b` THEN 8 ELSE 12 ).
            lv_hex = lv_x.
            INSERT lv_hex INTO TABLE lt_hex.
            lv_off = lv_off + 1.
            CONTINUE.
          WHEN OTHERS.
            IF lv_char CO `01234567`.
              " up to three octal digits
              DATA(lv_value) = 0.
              DATA(lv_digits) = 0.
              WHILE lv_off < lv_length AND lv_digits < 3 AND val+lv_off(1) CO `01234567`.
                lv_value = lv_value * 8 + CONV i( val+lv_off(1) ).
                lv_off = lv_off + 1.
                lv_digits = lv_digits + 1.
              ENDWHILE.
              lv_x = lv_value MOD 256.
              lv_hex = lv_x.
              INSERT lv_hex INTO TABLE lt_hex.
              CONTINUE.
            ENDIF.
        ENDCASE.
      ENDIF.
      lv_hex = zabaputil_cl_util_util_context=>conv_get_xstring_by_string( lv_char ).
      INSERT lv_hex INTO TABLE lt_hex.
      lv_off = lv_off + 1.
    ENDWHILE.
    lv_hex = concat_lines_of( lt_hex ).
    result = lv_hex.

  ENDMETHOD.

  METHOD encrypt_strings.

    DATA lt_part TYPE string_table.
    DATA lv_last TYPE i.
    DATA lv_bytes TYPE xstring.
    DATA lv_hex  TYPE string.

    " every string of the value, as the encrypted bytes in hex
    LOOP AT zabaputil_cl_util_pdf_reader=>tokens( val ) INTO DATA(ls_token) WHERE kind = `S` OR kind = `H`.
      INSERT substring( val = val
                        off = lv_last
                        len = ls_token-off - lv_last ) INTO TABLE lt_part.
      IF ls_token-kind = `S`.
        lv_bytes = literal_bytes( substring( val = ls_token-text
                                             off = 1
                                             len = ls_token-len - 2 ) ).
      ELSE.
        lv_hex = condense( val = substring( val = ls_token-text
                                            off = 1
                                            len = ls_token-len - 2 )
                           del = ` ` ).
        IF strlen( lv_hex ) MOD 2 = 1.
          lv_hex = lv_hex && `0`.
        ENDIF.
        lv_bytes = lv_hex.
      ENDIF.
      lv_hex = encrypt( num = num
                        val = lv_bytes ).
      INSERT |<{ lv_hex }>| INTO TABLE lt_part.
      lv_last = ls_token-off + ls_token-len.
    ENDLOOP.
    INSERT substring( val = val
                      off = lv_last ) INTO TABLE lt_part.
    result = concat_lines_of( lt_part ).

  ENDMETHOD.

ENDCLASS.
