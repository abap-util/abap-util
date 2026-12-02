[![ABAP_STANDARD](https://github.com/abap-util/technical-api/actions/workflows/ABAP_STANDARD.yaml/badge.svg)](https://github.com/abap-util/technical-api/actions/workflows/ABAP_STANDARD.yaml)
[![ABAP_CLOUD](https://github.com/abap-util/technical-api/actions/workflows/ABAP_CLOUD.yaml/badge.svg)](https://github.com/abap-util/technical-api/actions/workflows/ABAP_CLOUD.yaml)
[![ABAP_702](https://github.com/abap-util/technical-api/actions/workflows/ABAP_702.yaml/badge.svg)](https://github.com/abap-util/technical-api/actions/workflows/ABAP_702.yaml)
<br>
[![test_unit](https://github.com/abap-util/technical-api/actions/workflows/test_unit.yaml/badge.svg)](https://github.com/abap-util/technical-api/actions/workflows/test_unit.yaml)
[![test_rename](https://github.com/abap-util/technical-api/actions/workflows/test_rename.yaml/badge.svg)](https://github.com/abap-util/technical-api/actions/workflows/test_rename.yaml)
[![auto_downport](https://github.com/abap-util/technical-api/actions/workflows/auto_downport.yaml/badge.svg)](https://github.com/abap-util/technical-api/actions/workflows/auto_downport.yaml)

# abap-util
A wrapper around the SAP environment: static ABAP methods in front of the kernel classes, function modules and released APIs of the system

📖 **[Documentation](https://abap-util.github.io/docs/)** — guides and full API reference

#### What It Is
abap-util adds no functionality of its own to a system. It puts one call signature in front of what the SAP environment already offers, and decides at runtime which implementation of the environment to call:

* **One façade class** — `zabaputil_cl_util_util_context` holds the wrappers as static methods (about 600), grouped by name prefix (`c_`, `json_`, `xml_`, `rtti_`, `uuid_`, `time_`, `bal_`, `lock_`, `bapi_`, ...). HTTP, language models, persistence, logging, messages, ranges, the XML builder and XLSX each have a class of their own next to it.
* **Environment detection at runtime** — `check_abap_cloud( )` tests whether a classic DDIC object (`T100`) can be described and caches the answer. A method with two implementations branches on it: `cl_abap_context_info` on ABAP Cloud, `USR01` / `USER_ADDR` / `ADR6` on-premise; PCRE there, POSIX here.
* **Dynamic calls only** — whatever does not exist in every target is called by name (`CALL METHOD (lv_classname)=>...`, `CALL FUNCTION lv_fm`), with a fallback where a second mechanism exists (`CL_SYSTEM_UUID`, then `GUID_CREATE`). The source has no static reference to an object that is missing in one of the targets, so one source activates on NetWeaver 7.02, Standard ABAP and ABAP Cloud.
* **One exception** — `zabaputil_cx_util_util_error` (no-check). Classic exceptions, `error_message` and failed dynamic calls of the wrapped objects end in it; a method without an implementation for the current environment raises it as well.
* **Three language versions, one source** — `main` is written in 7.50 syntax and linted as Standard ABAP (`v750`) and as ABAP Cloud; the branch `702` is the same source downported by abaplint. The unit tests run transpiled to JavaScript on every pull request, without an SAP system.

What is not a wrapper is vendored: [ajson](https://github.com/sbcgua/ajson) for JSON (`src/00/01`) and [S-RTTI](https://github.com/sandraros/S-RTTI) for serializable type descriptions (`src/00/02`).

#### Compatibility
* S/4HANA Public Cloud and BTP ABAP Environment (ABAP Cloud)
* S/4HANA Private Cloud and on-premise (ABAP Cloud, Standard ABAP)
* NetWeaver AS ABAP 7.02 or higher (Standard ABAP)

Methods that need Standard ABAP (long texts, MIME repository, spool, forms, GOS, BDS, …) raise `zabaputil_cx_util_util_error` on ABAP Cloud.

#### Installation
Install via [abapGit](https://abapgit.org) - pick the branch that fits the system:

| Branch | For |
|---|---|
| `main` | NetWeaver 7.50 and higher, S/4HANA, ABAP Cloud |
| `702` | NetWeaver 7.02 to 7.4x - downported from `main` on every push |
| `rename_<name>` | an installation under another name, built on request (see [Renaming](#renaming)) |

#### Consumption Model — Copy, Don't Depend
abap-util is meant to be consumed **as a renamed copy, not as an installed dependency**. abapGit has no dependency management, so a hard dependency would force every user to install packages in the right order and keep versions in sync. Instead, this repository is the **master catalog with all utility classes and all methods**, and every project embeds a renamed copy of exactly the classes it needs. Only the context class is additionally **trimmed to the methods the project uses**, with the helpers they call:

| Project | Copies | Scope |
|---|---|---|
| [abap2UI5](https://github.com/abap2UI5/abap2UI5) | `z2ui5_cl_ui5_util_context`, `z2ui5_cl_ui5_util_http`, `z2ui5_cx_ui5_util_error` (`src/00/03/`) | context class trimmed to the methods of the core framework, the other two as-is |
| [popups](https://github.com/abap2UI5-addons/popups) | `z2ui5_cl_popup_context`, `z2ui5_cx_popup_error` (`src/00/`) | context class trimmed to the methods of the popup apps, the exception as-is |
| [business-api](https://github.com/abap-util/business-api) | `zabaputil_cl_bus_util_context`, `zabaputil_cx_bus_util_error` (`src/00/`) | context class trimmed to the `bapi_*` methods and `conv_alpha_in` with their helpers, the exception as-is |

Every consumer installs with zero dependencies and keeps its own namespace — several projects, even on different versions, coexist in one system. abap-util stays the place where all methods converge, are unit-tested and are kept compatible with every release:

* **Copy per class** — a project takes the classes it needs and renames them into its own namespace by one prefix swap: `zabaputil_<type>_util_` becomes `<prefix>_<type>_<segment>_` (abap2UI5: `zabaputil_cl_util_util_context` becomes `z2ui5_cl_ui5_util_context`; business-api keeps the prefix and puts its segment `bus` in: `zabaputil_cl_bus_util_context`). ajson and S-RTTI (`zabaputil_cl_util_ajs*`, `zabaputil_cl_util_srt_*`) are copied the same way.
* **Develop locally** — a method a project needs is written into its own copy first, no upstream detour.
* **Sync back** — what was added or fixed in a copy is merged back here regularly, so this catalog stays the superset and every other consumer can pick it up. Fix it here, then update the copies.

Not every class next to a copy has a master here: `z2ui5_cl_ui5_util_json_fl` is owned by abap2UI5, and abap2UI5's `src/99/01/` holds frozen copies from before this model that receive no fixes. Neither is a source for the sync.

#### Usage

###### Strings
```abap
DATA(lv_upper) = zabaputil_cl_util_util_context=>c_trim_upper( ` Hello World  ` ). " => 'HELLO WORLD'
DATA(lv_lower) = zabaputil_cl_util_util_context=>c_trim_lower( ` Hello World  ` ). " => 'hello world'
DATA(lv_trim)  = zabaputil_cl_util_util_context=>c_trim( ` Hello World  ` ).       " => 'Hello World'

" Predicates
DATA(lv_has)   = zabaputil_cl_util_util_context=>c_contains(    val = `Hello World`  sub    = `World` ). " => abap_true
DATA(lv_pre)   = zabaputil_cl_util_util_context=>c_starts_with( val = `Hello World`  prefix = `Hello` ). " => abap_true
DATA(lv_suf)   = zabaputil_cl_util_util_context=>c_ends_with(   val = `Hello World`  suffix = `World` ). " => abap_true

" Split & Join
DATA(lt_parts) = zabaputil_cl_util_util_context=>c_split( val = `a,b,c`  sep = `,` ). " => ('a' 'b' 'c')
DATA(lv_csv)   = zabaputil_cl_util_util_context=>c_join(  tab = lt_parts  sep = `;` ). " => 'a;b;c'

" Word wrap and fixed-width pieces
DATA(lt_lines)  = zabaputil_cl_util_util_context=>c_wrap( val = `The quick brown fox`  width = 10 ). " => ('The quick' 'brown fox')
DATA(lt_pieces) = zabaputil_cl_util_util_context=>c_split_by_length( val = `abcdefg`  len = 3 ).     " => ('abc' 'def' 'g')

" Padding, truncating, replacing
DATA(lv_pad)   = zabaputil_cl_util_util_context=>c_pad_left(    val = `42`  len = 5 ).            " => '00042'
DATA(lv_cut)   = zabaputil_cl_util_util_context=>c_truncate(    val = `Hello World`  max = 8 ).   " => 'Hello...'
DATA(lv_rep)   = zabaputil_cl_util_util_context=>c_replace_all( val = `a-b-c`  sub = `-`  new_val = `_` ). " => 'a_b_c'
DATA(lv_sub)   = zabaputil_cl_util_util_context=>c_substring_safe( val = `abc`  off = 1  len = 99 ). " no dump => 'bc'
DATA(lv_blank) = zabaputil_cl_util_util_context=>c_is_blank( `   ` ). " => abap_true
```

###### Validation
```abap
DATA(lv_ok1) = zabaputil_cl_util_util_context=>check_is_email(          `mail@example.com` ). " => abap_true
DATA(lv_ok2) = zabaputil_cl_util_util_context=>check_is_numeric_string( `12.34` ).            " => abap_true
DATA(lv_ok3) = zabaputil_cl_util_util_context=>check_is_date_valid(     `2025-02-30` ).       " => abap_false
DATA(lv_ok4) = zabaputil_cl_util_util_context=>check_is_guid(           lv_uuid ).
DATA(lv_ok5) = zabaputil_cl_util_util_context=>check_max_length( val = lv_input  max = 40 ).
```

###### JSON
```abap
" Structure to JSON
DATA(lv_json) = zabaputil_cl_util_util_context=>json_stringify( ls_flight ).
" => '{"CARRID":"LH","CONNID":"0400","FLDATE":"2025-01-15"}'

" JSON to Structure
zabaputil_cl_util_util_context=>json_parse(
    val  = lv_json
    data = ls_flight ).
```

###### XML
```abap
" Serialize any ABAP data to XML
DATA(lv_xml) = zabaputil_cl_util_util_context=>xml_stringify( ls_data ).

" Deserialize XML back to ABAP data
zabaputil_cl_util_util_context=>xml_parse(
    xml = lv_xml
    any = ls_data ).
```

###### UUID
```abap
DATA(lv_uuid_32) = zabaputil_cl_util_util_context=>uuid_get_c32( ). " => '550E8400E29B41D4A716446655440000'
DATA(lv_uuid_22) = zabaputil_cl_util_util_context=>uuid_get_c22( ). " => 'VQ6EAOKbQdSnFkRmVU'
DATA(lv_uuid_36) = zabaputil_cl_util_util_context=>uuid_get_c36( ). " => '550E8400-E29B-41D4-A716-446655440000'

" Convert between formats
DATA(lv_c36) = zabaputil_cl_util_util_context=>uuid_conv_c32_to_c36( lv_uuid_32 ).
DATA(lv_c32) = zabaputil_cl_util_util_context=>uuid_conv_c36_to_c32( lv_c36 ).
DATA(lv_c22) = zabaputil_cl_util_util_context=>uuid_conv_c32_to_c22( lv_uuid_32 ).
```

###### Escaping & URL Encoding
```abap
DATA(lv_html) = zabaputil_cl_util_util_context=>c_escape_html( `Tom & <b>Jerry</b>` ). " => 'Tom &amp; &lt;b&gt;Jerry&lt;/b&gt;'
DATA(lv_json) = zabaputil_cl_util_util_context=>c_escape_json( `say "hi"` ).           " => 'say \"hi\"'

DATA(lv_enc) = zabaputil_cl_util_util_context=>url_encode( `a b&c=ä` ). " => 'a%20b%26c%3D%C3%A4'
DATA(lv_dec) = zabaputil_cl_util_util_context=>url_decode( lv_enc ).    " => 'a b&c=ä'
```

###### Regular Expressions
PCRE on ABAP Cloud, POSIX on Standard ABAP - same API everywhere.
```abap
DATA(lv_match) = zabaputil_cl_util_util_context=>regex_match(    val = `ID-4711`  regex = `^ID-\d+$` ). " => abap_true
DATA(lt_nums)  = zabaputil_cl_util_util_context=>regex_find_all( val = `a1 b22 c333`  regex = `\d+` ).  " => ('1' '22' '333')
DATA(lv_new)   = zabaputil_cl_util_util_context=>regex_replace_all(
    val     = `a1b2`
    regex   = `\d`
    new_val = `#` ). " => 'a#b#'
```

###### Hashing & HMAC
```abap
DATA(lv_hash) = zabaputil_cl_util_util_context=>hash_calculate( `Hello World` ).                   " SHA256 hex string
DATA(lv_sha1) = zabaputil_cl_util_util_context=>hash_calculate( val = `Hello`  algorithm = `SHA1` ).
DATA(lv_hmac) = zabaputil_cl_util_util_context=>hash_hmac( val = `payload`  key = `secret` ).      " HMAC-SHA256
```

###### Outbound HTTP Client
Unified API - `cl_web_http_client` on ABAP Cloud, `cl_http_client` on-premise.
```abap
DATA(ls_response) = zabaputil_cl_util_util_context=>http_get( `https://api.example.com/data` ).
" => ls_response-code = 200, ls_response-body = '...'

DATA(ls_result) = zabaputil_cl_util_util_context=>http_post(
    url          = `https://api.example.com/items`
    body         = lv_json
    content_type = `application/json`
    t_header     = VALUE #( ( n = `Authorization`  v = `Bearer ...` ) ) ).
```

###### Currency & Units
```abap
DATA(lv_decimals) = zabaputil_cl_util_util_context=>cur_get_decimals( `JPY` ). " => 0 (TCURX / I_Currency)

" Shift internal amounts to their display value and back
DATA(lv_display)  = zabaputil_cl_util_util_context=>cur_amount_to_external( val = lv_amount  currency = `JPY` ).
DATA(lv_internal) = zabaputil_cl_util_util_context=>cur_amount_to_internal( val = lv_display currency = `JPY` ).

" Unit conversion (UNIT_CONVERSION_SIMPLE / I_UnitOfMeasure)
DATA(lv_meters) = zabaputil_cl_util_util_context=>unit_convert( val = CONV decfloat34( 2 )  unit_from = `KM`  unit_to = `M` ).
DATA(lv_unit_decimals) = zabaputil_cl_util_util_context=>unit_get_decimals( `KG` ). " T006 / I_UnitOfMeasure, -1 if unknown

" A value as the current user reads it: date, time and number in the user's format,
" an amount with the decimals of its currency, a quantity with those of its unit
DATA(lv_date_text)   = zabaputil_cl_util_util_context=>conv_get_text_by_user( sy-datum ).
DATA(lv_amount_text) = zabaputil_cl_util_util_context=>conv_get_text_by_user( val = ls_order-netwr currency = ls_order-waers ).
DATA(lv_qty_text)    = zabaputil_cl_util_util_context=>conv_get_text_by_user( val = ls_item-menge unit = ls_item-meins ).
```

###### Languages
```abap
DATA(lv_iso) = zabaputil_cl_util_util_context=>lang_sap_to_iso( `D` ).  " => 'de'
DATA(lv_sap) = zabaputil_cl_util_util_context=>lang_iso_to_sap( `en` ). " => 'E'
```

###### RTTI
```abap
" Check if a class exists
IF zabaputil_cl_util_util_context=>rtti_check_class_exists( 'ZCL_MY_CLASS' ) = abap_true.
  " ...
ENDIF.

" Get type name of any variable
DATA(lv_type) = zabaputil_cl_util_util_context=>rtti_get_type_name( ls_flight ). " => 'SFLIGHT'

" Create dynamic internal table by DDIC name
DATA(lr_table) = zabaputil_cl_util_util_context=>rtti_create_tab_by_name( 'SFLIGHT' ).

" Get component list of a structure
DATA(lt_components) = zabaputil_cl_util_util_context=>rtti_get_t_attri_by_any( ls_flight ).

" Does a class inherit from another one - before a cast to a class named from outside
IF zabaputil_cl_util_util_context=>rtti_check_class_inherits( class = lv_name  superclass = `ZCL_MY_BASE` ) = abap_true.
  " ...
ENDIF.
```

###### URL Parameters
```abap
" Read a parameter from URL
DATA(lv_id) = zabaputil_cl_util_util_context=>url_param_get(
    val = 'ID'
    url = '/sap/bc/http/myapp?ID=12345&MODE=edit' ). " => '12345'

" Build a URL from parameters
DATA(lv_url) = zabaputil_cl_util_util_context=>url_param_create_url(
    t_params = VALUE #(
        ( n = 'ID'   v = '12345' )
        ( n = 'MODE' v = 'edit' ) ) ). " => 'ID=12345&MODE=edit'

" Add/update a parameter
DATA(lv_new_url) = zabaputil_cl_util_util_context=>url_param_set(
    url   = '/app?ID=1'
    name  = 'LANG'
    value = 'DE' ). " => '/app?ID=1&LANG=DE'
```

###### Base64 & Encoding
```abap
" String <-> xstring
DATA(lv_xstring) = zabaputil_cl_util_util_context=>conv_get_xstring_by_string( 'Hello' ).
DATA(lv_string)  = zabaputil_cl_util_util_context=>conv_get_string_by_xstring( lv_xstring ).

" Base64 encode/decode
DATA(lv_base64)  = zabaputil_cl_util_util_context=>conv_encode_x_base64( lv_xstring ).
DATA(lv_decoded) = zabaputil_cl_util_util_context=>conv_decode_x_base64( lv_base64 ).
```

###### CSV
```abap
" Internal table to CSV
DATA(lv_csv) = zabaputil_cl_util_util_context=>itab_get_csv_by_itab( lt_flights ).

" CSV to internal table (returns data reference)
DATA(lr_itab) = zabaputil_cl_util_util_context=>itab_get_itab_by_csv( lv_csv ).
```

###### XLSX / Excel
`zabaputil_cl_util_util_xlsx` writes and reads `.xlsx` workbooks in plain ABAP - no abap2xlsx, no XCO, the same code on ABAP Cloud, Standard ABAP and 7.02.
```abap
" Internal table to Excel and back, in one call each
DATA(lv_xlsx) = zabaputil_cl_util_util_xlsx=>xlsx_by_itab( lt_flights ).

zabaputil_cl_util_util_xlsx=>itab_by_xlsx(
    EXPORTING val    = lv_xlsx
    IMPORTING result = lt_flights ).   " by the header row, every value in the type of its component

" Several sheets, with a layout
DATA(lv_book) = zabaputil_cl_util_util_xlsx=>factory(
    )->add_sheet( val  = lt_flights
                  name = `Flights`
    )->add_sheet( val    = lt_bookings
                  name   = `Bookings`
                  layout = VALUE #( freeze_header = abap_true
                                    table_style   = `TableStyleMedium2`
                                    t_column      = VALUE #( ( name = `BOOKID` header = `Booking` )
                                                             ( name = `PRICE`  header = `Price` format = `#,##0.00` )
                                                             ( name = `FLDATE` header = `Date` width = 14 ) ) )
    )->get_xlsx( ).

" Reading: the sheets, a sheet as a typed table, as a table of strings, cell by cell
DATA(lo_book)  = zabaputil_cl_util_util_xlsx=>factory_by_xlsx( lv_book ).
DATA(lt_names) = lo_book->get_sheet_names( ).                 " => ( 'Flights' 'Bookings' )
lo_book->get_table( EXPORTING sheet  = `Flights`
                    IMPORTING result = lt_flights ).
DATA(lr_any)   = lo_book->get_table_ref( index = 2 ).         " columns named after the header row
DATA(lt_cells) = lo_book->get_cells( sheet = `Bookings` ).    " row, col, kind, value

" A block that starts in B3, as an Excel table with a name, a formula column and a totals row
DATA(lv_report) = zabaputil_cl_util_util_xlsx=>xlsx_by_itab(
    val    = lt_bookings
    layout = VALUE #( start_cell     = `B3`
                      table_style    = `TableStyleMedium2`
                      table_name     = `Bookings`
                      column_stripes = abap_true
                      t_column       = VALUE #( ( name = `BOOKID` header = `Booking` total = `Total` )
                                                ( name = `SEATS`  header = `Seats`   total = `sum` )
                                                ( name = `PRICE`  header = `Price`   format = `#,##0.00` )
                                                ( header = `Amount` formula = `D{row}*E{row}`
                                                  format = `#,##0.00` total = `sum` ) ) ) ).
```
An Excel table can also go without its row stripes (`no_row_stripes`) or its filter buttons (`no_filter`). A totals cell is `sum`, `average`, `count`, `countNums`, `min`, `max`, `stdDev`, `var` or a label; in a formula `{row}` stands for the number of the row.

A number is written as a number, a date as a date, a time as a time, a timestamp as a date with its time, a flag as a boolean; a NUMC keeps its leading zeros. Reading tells a date from a number by the format of its cell and hands it back as `YYYY-MM-DD`. Not covered: formatting cell by cell, formulas in single cells (a formula cell is read with its last value), merged cells, charts, images, `.xls` files, workbooks with a password.

`zabaputil_cl_util_util_context=>conv_get_xlsx_by_itab( lt_flights )` stays the one-sheet writer inside the context class, for a copy that does not carry the XLSX class.

###### Internal Tables
```abap
" Move corresponding rows between tables of different row types
zabaputil_cl_util_util_context=>itab_corresponding(
    EXPORTING val = lt_source
    CHANGING  tab = lt_target ).

" Filter table in place by a substring across all clike fields
zabaputil_cl_util_util_context=>itab_filter_by_val(
    EXPORTING val = `LH`
    CHANGING  tab = lt_flights ).

" Project a flat structure to a list of name/value pairs
DATA(lt_kv) = zabaputil_cl_util_util_context=>itab_get_by_struc( ls_flight ).
" => [ ( name = 'CARRID' value = 'LH' ) ( name = 'CONNID' value = '0400' ) ... ]

" Sort, slice & paginate dynamically
zabaputil_cl_util_util_context=>itab_sort_by(
    EXPORTING fieldname = `PRICE`  descending = abap_true
    CHANGING  tab       = lt_flights ).

DATA(lr_top10) = zabaputil_cl_util_util_context=>itab_slice( tab = lt_flights  from = 1  to = 10 ).

zabaputil_cl_util_util_context=>itab_paginate(
    EXPORTING tab         = lt_flights  page = 2  page_size = 20
    IMPORTING result      = lr_page
              total_count = lv_count
              total_pages = lv_pages ).

" Count rows grouped by a field
DATA(lt_counts) = zabaputil_cl_util_util_context=>itab_count_by( tab = lt_flights  fieldname = `CARRID` ).
" => [ ( n = 'LH' v = '42' ) ( n = 'AA' v = '17' ) ... ]

" Aggregations
DATA(lv_total)    = zabaputil_cl_util_util_context=>itab_sum_by(       tab = lt_flights  fieldname = `PRICE` ).
DATA(lt_carriers) = zabaputil_cl_util_util_context=>itab_distinct(     tab = lt_flights  fieldname = `CARRID` ).
DATA(lt_sums)     = zabaputil_cl_util_util_context=>itab_group_sum_by( tab = lt_flights  group_by = `CARRID`  sum_by = `PRICE` ).

" Search and reverse
DATA(lv_found) = zabaputil_cl_util_util_context=>itab_contains( tab = lt_flights  fieldname = `CARRID`  val = `LH` ).
zabaputil_cl_util_util_context=>itab_reverse( CHANGING tab = lt_flights ).
```

###### Data Compare & Access
```abap
" Deep equality for any two values
DATA(lv_same) = zabaputil_cl_util_util_context=>data_equals( a = ls_before  b = ls_after ).

" Field-by-field diff of two structures
DATA(lt_diff) = zabaputil_cl_util_util_context=>data_diff( old = ls_before  new = ls_after ).
" => [ ( fieldname = 'PRICE' old_value = '100' new_value = '120' ) ... ]

" Read/write nested fields by path
DATA(lv_city) = zabaputil_cl_util_util_context=>data_get_by_path( data = ls_order  path = `CUSTOMER-ADDRESS-CITY` ).
zabaputil_cl_util_util_context=>data_set_by_path(
    EXPORTING path  = `CUSTOMER-ADDRESS-CITY`  value = `Berlin`
    CHANGING  data  = ls_order ).

" Is a value in any component of a structure
DATA(lv_in) = zabaputil_cl_util_util_context=>data_contains_value( struct = ls_order  val = `Berlin` ).

" A flat character-like structure as a fixed-width record and back
DATA(lv_record) = zabaputil_cl_util_util_context=>conv_struct_to_text( ls_record ).
zabaputil_cl_util_util_context=>conv_text_to_struct( EXPORTING val    = lv_record
                                                     IMPORTING result = ls_record ).
```

###### Range & Token Filters
```abap
" Build select-options ranges programmatically
DATA(ls_eq) = zabaputil_cl_util_util_range=>eq( `LH` ).        " I EQ 'LH'
DATA(ls_bt) = zabaputil_cl_util_util_range=>bt( low = `100` high = `200` ).
DATA(ls_cp) = zabaputil_cl_util_util_range=>cp( `LH*` ).        " I CP 'LH*'
DATA(ls_ne) = zabaputil_cl_util_util_range=>ne( `XX` ).         " E EQ 'XX'

" Token strings (e.g. from a UI search field) <-> ranges
DATA(ls_range) = zabaputil_cl_util_util_context=>filter_get_range_by_token( `>=100` ).
DATA(lt_token) = zabaputil_cl_util_util_context=>filter_get_token_t_by_range_t( lt_range ).

" Apply a multi-field filter on an internal table in place
zabaputil_cl_util_util_context=>filter_itab(
    EXPORTING filter = lt_filter
    CHANGING  val    = lt_flights ).
```

###### Messages
```abap
" Resolve any message-like input (sy, exception, T100 record, ...) to a single text
DATA(lv_text) = zabaputil_cl_util_util_msg=>msg_get_text( sy ).

" Get the current sy-msg* as a typed message table (type, id, number, text, ...)
DATA(lt_msg)  = zabaputil_cl_util_util_msg=>msg_get_by_sy( ).

" Map an arbitrary value to a message text via a configurable mapping
DATA(lv_mapped) = zabaputil_cl_util_util_msg=>msg_map( name = `STATUS` ).

" Resolve a T100 message with placeholders
DATA(lv_t100) = zabaputil_cl_util_util_context=>text_get( msgid = `ZMY_MESSAGES`  msgno = `001`  v1 = `42` ).

" Domain fixed values as text (enum-style)
DATA(lv_text) = zabaputil_cl_util_util_context=>enum_to_text( domain = `ZSTATUS`  value = `A` ). " => 'Active'
DATA(lt_all)  = zabaputil_cl_util_util_context=>enum_get_all( domain = `ZSTATUS` ).
```

###### Timestamps
```abap
DATA(lv_now)  = zabaputil_cl_util_util_context=>time_get_timestampl( ).
DATA(lv_past) = zabaputil_cl_util_util_context=>time_subtract_seconds( time = lv_now  seconds = 3600 ).
DATA(lv_next) = zabaputil_cl_util_util_context=>time_add_seconds(      time = lv_now  seconds = 60 ).
DATA(lv_diff) = zabaputil_cl_util_util_context=>time_diff_seconds(     time_from = lv_past  time_to = lv_now ).
DATA(lv_date) = zabaputil_cl_util_util_context=>time_get_date_by_stampl( lv_now ).
DATA(lv_time) = zabaputil_cl_util_util_context=>time_get_time_by_stampl( lv_now ).

" Build a timestampl from date/time
DATA(lv_stmp) = zabaputil_cl_util_util_context=>time_get_stampl_by_date_time(
    date = sy-datum
    time = sy-uzeit ).

" Date <-> string with format pattern
DATA(lv_iso)  = zabaputil_cl_util_util_context=>conv_date_to_string(   val = sy-datum    format = `YYYY-MM-DD` ).
DATA(lv_dat)  = zabaputil_cl_util_util_context=>conv_string_to_date(   val = `2024-03-15` format = `YYYY-MM-DD` ).

" Stopwatch - measure runtime in milliseconds
DATA(lv_start) = zabaputil_cl_util_util_context=>time_measure_start( ).
" ... do work ...
DATA(lv_ms)    = zabaputil_cl_util_util_context=>time_measure_stop( lv_start ).

" Time zones
DATA(lv_tz) = zabaputil_cl_util_util_context=>time_get_user_timezone( ).
zabaputil_cl_util_util_context=>time_stampl_to_tz(
    EXPORTING val  = lv_now
              tz   = `CET`
    IMPORTING date = lv_date
              time = lv_time ).
DATA(lv_stamp) = zabaputil_cl_util_util_context=>time_stampl_from_tz( date = lv_date  time = lv_time  tz = `CET` ).
```

###### Calendar & Workdays
```abap
DATA(lv_wd)   = zabaputil_cl_util_util_context=>cal_get_weekday( sy-datum ).  " 1 = Monday ... 7 = Sunday
DATA(lv_we)   = zabaputil_cl_util_util_context=>cal_is_weekend(  sy-datum ).
DATA(lv_work) = zabaputil_cl_util_util_context=>cal_is_workday(  sy-datum ).  " optional: calendar_id for factory calendars

" Workday arithmetic
DATA(lv_due)  = zabaputil_cl_util_util_context=>cal_add_workdays(   date = sy-datum  days = 5 ).
DATA(lv_days) = zabaputil_cl_util_util_context=>cal_count_workdays( date_from = lv_start_date  date_to = lv_end_date ).
```

###### Barcodes (GS1)
```abap
" Parse a scanned GS1-128 / GS1 DataMatrix / GS1 QR code (raw with GS separators or human-readable)
DATA(lt_gs1) = zabaputil_cl_util_util_context=>barcode_gs1_parse( `(01)09506000134352(17)251231(10)ABC123` ).
" => ai = `01` title = `GTIN` value = `09506000134352`
"    ai = `17` title = `USE BY or EXPIRY` value = `251231` date = 20251231
"    ai = `10` title = `BATCH/LOT` value = `ABC123`

" Scanner sends `|` instead of GS? Pass it as separator
lt_gs1 = zabaputil_cl_util_util_context=>barcode_gs1_parse( val = lv_scan  separator = `|` ).

" Read single values - a three-digit AI also finds the measure AIs (3103 = kg with 3 decimals)
DATA(lv_batch)  = zabaputil_cl_util_util_context=>barcode_gs1_get_value( t_gs1 = lt_gs1  ai = `10` ).
DATA(lv_weight) = zabaputil_cl_util_util_context=>barcode_gs1_get_value( t_gs1 = lt_gs1  ai = `310` ).

" Build the element string for a label (GS after variable-length fields)
DATA(lv_code)  = zabaputil_cl_util_util_context=>barcode_gs1_build( lt_gs1 ).
DATA(lv_text)  = zabaputil_cl_util_util_context=>barcode_gs1_build( t_gs1 = lt_gs1  human_readable = abap_true ).

" Check digits of GTIN, GLN, SSCC
DATA(lv_digit) = zabaputil_cl_util_util_context=>barcode_gs1_calc_check_digit( `0950600013435` ). " => '2'
DATA(lv_ok)    = zabaputil_cl_util_util_context=>check_is_gs1_check_digit( `09506000134352` ).    " => abap_true
```

###### Barcodes (own formats)
```abap
" A label that is not GS1: describe its fields once, then split every scan with it.
" Fields with a separator between them - the n-th part is the n-th field
DATA(lt_value) = zabaputil_cl_util_util_context=>barcode_split_separator(
    val       = `4711|LOT42|12`
    separator = `|`
    t_field   = VALUE #( ( name = `MATERIAL` ) ( name = `BATCH` ) ( name = `QUANTITY` optional = abap_true ) ) ).
" => name = `MATERIAL` value = `4711`, name = `BATCH` value = `LOT42`, name = `QUANTITY` value = `12`

" Fields at fixed places - pos counts from 1, len 0 takes the rest, padding is dropped
lt_value = zabaputil_cl_util_util_context=>barcode_split_position(
    val     = `0004711LOT42A012`
    t_field = VALUE #( ( name = `MATERIAL` pos = 1 len = 7 ) ( name = `BATCH` pos = 8 len = 6 ) ( name = `QUANTITY` pos = 14 ) ) ).

" Fields that say what they are by a prefix - one per scan, or several with GS (or `separator`) between them
lt_value = zabaputil_cl_util_util_context=>barcode_split_prefix(
    val     = `Q12`
    t_field = VALUE #( ( name = `MATERIAL` prefix = `P` optional = abap_true ) ( name = `QUANTITY` prefix = `Q` optional = abap_true ) ) ).
" => name = `QUANTITY` value = `12`

" A missing field that is not optional and a value longer than len raise zabaputil_cx_util_util_error
```

###### Error Handling
```abap
" Raise exception conditionally
zabaputil_cl_util_util_context=>x_check_raise( when = xsdbool( sy-subrc <> 0 ) ).

" Raise exception directly
zabaputil_cl_util_util_context=>x_raise( 'Something went wrong' ).

" Get last T100 message from exception
TRY.
    " ...
  CATCH cx_root INTO DATA(lx_error).
    DATA(lv_msg) = zabaputil_cl_util_util_context=>x_get_last_t100( lx_error ).
ENDTRY.
```

###### Context
```abap
DATA(lv_user)  = zabaputil_cl_util_util_context=>context_get_user_tech( ). " => 'DEVELOPER'
DATA(lv_cloud) = zabaputil_cl_util_util_context=>check_abap_cloud( ). " => abap_true / abap_false
DATA(lt_stack) = zabaputil_cl_util_util_context=>context_get_callstack( ).

" User details - cl_abap_context_info on Cloud, USR01/USER_ADDR/ADR6 on-premise
DATA(ls_user) = zabaputil_cl_util_util_context=>context_get_user_info( ).
" => uname, name_formatted, email, langu, timezone, date_format, decimal_format
```

###### HTTP Handler
```abap
" On-Premise
DATA(lo_http) = zabaputil_cl_util_util_http=>factory( server = lo_server ).

" ABAP Cloud
DATA(lo_http) = zabaputil_cl_util_util_http=>factory_cloud( req = lo_req  res = lo_res ).

" Unified API - works the same in both environments
DATA(ls_req_info) = lo_http->get_req_info( ).  " method, body, path, params
DATA(lv_body)     = lo_http->get_cdata( ).
DATA(lv_method)   = lo_http->get_method( ).
lo_http->set_cdata( lv_json ).
lo_http->set_status( code = 200  reason = 'OK' ).
```

###### Language Models
```abap
" Claude by default: claude-opus-5-5 on api.anthropic.com - the key in the destination where the platform allows it
DATA(ls_config) = zabaputil_cl_util_util_ai=>config_default( zabaputil_cl_util_util_ai=>cs_provider-anthropic ).
ls_config-destination = `ZANTHROPIC`.
DATA(ls_answer) = zabaputil_cl_util_util_ai=>complete( prompt = `Summarize this note: ...`  config = ls_config ).
IF ls_answer-refused = abap_false.
  " ls_answer-text, -input_tokens, -output_tokens
ENDIF.

" A conversation with an OpenAI-compatible endpoint (Generative AI Hub, Azure OpenAI, Ollama)
ls_config = zabaputil_cl_util_util_ai=>config_default( zabaputil_cl_util_util_ai=>cs_provider-openai ).
ls_config-url   = `https://llm.example.com/v1/chat/completions`.
ls_config-model = `my-model`.
ls_config-json  = abap_true.
ls_answer = zabaputil_cl_util_util_ai=>chat( config   = ls_config
                                        messages = VALUE #( ( role = `system` content = `Extract the fields as JSON.` )
                                                            ( role = `user`   content = lv_mail ) ) ).

" The ABAP AI SDK with an intelligent scenario of the system
ls_config = zabaputil_cl_util_util_ai=>config_default( zabaputil_cl_util_util_ai=>cs_provider-islm ).
ls_config-islm_scenario = `ZMY_SCENARIO`.
ls_answer = zabaputil_cl_util_util_ai=>complete( prompt = `...`  config = ls_config ).
```
The answer of a model is text: show it escaped, and check what you take from it - never run it. The ISLM path calls the SDK by name, as SAP's tutorials name it; it has not been run on a system yet.

###### Logging
```abap
DATA(lo_log) = NEW zabaputil_cl_util_util_log( ).
lo_log->info(    `Step 1 completed` ).
lo_log->warning( `Cache miss, falling back` ).
lo_log->error(   `Step 3 failed` ).
lo_log->success( `Done` ).

" Add an exception directly
TRY.
    " ...
  CATCH cx_root INTO DATA(lx).
    lo_log->add( lx ).
ENDTRY.

IF lo_log->has_error( ) = abap_true.
  " ...
ENDIF.

DATA(lv_csv_log)  = lo_log->to_csv( ).   " Export as CSV
DATA(lv_xlsx_log) = lo_log->to_xlsx( ).  " Export as XLSX
DATA(lt_messages) = lo_log->to_msg( ).   " Get as message table
DATA(lv_text)     = lo_log->to_string( ).
```

###### Application Log (BAL)
```abap
" Search application logs
DATA(lt_logs) = zabaputil_cl_util_util_context=>bal_search(
    object    = `ZMY_APP`
    date_from = lv_start_date ).
" msg_count of each header: its number of messages (Standard ABAP)

" The messages of one log, by the handle the search returned
DATA(lt_msgs) = zabaputil_cl_util_util_context=>bal_read_by_handle( lt_logs[ 1 ]-log_handle ).

" Read the latest message / messages of a specific type
DATA(ls_last)   = zabaputil_cl_util_util_context=>bal_read_latest(  object = `ZMY_APP`  subobject = `IMPORT`  id = `RUN1` ).
DATA(lt_errors) = zabaputil_cl_util_util_context=>bal_read_by_type( object = `ZMY_APP`  subobject = `IMPORT`  id = `RUN1`  msg_type = `E` ).
DATA(lv_count)  = zabaputil_cl_util_util_context=>bal_count(        object = `ZMY_APP`  subobject = `IMPORT`  id = `RUN1` ).

" Housekeeping: delete logs older than N days
zabaputil_cl_util_util_context=>bal_delete_before( object = `ZMY_APP`  days = 30 ).
```

###### Locks (Enqueue/Dequeue)
```abap
" Set / check / release a lock
DATA(lv_locked) = zabaputil_cl_util_util_context=>lock_set( `ZMY_LOCK_OBJECT` ).
DATA(lv_is)     = zabaputil_cl_util_util_context=>lock_is_locked( `ZMY_LOCK_OBJECT` ).
DATA(lv_owner)  = zabaputil_cl_util_util_context=>lock_get_owner( `ZMY_LOCK_OBJECT` ).
zabaputil_cl_util_util_context=>lock_delete( `ZMY_LOCK_OBJECT` ).

" Retry until the lock is available (5 retries, 500 ms delay by default)
DATA(lv_got_it) = zabaputil_cl_util_util_context=>lock_set_wait( val = `ZMY_LOCK_OBJECT`  retries = 10 ).

" Read current lock entries
DATA(lt_locks) = zabaputil_cl_util_util_context=>lock_read( lock_object = `ZMY_LOCK_OBJECT` ).

" A module name from a request: check it is the lock module of an active lock object first
IF zabaputil_cl_util_util_context=>lock_check_function( lv_module ) = abap_true.
  zabaputil_cl_util_util_context=>lock_call_function( EXPORTING val     = lv_module
                                                           t_param = lt_param
                                                 IMPORTING result  = DATA(lv_ok)
                                                           message = DATA(lv_why) ).  " `...: locked by JDOE`
ENDIF.

" Value lists of a lock display: lock objects with their tables, clients, users
DATA(lt_objects) = zabaputil_cl_util_util_context=>lock_get_objects( t_name = VALUE #( ( sign = `I` option = `CP` low = `EZ*` ) ) ).
DATA(lt_clients) = zabaputil_cl_util_util_context=>sys_get_clients( ).
DATA(lt_users)   = zabaputil_cl_util_util_context=>user_get_list( max_rows = 200 ).
```

###### ZIP
```abap
" Pack files into a ZIP archive
DATA(lv_zip) = zabaputil_cl_util_util_context=>zip_pack( VALUE #(
    ( name = `data.json`  content = lv_json_x )
    ( name = `readme.txt` content = lv_text_x ) ) ).

" Unpack a ZIP archive
DATA(lt_files) = zabaputil_cl_util_util_context=>zip_unpack( lv_zip ). " => name + content per file
```

###### Compression (DEFLATE / zlib)
```abap
" Raw DEFLATE (RFC 1951), as CL_ABAP_GZIP writes it
DATA(lv_deflated) = zabaputil_cl_util_util_context=>gzip_compress( lv_bytes ).
DATA(lv_bytes2)   = zabaputil_cl_util_util_context=>gzip_decompress( lv_deflated ).

" A zlib stream (RFC 1950): header, DEFLATE data, Adler-32 - what PDF and PNG use
DATA(lv_zlib)   = zabaputil_cl_util_util_context=>zlib_compress( lv_bytes ).
DATA(lv_bytes3) = zabaputil_cl_util_util_context=>zlib_decompress( lv_zlib ).
DATA(lv_adler)  = zabaputil_cl_util_util_context=>hash_adler32( lv_bytes ). " => 4 bytes

" The Unicode code points of a text
DATA(lt_codepoints) = zabaputil_cl_util_util_context=>c_get_codepoints( `A` ). " => 65
```

###### PDF
PDF files, forms, barcodes, PDF/A and Factur-X in plain ABAP are a repository of their own since 2026-11: [abap-util/abap-pdf](https://github.com/abap-util/abap-pdf). It carries a trimmed copy of the context class of this catalog for its system calls.

###### Transport Requests
```abap
DATA(lt_requests) = zabaputil_cl_util_util_context=>tr_get_user_requests( ).             " my open requests
DATA(lt_objects)  = zabaputil_cl_util_util_context=>tr_get_objects( `DEVK900123` ).
DATA(lv_descr)    = zabaputil_cl_util_util_context=>tr_get_description( `DEVK900123` ).
DATA(lv_released) = zabaputil_cl_util_util_context=>tr_is_released( `DEVK900123` ).

zabaputil_cl_util_util_context=>tr_add_object(
    trkorr   = `DEVK900123`
    object   = `CLAS`
    obj_name = `ZCL_MY_CLASS` ).

" Any requests: select-options on number, owner and text; released ones, tasks, transports of copies on request
DATA(lt_found) = zabaputil_cl_util_util_context=>tr_get_requests( t_owner = VALUE #( ( sign = `I` option = `EQ` low = sy-uname ) )
                                                             t_text  = VALUE #( ( sign = `I` option = `CP` low = `*invoice*` ) ) ).

" Transport of copies: create, copy the objects, release, import into every system of the target
DATA(lv_toc) = zabaputil_cl_util_util_context=>tr_create( text = `Copy of DEVK900123`  target = `/QAS_GROUP/` ).
zabaputil_cl_util_util_context=>tr_copy_objects( source = `DEVK900123`  destination = lv_toc ).
zabaputil_cl_util_util_context=>tr_release( lv_toc ).
LOOP AT zabaputil_cl_util_util_context=>tr_get_target_systems( `/QAS_GROUP/` ) INTO DATA(lv_system).  " `QAS.100`
  " destination: an RFC destination into the target system; wait while the request is not in its queue yet
  DATA(lv_rc) = zabaputil_cl_util_util_context=>tr_import( trkorr           = lv_toc
                                                      target_system    = lv_system
                                                      destination      = lv_system
                                                      max_wait_seconds = 30 ).
ENDLOOP.
```

###### System Utilities
```abap
" Authorization check - an empty activity checks the field alone (objects without ACTVT)
IF zabaputil_cl_util_util_context=>auth_check( object = `S_TCODE`  field = `TCD`  value = `SE38`  activity = `` ) = abap_true.
  " ...
ENDIF.

" Next number from a number range
DATA(lv_number) = zabaputil_cl_util_util_context=>numrange_get_next( object = `ZMY_NR` ).

" Read change documents
DATA(lt_changes) = zabaputil_cl_util_util_context=>changdoc_read(
    objectclass = `ZMY_OBJECT`
    objectid    = lv_object_id ).

" Submit a report as background job
DATA(lv_job) = zabaputil_cl_util_util_context=>job_submit_report( report = `ZMY_REPORT`  variant = `DEFAULT` ).

" ... at a time, every day; or wake the jobs waiting for an event
DATA(ls_job) = zabaputil_cl_util_util_context=>job_submit( report = `ZMY_REPORT`  start_date = sy-datum  start_time = `220000`  period_days = 1 ).
zabaputil_cl_util_util_context=>job_event_raise( `ZMY_EVENT` ).

" One call for both platforms: the report on Standard ABAP, the job template (application job) on ABAP Cloud
ls_job = zabaputil_cl_util_util_context=>job_submit(
    report   = `ZMY_REPORT`
    template = `ZMY_JOB_TEMPLATE`
    job_text = `Nightly import`
    t_param  = VALUE #( ( name = `P_BUKRS` t_range = VALUE #( ( low = `1000` ) ) ) ) ).

" Cancel a job (abort a running one, delete a scheduled one) and the job the code runs in
zabaputil_cl_util_util_context=>job_cancel( jobname = ls_job-jobname  jobcount = ls_job-jobcount ).
DATA(ls_running) = zabaputil_cl_util_util_context=>job_get_runtime_info( ).

" Send an e-mail
zabaputil_cl_util_util_context=>mail_send(
    to      = `mail@example.com`
    subject = `Import finished`
    body    = `<h1>Done!</h1>`
    html    = abap_true ).

" User parameter defaults (SPA/GPA, table USR05)
DATA(lv_plant) = zabaputil_cl_util_util_context=>param_get_user_default( `WRK` ).

" Background job status (table TBTCO; on ABAP Cloud the application job's status)
DATA(lv_status) = zabaputil_cl_util_util_context=>job_get_status( jobname = `ZMY_JOB`  jobcount = lv_jobcount ).
DATA(lv_done)   = zabaputil_cl_util_util_context=>job_status_is_final( lv_status ).

" Interface monitoring, read-only, Standard ABAP: tRFC (SM58), qRFC queues (SMQ1/SMQ2), IDocs (WE02), short dumps (ST22)
DATA(lt_trfc)   = zabaputil_cl_util_util_context=>trfc_search( t_status = VALUE #( ( sign = `I` option = `EQ` low = `SYSFAIL` ) ) ).
DATA(lt_queues) = zabaputil_cl_util_util_context=>qrfc_out_get_overview( ).
DATA(lt_idocs)  = zabaputil_cl_util_util_context=>idoc_search( t_status = VALUE #( ( sign = `I` option = `EQ` low = `51` ) )  date_from = sy-datum ).
DATA(lt_status) = zabaputil_cl_util_util_context=>idoc_get_status( lt_idocs[ 1 ]-docnum ).
DATA(lt_dumps)  = zabaputil_cl_util_util_context=>dump_search( date_from = sy-datum ).

" Workflow inbox (SAP Business Workflow, SAP_WAPI_*), Standard ABAP: the work items, what to decide, the decision
DATA(lt_items)  = zabaputil_cl_util_util_context=>wf_get_worklist( ).
DATA(ls_detail) = zabaputil_cl_util_util_context=>wf_get_detail( lt_items[ 1 ]-workitem_id ).
zabaputil_cl_util_util_context=>wf_decide( workitem_id = ls_detail-workitem_id  decision_key = ls_detail-t_alternative[ 1 ]-key  note = `ok` ).

" The job list (SM37) and the number range intervals (SNRO) - select-options, newest jobs first
DATA(lt_jobs)      = zabaputil_cl_util_util_context=>job_search( t_status = VALUE #( ( sign = `I` option = `EQ` low = `A` ) )  date_from = sy-datum ).
DATA(lt_intervals) = zabaputil_cl_util_util_context=>numrange_get_intervals( t_object = VALUE #( ( sign = `I` option = `CP` low = `Z*` ) ) ).

" Output devices for a print dialog (TSP03D, locked ones left out) and the user's default (SU3)
DATA(lt_printers) = zabaputil_cl_util_util_context=>print_get_printers( ).
DATA(lv_printer)  = zabaputil_cl_util_util_context=>print_get_default_printer( ).

" Generic DB access by table name
DATA(lv_exists) = zabaputil_cl_util_util_context=>db_check_table_exists( `T000` ).
DATA(lr_rows)   = zabaputil_cl_util_util_context=>db_select_by_name( tabname = `T000`  max_rows = 10 ).
DATA(lv_count)  = zabaputil_cl_util_util_context=>db_count_by_name( tabname = `T000` ).

" Function modules, selection variables (STVARV) and the work process - Standard ABAP only
DATA(lv_exists)  = zabaputil_cl_util_util_context=>sys_fm_check_exists( `BAPI_USER_GET_DETAIL` ).
DATA(lv_fm_text) = zabaputil_cl_util_util_context=>sys_fm_get_text( `BAPI_USER_GET_DETAIL` ).
DATA(lv_param)   = zabaputil_cl_util_util_context=>param_get_tvarvc( `ZMY_PARAMETER` ).
DATA(lt_selopt)  = zabaputil_cl_util_util_context=>param_get_tvarvc_range( `ZMY_SELECT_OPTION` ).
DATA(ls_wp)      = zabaputil_cl_util_util_context=>context_get_work_process( ). " => number, pid

" Misc helpers
DATA(lv_dist) = zabaputil_cl_util_util_context=>c_levenshtein( val1 = `kitten`  val2 = `sitting` ). " => 3
DATA(lv_mime) = zabaputil_cl_util_util_context=>file_get_mimetype( `report.xlsx` ).
DATA(lv_val)  = zabaputil_cl_util_util_context=>num_round( val = CONV decfloat34( '2.345' )  decimals = 2 ). " => 2.35
```

###### Parallel Processing
```abap
" every task implements IF_ABAP_PARALLEL (method DO) and carries its input and result in attributes
DATA(lt_result) = zabaputil_cl_util_util_context=>parallel_run( t_task = lt_tasks  tasks = 4 ).
LOOP AT lt_result INTO DATA(ls_result).
  DATA(lo_task) = CAST zcl_my_task( ls_result-task ).  " the copy that ran, with its results
ENDLOOP.

" debugging, or a release without CL_ABAP_PARALLEL: one after the other in this session
lt_result = zabaputil_cl_util_util_context=>parallel_run( t_task = lt_tasks  sequential = abap_true  method = `RUN` ).
```

###### Long Texts (SAPscript)
```abap
DATA(lv_text) = zabaputil_cl_util_util_context=>longtext_read( object = `VBBK`  id = `0001`  name = lv_vbeln ).
zabaputil_cl_util_util_context=>longtext_save(   object = `VBBK`  id = `0001`  name = lv_vbeln  val = lv_text ).
zabaputil_cl_util_util_context=>longtext_delete( object = `VBBK`  id = `0001`  name = lv_vbeln ).

" the line format conversion on its own (132 characters, `*` paragraph, `=` continuation)
DATA(lt_lines) = zabaputil_cl_util_util_context=>longtext_to_lines( lv_text ).
lv_text        = zabaputil_cl_util_util_context=>longtext_from_lines( lt_lines ).
```

###### RFC
```abap
" call any function module by name, parameters and result as JSON - locally or remote
DATA(lv_json) = zabaputil_cl_util_util_context=>rfc_call_dynamic(
    function    = `BAPI_USER_GET_DETAIL`
    params      = `{"USERNAME":"DEVELOPER"}`
    destination = `NONE` ).

" is the destination reachable?
IF zabaputil_cl_util_util_context=>rfc_check_destination( `ZMY_DEST` ) = abap_false.
  zabaputil_cl_util_util_context=>rfc_ping( `ZMY_DEST` ).  " raises with the communication error text
ENDIF.
```

###### BAPI Calls
```abap
" one message table and one LUW contract for every BAPI and function module.
" The message table is any table with the components of BAPIRET2 (TYPE, ID,
" NUMBER, MESSAGE, MESSAGE_V1..4) - BAPIRET2, BAPIRET1, BAPIRETURN1, ...
DATA lt_return   TYPE bapirettab.
DATA lv_is_error TYPE abap_bool.

TRY.
    CALL FUNCTION 'BAPI_USER_CHANGE' ... TABLES return = lt_bapi_return.
    zabaputil_cl_util_util_context=>bapi_msg_add_table( EXPORTING it_table   = lt_bapi_return  " PROTT, MESG, BAPIRET1/2, ...
                                                   CHANGING  ct_bapiret = lt_return ).
  CATCH cx_root INTO DATA(lx).
    zabaputil_cl_util_util_context=>bapi_msg_add_exception( EXPORTING ix_error   = lx
                                                       CHANGING  ct_bapiret = lt_return ).
ENDTRY.

" error flag from E/A/X, BAPI_TRANSACTION_COMMIT on success, ROLLBACK on error
zabaputil_cl_util_util_context=>bapi_finish( EXPORTING iv_commit   = abap_true
                                        CHANGING  ct_bapiret  = lt_return
                                                  cv_is_error = lv_is_error ).

" further: bapi_msg_add_sy (after EXCEPTIONS error_message), bapi_msg_add_text,
" bapi_msg_add_bapiret2, bapi_check_is_error, bapi_call_function (module by
" name, for one that may not exist in every system)
DATA(lv_number) = zabaputil_cl_util_util_context=>conv_alpha_in( `80001234` ).   " 0080001234

" helpers that know a logistics module (material number fields of a BAPI
" structure, delivery and HU buffers) are in business-api, not here
```

###### MIME Repository, Spool & Forms
```abap
DATA(lv_logo) = zabaputil_cl_util_util_context=>mime_read( `/SAP/PUBLIC/ZMY_APP/logo.png` ).
zabaputil_cl_util_util_context=>mime_save( url = `/SAP/PUBLIC/ZMY_APP/logo.png`  content = lv_logo ).

" spool request (SAPscript, Smart Forms, ABAP list, Adobe form) as PDF
DATA(lv_pdf) = zabaputil_cl_util_util_context=>spool_get_pdf( lv_spool_id ).

" Adobe form as PDF - the components of data are the form interface parameters
lv_pdf = zabaputil_cl_util_util_context=>form_get_pdf( form_name = `ZMY_FORM`  data = ls_form_data ).

" binary tables to xstring (the inverse of conv_get_bintab_by_xstring)
DATA(lv_x) = zabaputil_cl_util_util_context=>conv_get_xstring_by_bintab( val = lt_solix  length = lv_size ).
```

###### Report Variants
```abap
DATA(lt_variants) = zabaputil_cl_util_util_context=>variant_list( `ZMY_REPORT` ).
DATA(lt_values)   = zabaputil_cl_util_util_context=>variant_read( report = `ZMY_REPORT`  variant = `DEFAULT` ).
```

###### ABAP Messaging Channels
```abap
zabaputil_cl_util_util_context=>amc_send( application_id = `ZMY_AMC`  channel_id = `/updates`  message = `refresh` ).
```

###### Attachments (GOS)
```abap
DATA(lv_doc_id) = zabaputil_cl_util_util_context=>gos_attach( object_type = `BUS2012`  object_key = lv_ebeln
                                                         file_name   = `offer.pdf`  content = lv_pdf ).
DATA(lt_files)  = zabaputil_cl_util_util_context=>gos_list( object_type = `BUS2012`  object_key = lv_ebeln ).
DATA(lv_file)   = zabaputil_cl_util_util_context=>gos_read( lt_files[ 1 ]-doc_id ).
zabaputil_cl_util_util_context=>gos_delete( object_type = `BUS2012`  object_key = lv_ebeln  doc_id = lt_files[ 1 ]-doc_id ).
```

###### Business Document Service (BDS)
The documents transaction OAOR shows for a class name, class type (`OT`, `BO`, `CL`) and object key (`CL_BDS_DOCUMENT_SET`):
```abap
DATA(lv_doc_id) = zabaputil_cl_util_util_context=>bds_save( classname       = `ZMY_SIGNATURES`  object_key = lv_key
                                                       file_name       = `SIGNATURE_4711.png`  content = lv_png
                                                       replace_pattern = `SIGNATURE_*`  " deletes the older ones
                                                       register        = abap_true ).   " BDS_LOCL entry from SOFFICEINTEGRATION
DATA(lt_docs)   = zabaputil_cl_util_util_context=>bds_list( classname = `ZMY_SIGNATURES`  object_key = lv_key ).
DATA(lv_file)   = zabaputil_cl_util_util_context=>bds_read( classname = `ZMY_SIGNATURES`  object_key = lv_key  doc_id = lt_docs[ 1 ]-doc_id ).
zabaputil_cl_util_util_context=>bds_delete( classname = `ZMY_SIGNATURES`  object_key = lv_key  doc_id = lt_docs[ 1 ]-doc_id ).

DATA(lt_classes) = zabaputil_cl_util_util_context=>bds_list_classes( `Z*` ).                " BDS_LOCL, for a value help
DATA(lt_keys)    = zabaputil_cl_util_util_context=>bds_list_keys( `ZMY_SIGNATURES` ).      " the objects that have documents
```
`bds_list` returns file name, description, MIME type, size, document class and type, created/changed by and at, and the `doc_id` that `bds_read` and `bds_delete` take - both refuse a `doc_id` that is not a document of the object they are given. `bds_list_keys` reads the link table of the class (`BDS_LOCL`, `BDS_CONN00` by default). `bds_save` and `bds_delete` commit unless `with_commit = abap_false`.

The long text, RFC, MIME, spool, form, variant, AMC, GOS and BDS methods need Standard ABAP; on ABAP Cloud they raise `zabaputil_cx_util_util_error` (`rfc_ping` and `rfc_check_destination` take a BTP destination there).

###### XML Builder
Fluent builder for nested XML / UI5 view fragments.
`__` opens an element (must be closed with `n( )`), `_` writes a self-closing leaf,
`p` adds a single attribute, the `p =` parameter takes an attribute table.
```abap
DATA(lo_view) = zabaputil_cl_util_util_xml=>factory(
  )->__( n = `View` ns = `mvc`
         p = VALUE #( ( n = `xmlns`     v = `sap.m` )
                      ( n = `xmlns:mvc` v = `sap.ui.core.mvc` ) ) ).

DATA(lo_page) = lo_view->__( n = `Page`
  p = VALUE #( ( n = `title`         v = `Hello` )
               ( n = `showNavButton` v = `true` ) ) ).

lo_page->__( `content`
  )->_( n = `Button` p = VALUE #( ( n = `text` v = `Click me` ) )
  )->n( ).  " close <content>

DATA(lv_xml)        = lo_view->stringify( ).
DATA(lv_xml_pretty) = lo_view->stringify( indent = abap_true ).
```

###### Persistence
```abap
" Save any ABAP value under a composite handle (key/value store)
DATA(lv_id) = zabaputil_cl_util_util_db=>save(
    uname  = sy-uname
    handle = `FILTER`
    data   = ls_filter ).

" Load it back
zabaputil_cl_util_util_db=>load_by_handle(
    EXPORTING uname  = sy-uname
              handle = `FILTER`
    IMPORTING result = ls_filter ).

zabaputil_cl_util_util_db=>delete_by_handle( uname = sy-uname  handle = `FILTER` ).
```

#### Renaming
To install abap-util under another name, run the workflow [build_rename](https://github.com/abap-util/technical-api/actions/workflows/build_rename.yaml) with a customer name such as `ZMYUTIL` or a registered namespace such as `/MYNS/`. It swaps the prefix `zabaputil_<type>_util_` for `zmyutil_<type>_` (`zabaputil_cl_util_util_context` becomes `zmyutil_cl_util_context`, `zabaputil_cl_util_ajs` `zmyutil_cl_ajs`) and pushes the result to the branch `rename_<name>`, ready for abapGit. Every object name has at most 30 characters, so even a 10-character name stays within the limit - `test_rename` checks that on every pull request.

#### Development
```bash
npm ci
npm run lint            # abaplint, Standard ABAP (v750)
npm run lint:cloud      # abaplint, ABAP Cloud
npm run downport        # rewrite src/ to 7.02 syntax - what auto_downport pushes to 702
npm run auto_transpile  # transpile to JavaScript
npm run unit            # run the unit tests in Node.js
npm run rename          # rename every object to the longest prefix allowed
npm test                # lint, lint:cloud, rename, auto_transpile and unit in one go
```
`node .github/scripts/sync-check.mjs --consumer <dir>` compares a consumer's renamed copies with their masters here - which methods changed, which exist only in the copy.
The rules every change keeps - compatibility with all three targets, the master-catalog contract, the sync-back - are in [AGENTS.md](AGENTS.md).

#### Documentation
The full API reference with all methods, parameters and further examples lives at **[abap-util.github.io/docs](https://abap-util.github.io/docs/)**.

#### Credits
* [ajson](https://github.com/sbcgua/ajson) (MIT, Copyright (c) 2020 Alexander Tsybulsky) - the classes of `src/00/01`
* [S-RTTI](https://github.com/sandraros/S-RTTI) (MIT, Copyright (c) 2019 sandraros) - the classes of `src/00/02`
* [steampunkification](https://github.com/heliconialabs/steampunkification)

The notices and licences of ajson and S-RTTI are in
[LICENSES-THIRD-PARTY.txt](LICENSES-THIRD-PARTY.txt); a project that vendors those classes takes
that file along.

#### Contribution & Support
Pull requests are welcome - bug fixes, new methods and better documentation alike. If you run into a problem, open an issue.
