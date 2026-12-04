# abap-util API

Every public method of abap-util: a wrapper around the SAP environment - kernel classes, function modules and released APIs behind static ABAP methods that work the same on NetWeaver 7.02, Standard ABAP and ABAP Cloud.

abap-util is consumed as a renamed copy, not as an installed dependency: a project copies the classes it needs into its own namespace. What is listed here is the master of those copies.

## How to read this

- One section per class, one row per public method, in the order of the source.
- **In** are the importing and changing parameters, **Out** the exporting, changing and returning ones, each with its type. `[name]` is optional, `= value` its default.
- A type `ty_...` is a public type of the same class, listed under **Types** at the end of its section; `class=>ty_...` is one of another class.
- Every method is static unless its row says *instance*.
- A method that cannot do its work raises `zabaputil_cx_util_util_error` (no-check) - also where the current environment has no implementation for it.
- This file is generated from the ABAP Doc of the classes (`npm run api`). Change the comment in the class, not this file.

## Classes

| Area | Class | What it is for | Methods |
|---|---|---|---|
| util | [`zabaputil_cl_util_util_ai`](#zabaputil_cl_util_util_ai) | A language model behind one call | 6 |
| util | [`zabaputil_cl_util_util_context`](#zabaputil_cl_util_util_context) | The façade: every wrapper that needs no state, as a static method, sorted by name prefix | 472 |
| util | [`zabaputil_cl_util_util_db`](#zabaputil_cl_util_util_db) | Key / value persistence in table `zabaputil_t_91`: any data, stored as XML under a user and up to three handles | 5 |
| util | [`zabaputil_cl_util_util_http`](#zabaputil_cl_util_util_http) | HTTP in both directions: the request and response of an inbound handler, and an outbound client - `if_http_*` on-premise, `if_web_http_*` on ABAP Cloud | 16 |
| util | [`zabaputil_cl_util_util_log`](#zabaputil_cl_util_util_log) | A message collector: takes messages of any kind and hands them back as table, text, CSV or XLSX | 18 |
| util | [`zabaputil_cl_util_util_msg`](#zabaputil_cl_util_util_msg) | Message handling - kept for callers of the class; the same methods are in the context class | 5 |
| util | [`zabaputil_cl_util_util_range`](#zabaputil_cl_util_util_range) | Builds range rows (select-options) and renders ranges as a WHERE clause | 11 |
| util | [`zabaputil_cl_util_util_xlsx`](#zabaputil_cl_util_util_xlsx) | util - xlsx reader and writer An Excel workbook (.xlsx, Office Open XML) written from internal tables and read into them - no abap2xlsx, no XCO. What the class needs of the system (ZIP, UTF-8, the XML reader, RTTI) it takes from zabaputil_cl_util_util_context, so it runs on every release down to 7.02 and on ABAP Cloud | 31 |
| util | [`zabaputil_cl_util_util_xml`](#zabaputil_cl_util_util_xml) | A fluent builder for XML documents | 11 |
| util | [`zabaputil_cx_util_util_error`](#zabaputil_cx_util_util_error) | The one exception of the catalog (no-check): a text or a cause, the chain of previous exceptions, a full report | 4 |

## zabaputil_cl_util_util_ai

A language model behind one call. Source: [src/zabaputil_cl_util_util_ai.clas.abap](src/zabaputil_cl_util_util_ai.clas.abap)

| Method | What it does | In | Out |
|---|---|---|---|
| `config_default` | The defaults of a provider: endpoint, model, max_tokens, timeout and the version header | `provider` clike | `result` ty_s_config |
| `chat` | Sends the conversation and returns the answer | `messages` ty_t_message<br>`config` ty_s_config | `result` ty_s_answer |
| `complete` | chat( ) with one user message | `prompt` clike<br>`config` ty_s_config | `result` ty_s_answer |
| `request_body` | The JSON body chat( ) sends to an HTTP provider | `messages` ty_t_message<br>`config` ty_s_config | `result` string |
| `request_header` | The header fields chat( ) sends to an HTTP provider | `config` ty_s_config | `result` zabaputil_cl_util_util_context=&gt;ty_t_name_value |
| `answer_parse` | The answer in the body of a response of an HTTP provider | `provider` clike<br>`body` clike | `result` ty_s_answer |

### <a id="zabaputil-cl-util-util-ai-types"></a>Types

| Type | Definition |
|---|---|
| `ty_s_message` | `role` string<br>`content` string |
| `ty_t_message` | STANDARD TABLE OF ty_s_message WITH EMPTY KEY |
| `ty_s_config` | `provider` string<br>`url` string<br>`destination` string<br>`model` string<br>`system` string<br>`max_tokens` i<br>`effort` string<br>`temperature` string<br>`timeout` i<br>`json` abap_bool<br>`fallback` abap_bool<br>`api_key` string<br>`islm_scenario` string<br>`t_header` zabaputil_cl_util_util_context=&gt;ty_t_name_value |
| `ty_s_answer` | `text` string<br>`stop_reason` string<br>`refused` abap_bool<br>`model` string<br>`input_tokens` i<br>`output_tokens` i<br>`status_code` i<br>`raw` string |

## zabaputil_cl_util_util_context

The façade: every wrapper that needs no state, as a static method, sorted by name prefix. Source: [src/zabaputil_cl_util_util_context.clas.abap](src/zabaputil_cl_util_util_context.clas.abap)

[Strings, regular expressions, escaping](#zabaputil-cl-util-util-context-strings-regular-expressions-escaping) · [Validation and checks](#zabaputil-cl-util-util-context-validation-and-checks) · [Conversion, base64, numbers](#zabaputil-cl-util-util-context-conversion-base64-numbers) · [JSON, XML, CSV](#zabaputil-cl-util-util-context-json-xml-csv) · [UUID, hashing, compression](#zabaputil-cl-util-util-context-uuid-hashing-compression) · [URL and outbound HTTP](#zabaputil-cl-util-util-context-url-and-outbound-http) · [Internal tables and data access](#zabaputil-cl-util-util-context-internal-tables-and-data-access) · [Ranges, filters, tokens](#zabaputil-cl-util-util-context-ranges-filters-tokens) · [RTTI and DDIC](#zabaputil-cl-util-util-context-rtti-and-ddic) · [Messages and errors](#zabaputil-cl-util-util-context-messages-and-errors) · [BAPI calls](#zabaputil-cl-util-util-context-bapi-calls) · [Time, calendar, factory calendar](#zabaputil-cl-util-util-context-time-calendar-factory-calendar) · [Currency, units, languages](#zabaputil-cl-util-util-context-currency-units-languages) · [Barcodes](#zabaputil-cl-util-util-context-barcodes) · [Context: user, system, session](#zabaputil-cl-util-util-context-context-user-system-session) · [Database](#zabaputil-cl-util-util-context-database) · [Locks](#zabaputil-cl-util-util-context-locks) · [Application log (BAL)](#zabaputil-cl-util-util-context-application-log-bal) · [Transport requests](#zabaputil-cl-util-util-context-transport-requests) · [Background, parallel, RFC, messaging](#zabaputil-cl-util-util-context-background-parallel-rfc-messaging) · [Files, documents, output](#zabaputil-cl-util-util-context-files-documents-output)

### <a id="zabaputil-cl-util-util-context-strings-regular-expressions-escaping"></a>Strings, regular expressions, escaping

| Method | What it does | In | Out |
|---|---|---|---|
| `c_trim_upper` | Removes leading and trailing whitespace and converts to upper case | `val` clike | `result` string |
| `c_trim` | Removes leading and trailing whitespace including tabs and line breaks | `val` any | `result` string |
| `c_trim_lower` | Removes leading and trailing whitespace and converts to lower case | `val` clike | `result` string |
| `c_contains` | True if the text contains the substring | `val` clike<br>`sub` clike | `result` abap_bool |
| `c_starts_with` | True if the text starts with the prefix | `val` clike<br>`prefix` clike | `result` abap_bool |
| `c_ends_with` | True if the text ends with the suffix | `val` clike<br>`suffix` clike | `result` abap_bool |
| `c_split` | Splits a text at a separator into a table of strings | `val` clike<br>`sep` clike | `result` string_table |
| `c_split_any` | Splits a text at any of several separators into its parts, each one trimmed, empty parts left out | `val` clike<br>`[t_sep]` string_table | `result` string_table |
| `c_join` | Concatenates a table of strings with a separator | `tab` string_table<br>`[sep]` clike = `` | `result` string |
| `c_pad_left` | Fills a text on the left up to a length (default pad character 0) | `val` clike<br>`len` i<br>`[pad]` c = '0' | `result` string |
| `c_pad_right` | Fills a text on the right up to a length | `val` clike<br>`len` i<br>`[pad]` c = ' ' | `result` string |
| `c_truncate` | Cuts a text to a maximum length and ends it with an ellipsis | `val` clike<br>`max` i<br>`[ellipsis]` string = `...` | `result` string |
| `c_substring_safe` | Substring by offset and length that never dumps when either is out of range | `val` clike<br>`[off]` i = 0<br>`[len]` i = -1 | `result` string |
| `c_replace_all` | Replaces every occurrence of a substring | `val` clike<br>`sub` clike<br>`new_val` clike | `result` string |
| `c_is_blank` | True if the text is empty or whitespace only | `val` any | `result` abap_bool |
| `text_edit_mask` | val through an edit mask, as WRITE . | `val` any<br>`mask` clike | `result` string |
| `c_html_to_text` | The text of an HTML fragment: the tags are taken out, a line ends at a break and at the end of a paragraph, a block, a heading, a table row or a list ... | `val` clike | `result` string |
| `text_get` | The text of a message with its variables | `msgid` clike<br>`msgno` clike<br>`[v1]` clike<br>`[v2]` clike<br>`[v3]` clike<br>`[v4]` clike<br>`[langu]` clike = sy-langu | `result` string |
| `c_get_codepoints` | The Unicode code points of a text, one row per character | `val` clike | `result` ty_t_codepoint |
| `c_escape_html` | Escapes a text for HTML | `val` clike | `result` string |
| `c_escape_json` | Escapes a text for a JSON string | `val` clike | `result` string |
| `c_escape_js` | Escape a text for a JavaScript string literal in a script - single- or double-quoted alike | `val` clike | `result` string |
| `c_escape_xml` | Escape a text for an XML attribute value | `val` clike | `result` string |
| `c_unescape_xml` | The text of an XML text node or attribute value with its references resolved | `val` clike | `result` string |
| `c_filter_chars` | The characters of val that occur in allowed, in their order - an allow-list strip for a value that is reflected back somewhere | `val` clike<br>`allowed` clike | `result` string |
| `c_cut_at` | val up to the first occurrence of sub - val itself when sub does not occur (unlike substring_before( ), which answers empty then) | `val` clike<br>`sub` clike | `result` string |
| `c_levenshtein` | Edit distance between two texts | `val1` clike<br>`val2` clike | `result` i |
| `regex_match` | True if the text matches the regular expression | `val` clike<br>`regex` clike | `result` abap_bool |
| `regex_find_all` | All matches of a regular expression in a text | `val` clike<br>`regex` clike | `result` string_table |
| `regex_replace_all` | Replaces every match of a regular expression | `val` clike<br>`regex` clike<br>`new_val` clike | `result` string |
| `c_wrap` | val broken into lines of at most width characters: a line ends at the last blank that still fits, a word longer than width is cut at width | `val` clike<br>`width` i | `result` string_table |
| `c_split_by_length` | val cut into pieces of len characters, the last one as long as what is left | `val` clike<br>`len` i | `result` string_table |
| `text_align` | val in width characters, aligned LEFT, RIGHT or CENTER with blanks | `val` string<br>`width` i<br>`[align]` string = `LEFT` | `result` string |

### <a id="zabaputil-cl-util-util-context-validation-and-checks"></a>Validation and checks

| Method | What it does | In | Out |
|---|---|---|---|
| `check_bound_a_not_initial` | True if the reference is bound and the data behind it is not initial | `val` REF TO data | `result` abap_bool |
| `check_unassign_initial` | True if the reference is not bound or the data behind it is initial | `val` REF TO data | `result` abap_bool |
| `check_is_email` | True if the text has the form of an e-mail address | `val` clike | `result` abap_bool |
| `check_is_numeric_string` | True if the text is a number | `val` clike | `result` abap_bool |
| `check_is_number_text` | Does conv_string_to_number read val as a number, without leaving anything out | `val` clike | `result` abap_bool |
| `check_int_digits` | Is val, surrounding blanks aside, one to nine digits | `val` clike | `result` abap_bool |
| `check_is_date_valid` | True if the text is a date of the calendar in the format named | `val` clike<br>`[format]` clike = `YYYY-MM-DD` | `result` abap_bool |
| `check_is_guid` | True if the text is a UUID with 32 or 36 characters | `val` clike | `result` abap_bool |
| `check_max_length` | True if the text is not longer than the maximum | `val` clike<br>`max` i | `result` abap_bool |
| `check_is_gs1_check_digit` | abap_true if the last digit of val is the correct GS1 check digit | `val` clike | `result` abap_bool |
| `check_abap_cloud` | True if the system is ABAP Cloud - decided once by whether the classic DDIC can be described |  | `result` abap_bool |

### <a id="zabaputil-cl-util-util-context-conversion-base64-numbers"></a>Conversion, base64, numbers

| Method | What it does | In | Out |
|---|---|---|---|
| `conv_get_as_data_ref` | Returns a reference to the data passed in | `val` data | `result` REF TO data |
| `boolean_check_by_data` | True if the data object is typed with one of the boolean DDIC types (abap_bool, xfeld, flag, ...) | `val` any | `result` abap_bool |
| `boolean_abap_2_json` | Renders abap_true / abap_false as the JSON literals true / false | `val` any | `result` string |
| `boolean_check_by_name` | True if the type name is one of the boolean DDIC types | `val` string | `result` abap_bool |
| `conv_copy_ref_data` | Creates a copy of the data behind a reference and returns a reference to it | `from` any | `result` REF TO data |
| `conv_get_xstring_by_data_uri` | The content of a data URI (data:[mime][;base64],payload) - see conv_get_file_by_data_uri | `val` clike | `result` xstring |
| `conv_get_file_by_data_uri` | A data URI (RFC 2397, data:[mime][;charset=...][;base64],payload) as MIME type and content | `val` clike<br>`[file_name]` clike | `result` ty_s_data_uri |
| `conv_exit` | Run a conversion exit: CONVERSION_EXIT_&lt;convexit&gt;_INPUT, or _OUTPUT | `convexit` clike<br>`[output]` abap_bool = abap_false<br>`[from]` any<br>`value` data | `value` data |
| `conv_string_to_date` | Parses a date given as text in the format named (default YYYY-MM-DD) | `val` clike<br>`[format]` clike = `YYYY-MM-DD` | `result` d |
| `conv_date_to_string` | Renders a date as text in the format named (default YYYY-MM-DD) | `val` d<br>`[format]` clike = `YYYY-MM-DD` | `result` string |
| `conv_number_to_string` | Renders a number as text with a number of decimals and an optional thousands separator | `val` numeric<br>`[decimals]` i = -1<br>`[sep_thousands]` c = ''<br>`[sep_decimal]` c = '.' | `result` string |
| `conv_string_to_number` | Parses a number given as text, with either decimal separator | `val` clike | `result` decfloat34 |
| `conv_string_to_time` | A time as a user types it - HH:MM:SS, HH:MM, with AM / PM, or the six digits HHMMSS - as a time | `val` clike | `result` t |
| `conv_get_xstring_by_bintab` | The bytes of a binary table (SOLIX, BAPICONTEN, W3MIME, TLINE holding raw bytes, ...) as one xstring - the inverse of conv_get_bintab_by_xstring | `val` STANDARD TABLE<br>`[length]` i | `result` xstring |
| `conv_alpha_in` | A document or object number in the internal format: a number padded with leading zeros to iv_length, anything else unchanged | `iv_value` clike<br>`[iv_length]` i = 10 | `rv_result` string |
| `conv_alpha_out` | A document or object number as a user reads it: a number without its leading zeros, anything else unchanged | `iv_value` clike | `rv_result` string |
| `conv_number_to_string_short` | A number as short text for a screen: no trailing zeros after the decimal separator, no separator when nothing follows it | `val` numeric<br>`[sep_decimal]` c = ','<br>`[zero_as_blank]` abap_bool = abap_false | `result` string |
| `conv_decode_x_base64` | Decodes base64 text to binary | `val` string | `result` xstring |
| `conv_encode_x_base64` | Encodes binary as base64 text | `val` xstring | `result` string |
| `conv_get_string_by_xstring` | Converts UTF-8 binary to text | `val` xstring | `result` string |
| `conv_get_xstring_by_string` | Converts text to UTF-8 binary | `val` string | `result` xstring |
| `conv_get_bintab_by_xstring` | Cut an XSTRING into the lines of a binary table, as SCMS_XSTRING_TO_BINARY does - without the function module, so it runs on ABAP Cloud too | `val` xstring | `result` STANDARD TABLE |
| `convexit_ext` | Runs the input conversion exit of a field (CONVERSION_EXIT_*_INPUT); no conversion on ABAP Cloud | `name` ty_s_dfies<br>`val` data<br>`result` data | `result` data |
| `conv_get_xlsx_by_itab` | An Excel workbook (Office Open XML) of one sheet: a header row with the component names, then one row per line of val | `val` ANY TABLE | `result` xstring |
| `conv_get_itab_by_xlsx` | Deprecated - raises always | `val` xstring | `result` REF TO data |
| `num_get_statistics` | Count, sum, minimum, maximum, mean, standard deviation and coefficient of variation of a table of numbers (its lines numeric) | `val` ANY TABLE<br>`[sample]` abap_bool = abap_false | `result` ty_s_num_statistics |
| `num_round` | Rounds a number to a number of decimals (half up by default) | `val` decfloat34<br>`[decimals]` i = 0<br>`[mode]` clike = `HALF_UP` | `result` decfloat34 |
| `conv_get_text_by_user` | A value as the current user reads it: a date or a time in the user's format (DATE = USER, TIME = USER), a number with the user's separators (NUMBER = ... | `val` any<br>`[currency]` clike<br>`[unit]` clike<br>`[decimals]` i = -1 | `result` string |
| `conv_struct_to_text` | A flat structure as one text: every component in its full length, one behind the other, nested structures included | `val` any | `result` string |
| `conv_text_to_struct` | The reverse of conv_struct_to_text: val cut into the components of result by their lengths | `val` clike | `result` any |
| `conv_get_string_by_file` | Converts the binary content of a text file to text - UTF-8, else Windows-1252 | `val` xstring | `result` string |
| `value_table_select` | the rows of value table table with the text of its text table in the logon language as last column - unbound when it cannot be read | `table` ty_s_value_table<br>`[max]` i = 500<br>`[pattern]` clike | `result` REF TO data |
| `conv_alpha_in_by_type` | the conversion exit ALPHA of the data element of val, as SAP GUI runs it on input: 4711 into a KUNNR is 0000004711 - else val stays | `val` any | `val` any |
| `conv_to_text` | Renders a value as text - date and time in the format of the user | `val` any | `result` string |
| `value_check` | VALUE CHECK - is val one of the fixed values of its domain or a key of its value table | `val` any | `result` abap_bool |

### <a id="zabaputil-cl-util-util-context-json-xml-csv"></a>JSON, XML, CSV

| Method | What it does | In | Out |
|---|---|---|---|
| `json_stringify` | Serializes any ABAP data to JSON (ajson) | `any` any | `result` string |
| `xml_parse` | Deserializes asXML into ABAP data (transformation ID) | `xml` clike | `any` any |
| `xml_stringify` | Serializes any ABAP data to asXML (transformation ID) | `any` any | `result` string |
| `json_parse` | Deserializes JSON into ABAP data (ajson) | `val` any<br>`data` any | `data` any |
| `xml_srtti_stringify` | Serializes data together with its type description to XML (S-RTTI) | `data` any | `result` string |
| `xml_srtti_parse` | Creates data from XML that carries its own type description (S-RTTI) | `rtti_data` clike | `result` REF TO data |
| `csv_get_cells` | A CSV text as a grid of cell texts, one string_table per row, read by RFC 4180 and nothing converted | `val` string<br>`[separator]` string = `;` | `result` ty_t_csv_cells |
| `csv_escape_cell` | One CSV cell: wrapped in double quotes when it carries the separator, a quote or a line break, quotes doubled | `val` string<br>`[separator]` string = `;` | `result` string |
| `xml_reader_create` | A reader over an XML document, node by node and without building a tree - what a large document (the sheet of a workbook) needs | `val` xstring | `result` REF TO object |
| `xml_reader_next` | The next node of the document: an element opening (name, and its attributes when t_attribute is asked for), its text (value) or its end (name) | `reader` REF TO object | `kind` string<br>`name` string<br>`value` string<br>`t_attribute` ty_t_xml_attribute |
| `xml_srtti_descr` | the S-RTTI descriptor object of a data object - the shipped mirror, or the system's own S-RTTI where it is installed | `data` any | `result` REF TO object |
| `xml_srtti_parse_pair` | The way back for xml_srtti_stringify_pair: one parse per document | `iv_type` clike<br>`iv_data` clike | `result` REF TO data |
| `xml_srtti_stringify_pair` | The S-RTTI descriptor graph and the data of a dynamically typed object as TWO asXML documents | `data` any | `ev_type` string<br>`ev_data` string |
| `entity_select` | the rows of entity - a CDS view entity, or a table or view of the DDIC - as the value help of a field: what @Consumption.valueHelpDefinition names | `entity` clike<br>`[max]` i = 500<br>`[column]` clike<br>`[pattern]` clike | `result` REF TO data |

### <a id="zabaputil-cl-util-util-context-uuid-hashing-compression"></a>UUID, hashing, compression

| Method | What it does | In | Out |
|---|---|---|---|
| `uuid_get_c32` | Creates a UUID, 32 characters (cl_system_uuid, then GUID_CREATE) |  | `result` string |
| `uuid_get_c22` | Creates a UUID, 22 characters (base64) |  | `result` string |
| `zip_pack` | Packs files (name, content) into a ZIP archive | `files` ty_t_zip_file | `result` xstring |
| `zip_unpack` | Unpacks a ZIP archive into files (name, content) | `val` xstring | `result` ty_t_zip_file |
| `zip_load` | A ZIP archive opened, its files unpacked one at a time with zip_get( ) - for an archive of which a few files are read | `val` xstring | `result` REF TO object |
| `zip_names` | the names of the files of an archive opened with zip_load( ) | `zip` REF TO object | `result` string_table |
| `zip_get` | one file of an archive opened with zip_load( ), unpacked - raises for a name the archive does not have, or a file that cannot be unpacked | `zip` REF TO object<br>`name` clike | `result` xstring |
| `gzip_compress` | DEFLATE (RFC 1951) of bytes, without any header - what CL_ABAP_GZIP writes | `val` xstring | `result` xstring |
| `gzip_decompress` | The bytes of a DEFLATE stream (RFC 1951, no header) | `val` xstring | `result` xstring |
| `zlib_compress` | A zlib stream (RFC 1950): the two header bytes 78 9C, the DEFLATE data and the Adler-32 of the input | `val` xstring | `result` xstring |
| `zlib_decompress` | The bytes of a zlib stream (RFC 1950) | `val` xstring | `result` xstring |
| `hash_adler32` | Adler-32 of bytes, as four bytes in network byte order - the checksum that ends a zlib stream | `val` xstring | `result` xstring |
| `uuid_get_c36` | Creates a UUID, 36 characters with hyphens |  | `result` string |
| `uuid_conv_c32_to_c36` | Converts a UUID from 32 characters to 36 with hyphens | `val` clike | `result` string |
| `uuid_conv_c36_to_c32` | Converts a UUID from 36 characters with hyphens to 32 | `val` clike | `result` string |
| `uuid_conv_c32_to_c22` | The URL-safe base64 form (A-Z a-z 0-9 - _) of a c32 UUID | `val` clike | `result` string |
| `uuid_conv_c22_to_c32` | The inverse of uuid_conv_c32_to_c22 - same alphabet, see there | `val` clike | `result` string |
| `hash_calculate` | Hash of a text as hex (SHA-256 by default) | `val` clike<br>`[algorithm]` clike = `SHA256` | `result` string |
| `hash_calculate_raw` | The hash of bytes, as bytes - MD5, SHA1, SHA256, . | `val` xstring<br>`[algorithm]` clike = `SHA256` | `result` xstring |
| `hash_hmac` | HMAC of a text with a key as hex (SHA-256 by default) | `val` clike<br>`key` clike<br>`[algorithm]` clike = `SHA256` | `result` string |
| `hash_checksum` | A checksum of a text for a cache validator, not a cryptographic hash | `val` clike | `result` string |
| `hash_string` | A digest of a text for EQUALITY comparisons only | `val` clike | `result` string |

### <a id="zabaputil-cl-util-util-context-url-and-outbound-http"></a>URL and outbound HTTP

| Method | What it does | In | Out |
|---|---|---|---|
| `url_param_get` | Reads one parameter out of the query string of a URL | `val` clike<br>`url` clike | `result` string |
| `url_param_create_url` | Builds a query string from a table of name / value pairs | `t_params` ty_t_name_value | `result` string |
| `url_param_set` | Sets one parameter in the query string of a URL | `url` string<br>`name` string<br>`value` string | `result` string |
| `url_param_get_tab` | Splits the query string of a URL into a table of name / value pairs | `val` clike | `result` ty_t_name_value |
| `app_get_url` | URL that starts an abap2UI5 app class, built from the parts of the current browser location | `classname` clike<br>`origin` clike<br>`pathname` clike<br>`search` clike<br>`[hash]` clike | `result` string |
| `app_get_url_source_code` | ADT URL of the source code of a class | `classname` clike<br>`origin` clike | `result` string |
| `url_encode` | Percent-encodes a text for a URL | `val` clike | `result` string |
| `url_decode` | Decodes a percent-encoded text | `val` clike | `result` string |
| `url_get_origin` | The origin (scheme, host, port) of an absolute URL - `https://host[:port]` or the protocol-relative `//host` | `val` clike | `result` string |
| `url_get_authority` | The bare host[:port] authority of an Origin, Referer or Host value | `val` clike | `result` string |
| `http_check_etag_match` | Whether an If-None-Match header matches the current ETag | `if_none_match` clike<br>`etag` clike | `result` abap_bool |
| `http_get` | Sends a GET request to a URL and returns status, headers and body | `url` clike<br>`[t_header]` ty_t_name_value | `result` ty_s_http_response |
| `http_post` | Sends a POST request with a body to a URL and returns status, headers and body | `url` clike<br>`body` clike<br>`[content_type]` clike = `application/json`<br>`[t_header]` ty_t_name_value | `result` ty_s_http_response |
| `url_unescape_x` | the bytes of percent-encoded val - %XX is the byte XX, every other character its UTF-8, a + stays a + (the data of a data URI, RFC 2397; not a form ... | `val` string | `result` xstring |
| `url_escape` | val for a URL: every byte of its UTF-8 but the unreserved characters A-Z a-z 0-9 - _  | `val` string | `result` string |

### <a id="zabaputil-cl-util-util-context-internal-tables-and-data-access"></a>Internal tables and data access

| Method | What it does | In | Out |
|---|---|---|---|
| `expand_components` | Resolves the includes of a component table recursively, at most 16 levels deep | `val` abap_component_tab<br>`[depth]` i = 0 | `result` abap_component_tab |
| `unassign_object` | Dereferences a data reference to an object reference; initial if the reference is not bound | `val` any | `result` REF TO object |
| `unassign_data` | Dereferences a data reference to its value; initial if the reference is not bound | `val` any | `result` REF TO data |
| `itab_get_itab_by_csv` | separator: the character between the cells, `;` as before the parameter existed (`,` or a tab for files of other locales) | `val` string<br>`[separator]` string = `;` | `result` REF TO data |
| `itab_get_csv_by_itab` | separator as in itab_get_itab_by_csv | `val` any<br>`[separator]` string = `;` | `result` string |
| `itab_corresponding` | Appends the rows of one table to another with MOVE-CORRESPONDING | `val` STANDARD TABLE<br>`tab` STANDARD TABLE | `tab` STANDARD TABLE |
| `itab_filter_by_val` | Deletes the rows in which no field, or none of the fields named, contains the search text | `val` clike<br>`[fields]` string_table<br>`[ignore_case]` abap_bool = abap_false<br>`tab` STANDARD TABLE | `tab` STANDARD TABLE |
| `itab_get_by_struc` | Turns a structure into a table of name / value rows, one per elementary component | `val` any | `result` ty_t_name_value |
| `itab_filter_by_t_range` | Deletes the rows of a table that do not match a filter of ranges per field | `val` ty_t_filter_multi<br>`tab` STANDARD TABLE | `tab` STANDARD TABLE |
| `itab_sort_by` | Sorts a table by a field given by name; the sort is stable | `fieldname` clike<br>`[descending]` abap_bool = abap_false<br>`tab` STANDARD TABLE | `tab` STANDARD TABLE |
| `itab_sort_index` | The row numbers in index, brought into the order of the sort fields: a stable merge sort over the components order names, each ascending or descending | `tab` STANDARD TABLE<br>`order` abap_sortorder_tab<br>`index` ty_t_index | `index` ty_t_index |
| `itab_sort_by_order` | tab sorted by several fields, each ascending or descending - stable, see itab_sort_index | `order` abap_sortorder_tab<br>`tab` STANDARD TABLE | `tab` STANDARD TABLE |
| `itab_slice` | Rows from index to index of a table | `tab` STANDARD TABLE<br>`[from]` i = 1<br>`[to]` i = 0 | `result` REF TO data |
| `itab_paginate` | One page of a table, with the total number of rows and pages | `tab` STANDARD TABLE<br>`[page]` i = 1<br>`[page_size]` i = 20 | `result` REF TO data<br>`total_count` i<br>`total_pages` i |
| `itab_to_json` | Serializes an internal table to a JSON array | `val` any | `result` string |
| `itab_from_json` | Deserializes a JSON array into an internal table | `val` clike<br>`data` any | `data` any |
| `itab_count_by` | Number of rows per value of a field | `tab` STANDARD TABLE<br>`fieldname` clike | `result` ty_t_name_value |
| `data_equals` | True if two data objects have the same content, compared component by component | `a` any<br>`b` any | `result` abap_bool |
| `data_diff` | Components of two structures whose values differ, with the old and the new value | `old` any<br>`new` any | `result` ty_t_field_diff |
| `data_get_by_path` | Reads a value out of nested data by a path of component names (A-B-C) | `data` any<br>`path` clike | `result` string |
| `data_set_by_path` | Sets a value in nested data by a path of component names (A-B-C) | `path` clike<br>`value` clike<br>`data` any | `data` any |
| `tab_get_where_by_dfies` | Builds a WHERE clause from the key fields of a row, for the read of its check table | `mv_check_tab_field` string<br>`ms_data_row` REF TO data<br>`it_dfies` ty_t_dfies | `result` string |
| `itab_sum_by` | Sum of a numeric field over all rows | `tab` ANY TABLE<br>`fieldname` clike | `result` decfloat34 |
| `itab_distinct` | The distinct values of a field | `tab` ANY TABLE<br>`fieldname` clike | `result` string_table |
| `itab_group_sum_by` | Sum of a numeric field per value of another field | `tab` ANY TABLE<br>`group_by` clike<br>`sum_by` clike | `result` ty_t_name_value |
| `itab_reverse` | The rows of tab in reverse order | `tab` STANDARD TABLE | `tab` STANDARD TABLE |
| `itab_contains` | abap_true if a row of tab holds val in the component fieldname - without fieldname (or with TABLE_LINE) the row itself is compared | `tab` ANY TABLE<br>`val` any<br>`[fieldname]` clike | `result` abap_bool |
| `data_contains_value` | abap_true if a component of the structure struct equals val | `struct` any<br>`val` any | `result` abap_bool |
| `itab_filter_check_field` | True if the value of one field contains the search text | `field` any<br>`search` string<br>`ignore_case` abap_bool | `result` abap_bool |

### <a id="zabaputil-cl-util-util-context-ranges-filters-tokens"></a>Ranges, filters, tokens

| Method | What it does | In | Out |
|---|---|---|---|
| `filter_itab` | Deletes the rows of a table that do not match the ranges of a filter | `filter` ty_t_filter_multi<br>`val` STANDARD TABLE | `val` STANDARD TABLE |
| `filter_get_multi_by_data` | Builds an empty filter - one entry per component - for a structure or table | `val` data | `result` ty_t_filter_multi |
| `filter_get_data_by_multi` | Keeps the filter entries that have a range or a token | `val` ty_t_filter_multi | `result` ty_t_filter_multi |
| `filter_get_sql_where` | Renders a filter as the WHERE clause of a dynamic SELECT | `val` ty_t_filter_multi | `result` string |
| `filter_get_multi_by_sql_where` | The filters of a WHERE clause written as filter_get_sql_where writes it: conditions on one field joined with OR, those groups joined with AND | `val` clike | `result` ty_t_filter_multi |
| `filter_get_sql_by_sql_string` | Parses a SELECT statement given as text into table name, fields and filter | `val` clike | `result` ty_s_sql |
| `filter_update_tokens` | Applies the added and removed tokens of one filter entry to its token list | `val` ty_t_filter_multi<br>`name` string | `result` ty_t_filter_multi |
| `filter_get_range_t_by_token_t` | Converts a table of tokens to a range table | `val` ty_t_token | `result` ty_t_range |
| `filter_get_range_by_token` | Converts one token (=A, A...B, *A*, &gt;A, ...) to a range row | `val` string | `result` ty_s_range |
| `filter_get_range_by_value` | A range for one value the user typed: CP when it holds a `*`, EQ otherwise - the select-option behaviour of a search field | `val` any | `result` ty_t_range |
| `filter_get_range_t_by_value_t` | A range for a list of values, one line per distinct value - CP for a value with a `*`, EQ otherwise | `val` string_table | `result` ty_t_range |
| `filter_get_token_t_by_range_t` | Converts a range table to a table of tokens | `val` ANY TABLE | `result` ty_t_token |
| `filter_get_token_range_mapping` | The table of token notations and the range options they stand for |  | `result` ty_t_name_value |
| `range_alpha_in` | A range with its numbers in the internal format: low and high of every line through conv_alpha_in, except a pattern (CP, NP) | `val` ty_t_range<br>`[length]` i = 10 | `result` ty_t_range |
| `search_help_select` | the hit list of search help help, its list fields as columns - read without a dialog by F4IF_SELECT_VALUES; unbound when it cannot be read | `help` ty_s_search_help<br>`[max]` i = 500 | `result` REF TO data |
| `sql_like` | a condition column LIKE pattern for a dynamic WHERE: * and + of pattern are the wildcards, % _ # and quotes are escaped | `column` clike<br>`pattern` clike | `result` string |
| `range_to_text` | Renders a range table as readable text, the first three rows | `val` ANY TABLE | `result` string |
| `range_check` | True if a value matches a range table (like IN) | `val` any<br>`range` ANY TABLE | `result` abap_bool |

### <a id="zabaputil-cl-util-util-context-rtti-and-ddic"></a>RTTI and DDIC

| Method | What it does | In | Out |
|---|---|---|---|
| `rtti_get_ref_field` | the reference field of the component comp of struc as the DDIC has it | `struc` any<br>`comp` clike | `result` ty_s_ref_field |
| `rtti_check_serializable` | True if the object implements if_serializable_object (or is not bound) | `val` REF TO object | `result` abap_bool |
| `rtti_get_data_element_text_l` | Long field label of a data element in the logon language | `val` any | `result` string |
| `rtti_get_ddic_type_name` | DDIC name of an elementary type descriptor | `type` REF TO cl_abap_datadescr | `result` string |
| `rtti_get_typedescr_by_data_ref` | Type descriptor of the data a reference points to | `val` REF TO data | `result` REF TO cl_abap_typedescr |
| `rtti_check_table_standard` | Is the data object behind the reference a STANDARD table | `val` REF TO data | `result` abap_bool |
| `rtti_check_wide_numbers` | Whether the data object behind a data reference is, or holds anywhere below it (structure components, table lines - references are not followed), a ... | `val` REF TO data | `result` abap_bool |
| `rtti_get_flat_components` | The components of the FLAT structure behind a data reference - the structure itself, or the line of the STANDARD table it points to | `val` REF TO data | `result` ty_t_flat_comp |
| `rtti_check_namespaced` | Whether the type of the data object behind a data reference names a component with a namespace (`/ABC/FIELD`) | `val` REF TO data | `result` abap_bool |
| `rtti_get_typedescr_by_data` | Type descriptor of a data object | `val` any | `result` REF TO cl_abap_typedescr |
| `rtti_create_sel_tab_type` | Builds the type of a table like the one given, optionally with one more field for a selection flag | `ir_tab` REF TO data<br>`[add_sel_field]` abap_bool = abap_false<br>`[sel_field_name]` clike = `ZZSELKZ` | `result` ty_s_sel_tab_type |
| `rtti_get_t_attri_by_include` | Components of an included structure, includes resolved recursively | `type` REF TO cl_abap_datadescr<br>`[depth]` i = 0 | `result` abap_component_tab |
| `rtti_get_t_ddic_fixed_values` | Fixed values of the domain of a data element with their texts | `rollname` clike<br>`[langu]` clike = sy-langu | `result` ty_t_fix_val |
| `rtti_get_classname_by_ref` | Class name of an object reference | `val` REF TO object | `result` string |
| `rtti_get_intfname_by_ref` | Interface name of the static type of a reference | `in` any | `result` string |
| `rtti_get_ddic_name` | Dictionary name of a type description: its relative name where the type is a dictionary type (the data element of a component, as ... | `type` REF TO cl_abap_typedescr | `result` string |
| `rtti_get_t_attri_by_oref` | Public attributes of an object with their type descriptions | `val` any | `result` abap_attrdescr_tab |
| `rtti_get_t_attri_by_any` | Components of a structure, a table line or a reference to one, includes resolved | `val` any | `result` cl_abap_structdescr=&gt;component_table |
| `rtti_get_t_attri_by_table_name` | Components of a DDIC table or structure given by name | `table_name` any | `result` cl_abap_structdescr=&gt;component_table |
| `rtti_get_type_name` | Relative type name of a data object | `val` any | `result` string |
| `rtti_describe_by_name` | The type of the name - raises zabaputil_cx_util_util_error where there is none, where describe_by_name ends the program | `val` clike | `result` REF TO cl_abap_typedescr |
| `rtti_check_class_exists` | True if a class of that name exists and can be loaded | `val` clike | `result` abap_bool |
| `rtti_create_tab_by_name` | Creates an internal table with the line type of a DDIC table given by name | `val` clike | `result` REF TO data |
| `rtti_create_tab_by_comps` | A standard table whose line is built from components - the structdescr, the tabledescr and the CREATE DATA in one call | `val` abap_component_tab | `result` REF TO data |
| `rtti_get_t_type_node_by_name` | A type of the dictionary - a data element, a structure, a table type - or of a class (ZCL_X=&gt;TY_S_ROW) as nodes | `val` clike<br>`[depth]` i = 4 | `result` ty_t_type_node |
| `rtti_create_data_by_nodes` | Data of a type given as nodes, as rtti_get_t_type_node_by_name reads them or a caller builds them | `val` ty_t_type_node | `result` REF TO data |
| `rtti_create_tab_by_names` | A standard table whose line has one string component per name - the table for a file whose columns are only known when it is read (CSV, XLSX) | `val` string_table | `result` REF TO data |
| `rtti_check_type_exists` | Whether a type of that name exists - a DDIC object, a class, an interface | `val` clike | `result` abap_bool |
| `rtti_check_type_kind_dref` | True if the data object is a data reference | `val` any | `result` abap_bool |
| `rtti_get_type_kind` | Type kind of a data object (cl_abap_typedescr=&gt;typekind_*) | `val` any | `result` string |
| `rtti_check_ref_data` | True if the value is a reference to data, not to an object | `val` any | `result` abap_bool |
| `rtti_tab_get_relative_name` | Name of the line type of a table, or of the table a reference points to | `table` any | `result` string |
| `rtti_check_clike` | True if the data object is character-like | `val` any | `result` abap_bool |
| `rtti_check_table` | True if the data object is an internal table | `val` any | `result` abap_bool |
| `rtti_check_structure` | True if the data object is a structure | `val` any | `result` abap_bool |
| `rtti_check_numeric` | True if the data object has a numeric type | `val` any | `result` abap_bool |
| `rtti_check_typekind_number` | whether a type kind is a number: i, int1, int2, int8, p, f, decfloat16, decfloat34 - the one list the number checks share | `val` clike | `result` abap_bool |
| `rtti_get_comp_as_string` | A component of a structure, by its name, as text without leading and trailing blanks | `val` any<br>`comp` clike | `result` string |
| `enum_to_text` | Text of one fixed value of a domain | `domain` clike<br>`value` clike<br>`[langu]` clike = sy-langu | `result` string |
| `enum_get_all` | All fixed values of a domain with their texts | `domain` clike<br>`[langu]` clike = sy-langu | `result` ty_t_name_value |
| `rtti_get_data_element_texts` | Short, medium and long field label and heading of a data element | `val` clike | `result` ty_s_data_element_text |
| `rtti_get_data_element_text` | One text of a data element, picked from rtti_get_data_element_texts | `val` clike<br>`[type]` clike = `S` | `result` string |
| `rtti_get_classes_impl_intf` | Classes that implement an interface, optionally with their descriptions | `val` clike<br>`[read_description]` abap_bool = abap_false | `result` ty_t_classes |
| `rtti_get_class_impl_intf` | The one class that implements an interface - initial when there is none | `val` clike | `result` string |
| `rtti_create_by_intf` | An instance of the one class that implements an interface (see rtti_get_class_impl_intf) - unbound when there is none | `val` clike | `result` REF TO object |
| `rtti_check_printable` | True if the value can go into a string template - character-like, hex or numeric | `val` any | `result` abap_bool |
| `rtti_get_t_fixvalues` | Fixed values of the domain behind an elementary type descriptor | `elemdescr` REF TO cl_abap_elemdescr<br>`langu` clike | `result` ty_t_fix_val |
| `rtti_get_table_desrc` | Short description of a DDIC table; the table name on ABAP Cloud | `tabname` clike<br>`[langu]` clike | `result` string |
| `rtti_get_t_dfies_by_table_name` | DDIC field list (DFIES) of a table given by name | `table_name` string | `result` ty_t_dfies |
| `rtti_get_s_dfies_by_rollname` | The DDIC field description of a data element - length, type, conversion exit, texts | `val` clike | `result` ty_s_dfies |
| `bus_search_help_default` | Resolves the default of a search help parameter (DDSHFPROP-DEFAULTVAL) as the SAP F4 does | `iv_default` clike | `result` string |
| `bus_search_help_read` | Reads the values a search help offers for a field, as the F4 help would list them | `[iv_max_rows]` i = 0<br>`ms_shlp` ty_shlp_descr<br>`mv_fname` string<br>`mv_table` string<br>`mr_data` REF TO data<br>`mt_result_desc` ty_t_dfies_2<br>`mv_shlpfield` string<br>`mt_data` REF TO data<br>`ms_data_row` REF TO data | `ms_shlp` ty_shlp_descr<br>`mv_fname` string<br>`mv_table` string<br>`mr_data` REF TO data<br>`mt_result_desc` ty_t_dfies_2<br>`mv_shlpfield` string<br>`mt_data` REF TO data<br>`ms_data_row` REF TO data |
| `ddic_get_table_info` | What the dictionary and the repository say about a table | `tabname` clike | `result` ty_s_ddic_table_info |
| `ddic_find_tables` | The names of the active transparent tables a select-option on the name finds (DD02L, TABCLASS TRANSP), sorted by name | `t_name` ty_t_range<br>`[max_rows]` i = 0 | `result` string_table |
| `rtti_check_class_inherits` | abap_true if the class is superclass or inherits from it, over any number of levels | `class` clike<br>`superclass` clike | `result` abap_bool |
| `rtti_check_class_impl_intf` | True if the class implements the interface | `class` clike<br>`intf` clike | `result` abap_bool |
| `rtti_get_class_load_error` | The exception that loading a class raises; initial if it loads or does not exist | `class` clike | `result` REF TO cx_root |
| `rtti_get_ref_type_name` | Name of the type a data reference is typed with | `val` any | `result` string |
| `attri_name_by_ref` | Name of the public attribute of an object that a data reference points to | `app` REF TO object<br>`val` any | `result` string |
| `rtti_get_label` | Field label of the data element a data object is typed with | `val` any | `result` string |
| `rtti_check_boolean` | is the type an ABAP boolean (ABAP_BOOL, XSDBOOLEAN, BOOLE_D, ...) | `val` any | `result` abap_bool |
| `rtti_get_search_help` | Name and field of the search help of a data element; none on ABAP Cloud | `descr` REF TO cl_abap_typedescr | `result` ty_s_search_help |
| `rtti_check_boolean_descr` | True if the type descriptor is one of the boolean DDIC types | `descr` REF TO cl_abap_typedescr | `result` abap_bool |
| `rtti_get_t_comp` | Components of the line type of a table of structures | `val` ANY TABLE | `result` ty_t_comp |
| `rtti_get_label_by_descr` | Field label of the data element behind a type descriptor | `descr` REF TO cl_abap_typedescr | `result` string |
| `rtti_get_value_descr` | the type a value help is looked up for: val itself, or the LOW component of a range table | `val` any | `result` REF TO cl_abap_typedescr |
| `rtti_get_fixed_values` | the fixed values of the domain of a DDIC type - empty for any other type | `descr` REF TO cl_abap_typedescr | `result` ty_t_fix_value |
| `rtti_get_value_table` | the value table of the domain of a DDIC type - on premise only, empty on ABAP Cloud, where the DDIC is not read | `descr` REF TO cl_abap_typedescr | `result` ty_s_value_table |
| `rtti_check_value_help` | does the type have a standard F4 - fixed values or a value table | `descr` REF TO cl_abap_typedescr | `result` abap_bool |
| `rtti_get_dtel_name` | the data element a value (or the LOW of a range) is typed with - empty for a built-in or local type | `val` any | `result` string |
| `dtel_docu_check` | has the data element documentation (F1) - on premise | `name` clike | `result` abap_bool |
| `dtel_docu_read` | the documentation of the data element as paragraphs of plain text - the SAPscript formatting dropped; in the logon language, else English | `name` clike | `result` string_table |

### <a id="zabaputil-cl-util-util-context-messages-and-errors"></a>Messages and errors

| Method | What it does | In | Out |
|---|---|---|---|
| `ui5_get_msg_type` | Maps a SAP message type (E, A, X, W, S, I) to the UI5 message type | `val` clike | `result` string |
| `ui5_msg_box_format` | Renders messages of any kind as type, title and text of a message box; skip if none is a message | `val` any | `result` ty_s_msg_box |
| `ui5_data_box_format` | Everything a message box can be built from that is NOT a message | `val` any | `result` ty_s_msg_box |
| `ui5_escape_binding_literal` | A text for a UI5 property that is to be shown as written, not read by the binding parser | `val` clike | `result` string |
| `ui5_escape_handler_string` | A text for the body of a single-quoted string argument of a UI5 event handler expression (`press=".onPress('...')"`) | `val` clike | `result` string |
| `ui5_check_braces_balanced` | Whether every brace of a UI5 binding or expression closes the one before it - braces inside its single- or double-quoted strings do not count | `val` clike | `result` abap_bool |
| `ui5_get_type_require` | the core:require of the types the ui5_binding_* methods name: the aliases DateType, TimeType, FloatType, IntType, CurrType and UnitType |  | `result` string |
| `ui5_get_model_type` | the type alias of ui5_get_type_require( ) for an ABAP type kind (cl_abap_typedescr=&gt;typekind_*) | `type_kind` clike<br>`[check_currency]` abap_bool = abap_false<br>`[check_unit]` abap_bool = abap_false | `result` string |
| `ui5_get_format_options` | the formatOptions that go with ui5_get_model_type( ), as a binding object literal | `type_kind` clike<br>`[decimals]` i = 0<br>`[check_currency]` abap_bool = abap_false<br>`[check_unit]` abap_bool = abap_false | `result` string |
| `ui5_binding_by_kind` | the binding of path with the type and the format options of an ABAP type kind - {path} when the kind has no type | `path` clike<br>`type_kind` clike<br>`[decimals]` i = 0<br>`[currency_path]` clike<br>`[unit_path]` clike | `result` string |
| `ui5_binding_typed` | the binding of path with the type of val - val is only described, never read | `path` clike<br>`val` any<br>`[currency_path]` clike<br>`[unit_path]` clike | `result` string |
| `ui5_binding_typed_comp` | the binding of the component comp of struc with a path relative to the row (`PRICE`) - for a cell of a table template | `struc` any<br>`comp` clike | `result` string |
| `msg_get_t` | Reads the messages out of any data (exception, BAPIRET, SYMSG, BAL, T100, tables of them) as one table | `val` any<br>`[val2]` any | `result` ty_t_msg |
| `msg_get` | Reads the first message out of any data (see msg_get_t) | `val` any<br>`[val2]` any | `result` ty_s_msg |
| `msg_get_collect` | Reads all messages out of any data as one text, one line per message | `val` any<br>`[val2]` any | `result` string |
| `msg_get_by_msg` | Builds the message of a message class, number and up to four variables | `id` any<br>`no` any<br>`[v1]` any<br>`[v2]` any<br>`[v3]` any<br>`[v4]` any | `result` ty_s_msg |
| `x_get_last_t100` | T100 message text of the last exception in a chain of previous exceptions | `val` REF TO cx_root | `result` string |
| `x_check_raise` | Raises zabaputil_cx_util_util_error if the condition is true | `[v]` clike = `CX_SY_SUBRC`<br>`when` abap_bool |  |
| `x_raise` | Raises zabaputil_cx_util_util_error with the given text | `[v]` clike = `CX_SY_SUBRC` |  |
| `error_get_source_position` | Program, include and line where an exception was raised | `val` REF TO cx_root | `result` string |
| `error_get_attributes` | Public attributes of an exception object as name / value rows | `val` REF TO cx_root | `result` ty_t_name_value |
| `msg_get_text` | Text of the first message in any data (see msg_get_t) | `val` any<br>`[val2]` any | `result` string |
| `msg_get_texts` | The texts of all messages in any data (see msg_get_t), one line each - messages without a text are left out | `val` any<br>`[val2]` any | `result` string_table |
| `msg_get_type_rank` | The rank of a message type, the worse the higher: E, A and X 4, W 3, S 2, I 1, anything else 0 | `val` clike | `result` i |
| `msg_get_type_worst` | The worse of two message types (see msg_get_type_rank), in upper case; an abort (A) or a dump (X) is returned as the error it is for a user (E) | `type1` clike<br>`type2` clike | `result` string |
| `msg_get_worst_type` | The worst message type of the messages in any data (see msg_get_t and msg_get_type_worst): E, W, S or I - initial when there is no message | `val` any<br>`[val2]` any | `result` string |
| `ui5_get_msg_t` | The messages in any data (see msg_get_t) with their UI5 message type (Error, Warning, Success, Information) | `val` any<br>`[val2]` any | `result` ty_t_ui5_msg |
| `msg_get_by_sy` | The message in sy-msgid, sy-msgno, sy-msgty and sy-msgv1 to 4 |  | `result` ty_t_msg |
| `msg_map` | Sets one message component (id, no, type, text, v1..4, ...) by its name in any message structure | `name` clike<br>`val` data<br>`msg` ty_s_msg | `result` ty_s_msg |

### <a id="zabaputil-cl-util-util-context-bapi-calls"></a>BAPI calls

| Method | What it does | In | Out |
|---|---|---|---|
| `bapi_finish` | Ends a call of a BAPI: sets cv_is_error when ct_bapiret holds a message of type E, A or X, and with iv_commit = abap_true commits ... | `[iv_commit]` abap_bool = abap_false<br>`ct_bapiret` ANY TABLE<br>`cv_is_error` abap_bool | `ct_bapiret` ANY TABLE<br>`cv_is_error` abap_bool |
| `bapi_check_is_error` | abap_true if the message table holds a message of type E, A or X | `it_bapiret` ANY TABLE | `rv_error` abap_bool |
| `bapi_msg_add_sy` | Adds the message in sy-msgid/sy-msgno/sy-msgv1..4, as left by a function module call with EXCEPTIONS error_message | `[iv_context]` clike<br>`ct_bapiret` ANY TABLE | `ct_bapiret` ANY TABLE |
| `bapi_msg_add_text` | Adds a message with a free text | `iv_text` clike<br>`[iv_type]` clike = 'E'<br>`ct_bapiret` ANY TABLE | `ct_bapiret` ANY TABLE |
| `bapi_msg_add_exception` | Adds an exception as error message, with the texts of its previous chain | `ix_error` REF TO cx_root<br>`ct_bapiret` ANY TABLE | `ct_bapiret` ANY TABLE |
| `bapi_msg_add_bapiret2` | Adds a single return structure (a BAPI's RETURN parameter), if it is filled - its components move by name into a new row | `is_return` any<br>`ct_bapiret` ANY TABLE | `ct_bapiret` ANY TABLE |
| `bapi_msg_add_table` | Adds the rows of any message table: BAPIRET1/2, BAPI_CORU_RETURN, BAPI_MATRETURN2, PROTT, MESG and the like | `it_table` ANY TABLE<br>`ct_bapiret` ANY TABLE | `ct_bapiret` ANY TABLE |
| `bapi_call_function` | Calls a function module by name with a parameter table - for modules whose types are not in every system (EWM) | `iv_name` clike<br>`it_param` abap_func_parmbind_tab<br>`ct_bapiret` ANY TABLE | `ct_bapiret` ANY TABLE |

### <a id="zabaputil-cl-util-util-context-time-calendar-factory-calendar"></a>Time, calendar, factory calendar

| Method | What it does | In | Out |
|---|---|---|---|
| `time_get_timestampl` | Current UTC timestamp, long form |  | `result` timestampl |
| `time_get_timestamp` | The current time stamp in whole seconds, as GET TIME STAMP fills a TIMESTAMP: truncated |  | `result` timestamp |
| `time_subtract_seconds` | Subtracts seconds from a timestamp | `time` timestampl<br>`seconds` i | `result` timestampl |
| `time_get_time_by_stampl` | Time of a timestamp in the time zone of the user | `val` timestampl | `result` t |
| `time_get_date_by_stampl` | Date of a timestamp in the time zone of the user | `val` timestampl | `result` d |
| `time_get_text_by_stampl` | A time stamp as readable ISO text: `2026-11-23 14:05:09`, the fraction only when it is not zero (`2026-11-23 14:05:09,1234567`) | `val` timestampl<br>`[time_zone]` clike | `result` string |
| `time_add_seconds` | Adds seconds to a timestamp | `time` timestampl<br>`seconds` i | `result` timestampl |
| `time_get_stampl_by_date_time` | Builds a timestamp from a date and a time in the time zone of the user | `date` d<br>`time` t | `result` timestampl |
| `time_diff_seconds` | Seconds between two timestamps | `time_from` timestampl<br>`time_to` timestampl | `result` i |
| `time_measure_start` | Timestamp to hand to time_measure_stop |  | `result` timestampl |
| `time_measure_stop` | Milliseconds since time_measure_start | `start_time` timestampl | `result` i |
| `cal_get_weekday` | Day of the week of a date, 1 (Monday) to 7 (Sunday) | `date` d | `result` i |
| `cal_is_weekend` | True if the date is a Saturday or Sunday | `date` d | `result` abap_bool |
| `cal_get_week` | The ISO 8601 week of the date (1 to 53): weeks start on Monday, the first week of a year is the one with its first Thursday | `date` d | `result` i |
| `cal_get_week_year` | The year the ISO 8601 week of the date belongs to (cal_get_week) - around New Year not always the year of the date | `date` d | `result` i |
| `cal_get_quarter` | The quarter of the date, 1 to 4 | `date` d | `result` i |
| `cal_get_day_of_year` | The number of the day in its year, 1 to 366 | `date` d | `result` i |
| `cal_get_first_day_of_month` | First day of the month of a date | `date` d | `result` d |
| `cal_get_last_day_of_month` | Last day of the month of a date | `date` d | `result` d |
| `cal_get_first_day_of_week` | The Monday of the date's week | `date` d | `result` d |
| `cal_get_last_day_of_week` | The Sunday of the date's week | `date` d | `result` d |
| `cal_add_months` | The date months later (earlier for a negative number) | `date` d<br>`months` i | `result` d |
| `cal_get_periods` | The periods (YYYYMM) of the last months months before the month of date, the oldest first - with with_current the month of date is the last of them | `date` d<br>`months` i<br>`[with_current]` abap_bool = abap_false | `result` string_table |
| `cal_get_years_between` | The full years from date_from to date_to - an age | `date_from` d<br>`date_to` d | `result` i |
| `cal_is_workday` | True if the date is a working day of the factory calendar | `date` d<br>`[calendar_id]` clike | `result` abap_bool |
| `cal_add_workdays` | Adds working days of the factory calendar to a date | `date` d<br>`days` i<br>`[calendar_id]` clike | `result` d |
| `cal_count_workdays` | Number of working days between two dates | `date_from` d<br>`date_to` d<br>`[calendar_id]` clike | `result` i |
| `time_get_user_timezone` | Time zone of the current user |  | `result` string |
| `time_get_user_now` | Now in the user's time zone (or in tz): the date and time the user sees, not the system's | `[tz]` clike | `result` ty_s_now |
| `time_get_utc_now` | Now in UTC, whatever the system's and the user's time zone |  | `result` ty_s_now |
| `time_stampl_to_tz` | tz: an SAP time zone key (TTZZ, at most six characters: `UTC`, `CET`, `EST`) - not an IANA name like Europe/Berlin | `val` timestampl<br>`[tz]` clike = `UTC` | `date` d<br>`time` t |
| `time_stampl_from_tz` | tz as in time_stampl_to_tz | `date` d<br>`time` t<br>`[tz]` clike = `UTC` | `result` timestampl |
| `time_get_iso_by_stamp` | A UTC time stamp as an ISO 8601 instant, `YYYY-MM-DDTHH:MM:SSZ` - `0000-00-00T00:00:00Z` for an initial one and for one that is no valid point in time | `val` timestamp | `result` string |
| `time_get_iso_by_stampl` | The same for a long time stamp, with its fraction | `val` timestampl | `result` string |
| `time_diff_milliseconds` | Milliseconds from time_from to time_to - two time_get_timestampl( ) readings - negative when time_to lies before time_from, 0 when either is initial | `time_from` timestampl<br>`time_to` timestampl | `result` i |

### <a id="zabaputil-cl-util-util-context-currency-units-languages"></a>Currency, units, languages

| Method | What it does | In | Out |
|---|---|---|---|
| `lang_sap_to_iso` | Converts a SAP language key (E) to the ISO code (EN) | `val` clike | `result` string |
| `lang_iso_to_sap` | Converts an ISO language code (EN) to the SAP language key (E) | `val` clike | `result` string |
| `cur_get_decimals` | Number of decimals of a currency | `val` clike | `result` i |
| `cur_amount_to_external` | Converts an amount from the internal two-decimal form to the decimals of its currency | `val` decfloat34<br>`[currency]` clike<br>`[decimals]` i = -1 | `result` decfloat34 |
| `cur_amount_to_internal` | Converts an amount from the decimals of its currency to the internal two-decimal form | `val` decfloat34<br>`[currency]` clike<br>`[decimals]` i = -1 | `result` decfloat34 |
| `unit_convert` | val in unit_from as a value in unit_to | `val` decfloat34<br>`unit_from` clike<br>`unit_to` clike | `result` decfloat34 |
| `currency_convert` | An amount in currency_from as an amount in currency_to, at the exchange rate of rate_type on date (today when initial) | `val` decfloat34<br>`currency_from` clike<br>`currency_to` clike<br>`[date]` d<br>`[rate_type]` clike = `M` | `result` decfloat34 |
| `currency_get_decimals` | The decimals of a currency: TCURX on premise, I_Currency on ABAP Cloud | `currency` clike | `result` i |
| `unit_get_decimals` | The decimals a unit of measure is shown with: T006-DECAN on premise, I_UnitOfMeasure on ABAP Cloud | `unit` clike | `result` i |

### <a id="zabaputil-cl-util-util-context-barcodes"></a>Barcodes

| Method | What it does | In | Out |
|---|---|---|---|
| `barcode_gs1_parse` | Splits a GS1 barcode into its element strings | `val` clike<br>`[separator]` clike<br>`[check_digit]` abap_bool = abap_true<br>`[ref_date]` d | `result` ty_t_gs1 |
| `barcode_gs1_build` | Builds a GS1 element string from AI/value pairs - the inverse of barcode_gs1_parse | `t_gs1` ty_t_gs1<br>`[separator]` clike<br>`[human_readable]` abap_bool = abap_false<br>`[check_digit]` abap_bool = abap_false | `result` string |
| `barcode_gs1_get_value` | The value of an AI in a parsed barcode, initial if it is missing | `t_gs1` ty_t_gs1<br>`ai` clike | `result` string |
| `barcode_gs1_get_number` | The digits of a measure or amount AI with its implied decimals as a number text with a dot: `001250` with three decimals is `1.250`, with none `1250` | `value` clike<br>`[decimals]` i = 0 | `result` string |
| `barcode_gs1_calc_check_digit` | The GS1 check digit (modulo 10, weights 3-1 from the right) for the digits of a GTIN-8/12/13/14, GLN, SSCC etc. without the check digit | `val` clike | `result` string |
| `barcode_split_separator` | Splits a barcode whose fields follow each other with a separator between them: `4711\|LOT42\|12` with the fields material, batch and quantity | `val` clike<br>`separator` clike<br>`t_field` ty_t_barcode_field | `result` ty_t_barcode_value |
| `barcode_split_position` | Splits a barcode of fixed layout: every field has its place, given by pos (from 1) and len (0 = to the end) | `val` clike<br>`t_field` ty_t_barcode_field | `result` ty_t_barcode_value |
| `barcode_split_prefix` | Splits a barcode whose fields say what they are by a prefix: `P4711` is a material, `Q12` a quantity | `val` clike<br>`t_field` ty_t_barcode_field<br>`[separator]` clike | `result` ty_t_barcode_value |

### <a id="zabaputil-cl-util-util-context-context-user-system-session"></a>Context: user, system, session

| Method | What it does | In | Out |
|---|---|---|---|
| `user_format_date_pattern` | The date format of the user as the pattern conv_string_to_date, conv_date_to_string and check_is_date_valid take (`DD.MM.YYYY`, `MM/DD/YYYY`, ...) |  | `result` string |
| `dump_search` | Short dumps, newest first - what the list of ST22 shows | `[t_user]` ty_t_range<br>`[date_from]` d<br>`[date_to]` d<br>`[max_rows]` i = 200 | `result` ty_t_dump |
| `context_get_callstack` | The ABAP call stack of the current position |  | `result` ty_t_stack |
| `context_get_tenant` | The id of the tenant (ABAP Cloud) - empty on a system without tenants |  | `result` string |
| `context_get_tenant_info` | The tenant of the system (ABAP Cloud): id, GUID (36 characters), subaccount and global account and the URL of its launchpad |  | `result` ty_s_tenant |
| `context_get_sy` | The system fields (sy) as a structure |  | `result` ty_syst |
| `sy_get` | Date, time, user, system id and release of the current session |  | `result` ty_s_sy |
| `context_get_user_tech` | Technical name of the current user |  | `result` string |
| `auth_check` | AUTHORITY-CHECK of one field and the activity | `object` clike<br>`field` clike<br>`value` clike<br>`[activity]` clike = '03' | `result` abap_bool |
| `auth_check_table_display` | May the user display the contents of a table - the check SE16 makes | `tabname` clike | `result` abap_bool |
| `auth_check_tcode` | May the user start a transaction - S_TCODE for the code, the check the SAP GUI makes when a code is typed into the command field | `tcode` clike | `result` abap_bool |
| `context_get_user_info` | Name, e-mail, language, time zone and formats of a user - initial uname is the current one | `[uname]` clike | `result` ty_s_user_info |
| `context_get_terminal_info` | Network address and terminal name of the current user session (TH_USER_INFO) |  | `result` ty_s_terminal_info |
| `param_get_user_default` | Value of a user parameter (SU3, SPA/GPA) of a user | `val` clike<br>`[uname]` clike | `result` string |
| `param_set_user_default` | Sets a user parameter (SPA/GPA, as in SU3) persistently - the counterpart of param_get_user_default | `val` clike<br>`value` clike<br>`[uname]` clike<br>`[with_commit]` abap_bool = abap_true |  |
| `sys_get_clients` | The clients of the system (T000) with their names |  | `result` ty_t_client |
| `sys_get_client_settings` | The settings of a client as SCC4 keeps them (T000): its role and the option for changes and transports of client-specific objects | `[client]` clike = sy-mandt | `result` ty_s_client_settings |
| `user_get_list` | Users of the client (USR02) with their full names (USER_ADDR), sorted by name | `[t_name]` ty_t_range<br>`[only_valid]` abap_bool = abap_true<br>`[max_rows]` i = 200 | `result` ty_t_user |
| `user_get_roles` | The roles assigned to a user (AGR_USERS) with their texts in the logon language (AGR_TEXTS), sorted by name | `[user]` clike = sy-uname<br>`[only_valid]` abap_bool = abap_true | `result` ty_t_user_role |
| `param_get_profile` | The current value of a profile parameter, as RZ11 shows it (CL_SPFL_PROFILE_PARAMETER=&gt;GET_VALUE, named dynamically) | `name` clike | `result` string |
| `sys_fm_check_exists` | abap_true if a function module of this name exists (TFDIR) | `function` clike | `result` abap_bool |
| `sys_fm_get_text` | The short text of a function module (TFTIT) in langu, by default the logon language | `function` clike<br>`[langu]` clike | `result` string |
| `param_get_tvarvc` | The value of a parameter of the selection variable table (TVARVC, transaction STVARV, type P) | `name` clike | `result` string |
| `param_get_tvarvc_range` | The rows of a select option of the selection variable table (TVARVC, transaction STVARV, type S) as a range | `name` clike | `result` ty_t_range |
| `context_get_work_process` | The work process the current session runs in (TH_GET_OWN_WP_NO) |  | `result` ty_s_work_process |

### <a id="zabaputil-cl-util-util-context-database"></a>Database

| Method | What it does | In | Out |
|---|---|---|---|
| `db_rollback` | Rolls back the database changes of the current LUW (ROLLBACK WORK) |  |  |
| `numrange_get_next` | The next number of a number range object | `object` clike<br>`[subobject]` clike = `01`<br>`[nr_subobject]` clike<br>`[toyear]` clike | `result` string |
| `numrange_get` | Numbers of a number range interval - quantity of them at once | `object` clike<br>`[subobject]` clike = `01`<br>`[nr_subobject]` clike<br>`[toyear]` clike<br>`[quantity]` i = 1 | `result` ty_s_numrange |
| `numrange_get_intervals` | The intervals of number range objects with their current numbers (NRIV) - what SNRO / SNUM show | `[t_object]` ty_t_range<br>`[max_rows]` i = 500 | `result` ty_t_numrange_interval |
| `changdoc_read` | Change documents of an object class and object id, with positions | `objectclass` clike<br>`objectid` clike<br>`[date_from]` d = '19000101'<br>`[date_to]` d = '99991231' | `result` ty_t_changdoc |
| `db_reset_table_buffer` | Reset the table buffer of a database table on the application server, so a buffered customizing table shows a change at once and not only after the ... | `val` clike |  |
| `db_check_table_exists` | True if a database table of that name exists | `val` clike | `result` abap_bool |
| `db_select_by_name` | check_auth = abap_true: raises zabaputil_cx_util_util_error unless the user may display the table (auth_check_table_display) | `tabname` clike<br>`[where]` clike<br>`[max_rows]` i = 0<br>`[check_auth]` abap_bool = abap_false | `result` REF TO data |
| `db_count_by_name` | check_auth: as for db_select_by_name | `tabname` clike<br>`[where]` clike<br>`[check_auth]` abap_bool = abap_false | `result` i |

### <a id="zabaputil-cl-util-util-context-locks"></a>Locks

| Method | What it does | In | Out |
|---|---|---|---|
| `lock_call_function` | Calls an ENQUEUE_ / DEQUEUE_ module by name with its parameters; subrc, message and the lock owner come back | `val` clike<br>`[t_param]` ty_t_lock_param | `subrc` i<br>`result` abap_bool<br>`message` string<br>`owner` string |
| `lock_check_function` | abap_true when val names the ENQUEUE_ or DEQUEUE_ module of an active lock object (DD25L, aggregate type E) | `val` clike | `result` abap_bool |
| `lock_get_objects` | The active lock objects with their tables (DD25L, DD26S), one row per table, sorted by name | `[t_name]` ty_t_range<br>`[max_rows]` i = 500 | `result` ty_t_lock_object |
| `lock_set` | Sets a lock with an ENQUEUE_ module; true if it was set | `val` clike<br>`[t_param]` ty_t_lock_param | `result` abap_bool |
| `lock_set_wait` | Sets a lock and retries with a delay while another user holds it | `val` clike<br>`[t_param]` ty_t_lock_param<br>`[retries]` i = 5<br>`[delay_ms]` i = 500 | `result` abap_bool |
| `lock_is_locked` | True if another user holds the lock - sets and releases it to find out | `val` clike<br>`[t_param]` ty_t_lock_param | `result` abap_bool |
| `lock_get_owner` | The user holding the lock of the ENQUEUE_ module val for the values in t_param | `val` clike<br>`[t_param]` ty_t_lock_param | `result` string |
| `lock_get_dequeue_by_enqueue` | Name of the DEQUEUE_ module that belongs to an ENQUEUE_ module | `val` clike | `result` string |
| `lock_read` | Lock entries by lock object, user and client (SM12) | `[lock_object]` clike<br>`[user]` clike<br>`[client]` clike | `result` ty_t_lock |
| `lock_delete` | Releases a lock with the DEQUEUE_ module | `val` clike<br>`[t_param]` ty_t_lock_param | `result` abap_bool |
| `lock_delete_entries` | Deletes lock entries as read by lock_read | `t_lock` ty_t_lock | `result` abap_bool |
| `lock_delete_all` | Releases every lock of the current program and user (DEQUEUE_ALL, on ABAP Cloud CL_ABAP_LOCK_OBJECT_FACTORY=&gt;DEQUEUE_ALL) | `[synchronous]` abap_bool = abap_false |  |

### <a id="zabaputil-cl-util-util-context-application-log-bal"></a>Application log (BAL)

| Method | What it does | In | Out |
|---|---|---|---|
| `bal_get_headers` | The header fields of logs a search does not return (BALHDR by handle) | `t_handle` string_table | `result` ty_t_bal_header_count |
| `bal_refresh` | Takes the logs behind the handles out of the memory of the session again (BAL_GLB_MEMORY_REFRESH) | `t_handle` string_table |  |
| `bal_search` | Application logs by object, subobject, external id, date and user | `[object]` clike<br>`[subobject]` clike<br>`[id]` clike<br>`[date_from]` d<br>`[date_to]` d<br>`[user]` clike | `result` ty_t_bal_header |
| `bal_read_latest` | Messages of the newest application log of an object, subobject and external id | `object` clike<br>`subobject` clike<br>`id` clike | `result` ty_s_msg |
| `bal_delete_before` | with_commit: COMMIT WORK after the delete (the default, as before the parameter existed) - that commits the caller's open work too | `object` clike<br>`[subobject]` clike<br>`[days]` i = 30<br>`[with_commit]` abap_bool = abap_true |  |
| `bal_read_by_type` | Messages of an application log, restricted to one message type | `object` clike<br>`subobject` clike<br>`id` clike<br>`[msg_type]` clike = `E` | `result` ty_t_msg |
| `bal_count` | Number of messages in the application logs of an object, subobject and external id | `object` clike<br>`subobject` clike<br>`id` clike | `result` i |
| `bal_read` | Messages of the application logs of an object, subobject and external id | `object` clike<br>`subobject` clike<br>`id` clike | `result` ty_t_msg |
| `bal_read_by_handle` | The messages of one log, by the handle bal_search returned (log_handle) - bal_read reads every log of an object, subobject and external number | `log_handle` clike | `result` ty_t_msg |
| `bal_create` | with_commit: COMMIT WORK after the log is saved (the default, as before the parameter existed) - that commits the caller's open work too | `object` clike<br>`subobject` clike<br>`id` clike<br>`t_log` ty_t_msg<br>`[with_commit]` abap_bool = abap_true<br>`[second_db_connection]` abap_bool = abap_false<br>`[assign_to_job]` abap_bool = abap_false<br>`[expiry_date]` d<br>`[keep_until_expiry]` abap_bool = abap_false | `result` string |
| `bal_update` | Appends to the newest log of object, subobject and id (on-premise; on ABAP Cloud the first one the log API returns), or creates one | `object` clike<br>`subobject` clike<br>`id` clike<br>`t_log` ty_t_msg<br>`[with_commit]` abap_bool = abap_true<br>`[second_db_connection]` abap_bool = abap_false<br>`[assign_to_job]` abap_bool = abap_false | `result` string |
| `bal_delete` | Deletes the logs of object, subobject and id - all three initial deletes nothing, never every log of the client | `object` clike<br>`subobject` clike<br>`id` clike<br>`[with_commit]` abap_bool = abap_true |  |

### <a id="zabaputil-cl-util-util-context-transport-requests"></a>Transport requests

| Method | What it does | In | Out |
|---|---|---|---|
| `bus_tr_read` | Modifiable customizing requests and tasks of the current user |  | `mt_data` ty_t_data |
| `bus_tr_add` | Records the rows of a customizing table in a transport task | `ir_data` REF TO data<br>`iv_tabname` string<br>`is_transport` ty_s_transport<br>`[iv_commit]` abap_bool = abap_true |  |
| `tr_get_objects` | Object list of a transport request | `trkorr` clike | `result` ty_t_tr_object |
| `tr_get_user_requests` | Transport requests of a user, optionally of one request type | `[user]` clike = sy-uname<br>`[request_type]` clike | `result` ty_t_tr_request |
| `tr_get_description` | Short text of a transport request | `trkorr` clike | `result` string |
| `tr_is_released` | True if the transport request is released | `trkorr` clike | `result` abap_bool |
| `tr_add_object` | Adds an object (PGMID, object type, name) to a transport request | `trkorr` clike<br>`[pgmid]` clike = 'R3TR'<br>`object` clike<br>`obj_name` clike |  |
| `tr_add_table_keys` | Records table entries on a task: per row the table as R3TR TABU with object function K (E071) and its key (E071K), through TR_APPEND_TO_COMM_OBJS_KEYS ... | `task` clike<br>`t_key` ty_t_tr_table_key |  |
| `tr_create` | Creates a transport request and returns its number | `text` clike<br>`target` clike<br>`[type]` clike = `T` | `result` string |
| `tr_release` | Releases a transport request or task | `trkorr` clike<br>`[ignore_locks]` abap_bool = abap_true |  |
| `tr_copy_objects` | Copies the object list of one transport request to another | `source` clike<br>`destination` clike |  |
| `tr_import` | Imports a request into a target system with TMS and returns the return code of tp (0 ok, 4 warnings, 152 not in the import queue yet) | `trkorr` clike<br>`target_system` clike<br>`[client]` clike<br>`[ignore_version]` abap_bool = abap_true<br>`[destination]` clike<br>`[max_wait_seconds]` i = 0 | `result` i |
| `tr_check_status` | Import status and return code of a request in a system (transport log, Standard ABAP only) | `trkorr` clike<br>`system` clike | `imported` abap_bool<br>`rc` i |
| `tr_get_target_systems` | The systems a transport target stands for, each as `SYSTEM.CLIENT` (`SYSTEM` where the target has no client) - the form tr_import takes | `target` clike | `result` string_table |
| `tr_get_requests` | Requests (and tasks) from E070 with their text from E07T - the logon language, another one where it has none -, newest first | `[t_trkorr]` ty_t_range<br>`[t_owner]` ty_t_range<br>`[t_text]` ty_t_range<br>`[with_released]` abap_bool = abap_false<br>`[with_tasks]` abap_bool = abap_false<br>`[with_copies]` abap_bool = abap_false<br>`[max_rows]` i = 500 | `result` ty_t_tr_header |

### <a id="zabaputil-cl-util-util-context-background-parallel-rfc-messaging"></a>Background, parallel, RFC, messaging

| Method | What it does | In | Out |
|---|---|---|---|
| `parallel_run` | Runs tasks in parallel sessions | `t_task` ty_t_object<br>`[tasks]` i = 0<br>`[timeout]` i = 0<br>`[sequential]` abap_bool = abap_false<br>`[method]` clike = `IF_ABAP_PARALLEL~DO` | `result` ty_t_parallel |
| `rfc_call_dynamic` | Calls a function module by name, locally or via RFC, with its parameters as JSON: `{"IV_MATNR":"4711","IT_ITEMS":[{...}]}` | `function` clike<br>`[params]` clike<br>`[destination]` clike | `result` string |
| `rfc_ping` | Pings an RFC destination (RFC_PING) and raises zabaputil_cx_util_util_error with the communication or system failure text if it cannot be reached | `destination` clike |  |
| `rfc_check_destination` | abap_true if the RFC destination can be reached - see rfc_ping | `destination` clike | `result` abap_bool |
| `qrfc_in_get_overview` | The qRFC inbound queues with their status and number of entries (TRFC_QIN_OVERVIEW, the list of SMQ2) | `[qname]` clike = `*`<br>`[client]` clike | `result` ty_t_qrfc_queue |
| `qrfc_in_restart` | Restarts a qRFC inbound queue (TRFC_QIN_RESTART) - e.g. one that stands in SYSFAIL, CPICERR or RETRY | `qname` clike |  |
| `qrfc_in_set_name` | Sets the name of the inbound queue for the next qRFC call of this LUW (TRFC_SET_QIN_PROPERTIES) - call it in front of CALL FUNCTION . | `qname` clike |  |
| `qrfc_out_get_overview` | The qRFC outbound queues with their status and number of entries (TRFC_QOUT_OVERVIEW, the list of SMQ1) - the counterpart of qrfc_in_get_overview | `[qname]` clike = `*`<br>`[dest]` clike<br>`[client]` clike | `result` ty_t_qrfc_queue |
| `trfc_search` | The transactional RFC calls that are not through (table ARFCSSTATE, the list of SM58), newest first | `[t_dest]` ty_t_range<br>`[t_function]` ty_t_range<br>`[t_status]` ty_t_range<br>`[t_user]` ty_t_range<br>`[date_from]` d<br>`[date_to]` d<br>`[max_rows]` i = 500 | `result` ty_t_trfc |
| `idoc_search` | IDoc control records (table EDIDC, the list of WE02 / WE05), newest first | `[t_docnum]` ty_t_range<br>`[t_status]` ty_t_range<br>`[t_direction]` ty_t_range<br>`[t_message_type]` ty_t_range<br>`[t_basic_type]` ty_t_range<br>`[t_partner]` ty_t_range<br>`[date_from]` d<br>`[date_to]` d<br>`[max_rows]` i = 500 | `result` ty_t_idoc |
| `idoc_get_status` | The status records of an IDoc (table EDIDS), oldest first, each with the description of its status (TEDS2) and its message as a text | `docnum` clike | `result` ty_t_idoc_status |
| `wf_get_worklist` | The work items in the inbox of a user (SAP_WAPI_CREATE_WORKLIST), newest first | `[user]` clike<br>`[t_task]` ty_t_range<br>`[only_open]` abap_bool = abap_true<br>`[max_rows]` i = 200 | `result` ty_t_wf_item |
| `wf_get_detail` | What an approver needs to decide on a work item | `workitem_id` clike | `result` ty_s_wf_detail |
| `wf_decide` | Completes a user decision with one of its alternatives (SAP_WAPI_DECISION_COMPLETE) | `workitem_id` clike<br>`decision_key` clike<br>`[note]` clike<br>`[with_commit]` abap_bool = abap_true |  |
| `wf_complete` | Completes a dialog work item that is no user decision (SAP_WAPI_WORKITEM_COMPLETE) | `workitem_id` clike<br>`[t_container]` ty_t_name_value<br>`[with_commit]` abap_bool = abap_true |  |
| `wf_reserve` | Reserves a work item for the current user (SAP_WAPI_RESERVE_WORKITEM) - it leaves the inboxes of the other recipients | `workitem_id` clike<br>`[with_commit]` abap_bool = abap_true |  |
| `wf_release` | Puts a reserved work item back (SAP_WAPI_PUT_BACK_WORKITEM) - every recipient sees it again | `workitem_id` clike<br>`[with_commit]` abap_bool = abap_true |  |
| `wf_forward` | Forwards a work item to another user (SAP_WAPI_FORWARD_WORKITEM) | `workitem_id` clike<br>`user` clike<br>`[with_commit]` abap_bool = abap_true |  |
| `amc_send` | Sends a text message to an ABAP Messaging Channel - subscribers (e.g. a WebSocket via ABAP Push Channel) get it at once | `application_id` clike<br>`channel_id` clike<br>`message` clike<br>`[channel_extension_id]` clike |  |
| `mail_send` | Sends a mail | `to` string<br>`subject` string<br>`body` string<br>`[html]` abap_bool = abap_false<br>`[sender]` string<br>`[with_commit]` abap_bool = abap_true<br>`[cc]` string<br>`[bcc]` string<br>`[attachments]` ty_t_mail_attachment | `result` abap_bool |
| `job_submit_report` | The name of the job started - job_get_status needs its count as well, which job_submit returns | `report` clike<br>`[variant]` clike<br>`[start_immediate]` abap_bool = abap_true<br>`[job_name]` clike | `result` string |
| `job_submit` | Starts a background job and returns its name and count, the key job_get_status, job_cancel and job_get_log take | `report` clike<br>`[variant]` clike<br>`[start_immediate]` abap_bool = abap_true<br>`[job_name]` clike<br>`[start_date]` d<br>`[start_time]` t<br>`[period_minutes]` i = 0<br>`[period_hours]` i = 0<br>`[period_days]` i = 0<br>`[period_weeks]` i = 0<br>`[period_months]` i = 0<br>`[template]` clike<br>`[job_text]` clike<br>`[t_param]` ty_t_job_param | `result` ty_s_job |
| `job_get_status` | The status of a background job, empty for a job that does not exist (or, on ABAP Cloud, cannot be read) | `jobname` clike<br>`jobcount` clike | `result` string |
| `job_status_is_final` | abap_true for a status of job_get_status after which nothing happens any more: F finished, A cancelled / failed | `status` clike | `result` abap_bool |
| `job_cancel` | Cancels a job: one that runs is aborted, one that has not started is deleted | `jobname` clike<br>`jobcount` clike |  |
| `job_get_runtime_info` | The background job the code runs in - empty when it does not run in a job |  | `result` ty_s_job_runtime |
| `job_search` | Background jobs (TBTCO), newest first - the list SM37 shows | `[t_name]` ty_t_range<br>`[t_user]` ty_t_range<br>`[t_status]` ty_t_range<br>`[date_from]` d<br>`[date_to]` d<br>`[max_rows]` i = 500 | `result` ty_t_job_info |
| `job_event_raise` | Raises a background event (SM64), which starts the jobs waiting for it | `eventid` clike<br>`[param]` clike |  |
| `job_get_log` | The job log of a background job (BP_JOBLOG_READ), oldest entry first | `jobname` clike<br>`jobcount` clike | `result` ty_t_job_log |

### <a id="zabaputil-cl-util-util-context-files-documents-output"></a>Files, documents, output

| Method | What it does | In | Out |
|---|---|---|---|
| `longtext_read` | A long text (READ_TEXT) as one string, lines separated by newline | `object` clike<br>`id` clike<br>`name` clike<br>`[langu]` clike = sy-langu | `result` string |
| `longtext_save` | Saves a long text (SAVE_TEXT), creating or replacing it | `object` clike<br>`id` clike<br>`name` clike<br>`val` clike<br>`[langu]` clike = sy-langu |  |
| `longtext_delete` | Deletes a long text (DELETE_TEXT); a missing text is no error | `object` clike<br>`id` clike<br>`name` clike<br>`[langu]` clike = sy-langu |  |
| `longtext_to_lines` | A string as SAPscript lines: every newline starts a paragraph (`*`), lines longer than 132 characters continue with format `=` | `val` clike | `result` ty_t_longtext_line |
| `longtext_from_lines` | SAPscript lines as a string - the inverse of longtext_to_lines | `val` ty_t_longtext_line | `result` string |
| `docu_read` | The documentation of a repository object (DOCU_GET) as one string, lines joined as longtext_read joins them | `id` clike<br>`object` clike<br>`[langu]` clike = sy-langu | `result` string |
| `docu_get_msg_object` | The DOCU_GET object name of a message long text: the message class padded to 20 characters, then the three-digit number | `msgid` clike<br>`msgno` clike | `result` string |
| `mime_read` | Reads a file of the MIME repository, e.g. `/SAP/PUBLIC/ZMY/logo.png` | `url` clike | `result` xstring |
| `mime_save` | Creates or replaces a file in the MIME repository | `url` clike<br>`content` xstring<br>`[package]` clike = `$TMP`<br>`[transport]` clike |  |
| `spool_get_pdf` | A spool request as PDF: SAPscript/Smart Forms (OTF), ABAP lists and Adobe forms (ADS) | `spool_id` i<br>`[owner_only]` abap_bool = abap_false | `result` xstring |
| `print_get_printers` | The output devices of the system (TSP03D) that are not locked in SPAD, sorted by long name | `[t_name]` ty_t_range<br>`[max_rows]` i = 500 | `result` ty_t_printer |
| `print_get_default_printer` | The default output device of a user (USR01-SPLD, maintained in SU3), as its long name; empty when the user has none | `[user]` clike = sy-uname | `result` string |
| `spool_create` | Creates a spool request from bytes that reach the printer as they are | `printer` clike<br>`content` xstring<br>`[title]` clike<br>`[doctype]` clike = `BIN`<br>`[copies]` i = 1<br>`[immediate]` abap_bool = abap_true<br>`[auto_delete]` abap_bool = abap_true | `result` i |
| `form_get_pdf` | Renders an Adobe form (PDF-based print form, SFP) to PDF | `form_name` clike<br>`[data]` any<br>`[langu]` clike = sy-langu | `result` xstring |
| `variant_list` | The variants of a report with their texts in langu | `report` clike<br>`[langu]` clike = sy-langu | `result` ty_t_variant |
| `variant_read` | The values of a report variant (RS_VARIANT_CONTENTS) | `report` clike<br>`variant` clike | `result` ty_t_variant_value |
| `gos_attach` | Attaches a file to a business object (GOS attachment list), e.g. object_type `BUS2012` with a purchase order number | `object_type` clike<br>`object_key` clike<br>`file_name` clike<br>`content` xstring<br>`[description]` clike | `result` string |
| `gos_list` | The GOS attachments of a business object | `object_type` clike<br>`object_key` clike | `result` ty_t_gos |
| `gos_read` | The content of a GOS attachment (doc_id from gos_list) | `doc_id` clike | `result` xstring |
| `gos_delete` | Removes a GOS attachment (doc_id from gos_list) from a business object and deletes its document | `object_type` clike<br>`object_key` clike<br>`doc_id` clike |  |
| `bds_list` | The documents of a BDS object (CL_BDS_DOCUMENT_SET=&gt;GET_INFO) - what transaction OAOR shows for classname / classtype / object_key | `classname` clike<br>`[classtype]` clike = `OT`<br>`object_key` clike | `result` ty_t_bds |
| `bds_read` | The content of a BDS document (doc_id from bds_list, CL_BDS_DOCUMENT_SET=&gt;GET_WITH_TABLE) | `classname` clike<br>`[classtype]` clike = `OT`<br>`object_key` clike<br>`doc_id` clike | `result` xstring |
| `bds_save` | Stores a file as a BDS document of an object (CL_BDS_DOCUMENT_SET=&gt;CREATE_WITH_TABLE) and returns its doc_id | `classname` clike<br>`[classtype]` clike = `OT`<br>`object_key` clike<br>`file_name` clike<br>`content` xstring<br>`[description]` clike<br>`[mime_type]` clike<br>`[doc_type]` clike<br>`[replace_pattern]` clike<br>`[register]` abap_bool = abap_false<br>`[register_template]` clike = `SOFFICEINTEGRATION`<br>`[with_commit]` abap_bool = abap_true | `result` string |
| `bds_delete` | Deletes a BDS document (doc_id from bds_list) of an object (CL_BDS_DOCUMENT_SET=&gt;DELETE) | `classname` clike<br>`[classtype]` clike = `OT`<br>`object_key` clike<br>`doc_id` clike<br>`[with_commit]` abap_bool = abap_true |  |
| `bds_list_classes` | The classes registered for BDS (table BDS_LOCL), for a value help | `[classname]` clike | `result` ty_t_bds_class |
| `bds_list_keys` | The keys of the objects of a BDS class that have documents: read from the link table of the class (BDS_LOCL, BDS_CONN00 by default), sorted | `classname` clike<br>`[classtype]` clike = `OT`<br>`[max_rows]` i = 0 | `result` string_table |
| `source_get_method` | Source lines of a method of a class | `iv_classname` clike<br>`iv_methodname` clike | `result` string_table |
| `source_get_method2` | Source of a method as one text, the leading comment column removed | `iv_classname` clike<br>`iv_methodname` clike | `result` string |
| `source_get_file_types` | The file types a code editor control knows |  | `result` string_table |
| `source_method_to_file` | Joins source lines to one text, the leading comment column removed | `it_source` string_table | `result` string |
| `file_get_mimetype` | MIME type for a file name by its extension | `val` clike | `result` string |
| `file_get_name_by_path` | The file name of a path as a browser or an upload hands it over | `val` clike | `result` string |

### <a id="zabaputil-cl-util-util-context-types"></a>Types

| Type | Definition |
|---|---|
| `ty_s_ui5_msg` | `type` string<br>`text` string |
| `ty_t_ui5_msg` | STANDARD TABLE OF ty_s_ui5_msg WITH EMPTY KEY |
| `ty_s_name_value` | `n` string<br>`v` string |
| `ty_t_name_value` | STANDARD TABLE OF ty_s_name_value WITH EMPTY KEY |
| `ty_s_token` | `key` string<br>`text` string<br>`visible` abap_bool<br>`selkz` abap_bool<br>`editable` abap_bool |
| `ty_t_token` | STANDARD TABLE OF ty_s_token WITH EMPTY KEY |
| `ty_s_range` | `sign` c LENGTH 1<br>`option` c LENGTH 2<br>`low` string<br>`high` string |
| `ty_t_range` | STANDARD TABLE OF ty_s_range WITH EMPTY KEY |
| `ty_s_filter_multi` | `name` string<br>`t_range` ty_t_range<br>`t_token` ty_t_token<br>`t_token_added` ty_t_token<br>`t_token_removed` ty_t_token |
| `ty_t_filter_multi` | STANDARD TABLE OF ty_s_filter_multi WITH EMPTY KEY |
| `ty_s_sql` | `tabname` string<br>`check_autoload` abap_bool<br>`layout_name` string<br>`layout_id` string<br>`count` i<br>`t_ref` REF TO data<br>`where` string<br>`t_filter` ty_t_filter_multi |
| `ty_s_msg` | `text` string<br>`id` string<br>`no` string<br>`type` string<br>`v1` string<br>`v2` string<br>`v3` string<br>`v4` string<br>`timestampl` timestampl<br>`t_meta` ty_t_name_value |
| `ty_t_msg` | STANDARD TABLE OF ty_s_msg WITH EMPTY KEY |
| `ty_s_msg_box` | `text` string<br>`type` string<br>`title` string<br>`details` string<br>`skip` abap_bool |
| `ty_s_ref_field` | `name` string<br>`currency` abap_bool |
| `ty_s_flat_comp` | `name` string<br>`json_kind` c LENGTH 1 |
| `ty_t_flat_comp` | STANDARD TABLE OF ty_s_flat_comp WITH EMPTY KEY |
| `ty_s_sel_tab_type` | `tabledescr` REF TO cl_abap_tabledescr<br>`check_table_line` abap_bool |
| `ty_s_fix_val` | `low` string<br>`high` string<br>`descr` string |
| `ty_t_fix_val` | STANDARD TABLE OF ty_s_fix_val WITH DEFAULT KEY |
| `ty_s_type_node` | `id` i<br>`parent` i<br>`name` string<br>`kind` string<br>`type` string<br>`length` i<br>`decimals` i |
| `ty_t_type_node` | STANDARD TABLE OF ty_s_type_node WITH EMPTY KEY |
| `ty_s_data_uri` | `mime_type` string<br>`content` xstring |
| `ty_t_index` | STANDARD TABLE OF i WITH EMPTY KEY |
| `ty_t_csv_cells` | STANDARD TABLE OF string_table WITH EMPTY KEY |
| `ty_s_gs1` | `ai` string<br>`title` string<br>`value` string<br>`decimals` i<br>`date` d |
| `ty_t_gs1` | STANDARD TABLE OF ty_s_gs1 WITH EMPTY KEY |
| `ty_s_barcode_field` | `name` string<br>`prefix` string<br>`pos` i<br>`len` i<br>`optional` abap_bool |
| `ty_t_barcode_field` | STANDARD TABLE OF ty_s_barcode_field WITH EMPTY KEY |
| `ty_s_barcode_value` | `name` string<br>`value` string |
| `ty_t_barcode_value` | STANDARD TABLE OF ty_s_barcode_value WITH EMPTY KEY |
| `ty_t_object` | STANDARD TABLE OF REF TO object WITH EMPTY KEY |
| `ty_s_parallel` | `index` i<br>`task` REF TO object<br>`message` string |
| `ty_t_parallel` | STANDARD TABLE OF ty_s_parallel WITH EMPTY KEY |
| `ty_s_longtext_line` | `format` string<br>`line` string |
| `ty_t_longtext_line` | STANDARD TABLE OF ty_s_longtext_line WITH EMPTY KEY |
| `ty_s_qrfc_queue` | `client` string<br>`qname` string<br>`dest` string<br>`qstate` string<br>`qdeep` i<br>`errmess` string |
| `ty_t_qrfc_queue` | STANDARD TABLE OF ty_s_qrfc_queue WITH EMPTY KEY |
| `ty_s_trfc` | `tid` string<br>`luw_count` string<br>`dest` string<br>`function` string<br>`status` string<br>`error_text` string<br>`user` string<br>`date` d<br>`time` t<br>`retries` i<br>`tcode` string<br>`host` string |
| `ty_t_trfc` | STANDARD TABLE OF ty_s_trfc WITH EMPTY KEY |
| `ty_s_idoc` | `docnum` string<br>`status` string<br>`direction` string<br>`message_type` string<br>`basic_type` string<br>`extension` string<br>`sender_port` string<br>`sender_type` string<br>`sender_partner` string<br>`receiver_port` string<br>`receiver_type` string<br>`receiver_partner` string<br>`created_date` d<br>`created_time` t<br>`changed_date` d<br>`changed_time` t |
| `ty_t_idoc` | STANDARD TABLE OF ty_s_idoc WITH EMPTY KEY |
| `ty_s_idoc_status` | `counter` string<br>`date` d<br>`time` t<br>`status` string<br>`status_text` string<br>`text` string<br>`msgtype` string<br>`msgid` string<br>`msgno` string<br>`user` string<br>`program` string<br>`segment` string<br>`field` string |
| `ty_t_idoc_status` | STANDARD TABLE OF ty_s_idoc_status WITH EMPTY KEY |
| `ty_s_dump` | `date` d<br>`time` t<br>`host` string<br>`user` string<br>`client` string<br>`modno` string<br>`runtime_error` string<br>`program` string |
| `ty_t_dump` | STANDARD TABLE OF ty_s_dump WITH EMPTY KEY |
| `ty_s_wf_item` | `workitem_id` string<br>`task_id` string<br>`text` string<br>`status` string<br>`priority` string<br>`created_date` d<br>`created_time` t<br>`due_date` d<br>`due_time` t<br>`creator` string<br>`forwarded_by` string<br>`is_decision` abap_bool |
| `ty_t_wf_item` | STANDARD TABLE OF ty_s_wf_item WITH EMPTY KEY |
| `ty_s_wf_object` | `category` string<br>`type` string<br>`key` string |
| `ty_t_wf_object` | STANDARD TABLE OF ty_s_wf_object WITH EMPTY KEY |
| `ty_s_wf_alternative` | `key` string<br>`text` string |
| `ty_t_wf_alternative` | STANDARD TABLE OF ty_s_wf_alternative WITH EMPTY KEY |
| `ty_s_wf_detail` | `workitem_id` string<br>`description` string<br>`t_container` ty_t_name_value<br>`t_object` ty_t_wf_object<br>`is_decision` abap_bool<br>`decision_title` string<br>`t_alternative` ty_t_wf_alternative |
| `ty_s_bapiret` | `type` c LENGTH 1<br>`id` c LENGTH 20<br>`number` n LENGTH 3<br>`message` c LENGTH 220<br>`log_no` c LENGTH 20<br>`log_msg_no` n LENGTH 6<br>`message_v1` c LENGTH 50<br>`message_v2` c LENGTH 50<br>`message_v3` c LENGTH 50<br>`message_v4` c LENGTH 50<br>`parameter` c LENGTH 32<br>`row` i<br>`field` c LENGTH 30<br>`system` c LENGTH 10 |
| `ty_t_bapiret` | STANDARD TABLE OF ty_s_bapiret WITH DEFAULT KEY |
| `ty_s_printer` | `short_name` string<br>`name` string<br>`device_type` string<br>`location` string<br>`message` string |
| `ty_t_printer` | STANDARD TABLE OF ty_s_printer WITH EMPTY KEY |
| `ty_s_variant` | `variant` string<br>`text` string |
| `ty_t_variant` | STANDARD TABLE OF ty_s_variant WITH EMPTY KEY |
| `ty_s_variant_value` | `selname` string<br>`kind` string<br>`sign` string<br>`option` string<br>`low` string<br>`high` string |
| `ty_t_variant_value` | STANDARD TABLE OF ty_s_variant_value WITH EMPTY KEY |
| `ty_s_gos` | `doc_id` string<br>`file_name` string<br>`description` string<br>`file_ext` string<br>`size` i<br>`created_by` string<br>`created_on` d |
| `ty_t_gos` | STANDARD TABLE OF ty_s_gos WITH EMPTY KEY |
| `ty_s_bds` | `doc_id` string<br>`file_name` string<br>`description` string<br>`mime_type` string<br>`file_ext` string<br>`doc_class` string<br>`doc_type` string<br>`size` i<br>`created_by` string<br>`created_at` string<br>`changed_by` string<br>`changed_at` string |
| `ty_t_bds` | STANDARD TABLE OF ty_s_bds WITH EMPTY KEY |
| `ty_s_bds_class` | `classname` string<br>`classtype` string<br>`link_table` string |
| `ty_t_bds_class` | STANDARD TABLE OF ty_s_bds_class WITH EMPTY KEY |
| `ty_s_field_diff` | `fieldname` string<br>`old_value` string<br>`new_value` string |
| `ty_t_field_diff` | STANDARD TABLE OF ty_s_field_diff WITH EMPTY KEY |
| `ty_syst` | `index` i<br>`pagno` i<br>`tabix` i<br>`tfill` i<br>`tlopc` i<br>`tmaxl` i<br>`toccu` i<br>`ttabc` i<br>`tstis` i<br>`ttabi` i<br>`dbcnt` i<br>`fdpos` i<br>`colno` i<br>`linct` i<br>`linno` i<br>`linsz` i<br>`pagct` i<br>`macol` i<br>`marow` i<br>`tleng` i<br>`sfoff` i<br>`willi` i<br>`lilli` i<br>`subrc` i<br>`fleng` i<br>`cucol` i<br>`curow` i<br>`lsind` i<br>`listi` i<br>`stepl` i<br>`tpagi` i<br>`winx1` i<br>`winy1` i<br>`winx2` i<br>`winy2` i<br>`winco` i<br>`winro` i<br>`windi` i<br>`srows` i<br>`scols` i<br>`loopc` i<br>`folen` i<br>`fodec` i<br>`tzone` i<br>`dayst` c LENGTH 1<br>`ftype` c LENGTH 1<br>`appli` x LENGTH 2<br>`fdayw` int1<br>`ccurs` p LENGTH 9 DECIMALS 0<br>`ccurt` p LENGTH 9 DECIMALS 0<br>`debug` c LENGTH 1<br>`ctype` c LENGTH 1<br>`input` c LENGTH 1<br>`langu` c LENGTH 1<br>`modno` i<br>`batch` c LENGTH 1<br>`binpt` c LENGTH 1<br>`calld` c LENGTH 1<br>`dynnr` c LENGTH 4<br>`dyngr` c LENGTH 4<br>`newpa` c LENGTH 1<br>`pri40` c LENGTH 1<br>`rstrt` c LENGTH 1<br>`wtitl` c LENGTH 1<br>`cpage` i<br>`dbnam` c LENGTH 20<br>`mandt` c LENGTH 3<br>`prefx` c LENGTH 3<br>`fmkey` c LENGTH 3<br>`pexpi` n LENGTH 1<br>`prini` n LENGTH 1<br>`primm` c LENGTH 1<br>`prrel` c LENGTH 1<br>`playo` c LENGTH 5<br>`prbig` c LENGTH 1<br>`playp` c LENGTH 1<br>`prnew` c LENGTH 1<br>`prlog` c LENGTH 1<br>`pdest` c LENGTH 4<br>`plist` c LENGTH 12<br>`pauth` n LENGTH 2<br>`prdsn` c LENGTH 6<br>`pnwpa` c LENGTH 1<br>`callr` c LENGTH 8<br>`repi2` c LENGTH 40<br>`rtitl` c LENGTH 70<br>`prrec` c LENGTH 12<br>`prtxt` c LENGTH 68<br>`prabt` c LENGTH 12<br>`lpass` c LENGTH 4<br>`nrpag` c LENGTH 1<br>`paart` c LENGTH 16<br>`prcop` n LENGTH 3<br>`batzs` c LENGTH 1<br>`bspld` c LENGTH 1<br>`brep4` c LENGTH 4<br>`batzo` c LENGTH 1<br>`batzd` c LENGTH 1<br>`batzw` c LENGTH 1<br>`batzm` c LENGTH 1<br>`ctabl` c LENGTH 4<br>`dbsys` c LENGTH 10<br>`dcsys` c LENGTH 4<br>`macdb` c LENGTH 4<br>`sysid` c LENGTH 8<br>`opsys` c LENGTH 10<br>`pfkey` c LENGTH 20<br>`saprl` c LENGTH 4<br>`tcode` c LENGTH 20<br>`ucomm` c LENGTH 70<br>`cfwae` c LENGTH 5<br>`chwae` c LENGTH 5<br>`spono` n LENGTH 10<br>`sponr` n LENGTH 10<br>`waers` c LENGTH 5<br>`cdate` d<br>`datum` d<br>`slset` c LENGTH 14<br>`subty` x LENGTH 1<br>`subcs` c LENGTH 1<br>`group` c LENGTH 1<br>`ffile` c LENGTH 8<br>`uzeit` t<br>`dsnam` c LENGTH 8<br>`tabid` c LENGTH 8<br>`tfdsn` c LENGTH 8<br>`uname` c LENGTH 12<br>`lstat` c LENGTH 16<br>`abcde` c LENGTH 26<br>`marky` c LENGTH 1<br>`sfnam` c LENGTH 30<br>`tname` c LENGTH 30<br>`msgli` c LENGTH 60<br>`title` c LENGTH 70<br>`entry` c LENGTH 72<br>`lisel` c LENGTH 255<br>`uline` c LENGTH 255<br>`xcode` c LENGTH 70<br>`cprog` c LENGTH 40<br>`xprog` c LENGTH 40<br>`xform` c LENGTH 30<br>`ldbpg` c LENGTH 40<br>`tvar0` c LENGTH 20<br>`tvar1` c LENGTH 20<br>`tvar2` c LENGTH 20<br>`tvar3` c LENGTH 20<br>`tvar4` c LENGTH 20<br>`tvar5` c LENGTH 20<br>`tvar6` c LENGTH 20<br>`tvar7` c LENGTH 20<br>`tvar8` c LENGTH 20<br>`tvar9` c LENGTH 20<br>`msgid` c LENGTH 20<br>`msgty` c LENGTH 1<br>`msgno` n LENGTH 3<br>`msgv1` c LENGTH 50<br>`msgv2` c LENGTH 50<br>`msgv3` c LENGTH 50<br>`msgv4` c LENGTH 50<br>`oncom` c LENGTH 1<br>`vline` c LENGTH 1<br>`winsl` c LENGTH 79<br>`staco` i<br>`staro` i<br>`datar` c LENGTH 1<br>`host` c LENGTH 32<br>`locdb` c LENGTH 1<br>`locop` c LENGTH 1<br>`datlo` d<br>`timlo` t<br>`zonlo` c LENGTH 6 |
| `ty_s_data_element_text` | `header` string<br>`short` string<br>`medium` string<br>`long` string |
| `ty_s_class_descr` | `classname` string<br>`description` string |
| `ty_t_classes` | STANDARD TABLE OF ty_s_class_descr WITH DEFAULT KEY |
| `ty_s_stack` | `class` string<br>`include` string<br>`method` string<br>`line` string |
| `ty_t_stack` | STANDARD TABLE OF ty_s_stack WITH DEFAULT KEY |
| `ty_s_tenant` | `id` string<br>`guid` string<br>`subaccount_id` string<br>`global_account_id` string<br>`ui_url` string |
| `ty_s_sy` | `datum` d<br>`uzeit` t<br>`uname` c LENGTH 12<br>`sysid` c LENGTH 8<br>`saprl` c LENGTH 4 |
| `ty_usr01` | `mandt` c LENGTH 3<br>`bname` c LENGTH 12<br>`stcod` c LENGTH 20<br>`spld` c LENGTH 4<br>`splg` c LENGTH 1<br>`spdb` c LENGTH 1<br>`spda` c LENGTH 1<br>`datfm` c LENGTH 1<br>`dcpfm` c LENGTH 1<br>`hdest` c LENGTH 8<br>`hmand` c LENGTH 3<br>`hname` c LENGTH 12<br>`menon` c LENGTH 1<br>`menue` c LENGTH 20<br>`strtt` c LENGTH 20<br>`langu` c LENGTH 1<br>`cattkennz` c LENGTH 1<br>`timefm` c LENGTH 1<br>`ianatzonecode` n LENGTH 4 |
| `ty_s_dfies` | `tabname` c LENGTH 30<br>`fieldname` c LENGTH 30<br>`langu` string<br>`position` n LENGTH 4<br>`offset` n LENGTH 6<br>`domname` c LENGTH 30<br>`rollname` c LENGTH 30<br>`checktable` c LENGTH 30<br>`leng` n LENGTH 6<br>`intlen` n LENGTH 6<br>`outputlen` n LENGTH 6<br>`decimals` n LENGTH 6<br>`datatype` c LENGTH 4<br>`inttype` c LENGTH 1<br>`reftable` c LENGTH 30<br>`reffield` c LENGTH 30<br>`precfield` c LENGTH 30<br>`authorid` c LENGTH 3<br>`memoryid` c LENGTH 20<br>`logflag` c LENGTH 1<br>`mask` c LENGTH 20<br>`masklen` n LENGTH 4<br>`convexit` c LENGTH 5<br>`headlen` n LENGTH 2<br>`scrlen1` n LENGTH 2<br>`scrlen2` n LENGTH 2<br>`scrlen3` n LENGTH 2<br>`fieldtext` c LENGTH 60<br>`reptext` c LENGTH 55<br>`scrtext_s` c LENGTH 10<br>`scrtext_m` c LENGTH 20<br>`scrtext_l` c LENGTH 40<br>`keyflag` c LENGTH 1<br>`lowercase` c LENGTH 1<br>`mac` c LENGTH 1<br>`genkey` c LENGTH 1<br>`noforkey` c LENGTH 1<br>`valexi` c LENGTH 1<br>`noauthch` c LENGTH 1<br>`sign` c LENGTH 1<br>`dynpfld` c LENGTH 1<br>`f4availabl` c LENGTH 1<br>`comptype` c LENGTH 1<br>`lfieldname` c LENGTH 132<br>`ltrflddis` c LENGTH 1<br>`bidictrlc` c LENGTH 1<br>`outputstyle` n LENGTH 2<br>`nohistory` c LENGTH 1<br>`ampmformat` c LENGTH 1 |
| `ty_t_dfies` | STANDARD TABLE OF ty_s_dfies WITH DEFAULT KEY |
| `trobj_name` | c LENGTH 120 |
| `sxco_transport` | c LENGTH 20 |
| `ty_s_transport` | `short_description` string<br>`transport` sxco_transport<br>`task` sxco_transport<br>`selkz` abap_bool<br>`locl` abap_bool |
| `ty_t_data` | STANDARD TABLE OF ty_s_transport WITH EMPTY KEY |
| `ty_s_dfies_2` | `tabname` c LENGTH 30<br>`fieldname` c LENGTH 30<br>`langu` c LENGTH 1<br>`position` n LENGTH 4<br>`offset` n LENGTH 6<br>`domname` c LENGTH 30<br>`rollname` c LENGTH 30<br>`checktable` c LENGTH 30<br>`leng` n LENGTH 6<br>`intlen` n LENGTH 6<br>`outputlen` n LENGTH 6<br>`decimals` n LENGTH 6<br>`datatype` c LENGTH 4<br>`inttype` c LENGTH 1<br>`reftable` c LENGTH 30<br>`reffield` c LENGTH 30<br>`precfield` c LENGTH 30<br>`authorid` c LENGTH 3<br>`memoryid` c LENGTH 20<br>`logflag` c LENGTH 1<br>`mask` c LENGTH 20<br>`masklen` n LENGTH 4<br>`convexit` c LENGTH 5<br>`headlen` n LENGTH 2<br>`scrlen1` n LENGTH 2<br>`scrlen2` n LENGTH 2<br>`scrlen3` n LENGTH 2<br>`fieldtext` c LENGTH 60<br>`reptext` c LENGTH 55<br>`scrtext_s` c LENGTH 10<br>`scrtext_m` c LENGTH 20<br>`scrtext_l` c LENGTH 40<br>`keyflag` c LENGTH 1<br>`lowercase` c LENGTH 1<br>`mac` c LENGTH 1<br>`genkey` c LENGTH 1<br>`noforkey` c LENGTH 1<br>`valexi` c LENGTH 1<br>`noauthch` c LENGTH 1<br>`sign` c LENGTH 1<br>`dynpfld` c LENGTH 1<br>`f4availabl` c LENGTH 1<br>`comptype` c LENGTH 1<br>`lfieldname` c LENGTH 132<br>`ltrflddis` c LENGTH 1<br>`bidictrlc` c LENGTH 1<br>`outputstyle` n LENGTH 2<br>`nohistory` c LENGTH 1<br>`ampmformat` c LENGTH 1 |
| `ty_t_dfies_2` | STANDARD TABLE OF ty_s_dfies_2 WITH EMPTY KEY |
| `ty_shlp_intdescr` | `issimple` c LENGTH 1<br>`hotkey` c LENGTH 1<br>`selmtype` c LENGTH 1<br>`selmethod` c LENGTH 30<br>`texttab` c LENGTH 30<br>`selmexit` c LENGTH 30<br>`dialogtype` c LENGTH 1<br>`ddlanguage` c LENGTH 1<br>`ddtext` c LENGTH 60<br>`dialoginfo` c LENGTH 1<br>`f4state` c LENGTH 1<br>`tabname` c LENGTH 30<br>`fieldname` c LENGTH 30<br>`title` c LENGTH 60<br>`history` c LENGTH 1<br>`handle` int4<br>`autosuggest` c LENGTH 1<br>`fuzzy_search` c LENGTH 1<br>`fuzzy_similarity` p DECIMALS 1 LENGTH 2 |
| `ty_ddshiface` | `shlpfield` c LENGTH 30<br>`valtabname` c LENGTH 30<br>`valfield` c LENGTH 132<br>`value` c LENGTH 132<br>`internal` c LENGTH 1<br>`dispfield` c LENGTH 1<br>`f4field` c LENGTH 1<br>`topshlpnam` c LENGTH 30<br>`topshlpfld` c LENGTH 30 |
| `ty_ddshfprop` | `fieldname` c LENGTH 30<br>`shlpinput` c LENGTH 1<br>`shlpoutput` c LENGTH 1<br>`shlpselpos` n LENGTH 2<br>`shlplispos` n LENGTH 2<br>`shlpseldis` c LENGTH 1<br>`defaultval` c LENGTH 21 |
| `ty_ddshselopt` | `shlpname` c LENGTH 30<br>`shlpfield` c LENGTH 30<br>`sign` c LENGTH 1<br>`option` c LENGTH 2<br>`low` c LENGTH 45<br>`high` c LENGTH 45 |
| `ty_ddshtextsearch_field` | `fieldname` c LENGTH 30 |
| `tt_ddshtextsearch_fields` | STANDARD TABLE OF ty_ddshtextsearch_field WITH DEFAULT KEY |
| `ty_ddshtextsearch` | `request` c LENGTH 60<br>`fields` tt_ddshtextsearch_fields |
| `ty_shlp_descr` | `shlpname` c LENGTH 30<br>`shlptype` c LENGTH 2<br>`intdescr` ty_shlp_intdescr<br>`interface` STANDARD TABLE OF ty_ddshiface WITH EMPTY KEY<br>`fielddescr` STANDARD TABLE OF ty_s_dfies_2 WITH EMPTY KEY<br>`fieldprop` STANDARD TABLE OF ty_ddshfprop WITH EMPTY KEY<br>`selopt` STANDARD TABLE OF ty_ddshselopt WITH EMPTY KEY<br>`textsearch` ty_ddshtextsearch |
| `ty_s_bal_header` | `log_handle` string<br>`object` string<br>`subobject` string<br>`external_id` string<br>`log_date` d<br>`log_time` t<br>`user` string<br>`msg_count` i |
| `ty_t_bal_header` | STANDARD TABLE OF ty_s_bal_header WITH EMPTY KEY |
| `ty_s_bal_header_count` | `log_handle` string<br>`tcode` string<br>`program` string<br>`mode` string<br>`probclass` string<br>`cnt_all` i<br>`cnt_a` i<br>`cnt_e` i<br>`cnt_w` i<br>`cnt_i` i<br>`cnt_s` i |
| `ty_t_bal_header_count` | STANDARD TABLE OF ty_s_bal_header_count WITH EMPTY KEY |
| `ty_s_tr_object` | `pgmid` string<br>`object` string<br>`obj_name` string |
| `ty_t_tr_object` | STANDARD TABLE OF ty_s_tr_object WITH EMPTY KEY |
| `ty_s_tr_request` | `trkorr` string<br>`description` string<br>`owner` string<br>`status` string<br>`type` string |
| `ty_t_tr_request` | STANDARD TABLE OF ty_s_tr_request WITH EMPTY KEY |
| `ty_s_tr_table_key` | `tabname` string<br>`tabkey` string |
| `ty_t_tr_table_key` | STANDARD TABLE OF ty_s_tr_table_key WITH EMPTY KEY |
| `ty_s_tr_header` | `trkorr` string<br>`description` string<br>`owner` string<br>`status` string<br>`type` string<br>`target` string<br>`parent` string<br>`date` d<br>`time` t |
| `ty_t_tr_header` | STANDARD TABLE OF ty_s_tr_header WITH EMPTY KEY |
| `ty_s_lock_param` | `name` c LENGTH 30<br>`value` string |
| `ty_t_lock_param` | STANDARD TABLE OF ty_s_lock_param WITH DEFAULT KEY |
| `ty_s_lock` | `lock_object` string<br>`argument` string<br>`user` string<br>`mode` string<br>`client` string<br>`date` d<br>`time` t<br>`owner` string<br>`owner_vb` string |
| `ty_t_lock` | STANDARD TABLE OF ty_s_lock WITH DEFAULT KEY |
| `ty_s_lock_object` | `name` string<br>`tabname` string |
| `ty_t_lock_object` | STANDARD TABLE OF ty_s_lock_object WITH EMPTY KEY |
| `ty_s_changdoc` | `changenr` string<br>`username` string<br>`udate` d<br>`utime` t<br>`tcode` string<br>`fieldname` string<br>`old_value` string<br>`new_value` string<br>`tabname` string<br>`chngind` string |
| `ty_t_changdoc` | STANDARD TABLE OF ty_s_changdoc WITH EMPTY KEY |
| `ty_s_mail_attachment` | `name` string<br>`mime_type` string<br>`content` xstring |
| `ty_t_mail_attachment` | STANDARD TABLE OF ty_s_mail_attachment WITH EMPTY KEY |
| `ty_s_job` | `jobname` string<br>`jobcount` string |
| `ty_s_job_param` | `name` string<br>`t_range` ty_t_range |
| `ty_t_job_param` | STANDARD TABLE OF ty_s_job_param WITH EMPTY KEY |
| `ty_s_numrange` | `number` string<br>`returned_quantity` i<br>`returncode` string |
| `ty_s_numrange_interval` | `object` string<br>`subobject` string<br>`interval` string<br>`toyear` string<br>`from_number` string<br>`to_number` string<br>`current` string<br>`external` abap_bool |
| `ty_t_numrange_interval` | STANDARD TABLE OF ty_s_numrange_interval WITH EMPTY KEY |
| `ty_s_zip_file` | `name` string<br>`content` xstring |
| `ty_t_zip_file` | STANDARD TABLE OF ty_s_zip_file WITH EMPTY KEY |
| `ty_s_xml_attribute` | `name` string<br>`value` string |
| `ty_t_xml_attribute` | STANDARD TABLE OF ty_s_xml_attribute WITH EMPTY KEY |
| `ty_t_codepoint` | STANDARD TABLE OF i WITH EMPTY KEY |
| `ty_s_http_response` | `code` i<br>`reason` string<br>`body` string |
| `ty_s_user_info` | `uname` string<br>`name_formatted` string<br>`email` string<br>`langu` string<br>`timezone` string<br>`date_format` string<br>`decimal_format` string<br>`alias` string |
| `ty_s_num_statistics` | `count` i<br>`sum` decfloat34<br>`min` decfloat34<br>`max` decfloat34<br>`mean` decfloat34<br>`deviation` decfloat34<br>`variation` decfloat34 |
| `ty_s_now` | `date` d<br>`time` t<br>`time_zone` string<br>`timestampl` timestampl |
| `ty_s_terminal_info` | `address` string<br>`terminal` string |
| `ty_s_job_runtime` | `jobname` string<br>`jobcount` string<br>`catalog` string<br>`template` string |
| `ty_s_job_info` | `jobname` string<br>`jobcount` string<br>`status` string<br>`user` string<br>`start_date` d<br>`start_time` t<br>`end_date` d<br>`end_time` t |
| `ty_t_job_info` | STANDARD TABLE OF ty_s_job_info WITH EMPTY KEY |
| `ty_s_client` | `client` string<br>`text` string |
| `ty_t_client` | STANDARD TABLE OF ty_s_client WITH EMPTY KEY |
| `ty_s_client_settings` | `client` string<br>`cccategory` string<br>`cccoractiv` string |
| `ty_s_ddic_table_info` | `tabname` string<br>`found` abap_bool<br>`tabclass` string<br>`contflag` string<br>`clidep` abap_bool<br>`auth_group` string<br>`srcsystem` string |
| `ty_s_user` | `name` string<br>`full_name` string |
| `ty_t_user` | STANDARD TABLE OF ty_s_user WITH EMPTY KEY |
| `ty_s_user_role` | `name` string<br>`text` string<br>`valid_from` d<br>`valid_to` d |
| `ty_t_user_role` | STANDARD TABLE OF ty_s_user_role WITH EMPTY KEY |
| `ty_s_job_log` | `date` d<br>`time` t<br>`msgtype` string<br>`msgid` string<br>`msgno` string<br>`text` string |
| `ty_t_job_log` | STANDARD TABLE OF ty_s_job_log WITH EMPTY KEY |
| `ty_s_work_process` | `number` i<br>`pid` i |
| `ty_s_comp` | `name` string<br>`label` string<br>`type_kind` string<br>`decimals` i<br>`length` i<br>`boolean` abap_bool |
| `ty_t_comp` | STANDARD TABLE OF ty_s_comp WITH EMPTY KEY |
| `ty_s_fix_value` | `low` string<br>`high` string<br>`text` string |
| `ty_t_fix_value` | STANDARD TABLE OF ty_s_fix_value WITH EMPTY KEY |
| `ty_s_value_table` | `table` string<br>`field` string<br>`fields` string_table |
| `ty_s_search_help` | `name` string<br>`field` string |

## zabaputil_cl_util_util_db

Key / value persistence in table `zabaputil_t_91`: any data, stored as XML under a user and up to three handles. Source: [src/zabaputil_cl_util_util_db.clas.abap](src/zabaputil_cl_util_util_db.clas.abap)

| Method | What it does | In | Out |
|---|---|---|---|
| `delete_by_handle` | Deletes the entries stored for a user and up to three handles | `[uname]` clike<br>`[handle]` clike<br>`[handle2]` clike<br>`[handle3]` clike<br>`[check_commit]` abap_bool = abap_true |  |
| `save` | Stores any data as XML under a user and up to three handles and returns the id of the entry | `[uname]` clike<br>`[handle]` clike<br>`[handle2]` clike<br>`[handle3]` clike<br>`data` any<br>`[check_commit]` abap_bool = abap_true | `result` string |
| `load_by_id` | Reads one entry by its id | `[id]` clike | `result` any |
| `load_by_handle` | Reads the entry stored for a user and up to three handles | `[uname]` clike<br>`[handle]` clike<br>`[handle2]` clike<br>`[handle3]` clike | `result` any |
| `load_multi_by_handle` | Reads all entries that match a user and the handles given | `[uname]` clike<br>`[handle]` clike<br>`[handle2]` clike<br>`[handle3]` clike | `result` ty_t_db |

### <a id="zabaputil-cl-util-util-db-types"></a>Types

| Type | Definition |
|---|---|
| `ty_s_db` | zabaputil_t_91 |
| `ty_t_db` | STANDARD TABLE OF ty_s_db WITH EMPTY KEY |

## zabaputil_cl_util_util_http

HTTP in both directions: the request and response of an inbound handler, and an outbound client - `if_http_*` on-premise, `if_web_http_*` on ABAP Cloud. Source: [src/zabaputil_cl_util_util_http.clas.abap](src/zabaputil_cl_util_util_http.clas.abap)

| Method | What it does | In | Out |
|---|---|---|---|
| `client_create` | Creates an HTTP client for a destination or a URL - if_http_client or if_web_http_client | `[destination]` clike<br>`[url]` clike | `result` REF TO object |
| `client_call` | Sends one HTTP request to a destination or a URL and returns status, headers and body | `method` clike<br>`[body]` clike<br>`[destination]` clike<br>`[url]` clike<br>`[query]` clike | `result` ty_s_http_res |
| `client_request` | Sends the HTTP request described by a structure and returns status, headers and body | `is_req` ty_s_client_req | `result` ty_s_http_res |
| `factory` | Wraps the server object of an ICF handler (if_http_server) | `server` REF TO object | `result` REF TO zabaputil_cl_util_util_http |
| `factory_cloud` | Wraps request and response of a cloud HTTP service (if_web_http_request / _response) | `req` REF TO object<br>`res` REF TO object | `result` REF TO zabaputil_cl_util_util_http |
| `get_req_info` *(instance)* | Body, method, path and query of the request in one structure |  | `result` ty_s_http_req |
| `get_header_field` *(instance)* | Reads a header field of the request | `val` clike | `result` string |
| `get_cdata` *(instance)* | Reads the body of the request as text |  | `result` string |
| `get_method` *(instance)* | Reads the HTTP method of the request |  | `result` string |
| `set_cdata` *(instance)* | Sets the body of the response | `val` clike |  |
| `set_status` *(instance)* | Sets status code and reason of the response | `code` i<br>`reason` clike |  |
| `set_session_stateful` *(instance)* | Switches the session between stateful and stateless | `val` i |  |
| `get_response_cookie` *(instance)* | Reads a cookie of the response | `val` clike | `result` string |
| `delete_response_cookie` *(instance)* | Deletes a cookie of the response | `val` clike |  |
| `set_header_field` *(instance)* | Sets a header field of the response | `n` clike<br>`v` clike |  |
| `get_query` *(instance)* | Reads the query string of the request |  | `result` string |

### <a id="zabaputil-cl-util-util-http-types"></a>Types

| Type | Definition |
|---|---|
| `ty_s_http_req` | `method` string<br>`body` string<br>`path` string<br>`t_params` zabaputil_cl_util_util_context=&gt;ty_t_name_value<br>`query` string |
| `ty_s_http_res` | `body` string<br>`status_code` i<br>`status_reason` string |
| `ty_s_client_req` | `method` string<br>`url` string<br>`destination` string<br>`query` string<br>`body` string<br>`t_header` zabaputil_cl_util_util_context=&gt;ty_t_name_value<br>`timeout` i |

## zabaputil_cl_util_util_log

A message collector: takes messages of any kind and hands them back as table, text, CSV or XLSX. Source: [src/zabaputil_cl_util_util_log.clas.abap](src/zabaputil_cl_util_util_log.clas.abap)

| Method | What it does | In | Out |
|---|---|---|---|
| `add` *(instance)* | Adds the messages found in any data (exception, BAPIRET, sy, text, ...) to the log | `val` any | `result` REF TO zabaputil_cl_util_util_log |
| `info` *(instance)* | Adds a text as information | `val` clike | `result` REF TO zabaputil_cl_util_util_log |
| `error` *(instance)* | Adds a text as error | `val` clike | `result` REF TO zabaputil_cl_util_util_log |
| `warning` *(instance)* | Adds a text as warning | `val` clike | `result` REF TO zabaputil_cl_util_util_log |
| `success` *(instance)* | Adds a text as success message | `val` clike | `result` REF TO zabaputil_cl_util_util_log |
| `clear` *(instance)* | Removes all messages from the log |  | `result` REF TO zabaputil_cl_util_util_log |
| `has_error` *(instance)* | True if the log holds a message of type E, A or X |  | `result` abap_bool |
| `has_warning` *(instance)* | A warning or worse (W, E, A, X) |  | `result` abap_bool |
| `has_message` *(instance)* | A message of class id with number no in the log (no compared as a number: `1` and `001` are the same) | `id` clike<br>`no` clike | `result` abap_bool |
| `merge` *(instance)* | The messages of the other log appended to this one | `log` REF TO zabaputil_cl_util_util_log | `result` REF TO zabaputil_cl_util_util_log |
| `count` *(instance)* | Number of messages in the log |  | `result` i |
| `bal_save` *(instance)* | Writes the messages as a new application log - each call one more log with all messages | `object` clike<br>`subobject` clike<br>`id` clike<br>`[with_commit]` abap_bool = abap_true<br>`[second_db_connection]` abap_bool = abap_false<br>`[assign_to_job]` abap_bool = abap_false<br>`[expiry_date]` d<br>`[keep_until_expiry]` abap_bool = abap_false | `result` string |
| `bal_read` *(instance)* | Adds the messages of an application log (BAL) to the log | `object` clike<br>`subobject` clike<br>`id` clike |  |
| `to_csv` *(instance)* | The log as CSV |  | `result` string |
| `to_xlsx` *(instance)* | The log as XLSX workbook |  | `result` xstring |
| `to_msg` *(instance)* | The log as message table |  | `result` zabaputil_cl_util_util_context=&gt;ty_t_msg |
| `to_bapiret` *(instance)* | The messages in the shape of BAPIRET2 (the fields of the same name) - MOVE-CORRESPONDING to a BAPIRET2 table |  | `result` ty_t_bapiret |
| `to_string` *(instance)* | The log as text, one line per message |  | `result` string |

### <a id="zabaputil-cl-util-util-log-types"></a>Types

| Type | Definition |
|---|---|
| `ty_s_bapiret` | `type` c LENGTH 1<br>`id` c LENGTH 20<br>`number` n LENGTH 3<br>`message` c LENGTH 220<br>`message_v1` c LENGTH 50<br>`message_v2` c LENGTH 50<br>`message_v3` c LENGTH 50<br>`message_v4` c LENGTH 50 |
| `ty_t_bapiret` | STANDARD TABLE OF ty_s_bapiret WITH EMPTY KEY |

## zabaputil_cl_util_util_msg

Message handling - kept for callers of the class; the same methods are in the context class. Source: [src/zabaputil_cl_util_util_msg.clas.abap](src/zabaputil_cl_util_util_msg.clas.abap)

| Method | What it does | In | Out |
|---|---|---|---|
| `msg_get_text` | Text of the first message in any data | `val` any<br>`[val2]` any | `result` string |
| `msg_map` | Sets one message component by its name in a message structure | `name` clike<br>`val` data<br>`is_msg` zabaputil_cl_util_util_context=&gt;ty_s_msg | `result` zabaputil_cl_util_util_context=&gt;ty_s_msg |
| `msg_get` | Reads the messages out of any data - exception, BAPIRET, SYMSG, BAL or T100 structure, table of them | `val` any<br>`[val2]` any | `result` zabaputil_cl_util_util_context=&gt;ty_t_msg |
| `msg_get_by_sy` | The message in the sy-msg fields |  | `result` zabaputil_cl_util_util_context=&gt;ty_t_msg |
| `msg_get_collect` | Reads all messages out of any data as one text, one line per message | `val` any<br>`[val2]` any | `result` string |

## zabaputil_cl_util_util_range

Builds range rows (select-options) and renders ranges as a WHERE clause. Source: [src/zabaputil_cl_util_util_range.clas.abap](src/zabaputil_cl_util_util_range.clas.abap)

| Method | What it does | In | Out |
|---|---|---|---|
| `eq` | Range row: equal to the value | `val` clike<br>`[sign]` clike = `I` | `result` zabaputil_cl_util_util_context=&gt;ty_s_range |
| `ne` | Range row: not equal to the value | `val` clike<br>`[sign]` clike = `I` | `result` zabaputil_cl_util_util_context=&gt;ty_s_range |
| `bt` | Range row: between low and high | `low` clike<br>`high` clike<br>`[sign]` clike = `I` | `result` zabaputil_cl_util_util_context=&gt;ty_s_range |
| `cp` | Range row: matches the pattern | `val` clike<br>`[sign]` clike = `I` | `result` zabaputil_cl_util_util_context=&gt;ty_s_range |
| `gt` | Range row: greater than the value | `val` clike<br>`[sign]` clike = `I` | `result` zabaputil_cl_util_util_context=&gt;ty_s_range |
| `ge` | Range row: greater than or equal to the value | `val` clike<br>`[sign]` clike = `I` | `result` zabaputil_cl_util_util_context=&gt;ty_s_range |
| `lt` | Range row: less than the value | `val` clike<br>`[sign]` clike = `I` | `result` zabaputil_cl_util_util_context=&gt;ty_s_range |
| `le` | Range row: less than or equal to the value | `val` clike<br>`[sign]` clike = `I` | `result` zabaputil_cl_util_util_context=&gt;ty_s_range |
| `get_sql_multi` | Renders several ranges, one per field, as one WHERE clause | `t_sql` string_table | `result` string |
| `constructor` *(instance)* | Takes a field name and a reference to its range table | `iv_fieldname` clike<br>`ir_range` REF TO data |  |
| `get_sql` *(instance)* | Renders the range as the WHERE condition of its field |  | `result` string |

## zabaputil_cl_util_util_xlsx

util - xlsx reader and writer An Excel workbook (.xlsx, Office Open XML) written from internal tables and read into them - no abap2xlsx, no XCO. What the class needs of the system (ZIP, UTF-8, the XML reader, RTTI) it takes from zabaputil_cl_util_util_context, so it runs on every release down to 7.02 and on ABAP Cloud. Source: [src/zabaputil_cl_util_util_xlsx.clas.abap](src/zabaputil_cl_util_util_xlsx.clas.abap)

| Method | What it does | In | Out |
|---|---|---|---|
| `factory` | a new workbook, to be filled with add_sheet( ) | `[shared_strings]` abap_bool | `result` REF TO zabaputil_cl_util_util_xlsx |
| `factory_by_xlsx` | the workbook of a file, to be read - zabaputil_cx_util_util_error when the file is no .xlsx workbook | `val` xstring | `result` REF TO zabaputil_cl_util_util_xlsx |
| `xlsx_by_itab` | a workbook of one sheet, in one call | `val` ANY TABLE<br>`[layout]` ty_s_layout | `result` xstring |
| `itab_by_xlsx` | the first sheet of a file into a table, by its header row - see get_table( ) | `val` xstring | `result` ANY TABLE |
| `add_sheet` *(instance)* | One more sheet, with the rows of val where it is given - rendered at once, so val is not kept | `[val]` ANY TABLE<br>`[name]` clike<br>`[layout]` ty_s_layout | `result` REF TO zabaputil_cl_util_util_xlsx |
| `add_table` *(instance)* | One more table on the sheet added last, at layout-start_cell (A1 when it is empty): a second table, or one under a title | `val` ANY TABLE<br>`[layout]` ty_s_layout | `result` REF TO zabaputil_cl_util_util_xlsx |
| `set_cell` *(instance)* | One cell of the sheet added last - a title, a label, a note under a table | `row` i<br>`col` i<br>`[val]` any<br>`[formula]` clike<br>`[format]` clike<br>`[style]` ty_s_style<br>`[link]` clike | `result` REF TO zabaputil_cl_util_util_xlsx |
| `set_row` *(instance)* | The height, visibility or outline level of a row of the sheet added last - instead of what its table set | `row` i<br>`[height]` i<br>`[hidden]` abap_bool<br>`[outline_level]` i | `result` REF TO zabaputil_cl_util_util_xlsx |
| `set_column` *(instance)* | The width, visibility or outline level of a column of the sheet added last - instead of what its table set | `col` i<br>`[width]` i<br>`[hidden]` abap_bool<br>`[outline_level]` i | `result` REF TO zabaputil_cl_util_util_xlsx |
| `merge` *(instance)* | The cells of a range (`A1:D1`) as one cell of the sheet added last, which shows the value of the first | `range` clike | `result` REF TO zabaputil_cl_util_util_xlsx |
| `add_validation` *(instance)* | What the cells of a range (`B2:B100`) of the sheet added last take when they are typed in Excel | `range` clike<br>`validation` ty_s_validation | `result` REF TO zabaputil_cl_util_util_xlsx |
| `add_name` *(instance)* | A name for a range, as a formula names it (`Rates` for `'Rates'!$A$2:$B$20`) | `name` clike<br>`ref` clike<br>`[local]` abap_bool | `result` REF TO zabaputil_cl_util_util_xlsx |
| `add_rule` *(instance)* | A rule of conditional formatting for the cells of a range (`C2:C100`) of the sheet added last | `range` clike<br>`rule` ty_s_rule | `result` REF TO zabaputil_cl_util_util_xlsx |
| `add_comment` *(instance)* | A note on a cell of the sheet added last, shown when the mouse is on it | `row` i<br>`col` i<br>`text` clike<br>`[author]` clike | `result` REF TO zabaputil_cl_util_util_xlsx |
| `add_image` *(instance)* | A picture on the sheet added last, its top left corner in a cell | `row` i<br>`col` i<br>`image` xstring<br>`[width]` i<br>`[height]` i | `result` REF TO zabaputil_cl_util_util_xlsx |
| `protect_workbook` *(instance)* | The sheets of the workbook can be neither added, deleted, moved nor renamed - with Excel's legacy hash of the password, no encryption | `[password]` clike | `result` REF TO zabaputil_cl_util_util_xlsx |
| `set_properties` *(instance)* | the title, the author and the other document properties | `val` ty_s_properties | `result` REF TO zabaputil_cl_util_util_xlsx |
| `get_xlsx` *(instance)* | the file of the workbook built with add_sheet( ) |  | `result` xstring |
| `get_sheet_names` *(instance)* | the names of the sheets, in the order of the workbook | `[no_hidden]` abap_bool | `result` string_table |
| `get_cells` *(instance)* | Every cell of a sheet that holds a value, row by row | `[sheet]` clike<br>`[index]` i = 1<br>`[range]` clike<br>`[max_rows]` i<br>`[skip_hidden]` abap_bool<br>`[fill_merged]` abap_bool | `result` ty_t_cell |
| `get_table` *(instance)* | A sheet into a table | `[sheet]` clike<br>`[index]` i = 1<br>`[header_row]` i = 1<br>`[t_column]` ty_t_column<br>`[range]` clike<br>`[max_rows]` i<br>`[skip_hidden]` abap_bool<br>`[table_name]` clike<br>`[date_order]` clike = `DMY` | `result` ANY TABLE<br>`t_error` ty_t_error |
| `get_table_ref` *(instance)* | A sheet as a table of strings whose components are named after the header row (`Order Id` becomes ORDER_ID; a column without a header, or all of them ... | `[sheet]` clike<br>`[index]` i = 1<br>`[header_row]` i = 1<br>`[range]` clike<br>`[max_rows]` i<br>`[skip_hidden]` abap_bool<br>`[table_name]` clike | `result` REF TO data |
| `rows_open` *(instance)* | The rows of a sheet one at a time, for a sheet that is too large for a table: rows_open( ), then rows_next( ) until eof | `[sheet]` clike<br>`[index]` i = 1<br>`[range]` clike<br>`[skip_hidden]` abap_bool | `result` REF TO zabaputil_cl_util_util_xlsx |
| `rows_next` *(instance)* | the cells of the next row that holds a value - eof when there is none |  | `t_cell` ty_t_cell<br>`eof` abap_bool |
| `get_merged` *(instance)* | the merged ranges of a sheet (`A1:D1`) | `[sheet]` clike<br>`[index]` i = 1 | `result` string_table |
| `get_hyperlinks` *(instance)* | the links of the cells of a sheet | `[sheet]` clike<br>`[index]` i = 1 | `result` ty_t_hyperlink |
| `get_cell_formats` *(instance)* | The formats of the cells of a sheet that have one of their own - read on their own, so that a read of the values does not pay for them | `[sheet]` clike<br>`[index]` i = 1 | `result` ty_t_cell_format |
| `get_defined_names` *(instance)* | the defined names of the workbook |  | `result` ty_t_defined_name |
| `get_excel_tables` *(instance)* | the Excel tables of the workbook, sheet by sheet |  | `result` ty_t_excel_table |
| `column_to_letters` | 1 gives A, 27 gives AA, 16384 gives XFD | `val` i | `result` string |
| `column_to_number` | A gives 1, AA gives 27 - of a cell address (`$AB$12`) the column | `val` clike | `result` i |

### <a id="zabaputil-cl-util-util-xlsx-types"></a>Types

| Type | Definition |
|---|---|
| `ty_s_style` | `bold` abap_bool<br>`italic` abap_bool<br>`underline` abap_bool<br>`strike` abap_bool<br>`size` i<br>`font` string<br>`color` string<br>`fill` string<br>`border` string<br>`border_top` string<br>`border_bottom` string<br>`border_left` string<br>`border_right` string<br>`border_color` string<br>`halign` string<br>`valign` string<br>`wrap` abap_bool<br>`indent` i<br>`rotation` i<br>`unlocked` abap_bool |
| `ty_s_rule` | `type` string<br>`operator` string<br>`formula1` string<br>`formula2` string<br>`text` string<br>`rank` i<br>`percent` abap_bool<br>`bottom` abap_bool<br>`style` ty_s_style<br>`color_min` string<br>`color_mid` string<br>`color_max` string<br>`icon_set` string<br>`stop` abap_bool |
| `ty_s_validation` | `type` string<br>`operator` string<br>`t_value` string_table<br>`formula1` string<br>`formula2` string<br>`no_blank` abap_bool<br>`no_dropdown` abap_bool<br>`prompt_title` string<br>`prompt` string<br>`error_title` string<br>`error` string<br>`error_style` string |
| `ty_s_properties` | `title` string<br>`subject` string<br>`creator` string<br>`keywords` string<br>`description` string<br>`category` string<br>`company` string<br>`application` string<br>`created` p LENGTH 8 DECIMALS 0 |
| `ty_s_column` | `name` string<br>`header` string<br>`format` string<br>`width` i<br>`formula` string<br>`total` string<br>`style` ty_s_style<br>`hidden` abap_bool<br>`outline_level` i<br>`link` string<br>`validation` ty_s_validation<br>`rule` ty_s_rule<br>`conv_exit` string<br>`fixed_value_text` abap_bool<br>`currency` string<br>`unit` string |
| `ty_t_column` | STANDARD TABLE OF ty_s_column WITH EMPTY KEY |
| `ty_s_layout` | `t_column` ty_t_column<br>`no_header` abap_bool<br>`ddic_header` abap_bool<br>`freeze_header` abap_bool<br>`auto_filter` abap_bool<br>`table_style` string<br>`table_name` string<br>`no_row_stripes` abap_bool<br>`column_stripes` abap_bool<br>`no_filter` abap_bool<br>`start_cell` string<br>`header_style` ty_s_style<br>`row_height` i<br>`outline_level` i<br>`time_zone` string<br>`freeze_cell` string<br>`hidden` abap_bool<br>`tab_color` string<br>`no_gridlines` abap_bool<br>`zoom` i<br>`landscape` abap_bool<br>`paper_size` i<br>`fit_width` i<br>`fit_height` i<br>`margin` i<br>`print_area` string<br>`repeat_header` abap_bool<br>`header_text` string<br>`footer_text` string<br>`protect` abap_bool<br>`password` string |
| `ty_s_cell` | `row` i<br>`col` i<br>`kind` string<br>`value` string<br>`formula` string |
| `ty_t_cell` | STANDARD TABLE OF ty_s_cell WITH EMPTY KEY |
| `ty_s_error` | `sheet` string<br>`cell` string<br>`row` i<br>`col` i<br>`value` string<br>`component` string<br>`message` string |
| `ty_t_error` | STANDARD TABLE OF ty_s_error WITH EMPTY KEY |
| `ty_s_hyperlink` | `cell` string<br>`target` string<br>`display` string |
| `ty_t_hyperlink` | STANDARD TABLE OF ty_s_hyperlink WITH EMPTY KEY |
| `ty_s_defined_name` | `name` string<br>`sheet` string<br>`ref` string |
| `ty_t_defined_name` | STANDARD TABLE OF ty_s_defined_name WITH EMPTY KEY |
| `ty_s_excel_table` | `name` string<br>`sheet` string<br>`ref` string<br>`header_rows` i<br>`totals_rows` i |
| `ty_t_excel_table` | STANDARD TABLE OF ty_s_excel_table WITH EMPTY KEY |
| `ty_s_cell_format` | `row` i<br>`col` i<br>`format` string<br>`bold` abap_bool<br>`italic` abap_bool<br>`underline` abap_bool<br>`color` string<br>`fill` string<br>`halign` string<br>`wrap` abap_bool |
| `ty_t_cell_format` | STANDARD TABLE OF ty_s_cell_format WITH EMPTY KEY |

## zabaputil_cl_util_util_xml

A fluent builder for XML documents. Source: [src/zabaputil_cl_util_util_xml.clas.abap](src/zabaputil_cl_util_util_xml.clas.abap)

| Method | What it does | In | Out |
|---|---|---|---|
| `factory` | Creates the root node of a new XML document |  | `result` REF TO zabaputil_cl_util_util_xml |
| `constructor` *(instance)* | Creates a node; use factory for a document |  |  |
| `__` *(instance)* | Adds a child element and returns the child | `n` clike<br>`[ns]` clike<br>`[a]` clike<br>`[v]` clike<br>`[p]` zabaputil_cl_util_util_context=&gt;ty_t_name_value | `result` REF TO zabaputil_cl_util_util_xml |
| `_` *(instance)* | Adds a child element and returns the current node | `n` clike<br>`[ns]` clike<br>`[a]` clike<br>`[v]` clike<br>`[p]` zabaputil_cl_util_util_context=&gt;ty_t_name_value | `result` REF TO zabaputil_cl_util_util_xml |
| `_if` *(instance)* | Adds a child element if the condition is true and returns the current node | `when` abap_bool<br>`n` clike<br>`[ns]` clike<br>`[a]` clike<br>`[v]` clike<br>`[p]` zabaputil_cl_util_util_context=&gt;ty_t_name_value | `result` REF TO zabaputil_cl_util_util_xml |
| `__if` *(instance)* | Adds a child element if the condition is true and returns the child, else the current node | `when` abap_bool<br>`n` clike<br>`[ns]` clike<br>`[a]` clike<br>`[v]` clike<br>`[p]` zabaputil_cl_util_util_context=&gt;ty_t_name_value | `result` REF TO zabaputil_cl_util_util_xml |
| `p` *(instance)* | Sets an attribute of the current node | `n` clike<br>`v` clike | `result` REF TO zabaputil_cl_util_util_xml |
| `n` *(instance)* | Returns the parent node, or the ancestor with the name given | `[name]` clike | `result` REF TO zabaputil_cl_util_util_xml |
| `n_prev` *(instance)* | Returns the node that was added last |  | `result` REF TO zabaputil_cl_util_util_xml |
| `n_root` *(instance)* | Returns the root node |  | `result` REF TO zabaputil_cl_util_util_xml |
| `stringify` *(instance)* | Renders the node, or the whole document, as XML text | `[from_root]` abap_bool = abap_true<br>`[indent]` abap_bool = abap_false | `result` string |

## zabaputil_cx_util_util_error

The one exception of the catalog (no-check): a text or a cause, the chain of previous exceptions, a full report. Source: [src/zabaputil_cx_util_util_error.clas.abap](src/zabaputil_cx_util_util_error.clas.abap)

| Method | What it does | In | Out |
|---|---|---|---|
| `constructor` *(instance)* | Takes a text or an exception as the cause, and the previous exception | `[val]` any<br>`[previous]` REF TO cx_root |  |
| `get_text_own` *(instance)* | Text of this exception alone, without the chain of previous ones |  | `result` string |
| `get_text_own_by_x` | Text of any exception alone, without the chain of previous ones | `val` REF TO cx_root | `result` string |
| `get_text_full` | Full report of an exception: every message of the chain, attributes, source position | `val` REF TO cx_root | `result` string |
