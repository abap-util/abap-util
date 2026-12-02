# abap-util API

Every public method of abap-util: a wrapper around the SAP environment - kernel classes, function modules and released APIs behind static ABAP methods that work the same on NetWeaver 7.02, Standard ABAP and ABAP Cloud.

abap-util is consumed as a renamed copy, not as an installed dependency: a project copies the classes it needs into its own namespace. What is listed here is the master of those copies.

## How to read this

- One section per class, one row per public method, in the order of the source.
- **In** are the importing and changing parameters, **Out** the exporting, changing and returning ones. `[name]` is optional.
- Every method is static unless its row says *instance*.
- A method that cannot do its work raises `zabaputil_cx_util_util_error` (no-check) - also where the current environment has no implementation for it.
- This file is generated from the ABAP Doc of the classes (`npm run api`). Change the comment in the class, not this file.

## Classes

| Area | Class | What it is for | Methods |
|---|---|---|---|
| util | [`zabaputil_cl_util_util_ai`](#zabaputil_cl_util_util_ai) | A language model behind one call | 6 |
| util | [`zabaputil_cl_util_util_context`](#zabaputil_cl_util_util_context) | The façade: every wrapper that needs no state, as a static method, sorted by name prefix | 446 |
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
| `config_default` | The defaults of a provider: endpoint, model, max_tokens, timeout and the version header | `provider` | `result` |
| `chat` | Sends the conversation and returns the answer | `messages`, `config` | `result` |
| `complete` | chat( ) with one user message | `prompt`, `config` | `result` |
| `request_body` | The JSON body chat( ) sends to an HTTP provider | `messages`, `config` | `result` |
| `request_header` | The header fields chat( ) sends to an HTTP provider | `config` | `result` |
| `answer_parse` | The answer in the body of a response of an HTTP provider | `provider`, `body` | `result` |

## zabaputil_cl_util_util_context

The façade: every wrapper that needs no state, as a static method, sorted by name prefix. Source: [src/zabaputil_cl_util_util_context.clas.abap](src/zabaputil_cl_util_util_context.clas.abap)

[Strings, regular expressions, escaping](#zabaputil-cl-util-util-context-strings-regular-expressions-escaping) · [Validation and checks](#zabaputil-cl-util-util-context-validation-and-checks) · [Conversion, base64, numbers](#zabaputil-cl-util-util-context-conversion-base64-numbers) · [JSON, XML, CSV](#zabaputil-cl-util-util-context-json-xml-csv) · [UUID, hashing, compression](#zabaputil-cl-util-util-context-uuid-hashing-compression) · [URL and outbound HTTP](#zabaputil-cl-util-util-context-url-and-outbound-http) · [Internal tables and data access](#zabaputil-cl-util-util-context-internal-tables-and-data-access) · [Ranges, filters, tokens](#zabaputil-cl-util-util-context-ranges-filters-tokens) · [RTTI and DDIC](#zabaputil-cl-util-util-context-rtti-and-ddic) · [Messages and errors](#zabaputil-cl-util-util-context-messages-and-errors) · [BAPI calls](#zabaputil-cl-util-util-context-bapi-calls) · [Time, calendar, factory calendar](#zabaputil-cl-util-util-context-time-calendar-factory-calendar) · [Currency, units, languages](#zabaputil-cl-util-util-context-currency-units-languages) · [Barcodes](#zabaputil-cl-util-util-context-barcodes) · [Context: user, system, session](#zabaputil-cl-util-util-context-context-user-system-session) · [Database](#zabaputil-cl-util-util-context-database) · [Locks](#zabaputil-cl-util-util-context-locks) · [Application log (BAL)](#zabaputil-cl-util-util-context-application-log-bal) · [Transport requests](#zabaputil-cl-util-util-context-transport-requests) · [Background, parallel, RFC, messaging](#zabaputil-cl-util-util-context-background-parallel-rfc-messaging) · [Files, documents, output](#zabaputil-cl-util-util-context-files-documents-output)

### <a id="zabaputil-cl-util-util-context-strings-regular-expressions-escaping"></a>Strings, regular expressions, escaping

| Method | What it does | In | Out |
|---|---|---|---|
| `c_trim_upper` | Removes leading and trailing whitespace and converts to upper case | `val` | `result` |
| `c_trim` | Removes leading and trailing whitespace including tabs and line breaks | `val` | `result` |
| `c_trim_lower` | Removes leading and trailing whitespace and converts to lower case | `val` | `result` |
| `c_contains` | True if the text contains the substring | `val`, `sub` | `result` |
| `c_starts_with` | True if the text starts with the prefix | `val`, `prefix` | `result` |
| `c_ends_with` | True if the text ends with the suffix | `val`, `suffix` | `result` |
| `c_split` | Splits a text at a separator into a table of strings | `val`, `sep` | `result` |
| `c_join` | Concatenates a table of strings with a separator | `tab`, `[sep]` | `result` |
| `c_pad_left` | Fills a text on the left up to a length (default pad character 0) | `val`, `len`, `[pad]` | `result` |
| `c_pad_right` | Fills a text on the right up to a length | `val`, `len`, `[pad]` | `result` |
| `c_truncate` | Cuts a text to a maximum length and ends it with an ellipsis | `val`, `max`, `[ellipsis]` | `result` |
| `c_substring_safe` | Substring by offset and length that never dumps when either is out of range | `val`, `[off]`, `[len]` | `result` |
| `c_replace_all` | Replaces every occurrence of a substring | `val`, `sub`, `new_val` | `result` |
| `c_is_blank` | True if the text is empty or whitespace only | `val` | `result` |
| `text_edit_mask` | val through an edit mask, as WRITE . | `val`, `mask` | `result` |
| `c_html_to_text` | The text of an HTML fragment: the tags are taken out, a line ends at a break and at the end of a paragraph, a block, a heading, a table row or a list ... | `val` | `result` |
| `text_get` | The text of a message with its variables | `msgid`, `msgno`, `[v1]`, `[v2]`, `[v3]`, `[v4]`, `[langu]` | `result` |
| `c_get_codepoints` | The Unicode code points of a text, one row per character | `val` | `result` |
| `c_escape_html` | Escapes a text for HTML | `val` | `result` |
| `c_escape_json` | Escapes a text for a JSON string | `val` | `result` |
| `c_escape_js` | Escape a text for a JavaScript string literal in a script - single- or double-quoted alike | `val` | `result` |
| `c_escape_xml` | Escape a text for an XML attribute value | `val` | `result` |
| `c_unescape_xml` | The text of an XML text node or attribute value with its references resolved: the five named entities (&lt; &gt; &amp; &quot | `val` | `result` |
| `c_filter_chars` | The characters of val that occur in allowed, in their order - an allow-list strip for a value that is reflected back somewhere | `val`, `allowed` | `result` |
| `c_cut_at` | val up to the first occurrence of sub - val itself when sub does not occur (unlike substring_before( ), which answers empty then) | `val`, `sub` | `result` |
| `c_levenshtein` | Edit distance between two texts | `val1`, `val2` | `result` |
| `regex_match` | True if the text matches the regular expression | `val`, `regex` | `result` |
| `regex_find_all` | All matches of a regular expression in a text | `val`, `regex` | `result` |
| `regex_replace_all` | Replaces every match of a regular expression | `val`, `regex`, `new_val` | `result` |
| `c_wrap` | val broken into lines of at most width characters: a line ends at the last blank that still fits, a word longer than width is cut at width | `val`, `width` | `result` |
| `c_split_by_length` | val cut into pieces of len characters, the last one as long as what is left | `val`, `len` | `result` |
| `text_align` | val in width characters, aligned LEFT, RIGHT or CENTER with blanks | `val`, `width`, `[align]` | `result` |

### <a id="zabaputil-cl-util-util-context-validation-and-checks"></a>Validation and checks

| Method | What it does | In | Out |
|---|---|---|---|
| `check_bound_a_not_initial` | True if the reference is bound and the data behind it is not initial | `val` | `result` |
| `check_unassign_initial` | True if the reference is not bound or the data behind it is initial | `val` | `result` |
| `check_is_email` | True if the text has the form of an e-mail address | `val` | `result` |
| `check_is_numeric_string` | True if the text is a number | `val` | `result` |
| `check_is_number_text` | Does conv_string_to_number read val as a number, without leaving anything out | `val` | `result` |
| `check_int_digits` | Is val, surrounding blanks aside, one to nine digits | `val` | `result` |
| `check_is_date_valid` | True if the text is a date of the calendar in the format named | `val`, `[format]` | `result` |
| `check_is_guid` | True if the text is a UUID with 32 or 36 characters | `val` | `result` |
| `check_max_length` | True if the text is not longer than the maximum | `val`, `max` | `result` |
| `check_is_gs1_check_digit` | abap_true if the last digit of val is the correct GS1 check digit | `val` | `result` |
| `check_abap_cloud` | True if the system is ABAP Cloud - decided once by whether the classic DDIC can be described |  | `result` |

### <a id="zabaputil-cl-util-util-context-conversion-base64-numbers"></a>Conversion, base64, numbers

| Method | What it does | In | Out |
|---|---|---|---|
| `conv_get_as_data_ref` | Returns a reference to the data passed in | `val` | `result` |
| `boolean_check_by_data` | True if the data object is typed with one of the boolean DDIC types (abap_bool, xfeld, flag, ...) | `val` | `result` |
| `boolean_abap_2_json` | Renders abap_true / abap_false as the JSON literals true / false | `val` | `result` |
| `boolean_check_by_name` | True if the type name is one of the boolean DDIC types | `val` | `result` |
| `conv_copy_ref_data` | Creates a copy of the data behind a reference and returns a reference to it | `from` | `result` |
| `conv_get_xstring_by_data_uri` | The content of a data URI (data:[mime][;base64],payload) - see conv_get_file_by_data_uri | `val` | `result` |
| `conv_get_file_by_data_uri` | A data URI (RFC 2397, data:[mime][;charset=...][;base64],payload) as MIME type and content | `val`, `[file_name]` | `result` |
| `conv_exit` | Run a conversion exit: CONVERSION_EXIT_&lt;convexit&gt;_INPUT, or _OUTPUT | `convexit`, `[output]`, `[from]`, `value` | `value` |
| `conv_string_to_date` | Parses a date given as text in the format named (default YYYY-MM-DD) | `val`, `[format]` | `result` |
| `conv_date_to_string` | Renders a date as text in the format named (default YYYY-MM-DD) | `val`, `[format]` | `result` |
| `conv_number_to_string` | Renders a number as text with a number of decimals and an optional thousands separator | `val`, `[decimals]`, `[sep_thousands]` | `result` |
| `conv_string_to_number` | Parses a number given as text, with either decimal separator | `val` | `result` |
| `conv_string_to_time` | A time as a user types it - HH:MM:SS, HH:MM, with AM / PM, or the six digits HHMMSS - as a time | `val` | `result` |
| `conv_get_xstring_by_bintab` | The bytes of a binary table (SOLIX, BAPICONTEN, W3MIME, TLINE holding raw bytes, ...) as one xstring - the inverse of conv_get_bintab_by_xstring | `val`, `[length]` | `result` |
| `conv_alpha_in` | A document or object number in the internal format: a number padded with leading zeros to iv_length, anything else unchanged | `iv_value`, `[iv_length]` | `rv_result` |
| `conv_decode_x_base64` | Decodes base64 text to binary | `val` | `result` |
| `conv_encode_x_base64` | Encodes binary as base64 text | `val` | `result` |
| `conv_get_string_by_xstring` | Converts UTF-8 binary to text | `val` | `result` |
| `conv_get_xstring_by_string` | Converts text to UTF-8 binary | `val` | `result` |
| `conv_get_bintab_by_xstring` | Cut an XSTRING into the lines of a binary table, as SCMS_XSTRING_TO_BINARY does - without the function module, so it runs on ABAP Cloud too | `val` | `result` |
| `convexit_ext` | Runs the input conversion exit of a field (CONVERSION_EXIT_*_INPUT); no conversion on ABAP Cloud | `name`, `val`, `result` | `result` |
| `conv_get_xlsx_by_itab` | An Excel workbook (Office Open XML) of one sheet: a header row with the component names, then one row per line of val | `val` | `result` |
| `conv_get_itab_by_xlsx` | Deprecated - raises always | `val` | `result` |
| `num_round` | Rounds a number to a number of decimals (half up by default) | `val`, `[decimals]`, `[mode]` | `result` |
| `conv_get_text_by_user` | A value as the current user reads it: a date or a time in the user's format (DATE = USER, TIME = USER), a number with the user's separators (NUMBER = ... | `val`, `[currency]`, `[unit]`, `[decimals]` | `result` |
| `conv_struct_to_text` | A flat structure as one text: every component in its full length, one behind the other, nested structures included | `val` | `result` |
| `conv_text_to_struct` | The reverse of conv_struct_to_text: val cut into the components of result by their lengths | `val` | `result` |
| `conv_get_string_by_file` | Converts the binary content of a text file to text - UTF-8, else Windows-1252 | `val` | `result` |
| `value_table_select` | the rows of value table table with the text of its text table in the logon language as last column - unbound when it cannot be read | `table`, `[max]`, `[pattern]` | `result` |
| `conv_alpha_in_by_type` | the conversion exit ALPHA of the data element of val, as SAP GUI runs it on input: 4711 into a KUNNR is 0000004711 - else val stays | `val` | `val` |
| `conv_to_text` | Renders a value as text - date and time in the format of the user | `val` | `result` |
| `value_check` | VALUE CHECK - is val one of the fixed values of its domain or a key of its value table | `val` | `result` |

### <a id="zabaputil-cl-util-util-context-json-xml-csv"></a>JSON, XML, CSV

| Method | What it does | In | Out |
|---|---|---|---|
| `json_stringify` | Serializes any ABAP data to JSON (ajson) | `any` | `result` |
| `xml_parse` | Deserializes asXML into ABAP data (transformation ID) | `xml` | `any` |
| `xml_stringify` | Serializes any ABAP data to asXML (transformation ID) | `any` | `result` |
| `json_parse` | Deserializes JSON into ABAP data (ajson) | `val`, `data` | `data` |
| `xml_srtti_stringify` | Serializes data together with its type description to XML (S-RTTI) | `data` | `result` |
| `xml_srtti_parse` | Creates data from XML that carries its own type description (S-RTTI) | `rtti_data` | `result` |
| `csv_escape_cell` | One CSV cell: wrapped in double quotes when it carries the separator, a quote or a line break, quotes doubled | `val`, `[separator]` | `result` |
| `xml_reader_create` | A reader over an XML document, node by node and without building a tree - what a large document (the sheet of a workbook) needs | `val` | `result` |
| `xml_reader_next` | The next node of the document: an element opening (name, and its attributes when t_attribute is asked for), its text (value) or its end (name) | `reader` | `kind`, `name`, `value`, `t_attribute` |
| `xml_srtti_descr` | the S-RTTI descriptor object of a data object - the shipped mirror, or the system's own S-RTTI where it is installed | `data` | `result` |
| `xml_srtti_parse_pair` | The way back for xml_srtti_stringify_pair: one parse per document | `iv_type`, `iv_data` | `result` |
| `xml_srtti_stringify_pair` | The S-RTTI descriptor graph and the data of a dynamically typed object as TWO asXML documents | `data` | `ev_type`, `ev_data` |
| `entity_select` | the rows of entity - a CDS view entity, or a table or view of the DDIC - as the value help of a field: what @Consumption.valueHelpDefinition names | `entity`, `[max]`, `[column]`, `[pattern]` | `result` |

### <a id="zabaputil-cl-util-util-context-uuid-hashing-compression"></a>UUID, hashing, compression

| Method | What it does | In | Out |
|---|---|---|---|
| `uuid_get_c32` | Creates a UUID, 32 characters (cl_system_uuid, then GUID_CREATE) |  | `result` |
| `uuid_get_c22` | Creates a UUID, 22 characters (base64) |  | `result` |
| `zip_pack` | Packs files (name, content) into a ZIP archive | `files` | `result` |
| `zip_unpack` | Unpacks a ZIP archive into files (name, content) | `val` | `result` |
| `zip_load` | A ZIP archive opened, its files unpacked one at a time with zip_get( ) - for an archive of which a few files are read | `val` | `result` |
| `zip_names` | the names of the files of an archive opened with zip_load( ) | `zip` | `result` |
| `zip_get` | one file of an archive opened with zip_load( ), unpacked - raises for a name the archive does not have, or a file that cannot be unpacked | `zip`, `name` | `result` |
| `gzip_compress` | DEFLATE (RFC 1951) of bytes, without any header - what CL_ABAP_GZIP writes | `val` | `result` |
| `gzip_decompress` | The bytes of a DEFLATE stream (RFC 1951, no header) | `val` | `result` |
| `zlib_compress` | A zlib stream (RFC 1950): the two header bytes 78 9C, the DEFLATE data and the Adler-32 of the input | `val` | `result` |
| `zlib_decompress` | The bytes of a zlib stream (RFC 1950) | `val` | `result` |
| `hash_adler32` | Adler-32 of bytes, as four bytes in network byte order - the checksum that ends a zlib stream | `val` | `result` |
| `uuid_get_c36` | Creates a UUID, 36 characters with hyphens |  | `result` |
| `uuid_conv_c32_to_c36` | Converts a UUID from 32 characters to 36 with hyphens | `val` | `result` |
| `uuid_conv_c36_to_c32` | Converts a UUID from 36 characters with hyphens to 32 | `val` | `result` |
| `uuid_conv_c32_to_c22` | The URL-safe base64 form (A-Z a-z 0-9 - _) of a c32 UUID | `val` | `result` |
| `uuid_conv_c22_to_c32` | The inverse of uuid_conv_c32_to_c22 - same alphabet, see there | `val` | `result` |
| `hash_calculate` | Hash of a text as hex (SHA-256 by default) | `val`, `[algorithm]` | `result` |
| `hash_calculate_raw` | The hash of bytes, as bytes - MD5, SHA1, SHA256, . | `val`, `[algorithm]` | `result` |
| `hash_hmac` | HMAC of a text with a key as hex (SHA-256 by default) | `val`, `key`, `[algorithm]` | `result` |
| `hash_checksum` | A checksum of a text for a cache validator, not a cryptographic hash | `val` | `result` |
| `hash_string` | A digest of a text for EQUALITY comparisons only | `val` | `result` |

### <a id="zabaputil-cl-util-util-context-url-and-outbound-http"></a>URL and outbound HTTP

| Method | What it does | In | Out |
|---|---|---|---|
| `url_param_get` | Reads one parameter out of the query string of a URL | `val`, `url` | `result` |
| `url_param_create_url` | Builds a query string from a table of name / value pairs | `t_params` | `result` |
| `url_param_set` | Sets one parameter in the query string of a URL | `url`, `name`, `value` | `result` |
| `url_param_get_tab` | Splits the query string of a URL into a table of name / value pairs | `val` | `result` |
| `app_get_url` | URL that starts an abap2UI5 app class, built from the parts of the current browser location | `classname`, `origin`, `pathname`, `search`, `[hash]` | `result` |
| `app_get_url_source_code` | ADT URL of the source code of a class | `classname`, `origin` | `result` |
| `url_encode` | Percent-encodes a text for a URL | `val` | `result` |
| `url_decode` | Decodes a percent-encoded text | `val` | `result` |
| `url_get_origin` | The origin (scheme, host, port) of an absolute URL - `https://host[:port]` or the protocol-relative `//host` | `val` | `result` |
| `url_get_authority` | The bare host[:port] authority of an Origin, Referer or Host value | `val` | `result` |
| `http_check_etag_match` | Whether an If-None-Match header matches the current ETag | `if_none_match`, `etag` | `result` |
| `http_get` | Sends a GET request to a URL and returns status, headers and body | `url`, `[t_header]` | `result` |
| `http_post` | Sends a POST request with a body to a URL and returns status, headers and body | `url`, `body`, `[content_type]`, `[t_header]` | `result` |
| `url_unescape_x` | the bytes of percent-encoded val - %XX is the byte XX, every other character its UTF-8, a + stays a + (the data of a data URI, RFC 2397 | `val` | `result` |
| `url_escape` | val for a URL: every byte of its UTF-8 but the unreserved characters A-Z a-z 0-9 - _  | `val` | `result` |

### <a id="zabaputil-cl-util-util-context-internal-tables-and-data-access"></a>Internal tables and data access

| Method | What it does | In | Out |
|---|---|---|---|
| `expand_components` | Resolves the includes of a component table recursively, at most 16 levels deep | `val`, `[depth]` | `result` |
| `unassign_object` | Dereferences a data reference to an object reference; initial if the reference is not bound | `val` | `result` |
| `unassign_data` | Dereferences a data reference to its value; initial if the reference is not bound | `val` | `result` |
| `itab_get_itab_by_csv` | separator: the character between the cells, `;` as before the parameter existed (`,` or a tab for files of other locales) | `val`, `[separator]` | `result` |
| `itab_get_csv_by_itab` | separator as in itab_get_itab_by_csv | `val`, `[separator]` | `result` |
| `itab_corresponding` | Appends the rows of one table to another with MOVE-CORRESPONDING | `val`, `tab` | `tab` |
| `itab_filter_by_val` | Deletes the rows in which no field, or none of the fields named, contains the search text | `val`, `[fields]`, `[ignore_case]`, `tab` | `tab` |
| `itab_get_by_struc` | Turns a structure into a table of name / value rows, one per elementary component | `val` | `result` |
| `itab_filter_by_t_range` | Deletes the rows of a table that do not match a filter of ranges per field | `val`, `tab` | `tab` |
| `itab_sort_by` | Sorts a table by a field given by name; the sort is stable | `fieldname`, `[descending]`, `tab` | `tab` |
| `itab_sort_index` | The row numbers in index, brought into the order of the sort fields: a stable merge sort over the components order names, each ascending or descending | `tab`, `order`, `index` | `index` |
| `itab_sort_by_order` | tab sorted by several fields, each ascending or descending - stable, see itab_sort_index | `order`, `tab` | `tab` |
| `itab_slice` | Rows from index to index of a table | `tab`, `[from]`, `[to]` | `result` |
| `itab_paginate` | One page of a table, with the total number of rows and pages | `tab`, `[page]`, `[page_size]` | `result`, `total_count`, `total_pages` |
| `itab_to_json` | Serializes an internal table to a JSON array | `val` | `result` |
| `itab_from_json` | Deserializes a JSON array into an internal table | `val`, `data` | `data` |
| `itab_count_by` | Number of rows per value of a field | `tab`, `fieldname` | `result` |
| `data_equals` | True if two data objects have the same content, compared component by component | `a`, `b` | `result` |
| `data_diff` | Components of two structures whose values differ, with the old and the new value | `old`, `new` | `result` |
| `data_get_by_path` | Reads a value out of nested data by a path of component names (A-B-C) | `data`, `path` | `result` |
| `data_set_by_path` | Sets a value in nested data by a path of component names (A-B-C) | `path`, `value`, `data` | `data` |
| `tab_get_where_by_dfies` | Builds a WHERE clause from the key fields of a row, for the read of its check table | `mv_check_tab_field`, `ms_data_row`, `it_dfies` | `result` |
| `itab_sum_by` | Sum of a numeric field over all rows | `tab`, `fieldname` | `result` |
| `itab_distinct` | The distinct values of a field | `tab`, `fieldname` | `result` |
| `itab_group_sum_by` | Sum of a numeric field per value of another field | `tab`, `group_by`, `sum_by` | `result` |
| `itab_reverse` | The rows of tab in reverse order | `tab` | `tab` |
| `itab_contains` | abap_true if a row of tab holds val in the component fieldname - without fieldname (or with TABLE_LINE) the row itself is compared | `tab`, `val`, `[fieldname]` | `result` |
| `data_contains_value` | abap_true if a component of the structure struct equals val | `struct`, `val` | `result` |
| `itab_filter_check_field` | True if the value of one field contains the search text | `field`, `search`, `ignore_case` | `result` |

### <a id="zabaputil-cl-util-util-context-ranges-filters-tokens"></a>Ranges, filters, tokens

| Method | What it does | In | Out |
|---|---|---|---|
| `filter_itab` | Deletes the rows of a table that do not match the ranges of a filter | `filter`, `val` | `val` |
| `filter_get_multi_by_data` | Builds an empty filter - one entry per component - for a structure or table | `val` | `result` |
| `filter_get_data_by_multi` | Keeps the filter entries that have a range or a token | `val` | `result` |
| `filter_get_sql_where` | Renders a filter as the WHERE clause of a dynamic SELECT | `val` | `result` |
| `filter_get_multi_by_sql_where` | The filters of a WHERE clause written as filter_get_sql_where writes it: conditions on one field joined with OR, those groups joined with AND | `val` | `result` |
| `filter_get_sql_by_sql_string` | Parses a SELECT statement given as text into table name, fields and filter | `val` | `result` |
| `filter_update_tokens` | Applies the added and removed tokens of one filter entry to its token list | `val`, `name` | `result` |
| `filter_get_range_t_by_token_t` | Converts a table of tokens to a range table | `val` | `result` |
| `filter_get_range_by_token` | Converts one token (=A, A...B, *A*, &gt;A, ...) to a range row | `val` | `result` |
| `filter_get_range_by_value` | A range for one value the user typed: CP when it holds a `*`, EQ otherwise - the select-option behaviour of a search field | `val` | `result` |
| `filter_get_range_t_by_value_t` | A range for a list of values, one line per distinct value - CP for a value with a `*`, EQ otherwise | `val` | `result` |
| `filter_get_token_t_by_range_t` | Converts a range table to a table of tokens | `val` | `result` |
| `filter_get_token_range_mapping` | The table of token notations and the range options they stand for |  | `result` |
| `search_help_select` | the hit list of search help help, its list fields as columns - read without a dialog by F4IF_SELECT_VALUES; unbound when it cannot be read | `help`, `[max]` | `result` |
| `sql_like` | a condition column LIKE pattern for a dynamic WHERE: * and + of pattern are the wildcards, % _ # and quotes are escaped | `column`, `pattern` | `result` |
| `range_to_text` | Renders a range table as readable text, the first three rows | `val` | `result` |
| `range_check` | True if a value matches a range table (like IN) | `val`, `range` | `result` |

### <a id="zabaputil-cl-util-util-context-rtti-and-ddic"></a>RTTI and DDIC

| Method | What it does | In | Out |
|---|---|---|---|
| `rtti_get_ref_field` | the reference field of the component comp of struc as the DDIC has it | `struc`, `comp` | `result` |
| `rtti_check_serializable` | True if the object implements if_serializable_object (or is not bound) | `val` | `result` |
| `rtti_get_data_element_text_l` | Long field label of a data element in the logon language | `val` | `result` |
| `rtti_get_ddic_type_name` | DDIC name of an elementary type descriptor | `type` | `result` |
| `rtti_get_typedescr_by_data_ref` | Type descriptor of the data a reference points to | `val` | `result` |
| `rtti_check_table_standard` | Is the data object behind the reference a STANDARD table | `val` | `result` |
| `rtti_check_wide_numbers` | Whether the data object behind a data reference is, or holds anywhere below it (structure components, table lines | `val` | `result` |
| `rtti_get_flat_components` | The components of the FLAT structure behind a data reference - the structure itself, or the line of the STANDARD table it points to | `val` | `result` |
| `rtti_check_namespaced` | Whether the type of the data object behind a data reference names a component with a namespace (`/ABC/FIELD`) | `val` | `result` |
| `rtti_get_typedescr_by_data` | Type descriptor of a data object | `val` | `result` |
| `rtti_create_sel_tab_type` | Builds the type of a table like the one given, optionally with one more field for a selection flag | `ir_tab`, `[add_sel_field]`, `[sel_field_name]` | `result` |
| `rtti_get_t_attri_by_include` | Components of an included structure, includes resolved recursively | `type`, `[depth]` | `result` |
| `rtti_get_t_ddic_fixed_values` | Fixed values of the domain of a data element with their texts | `rollname`, `[langu]` | `result` |
| `rtti_get_classname_by_ref` | Class name of an object reference | `val` | `result` |
| `rtti_get_intfname_by_ref` | Interface name of the static type of a reference | `in` | `result` |
| `rtti_get_t_attri_by_oref` | Public attributes of an object with their type descriptions | `val` | `result` |
| `rtti_get_t_attri_by_any` | Components of a structure, a table line or a reference to one, includes resolved | `val` | `result` |
| `rtti_get_t_attri_by_table_name` | Components of a DDIC table or structure given by name | `table_name` | `result` |
| `rtti_get_type_name` | Relative type name of a data object | `val` | `result` |
| `rtti_describe_by_name` | The type of the name - raises zabaputil_cx_util_util_error where there is none, where describe_by_name ends the program | `val` | `result` |
| `rtti_check_class_exists` | True if a class of that name exists and can be loaded | `val` | `result` |
| `rtti_create_tab_by_name` | Creates an internal table with the line type of a DDIC table given by name | `val` | `result` |
| `rtti_create_tab_by_comps` | A standard table whose line is built from components - the structdescr, the tabledescr and the CREATE DATA in one call | `val` | `result` |
| `rtti_get_t_type_node_by_name` | A type of the dictionary - a data element, a structure, a table type - or of a class (ZCL_X=&gt;TY_S_ROW) as nodes | `val`, `[depth]` | `result` |
| `rtti_create_data_by_nodes` | Data of a type given as nodes, as rtti_get_t_type_node_by_name reads them or a caller builds them | `val` | `result` |
| `rtti_create_tab_by_names` | A standard table whose line has one string component per name - the table for a file whose columns are only known when it is read (CSV, XLSX) | `val` | `result` |
| `rtti_check_type_exists` | Whether a type of that name exists - a DDIC object, a class, an interface | `val` | `result` |
| `rtti_check_type_kind_dref` | True if the data object is a data reference | `val` | `result` |
| `rtti_get_type_kind` | Type kind of a data object (cl_abap_typedescr=&gt;typekind_*) | `val` | `result` |
| `rtti_check_ref_data` | True if the value is a reference to data, not to an object | `val` | `result` |
| `rtti_tab_get_relative_name` | Name of the line type of a table, or of the table a reference points to | `table` | `result` |
| `rtti_check_clike` | True if the data object is character-like | `val` | `result` |
| `rtti_check_table` | True if the data object is an internal table | `val` | `result` |
| `rtti_check_structure` | True if the data object is a structure | `val` | `result` |
| `rtti_check_numeric` | True if the data object has a numeric type | `val` | `result` |
| `rtti_check_typekind_number` | whether a type kind is a number: i, int1, int2, int8, p, f, decfloat16, decfloat34 - the one list the number checks share | `val` | `result` |
| `enum_to_text` | Text of one fixed value of a domain | `domain`, `value`, `[langu]` | `result` |
| `enum_get_all` | All fixed values of a domain with their texts | `domain`, `[langu]` | `result` |
| `rtti_get_data_element_texts` | Short, medium and long field label and heading of a data element | `val` | `result` |
| `rtti_get_data_element_text` | One text of a data element, picked from rtti_get_data_element_texts | `val`, `[clike]`, `[type]` | `result` |
| `rtti_get_classes_impl_intf` | Classes that implement an interface, optionally with their descriptions | `val`, `[read_description]` | `result` |
| `rtti_check_printable` | True if the value can go into a string template - character-like, hex or numeric | `val` | `result` |
| `rtti_get_t_fixvalues` | Fixed values of the domain behind an elementary type descriptor | `elemdescr`, `langu` | `result` |
| `rtti_get_table_desrc` | Short description of a DDIC table; the table name on ABAP Cloud | `tabname`, `[langu]` | `result` |
| `rtti_get_t_dfies_by_table_name` | DDIC field list (DFIES) of a table given by name | `table_name` | `result` |
| `rtti_get_s_dfies_by_rollname` | The DDIC field description of a data element - length, type, conversion exit, texts | `val` | `result` |
| `bus_search_help_read` | Reads the values a search help offers for a field, as the F4 help would list them | `[iv_max_rows]`, `ms_shlp`, `mv_fname`, `mv_table`, `mr_data`, `mt_result_desc`, `mv_shlpfield`, `mt_data`, `ms_data_row` | `ms_shlp`, `mv_fname`, `mv_table`, `mr_data`, `mt_result_desc`, `mv_shlpfield`, `mt_data`, `ms_data_row` |
| `rtti_check_class_inherits` | abap_true if the class is superclass or inherits from it, over any number of levels | `class`, `superclass` | `result` |
| `rtti_check_class_impl_intf` | True if the class implements the interface | `class`, `intf` | `result` |
| `rtti_get_class_load_error` | The exception that loading a class raises; initial if it loads or does not exist | `class` | `result` |
| `rtti_get_ref_type_name` | Name of the type a data reference is typed with | `val` | `result` |
| `attri_name_by_ref` | Name of the public attribute of an object that a data reference points to | `app`, `val` | `result` |
| `rtti_get_label` | Field label of the data element a data object is typed with | `val` | `result` |
| `rtti_check_boolean` | is the type an ABAP boolean (ABAP_BOOL, XSDBOOLEAN, BOOLE_D, ...) | `val` | `result` |
| `rtti_get_search_help` | Name and field of the search help of a data element; none on ABAP Cloud | `descr` | `result` |
| `rtti_check_boolean_descr` | True if the type descriptor is one of the boolean DDIC types | `descr` | `result` |
| `rtti_get_t_comp` | Components of the line type of a table of structures | `val` | `result` |
| `rtti_get_label_by_descr` | Field label of the data element behind a type descriptor | `descr` | `result` |
| `rtti_get_value_descr` | the type a value help is looked up for: val itself, or the LOW component of a range table | `val` | `result` |
| `rtti_get_fixed_values` | the fixed values of the domain of a DDIC type - empty for any other type | `descr` | `result` |
| `rtti_get_value_table` | the value table of the domain of a DDIC type - on premise only, empty on ABAP Cloud, where the DDIC is not read | `descr` | `result` |
| `rtti_check_value_help` | does the type have a standard F4 - fixed values or a value table | `descr` | `result` |
| `rtti_get_dtel_name` | the data element a value (or the LOW of a range) is typed with - empty for a built-in or local type | `val` | `result` |
| `dtel_docu_check` | has the data element documentation (F1) - on premise | `name` | `result` |
| `dtel_docu_read` | the documentation of the data element as paragraphs of plain text - the SAPscript formatting dropped; in the logon language, else English | `name` | `result` |

### <a id="zabaputil-cl-util-util-context-messages-and-errors"></a>Messages and errors

| Method | What it does | In | Out |
|---|---|---|---|
| `ui5_get_msg_type` | Maps a SAP message type (E, A, X, W, S, I) to the UI5 message type | `val` | `result` |
| `ui5_msg_box_format` | Renders messages of any kind as type, title and text of a message box; skip if none is a message | `val` | `result` |
| `ui5_data_box_format` | Everything a message box can be built from that is NOT a message | `val` | `result` |
| `ui5_escape_binding_literal` | A text for a UI5 property that is to be shown as written, not read by the binding parser | `val` | `result` |
| `ui5_escape_handler_string` | A text for the body of a single-quoted string argument of a UI5 event handler expression (`press=".onPress('...')"`) | `val` | `result` |
| `ui5_check_braces_balanced` | Whether every brace of a UI5 binding or expression closes the one before it - braces inside its single- or double-quoted strings do not count | `val` | `result` |
| `ui5_get_type_require` | the core:require of the types the ui5_binding_* methods name: the aliases DateType, TimeType, FloatType, IntType, CurrType and UnitType |  | `result` |
| `ui5_get_model_type` | the type alias of ui5_get_type_require( ) for an ABAP type kind (cl_abap_typedescr=&gt;typekind_*) | `type_kind`, `[check_currency]`, `[check_unit]` | `result` |
| `ui5_get_format_options` | the formatOptions that go with ui5_get_model_type( ), as a binding object literal | `type_kind`, `[decimals]`, `[check_currency]`, `[check_unit]` | `result` |
| `ui5_binding_by_kind` | the binding of path with the type and the format options of an ABAP type kind - {path} when the kind has no type | `path`, `type_kind`, `[decimals]`, `[currency_path]`, `[unit_path]` | `result` |
| `ui5_binding_typed` | the binding of path with the type of val - val is only described, never read | `path`, `val`, `[currency_path]`, `[unit_path]` | `result` |
| `ui5_binding_typed_comp` | the binding of the component comp of struc with a path relative to the row (`PRICE`) - for a cell of a table template | `struc`, `comp` | `result` |
| `msg_get_t` | Reads the messages out of any data (exception, BAPIRET, SYMSG, BAL, T100, tables of them) as one table | `val`, `[val2]` | `result` |
| `msg_get` | Reads the first message out of any data (see msg_get_t) | `val`, `[val2]` | `result` |
| `msg_get_collect` | Reads all messages out of any data as one text, one line per message | `val`, `[val2]` | `result` |
| `msg_get_by_msg` | Builds the message of a message class, number and up to four variables | `id`, `no`, `[v1]`, `[v2]`, `[v3]`, `[v4]` | `result` |
| `x_get_last_t100` | T100 message text of the last exception in a chain of previous exceptions | `val` | `result` |
| `x_check_raise` | Raises zabaputil_cx_util_util_error if the condition is true | `[v]`, `when` |  |
| `x_raise` | Raises zabaputil_cx_util_util_error with the given text | `[v]` |  |
| `error_get_source_position` | Program, include and line where an exception was raised | `val` | `result` |
| `error_get_attributes` | Public attributes of an exception object as name / value rows | `val` | `result` |
| `msg_get_text` | Text of the first message in any data (see msg_get_t) | `val`, `[val2]` | `result` |
| `msg_get_by_sy` | The message in sy-msgid, sy-msgno, sy-msgty and sy-msgv1 to 4 |  | `result` |
| `msg_map` | Sets one message component (id, no, type, text, v1..4, ...) by its name in any message structure | `name`, `val`, `msg` | `result` |

### <a id="zabaputil-cl-util-util-context-bapi-calls"></a>BAPI calls

| Method | What it does | In | Out |
|---|---|---|---|
| `bapi_finish` | Ends a call of a BAPI: sets cv_is_error when ct_bapiret holds a message of type E, A or X, and with iv_commit = abap_true commits ... | `[iv_commit]`, `ct_bapiret`, `cv_is_error` | `ct_bapiret`, `cv_is_error` |
| `bapi_check_is_error` | abap_true if the message table holds a message of type E, A or X | `it_bapiret` | `rv_error` |
| `bapi_msg_add_sy` | Adds the message in sy-msgid/sy-msgno/sy-msgv1..4, as left by a function module call with EXCEPTIONS error_message | `[iv_context]`, `ct_bapiret` | `ct_bapiret` |
| `bapi_msg_add_text` | Adds a message with a free text | `iv_text`, `[iv_type]`, `ct_bapiret` | `ct_bapiret` |
| `bapi_msg_add_exception` | Adds an exception as error message, with the texts of its previous chain | `ix_error`, `ct_bapiret` | `ct_bapiret` |
| `bapi_msg_add_bapiret2` | Adds a single return structure (a BAPI's RETURN parameter), if it is filled - its components move by name into a new row | `is_return`, `ct_bapiret` | `ct_bapiret` |
| `bapi_msg_add_table` | Adds the rows of any message table: BAPIRET1/2, BAPI_CORU_RETURN, BAPI_MATRETURN2, PROTT, MESG and the like | `it_table`, `ct_bapiret` | `ct_bapiret` |
| `bapi_call_function` | Calls a function module by name with a parameter table - for modules whose types are not in every system (EWM) | `iv_name`, `it_param`, `ct_bapiret` | `ct_bapiret` |

### <a id="zabaputil-cl-util-util-context-time-calendar-factory-calendar"></a>Time, calendar, factory calendar

| Method | What it does | In | Out |
|---|---|---|---|
| `time_get_timestampl` | Current UTC timestamp, long form |  | `result` |
| `time_get_timestamp` | The current time stamp in whole seconds, as GET TIME STAMP fills a TIMESTAMP: truncated |  | `result` |
| `time_subtract_seconds` | Subtracts seconds from a timestamp | `time`, `seconds` | `result` |
| `time_get_time_by_stampl` | Time of a timestamp in the time zone of the user | `val` | `result` |
| `time_get_date_by_stampl` | Date of a timestamp in the time zone of the user | `val` | `result` |
| `time_get_text_by_stampl` | A time stamp as readable ISO text: `2026-11-23 14:05:09`, the fraction only when it is not zero (`2026-11-23 14:05:09,1234567`) | `val`, `[time_zone]` | `result` |
| `time_add_seconds` | Adds seconds to a timestamp | `time`, `seconds` | `result` |
| `time_get_stampl_by_date_time` | Builds a timestamp from a date and a time in the time zone of the user | `date`, `time` | `result` |
| `time_diff_seconds` | Seconds between two timestamps | `time_from`, `time_to` | `result` |
| `time_measure_start` | Timestamp to hand to time_measure_stop |  | `result` |
| `time_measure_stop` | Milliseconds since time_measure_start | `start_time` | `result` |
| `cal_get_weekday` | Day of the week of a date, 1 (Monday) to 7 (Sunday) | `date` | `result` |
| `cal_is_weekend` | True if the date is a Saturday or Sunday | `date` | `result` |
| `cal_get_week` | The ISO 8601 week of the date (1 to 53): weeks start on Monday, the first week of a year is the one with its first Thursday | `date` | `result` |
| `cal_get_week_year` | The year the ISO 8601 week of the date belongs to (cal_get_week) - around New Year not always the year of the date | `date` | `result` |
| `cal_get_quarter` | The quarter of the date, 1 to 4 | `date` | `result` |
| `cal_get_day_of_year` | The number of the day in its year, 1 to 366 | `date` | `result` |
| `cal_get_first_day_of_month` | First day of the month of a date | `date` | `result` |
| `cal_get_last_day_of_month` | Last day of the month of a date | `date` | `result` |
| `cal_get_first_day_of_week` | The Monday of the date's week | `date` | `result` |
| `cal_get_last_day_of_week` | The Sunday of the date's week | `date` | `result` |
| `cal_add_months` | The date months later (earlier for a negative number) | `date`, `months` | `result` |
| `cal_get_years_between` | The full years from date_from to date_to - an age | `date_from`, `date_to` | `result` |
| `cal_is_workday` | True if the date is a working day of the factory calendar | `date`, `[calendar_id]` | `result` |
| `cal_add_workdays` | Adds working days of the factory calendar to a date | `date`, `days`, `[calendar_id]` | `result` |
| `cal_count_workdays` | Number of working days between two dates | `date_from`, `date_to`, `[calendar_id]` | `result` |
| `time_get_user_timezone` | Time zone of the current user |  | `result` |
| `time_get_user_now` | Now in the user's time zone (or in tz): the date and time the user sees, not the system's | `[tz]` | `result` |
| `time_get_utc_now` | Now in UTC, whatever the system's and the user's time zone |  | `result` |
| `time_stampl_to_tz` | tz: an SAP time zone key (TTZZ, at most six characters: `UTC`, `CET`, `EST`) - not an IANA name like Europe/Berlin | `val`, `[tz]` | `date`, `time` |
| `time_stampl_from_tz` | tz as in time_stampl_to_tz | `date`, `time`, `[tz]` | `result` |
| `time_get_iso_by_stamp` | A UTC time stamp as an ISO 8601 instant, `YYYY-MM-DDTHH:MM:SSZ` - `0000-00-00T00:00:00Z` for an initial one and for one that is no valid point in time | `val` | `result` |
| `time_get_iso_by_stampl` | The same for a long time stamp, with its fraction | `val` | `result` |
| `time_diff_milliseconds` | Milliseconds from time_from to time_to - two time_get_timestampl( ) readings - negative when time_to lies before time_from, 0 when either is initial | `time_from`, `time_to` | `result` |

### <a id="zabaputil-cl-util-util-context-currency-units-languages"></a>Currency, units, languages

| Method | What it does | In | Out |
|---|---|---|---|
| `lang_sap_to_iso` | Converts a SAP language key (E) to the ISO code (EN) | `val` | `result` |
| `lang_iso_to_sap` | Converts an ISO language code (EN) to the SAP language key (E) | `val` | `result` |
| `cur_get_decimals` | Number of decimals of a currency | `val` | `result` |
| `cur_amount_to_external` | Converts an amount from the internal two-decimal form to the decimals of its currency | `val`, `[currency]`, `[decimals]` | `result` |
| `cur_amount_to_internal` | Converts an amount from the decimals of its currency to the internal two-decimal form | `val`, `[currency]`, `[decimals]` | `result` |
| `unit_convert` | val in unit_from as a value in unit_to | `val`, `unit_from`, `unit_to` | `result` |
| `currency_convert` | An amount in currency_from as an amount in currency_to, at the exchange rate of rate_type on date (today when initial) | `val`, `currency_from`, `currency_to`, `[date]`, `[rate_type]` | `result` |
| `currency_get_decimals` | The decimals of a currency: TCURX on premise, I_Currency on ABAP Cloud - 2 for one the system does not list (SAP's rule | `currency` | `result` |
| `unit_get_decimals` | The decimals a unit of measure is shown with: T006-DECAN on premise, I_UnitOfMeasure on ABAP Cloud | `unit` | `result` |

### <a id="zabaputil-cl-util-util-context-barcodes"></a>Barcodes

| Method | What it does | In | Out |
|---|---|---|---|
| `barcode_gs1_parse` | Splits a GS1 barcode into its element strings | `val`, `[separator]`, `[check_digit]`, `[ref_date]` | `result` |
| `barcode_gs1_build` | Builds a GS1 element string from AI/value pairs - the inverse of barcode_gs1_parse | `t_gs1`, `[separator]`, `[human_readable]`, `[check_digit]` | `result` |
| `barcode_gs1_get_value` | The value of an AI in a parsed barcode, initial if it is missing | `t_gs1`, `ai` | `result` |
| `barcode_gs1_calc_check_digit` | The GS1 check digit (modulo 10, weights 3-1 from the right) for the digits of a GTIN-8/12/13/14, GLN, SSCC etc. without the check digit | `val` | `result` |
| `barcode_split_separator` | Splits a barcode whose fields follow each other with a separator between them: `4711\|LOT42\|12` with the fields material, batch and quantity | `val`, `separator`, `t_field` | `result` |
| `barcode_split_position` | Splits a barcode of fixed layout: every field has its place, given by pos (from 1) and len (0 = to the end) | `val`, `t_field` | `result` |
| `barcode_split_prefix` | Splits a barcode whose fields say what they are by a prefix: `P4711` is a material, `Q12` a quantity | `val`, `t_field`, `[separator]` | `result` |

### <a id="zabaputil-cl-util-util-context-context-user-system-session"></a>Context: user, system, session

| Method | What it does | In | Out |
|---|---|---|---|
| `user_format_date_pattern` | The date format of the user as the pattern conv_string_to_date, conv_date_to_string and check_is_date_valid take (`DD.MM.YYYY`, `MM/DD/YYYY`, ...) |  | `result` |
| `dump_search` | Short dumps, newest first - what the list of ST22 shows | `[t_user]`, `[date_from]`, `[date_to]`, `[max_rows]` | `result` |
| `context_get_callstack` | The ABAP call stack of the current position |  | `result` |
| `context_get_tenant` | The id of the tenant (ABAP Cloud) - empty on a system without tenants |  | `result` |
| `context_get_tenant_info` | The tenant of the system (ABAP Cloud): id, GUID (36 characters), subaccount and global account and the URL of its launchpad |  | `result` |
| `context_get_sy` | The system fields (sy) as a structure |  | `result` |
| `sy_get` | Date, time, user, system id and release of the current session |  | `result` |
| `context_get_user_tech` | Technical name of the current user |  | `result` |
| `auth_check` | AUTHORITY-CHECK of one field and the activity | `object`, `field`, `value`, `[activity]` | `result` |
| `auth_check_table_display` | May the user display the contents of a table - the check SE16 makes | `tabname` | `result` |
| `auth_check_tcode` | May the user start a transaction - S_TCODE for the code, the check the SAP GUI makes when a code is typed into the command field | `tcode` | `result` |
| `context_get_user_info` | Name, e-mail, language, time zone and formats of a user - initial uname is the current one | `[uname]` | `result` |
| `context_get_terminal_info` | Network address and terminal name of the current user session (TH_USER_INFO) |  | `result` |
| `param_get_user_default` | Value of a user parameter (SU3, SPA/GPA) of a user | `val`, `[uname]` | `result` |
| `param_set_user_default` | Sets a user parameter (SPA/GPA, as in SU3) persistently - the counterpart of param_get_user_default | `val`, `value`, `[uname]`, `[with_commit]` |  |
| `sys_get_clients` | The clients of the system (T000) with their names |  | `result` |
| `user_get_list` | Users of the client (USR02) with their full names (USER_ADDR), sorted by name | `[t_name]`, `[only_valid]`, `[max_rows]` | `result` |
| `param_get_profile` | The current value of a profile parameter, as RZ11 shows it (CL_SPFL_PROFILE_PARAMETER=&gt;GET_VALUE, named dynamically) | `name` | `result` |
| `sys_fm_check_exists` | abap_true if a function module of this name exists (TFDIR) | `function` | `result` |
| `sys_fm_get_text` | The short text of a function module (TFTIT) in langu, by default the logon language | `function`, `[langu]` | `result` |
| `param_get_tvarvc` | The value of a parameter of the selection variable table (TVARVC, transaction STVARV, type P) | `name` | `result` |
| `param_get_tvarvc_range` | The rows of a select option of the selection variable table (TVARVC, transaction STVARV, type S) as a range | `name` | `result` |
| `context_get_work_process` | The work process the current session runs in (TH_GET_OWN_WP_NO) |  | `result` |

### <a id="zabaputil-cl-util-util-context-database"></a>Database

| Method | What it does | In | Out |
|---|---|---|---|
| `db_rollback` | Rolls back the database changes of the current LUW (ROLLBACK WORK) |  |  |
| `numrange_get_next` | The next number of a number range object | `object`, `[subobject]`, `[nr_subobject]`, `[toyear]` | `result` |
| `numrange_get` | Numbers of a number range interval - quantity of them at once | `object`, `[subobject]`, `[nr_subobject]`, `[toyear]`, `[quantity]` | `result` |
| `numrange_get_intervals` | The intervals of number range objects with their current numbers (NRIV) - what SNRO / SNUM show | `[t_object]`, `[max_rows]` | `result` |
| `changdoc_read` | Change documents of an object class and object id, with positions | `objectclass`, `objectid`, `[date_from]`, `[date_to]` | `result` |
| `db_reset_table_buffer` | Reset the table buffer of a database table on the application server, so a buffered customizing table shows a change at once and not only after the ... | `val` |  |
| `db_check_table_exists` | True if a database table of that name exists | `val` | `result` |
| `db_select_by_name` | check_auth = abap_true: raises zabaputil_cx_util_util_error unless the user may display the table (auth_check_table_display) | `tabname`, `[where]`, `[max_rows]`, `[check_auth]` | `result` |
| `db_count_by_name` | check_auth: as for db_select_by_name | `tabname`, `[where]`, `[check_auth]` | `result` |

### <a id="zabaputil-cl-util-util-context-locks"></a>Locks

| Method | What it does | In | Out |
|---|---|---|---|
| `lock_call_function` | Calls an ENQUEUE_ / DEQUEUE_ module by name with its parameters; subrc and message come back | `val`, `[t_param]` | `subrc`, `result`, `message` |
| `lock_check_function` | abap_true when val names the ENQUEUE_ or DEQUEUE_ module of an active lock object (DD25L, aggregate type E) | `val` | `result` |
| `lock_get_objects` | The active lock objects with their tables (DD25L, DD26S), one row per table, sorted by name | `[t_name]`, `[max_rows]` | `result` |
| `lock_set` | Sets a lock with an ENQUEUE_ module; true if it was set | `val`, `[t_param]` | `result` |
| `lock_set_wait` | Sets a lock and retries with a delay while another user holds it | `val`, `[t_param]`, `[retries]`, `[delay_ms]` | `result` |
| `lock_is_locked` | True if another user holds the lock - sets and releases it to find out | `val`, `[t_param]` | `result` |
| `lock_get_owner` | The user holding the lock of the ENQUEUE_ module val for the values in t_param | `val`, `[t_param]` | `result` |
| `lock_get_dequeue_by_enqueue` | Name of the DEQUEUE_ module that belongs to an ENQUEUE_ module | `val` | `result` |
| `lock_read` | Lock entries by lock object, user and client (SM12) | `[lock_object]`, `[user]`, `[client]` | `result` |
| `lock_delete` | Releases a lock with the DEQUEUE_ module | `val`, `[t_param]` | `result` |
| `lock_delete_entries` | Deletes lock entries as read by lock_read | `t_lock` | `result` |
| `lock_delete_all` | Releases every lock of the current program and user (DEQUEUE_ALL, on ABAP Cloud CL_ABAP_LOCK_OBJECT_FACTORY=&gt;DEQUEUE_ALL) | `[synchronous]` |  |

### <a id="zabaputil-cl-util-util-context-application-log-bal"></a>Application log (BAL)

| Method | What it does | In | Out |
|---|---|---|---|
| `bal_search` | Application logs by object, subobject, external id, date and user | `[object]`, `[subobject]`, `[id]`, `[date_from]`, `[date_to]`, `[user]` | `result` |
| `bal_read_latest` | Messages of the newest application log of an object, subobject and external id | `object`, `subobject`, `id` | `result` |
| `bal_delete_before` | with_commit: COMMIT WORK after the delete (the default, as before the parameter existed) - that commits the caller's open work too | `object`, `[subobject]`, `[days]`, `[with_commit]` |  |
| `bal_read_by_type` | Messages of an application log, restricted to one message type | `object`, `subobject`, `id`, `[msg_type]` | `result` |
| `bal_count` | Number of messages in the application logs of an object, subobject and external id | `object`, `subobject`, `id` | `result` |
| `bal_read` | Messages of the application logs of an object, subobject and external id | `object`, `subobject`, `id` | `result` |
| `bal_read_by_handle` | The messages of one log, by the handle bal_search returned (log_handle) - bal_read reads every log of an object, subobject and external number | `log_handle` | `result` |
| `bal_create` | with_commit: COMMIT WORK after the log is saved (the default, as before the parameter existed) - that commits the caller's open work too | `object`, `subobject`, `id`, `t_log`, `[with_commit]`, `[second_db_connection]`, `[assign_to_job]`, `[expiry_date]`, `[keep_until_expiry]` | `result` |
| `bal_update` | Appends to the newest log of object, subobject and id (on-premise; on ABAP Cloud the first one the log API returns), or creates one | `object`, `subobject`, `id`, `t_log`, `[with_commit]`, `[second_db_connection]`, `[assign_to_job]` | `result` |
| `bal_delete` | Deletes the logs of object, subobject and id - all three initial deletes nothing, never every log of the client | `object`, `subobject`, `id`, `[with_commit]` |  |

### <a id="zabaputil-cl-util-util-context-transport-requests"></a>Transport requests

| Method | What it does | In | Out |
|---|---|---|---|
| `bus_tr_read` | Modifiable customizing requests and tasks of the current user |  | `mt_data` |
| `bus_tr_add` | Records the rows of a customizing table in a transport task | `ir_data`, `iv_tabname`, `is_transport`, `[iv_commit]` |  |
| `tr_get_objects` | Object list of a transport request | `trkorr` | `result` |
| `tr_get_user_requests` | Transport requests of a user, optionally of one request type | `[user]`, `[request_type]` | `result` |
| `tr_get_description` | Short text of a transport request | `trkorr` | `result` |
| `tr_is_released` | True if the transport request is released | `trkorr` | `result` |
| `tr_add_object` | Adds an object (PGMID, object type, name) to a transport request | `trkorr`, `[pgmid]`, `object`, `obj_name` |  |
| `tr_create` | Creates a transport request and returns its number | `text`, `target`, `[clike]`, `[type]` | `result` |
| `tr_release` | Releases a transport request or task | `trkorr`, `[ignore_locks]` |  |
| `tr_copy_objects` | Copies the object list of one transport request to another | `source`, `destination` |  |
| `tr_import` | Imports a request into a target system with TMS and returns the return code of tp (0 ok, 4 warnings, 152 not in the import queue yet) | `trkorr`, `target_system`, `[client]`, `[ignore_version]`, `[destination]`, `[max_wait_seconds]` | `result` |
| `tr_check_status` | Import status and return code of a request in a system (transport log, Standard ABAP only) | `trkorr`, `system` | `imported`, `rc` |
| `tr_get_target_systems` | The systems a transport target stands for, each as `SYSTEM.CLIENT` (`SYSTEM` where the target has no client) - the form tr_import takes | `target` | `result` |
| `tr_get_requests` | Requests (and tasks) from E070 with their text from E07T - the logon language, another one where it has none -, newest first | `[t_trkorr]`, `[t_owner]`, `[t_text]`, `[with_released]`, `[with_tasks]`, `[with_copies]`, `[max_rows]` | `result` |

### <a id="zabaputil-cl-util-util-context-background-parallel-rfc-messaging"></a>Background, parallel, RFC, messaging

| Method | What it does | In | Out |
|---|---|---|---|
| `parallel_run` | Runs tasks in parallel sessions | `t_task`, `[tasks]`, `[timeout]`, `[sequential]`, `[method]` | `result` |
| `rfc_call_dynamic` | Calls a function module by name, locally or via RFC, with its parameters as JSON: `{"IV_MATNR":"4711","IT_ITEMS":[{...}]}` | `function`, `[params]`, `[destination]` | `result` |
| `rfc_ping` | Pings an RFC destination (RFC_PING) and raises zabaputil_cx_util_util_error with the communication or system failure text if it cannot be reached | `destination` |  |
| `rfc_check_destination` | abap_true if the RFC destination can be reached - see rfc_ping | `destination` | `result` |
| `qrfc_in_get_overview` | The qRFC inbound queues with their status and number of entries (TRFC_QIN_OVERVIEW, the list of SMQ2) | `[qname]`, `[client]` | `result` |
| `qrfc_in_restart` | Restarts a qRFC inbound queue (TRFC_QIN_RESTART) - e.g. one that stands in SYSFAIL, CPICERR or RETRY | `qname` |  |
| `qrfc_in_set_name` | Sets the name of the inbound queue for the next qRFC call of this LUW (TRFC_SET_QIN_PROPERTIES) - call it in front of CALL FUNCTION . | `qname` |  |
| `qrfc_out_get_overview` | The qRFC outbound queues with their status and number of entries (TRFC_QOUT_OVERVIEW, the list of SMQ1) - the counterpart of qrfc_in_get_overview | `[qname]`, `[dest]`, `[client]` | `result` |
| `trfc_search` | The transactional RFC calls that are not through (table ARFCSSTATE, the list of SM58), newest first | `[t_dest]`, `[t_function]`, `[t_status]`, `[t_user]`, `[date_from]`, `[date_to]`, `[max_rows]` | `result` |
| `idoc_search` | IDoc control records (table EDIDC, the list of WE02 / WE05), newest first | `[t_docnum]`, `[t_status]`, `[t_direction]`, `[t_message_type]`, `[t_basic_type]`, `[t_partner]`, `[date_from]`, `[date_to]`, `[max_rows]` | `result` |
| `idoc_get_status` | The status records of an IDoc (table EDIDS), oldest first, each with the description of its status (TEDS2) and its message as a text | `docnum` | `result` |
| `wf_get_worklist` | The work items in the inbox of a user (SAP_WAPI_CREATE_WORKLIST), newest first | `[user]`, `[t_task]`, `[only_open]`, `[max_rows]` | `result` |
| `wf_get_detail` | What an approver needs to decide on a work item | `workitem_id` | `result` |
| `wf_decide` | Completes a user decision with one of its alternatives (SAP_WAPI_DECISION_COMPLETE) | `workitem_id`, `decision_key`, `[note]`, `[with_commit]` |  |
| `wf_complete` | Completes a dialog work item that is no user decision (SAP_WAPI_WORKITEM_COMPLETE) | `workitem_id`, `[t_container]`, `[with_commit]` |  |
| `wf_reserve` | Reserves a work item for the current user (SAP_WAPI_RESERVE_WORKITEM) - it leaves the inboxes of the other recipients | `workitem_id`, `[with_commit]` |  |
| `wf_release` | Puts a reserved work item back (SAP_WAPI_PUT_BACK_WORKITEM) - every recipient sees it again | `workitem_id`, `[with_commit]` |  |
| `wf_forward` | Forwards a work item to another user (SAP_WAPI_FORWARD_WORKITEM) | `workitem_id`, `user`, `[with_commit]` |  |
| `amc_send` | Sends a text message to an ABAP Messaging Channel - subscribers (e.g. a WebSocket via ABAP Push Channel) get it at once | `application_id`, `channel_id`, `message`, `[channel_extension_id]` |  |
| `mail_send` | Sends a mail | `to`, `subject`, `body`, `[html]`, `[sender]`, `[with_commit]`, `[cc]`, `[bcc]`, `[attachments]` | `result` |
| `job_submit_report` | The name of the job started - job_get_status needs its count as well, which job_submit returns | `report`, `[variant]`, `[start_immediate]`, `[job_name]` | `result` |
| `job_submit` | Starts a background job and returns its name and count, the key job_get_status, job_cancel and job_get_log take | `report`, `[variant]`, `[start_immediate]`, `[job_name]`, `[start_date]`, `[start_time]`, `[period_minutes]`, `[period_hours]`, `[period_days]`, `[period_weeks]`, `[period_months]`, `[template]`, `[job_text]`, `[t_param]` | `result` |
| `job_get_status` | The status of a background job, empty for a job that does not exist (or, on ABAP Cloud, cannot be read) | `jobname`, `jobcount` | `result` |
| `job_status_is_final` | abap_true for a status of job_get_status after which nothing happens any more: F finished, A cancelled / failed | `status` | `result` |
| `job_cancel` | Cancels a job: one that runs is aborted, one that has not started is deleted | `jobname`, `jobcount` |  |
| `job_get_runtime_info` | The background job the code runs in - empty when it does not run in a job |  | `result` |
| `job_search` | Background jobs (TBTCO), newest first - the list SM37 shows | `[t_name]`, `[t_user]`, `[t_status]`, `[date_from]`, `[date_to]`, `[max_rows]` | `result` |
| `job_event_raise` | Raises a background event (SM64), which starts the jobs waiting for it | `eventid`, `[param]` |  |
| `job_get_log` | The job log of a background job (BP_JOBLOG_READ), oldest entry first | `jobname`, `jobcount` | `result` |

### <a id="zabaputil-cl-util-util-context-files-documents-output"></a>Files, documents, output

| Method | What it does | In | Out |
|---|---|---|---|
| `longtext_read` | A long text (READ_TEXT) as one string, lines separated by newline | `object`, `id`, `name`, `[langu]` | `result` |
| `longtext_save` | Saves a long text (SAVE_TEXT), creating or replacing it | `object`, `id`, `name`, `val`, `[langu]` |  |
| `longtext_delete` | Deletes a long text (DELETE_TEXT); a missing text is no error | `object`, `id`, `name`, `[langu]` |  |
| `longtext_to_lines` | A string as SAPscript lines: every newline starts a paragraph (`*`), lines longer than 132 characters continue with format `=` | `val` | `result` |
| `longtext_from_lines` | SAPscript lines as a string - the inverse of longtext_to_lines | `val` | `result` |
| `docu_read` | The documentation of a repository object (DOCU_GET) as one string, lines joined as longtext_read joins them | `id`, `object`, `[langu]` | `result` |
| `docu_get_msg_object` | The DOCU_GET object name of a message long text: the message class padded to 20 characters, then the three-digit number | `msgid`, `msgno` | `result` |
| `mime_read` | Reads a file of the MIME repository, e.g. `/SAP/PUBLIC/ZMY/logo.png` | `url` | `result` |
| `mime_save` | Creates or replaces a file in the MIME repository | `url`, `content`, `[package]`, `[transport]` |  |
| `spool_get_pdf` | A spool request as PDF: SAPscript/Smart Forms (OTF), ABAP lists and Adobe forms (ADS) | `spool_id`, `[owner_only]` | `result` |
| `print_get_printers` | The output devices of the system (TSP03D) that are not locked in SPAD, sorted by long name | `[t_name]`, `[max_rows]` | `result` |
| `print_get_default_printer` | The default output device of a user (USR01-SPLD, maintained in SU3), as its long name; empty when the user has none | `[user]` | `result` |
| `form_get_pdf` | Renders an Adobe form (PDF-based print form, SFP) to PDF | `form_name`, `[data]`, `[langu]` | `result` |
| `variant_list` | The variants of a report with their texts in langu | `report`, `[langu]` | `result` |
| `variant_read` | The values of a report variant (RS_VARIANT_CONTENTS) | `report`, `variant` | `result` |
| `gos_attach` | Attaches a file to a business object (GOS attachment list), e.g. object_type `BUS2012` with a purchase order number | `object_type`, `object_key`, `file_name`, `content`, `[description]` | `result` |
| `gos_list` | The GOS attachments of a business object | `object_type`, `object_key` | `result` |
| `gos_read` | The content of a GOS attachment (doc_id from gos_list) | `doc_id` | `result` |
| `gos_delete` | Removes a GOS attachment (doc_id from gos_list) from a business object and deletes its document | `object_type`, `object_key`, `doc_id` |  |
| `bds_list` | The documents of a BDS object (CL_BDS_DOCUMENT_SET=&gt;GET_INFO) - what transaction OAOR shows for classname / classtype / object_key | `classname`, `[classtype]`, `object_key` | `result` |
| `bds_read` | The content of a BDS document (doc_id from bds_list, CL_BDS_DOCUMENT_SET=&gt;GET_WITH_TABLE) | `classname`, `[classtype]`, `object_key`, `doc_id` | `result` |
| `bds_save` | Stores a file as a BDS document of an object (CL_BDS_DOCUMENT_SET=&gt;CREATE_WITH_TABLE) and returns its doc_id | `classname`, `[classtype]`, `object_key`, `file_name`, `content`, `[description]`, `[mime_type]`, `[doc_type]`, `[replace_pattern]`, `[register]`, `[register_template]`, `[with_commit]` | `result` |
| `bds_delete` | Deletes a BDS document (doc_id from bds_list) of an object (CL_BDS_DOCUMENT_SET=&gt;DELETE) | `classname`, `[classtype]`, `object_key`, `doc_id`, `[with_commit]` |  |
| `bds_list_classes` | The classes registered for BDS (table BDS_LOCL), for a value help | `[classname]` | `result` |
| `bds_list_keys` | The keys of the objects of a BDS class that have documents: read from the link table of the class (BDS_LOCL, BDS_CONN00 by default), sorted | `classname`, `[classtype]`, `[max_rows]` | `result` |
| `source_get_method` | Source lines of a method of a class | `iv_classname`, `iv_methodname` | `result` |
| `source_get_method2` | Source of a method as one text, the leading comment column removed | `iv_classname`, `iv_methodname` | `result` |
| `source_get_file_types` | The file types a code editor control knows |  | `result` |
| `source_method_to_file` | Joins source lines to one text, the leading comment column removed | `it_source` | `result` |
| `file_get_mimetype` | MIME type for a file name by its extension | `val` | `result` |
| `file_get_name_by_path` | The file name of a path as a browser or an upload hands it over | `val` | `result` |

## zabaputil_cl_util_util_db

Key / value persistence in table `zabaputil_t_91`: any data, stored as XML under a user and up to three handles. Source: [src/zabaputil_cl_util_util_db.clas.abap](src/zabaputil_cl_util_util_db.clas.abap)

| Method | What it does | In | Out |
|---|---|---|---|
| `delete_by_handle` | Deletes the entries stored for a user and up to three handles | `[uname]`, `[handle]`, `[handle2]`, `[handle3]`, `[check_commit]` |  |
| `save` | Stores any data as XML under a user and up to three handles and returns the id of the entry | `[uname]`, `[handle]`, `[handle2]`, `[handle3]`, `data`, `[check_commit]` | `result` |
| `load_by_id` | Reads one entry by its id | `[id]` | `result` |
| `load_by_handle` | Reads the entry stored for a user and up to three handles | `[uname]`, `[handle]`, `[handle2]`, `[handle3]` | `result` |
| `load_multi_by_handle` | Reads all entries that match a user and the handles given | `[uname]`, `[handle]`, `[handle2]`, `[handle3]` | `result` |

## zabaputil_cl_util_util_http

HTTP in both directions: the request and response of an inbound handler, and an outbound client - `if_http_*` on-premise, `if_web_http_*` on ABAP Cloud. Source: [src/zabaputil_cl_util_util_http.clas.abap](src/zabaputil_cl_util_util_http.clas.abap)

| Method | What it does | In | Out |
|---|---|---|---|
| `client_create` | Creates an HTTP client for a destination or a URL - if_http_client or if_web_http_client | `[destination]`, `[url]` | `result` |
| `client_call` | Sends one HTTP request to a destination or a URL and returns status, headers and body | `method`, `[body]`, `[destination]`, `[url]`, `[query]` | `result` |
| `client_request` | Sends the HTTP request described by a structure and returns status, headers and body | `is_req` | `result` |
| `factory` | Wraps the server object of an ICF handler (if_http_server) | `server` | `result` |
| `factory_cloud` | Wraps request and response of a cloud HTTP service (if_web_http_request / _response) | `req`, `res` | `result` |
| `get_req_info` *(instance)* | Body, method, path and query of the request in one structure |  | `result` |
| `get_header_field` *(instance)* | Reads a header field of the request | `val` | `result` |
| `get_cdata` *(instance)* | Reads the body of the request as text |  | `result` |
| `get_method` *(instance)* | Reads the HTTP method of the request |  | `result` |
| `set_cdata` *(instance)* | Sets the body of the response | `val` |  |
| `set_status` *(instance)* | Sets status code and reason of the response | `code`, `reason` |  |
| `set_session_stateful` *(instance)* | Switches the session between stateful and stateless | `val` |  |
| `get_response_cookie` *(instance)* | Reads a cookie of the response | `val` | `result` |
| `delete_response_cookie` *(instance)* | Deletes a cookie of the response | `val` |  |
| `set_header_field` *(instance)* | Sets a header field of the response | `n`, `v` |  |
| `get_query` *(instance)* | Reads the query string of the request |  | `result` |

## zabaputil_cl_util_util_log

A message collector: takes messages of any kind and hands them back as table, text, CSV or XLSX. Source: [src/zabaputil_cl_util_util_log.clas.abap](src/zabaputil_cl_util_util_log.clas.abap)

| Method | What it does | In | Out |
|---|---|---|---|
| `add` *(instance)* | Adds the messages found in any data (exception, BAPIRET, sy, text, ...) to the log | `val` | `result` |
| `info` *(instance)* | Adds a text as information | `val` | `result` |
| `error` *(instance)* | Adds a text as error | `val` | `result` |
| `warning` *(instance)* | Adds a text as warning | `val` | `result` |
| `success` *(instance)* | Adds a text as success message | `val` | `result` |
| `clear` *(instance)* | Removes all messages from the log |  | `result` |
| `has_error` *(instance)* | True if the log holds a message of type E, A or X |  | `result` |
| `has_warning` *(instance)* | A warning or worse (W, E, A, X) |  | `result` |
| `has_message` *(instance)* | A message of class id with number no in the log (no compared as a number: `1` and `001` are the same) | `id`, `no` | `result` |
| `merge` *(instance)* | The messages of the other log appended to this one | `log` | `result` |
| `count` *(instance)* | Number of messages in the log |  | `result` |
| `bal_save` *(instance)* | Writes the messages as a new application log - each call one more log with all messages | `object`, `subobject`, `id`, `[with_commit]`, `[second_db_connection]`, `[assign_to_job]`, `[expiry_date]`, `[keep_until_expiry]` | `result` |
| `bal_read` *(instance)* | Adds the messages of an application log (BAL) to the log | `object`, `subobject`, `id` |  |
| `to_csv` *(instance)* | The log as CSV |  | `result` |
| `to_xlsx` *(instance)* | The log as XLSX workbook |  | `result` |
| `to_msg` *(instance)* | The log as message table |  | `result` |
| `to_bapiret` *(instance)* | The messages in the shape of BAPIRET2 (the fields of the same name) - MOVE-CORRESPONDING to a BAPIRET2 table |  | `result` |
| `to_string` *(instance)* | The log as text, one line per message |  | `result` |

## zabaputil_cl_util_util_msg

Message handling - kept for callers of the class; the same methods are in the context class. Source: [src/zabaputil_cl_util_util_msg.clas.abap](src/zabaputil_cl_util_util_msg.clas.abap)

| Method | What it does | In | Out |
|---|---|---|---|
| `msg_get_text` | Text of the first message in any data | `val`, `[val2]` | `result` |
| `msg_map` | Sets one message component by its name in a message structure | `name`, `val`, `is_msg` | `result` |
| `msg_get` | Reads the messages out of any data - exception, BAPIRET, SYMSG, BAL or T100 structure, table of them | `val`, `[val2]` | `result` |
| `msg_get_by_sy` | The message in the sy-msg fields |  | `result` |
| `msg_get_collect` | Reads all messages out of any data as one text, one line per message | `val`, `[val2]` | `result` |

## zabaputil_cl_util_util_range

Builds range rows (select-options) and renders ranges as a WHERE clause. Source: [src/zabaputil_cl_util_util_range.clas.abap](src/zabaputil_cl_util_util_range.clas.abap)

| Method | What it does | In | Out |
|---|---|---|---|
| `eq` | Range row: equal to the value | `val`, `[sign]` | `result` |
| `ne` | Range row: not equal to the value | `val`, `[sign]` | `result` |
| `bt` | Range row: between low and high | `low`, `high`, `[sign]` | `result` |
| `cp` | Range row: matches the pattern | `val`, `[sign]` | `result` |
| `gt` | Range row: greater than the value | `val`, `[sign]` | `result` |
| `ge` | Range row: greater than or equal to the value | `val`, `[sign]` | `result` |
| `lt` | Range row: less than the value | `val`, `[sign]` | `result` |
| `le` | Range row: less than or equal to the value | `val`, `[sign]` | `result` |
| `get_sql_multi` | Renders several ranges, one per field, as one WHERE clause | `t_sql` | `result` |
| `constructor` *(instance)* | Takes a field name and a reference to its range table | `iv_fieldname`, `ir_range` |  |
| `get_sql` *(instance)* | Renders the range as the WHERE condition of its field |  | `result` |

## zabaputil_cl_util_util_xlsx

util - xlsx reader and writer An Excel workbook (.xlsx, Office Open XML) written from internal tables and read into them - no abap2xlsx, no XCO. What the class needs of the system (ZIP, UTF-8, the XML reader, RTTI) it takes from zabaputil_cl_util_util_context, so it runs on every release down to 7.02 and on ABAP Cloud. Source: [src/zabaputil_cl_util_util_xlsx.clas.abap](src/zabaputil_cl_util_util_xlsx.clas.abap)

| Method | What it does | In | Out |
|---|---|---|---|
| `factory` | a new workbook, to be filled with add_sheet( ) | `[shared_strings]` | `result` |
| `factory_by_xlsx` | the workbook of a file, to be read - zabaputil_cx_util_util_error when the file is no .xlsx workbook | `val` | `result` |
| `xlsx_by_itab` | a workbook of one sheet, in one call | `val`, `[layout]` | `result` |
| `itab_by_xlsx` | the first sheet of a file into a table, by its header row - see get_table( ) | `val` | `result` |
| `add_sheet` *(instance)* | One more sheet, with the rows of val where it is given - rendered at once, so val is not kept | `[val]`, `[name]`, `[layout]` | `result` |
| `add_table` *(instance)* | One more table on the sheet added last, at layout-start_cell (A1 when it is empty): a second table, or one under a title | `val`, `[layout]` | `result` |
| `set_cell` *(instance)* | One cell of the sheet added last - a title, a label, a note under a table | `row`, `col`, `[val]`, `[formula]`, `[format]`, `[style]`, `[link]` | `result` |
| `set_row` *(instance)* | The height, visibility or outline level of a row of the sheet added last - instead of what its table set | `row`, `[height]`, `[hidden]`, `[outline_level]` | `result` |
| `set_column` *(instance)* | The width, visibility or outline level of a column of the sheet added last - instead of what its table set | `col`, `[width]`, `[hidden]`, `[outline_level]` | `result` |
| `merge` *(instance)* | The cells of a range (`A1:D1`) as one cell of the sheet added last, which shows the value of the first | `range` | `result` |
| `add_validation` *(instance)* | What the cells of a range (`B2:B100`) of the sheet added last take when they are typed in Excel | `range`, `validation` | `result` |
| `add_name` *(instance)* | A name for a range, as a formula names it (`Rates` for `'Rates'!$A$2:$B$20`) | `name`, `ref`, `[local]` | `result` |
| `add_rule` *(instance)* | A rule of conditional formatting for the cells of a range (`C2:C100`) of the sheet added last | `range`, `rule` | `result` |
| `add_comment` *(instance)* | A note on a cell of the sheet added last, shown when the mouse is on it | `row`, `col`, `text`, `[author]` | `result` |
| `add_image` *(instance)* | A picture on the sheet added last, its top left corner in a cell | `row`, `col`, `image`, `[width]`, `[height]` | `result` |
| `protect_workbook` *(instance)* | The sheets of the workbook can be neither added, deleted, moved nor renamed - with Excel's legacy hash of the password, no encryption | `[password]` | `result` |
| `set_properties` *(instance)* | the title, the author and the other document properties | `val` | `result` |
| `get_xlsx` *(instance)* | the file of the workbook built with add_sheet( ) |  | `result` |
| `get_sheet_names` *(instance)* | the names of the sheets, in the order of the workbook | `[no_hidden]` | `result` |
| `get_cells` *(instance)* | Every cell of a sheet that holds a value, row by row | `[sheet]`, `[index]`, `[range]`, `[max_rows]`, `[skip_hidden]`, `[fill_merged]` | `result` |
| `get_table` *(instance)* | A sheet into a table | `[sheet]`, `[index]`, `[header_row]`, `[t_column]`, `[range]`, `[max_rows]`, `[skip_hidden]`, `[table_name]`, `[date_order]` | `result`, `t_error` |
| `get_table_ref` *(instance)* | A sheet as a table of strings whose components are named after the header row (`Order Id` becomes ORDER_ID | `[sheet]`, `[index]`, `[header_row]`, `[range]`, `[max_rows]`, `[skip_hidden]`, `[table_name]` | `result` |
| `rows_open` *(instance)* | The rows of a sheet one at a time, for a sheet that is too large for a table: rows_open( ), then rows_next( ) until eof | `[sheet]`, `[index]`, `[range]`, `[skip_hidden]` | `result` |
| `rows_next` *(instance)* | the cells of the next row that holds a value - eof when there is none |  | `t_cell`, `eof` |
| `get_merged` *(instance)* | the merged ranges of a sheet (`A1:D1`) | `[sheet]`, `[index]` | `result` |
| `get_hyperlinks` *(instance)* | the links of the cells of a sheet | `[sheet]`, `[index]` | `result` |
| `get_cell_formats` *(instance)* | The formats of the cells of a sheet that have one of their own - read on their own, so that a read of the values does not pay for them | `[sheet]`, `[index]` | `result` |
| `get_defined_names` *(instance)* | the defined names of the workbook |  | `result` |
| `get_excel_tables` *(instance)* | the Excel tables of the workbook, sheet by sheet |  | `result` |
| `column_to_letters` | 1 gives A, 27 gives AA, 16384 gives XFD | `val` | `result` |
| `column_to_number` | A gives 1, AA gives 27 - of a cell address (`$AB$12`) the column | `val` | `result` |

## zabaputil_cl_util_util_xml

A fluent builder for XML documents. Source: [src/zabaputil_cl_util_util_xml.clas.abap](src/zabaputil_cl_util_util_xml.clas.abap)

| Method | What it does | In | Out |
|---|---|---|---|
| `factory` | Creates the root node of a new XML document |  | `result` |
| `constructor` *(instance)* | Creates a node; use factory for a document |  |  |
| `__` *(instance)* | Adds a child element and returns the child | `n`, `[ns]`, `[a]`, `[v]`, `[p]` | `result` |
| `_` *(instance)* | Adds a child element and returns the current node | `n`, `[ns]`, `[a]`, `[v]`, `[p]` | `result` |
| `_if` *(instance)* | Adds a child element if the condition is true and returns the current node | `when`, `n`, `[ns]`, `[a]`, `[v]`, `[p]` | `result` |
| `__if` *(instance)* | Adds a child element if the condition is true and returns the child, else the current node | `when`, `n`, `[ns]`, `[a]`, `[v]`, `[p]` | `result` |
| `p` *(instance)* | Sets an attribute of the current node | `n`, `v` | `result` |
| `n` *(instance)* | Returns the parent node, or the ancestor with the name given | `[name]` | `result` |
| `n_prev` *(instance)* | Returns the node that was added last |  | `result` |
| `n_root` *(instance)* | Returns the root node |  | `result` |
| `stringify` *(instance)* | Renders the node, or the whole document, as XML text | `[from_root]`, `[indent]` | `result` |

## zabaputil_cx_util_util_error

The one exception of the catalog (no-check): a text or a cause, the chain of previous exceptions, a full report. Source: [src/zabaputil_cx_util_util_error.clas.abap](src/zabaputil_cx_util_util_error.clas.abap)

| Method | What it does | In | Out |
|---|---|---|---|
| `constructor` *(instance)* | Takes a text or an exception as the cause, and the previous exception | `[val]`, `[previous]` |  |
| `get_text_own` *(instance)* | Text of this exception alone, without the chain of previous ones |  | `result` |
| `get_text_own_by_x` | Text of any exception alone, without the chain of previous ones | `val` | `result` |
| `get_text_full` | Full report of an exception: every message of the chain, attributes, source position | `val` | `result` |
