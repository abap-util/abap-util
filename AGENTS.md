# AGENTS.md — AI Assistant Guide for abap-util

> This file follows the cross-tool AGENTS.md convention and is the single
> agent instruction file of this repository — `CLAUDE.md` only points here.

## Project Overview

abap-util provides utility functions for ABAP as class-based methods — strings, JSON/XML/CSV/XLSX, RTTI, messages, logging, locks, calendar, transports, persistence and more. It hides language-version differences between ABAP Cloud and Standard ABAP behind one façade and supports all releases from NW 7.02 to ABAP Cloud.

**License:** MIT
**Language:** English — all code, comments, commit messages, PRs, issues, documentation, and communication must be in English.
**Documentation:** https://abap-util.github.io/docs/

## The Master-Catalog Principle (Superset of All Methods)

This is the most important concept in this repository. Read it before changing anything.

**abap-util is the master catalog for platform-abstraction utilities: it contains all available utility classes with all available methods. Downstream projects do not install it as a dependency — each project decides which classes it needs and embeds a renamed copy of exactly those classes.**

```
abap-util (master catalog, this repo)                Downstream projects (vendored copies)
┌─────────────────────────────────┐
│ zabaputil_cl_util_util_context  │  copy + rename   ┌────────────────────────────────────┐
│  (ALL utility methods,          │ ───────────────→ │ abap2UI5 (src/00/03/):             │
│   full unit test coverage,      │  context class:  │  z2ui5_cl_ui5_util_context (subset)│
│   linted for 7.02/Standard/     │  trim to used    │  z2ui5_cl_ui5_util_http            │
│   Cloud)                        │  methods         │  z2ui5_cx_ui5_util_error           │
│ zabaputil_cl_util_util_http     │ ───────────────→ ├────────────────────────────────────┤
│ zabaputil_cx_util_util_error    │  other classes:  │ ui-toolkit (src/00/):              │
│ ...                             │  copy as-is      │  z2ui5_cl_utk_util_context         │
│                                 │                  │  (subset for it and its addons)    │
└─────────────────────────────────┘                  └────────────────────────────────────┘
        ↑                                                          │
        └── periodic AI sync-back: what was added or fixed in ─────┘
            ANY vendored class downstream is merged into abap-util,
            so the master stays the superset of all methods
```

**Why copies instead of a dependency:**
- abapGit has no dependency management — a hard dependency would force installation order and version pinning on every user. Copies keep every consumer "clone and go".
- Namespace isolation: multiple projects (even on different versions of the utils) can coexist in one system without conflicts.
- The context-class copy only carries the methods the project actually uses instead of the full class.

**How the cycle works:**
1. **Class-level selection:** every project decides which utility classes it needs and vendors a renamed copy of exactly those classes.
2. **Method-level trimming — context class only:** the copy of `zabaputil_cl_util_util_context` is additionally reduced at method level to the methods the project actually uses. Trimming must keep the closure: every private/protected helper a kept method calls (transitively) stays in the copy. All other vendored classes are copied as-is.
3. **New methods are developed locally.** When a project needs a utility method during development that its context-class copy does not have, it is simply written directly into the project's local context class — no upstream round-trip is required. (If the method already exists in this catalog, copy it from here with its helper closure instead of re-implementing it.)
4. **Periodic AI sync-back:** every few weeks an AI compares abap-util with all consumers and merges what was added or fixed downstream into this repository — so abap-util always converges back to the superset of all methods, unit-tested and linted for all targets, and every other consumer can pick them up from here.

   **The rule, both ways: a fix never lives in one place only.** A fix or a method made in a consumer's copy goes up into this repository (with its tests), and every consumer then takes the current state from here - not only the one that made it. A copy that differs from the master is either a sync item (up or down) or named in its manifest as `settled` / `own` with the reason. Each consumer's CI enforces the way up, `consumers.yaml` here the way down (see "Checking a consumer's copies").

   **The sync covers every vendored class, not only the context class.** The context class is where most of the movement is, but a consumer fixes whatever it has a copy of: abap2UI5's `z2ui5_cx_ui5_util_error` and `z2ui5_cl_ui5_util_http` are copies of `zabaputil_cx_util_util_error` and `zabaputil_cl_util_util_http` and drift exactly the same way. Diff each consumer's full set of vendored classes against its master here.

   The class names above are abap2UI5's current ones. They carry a `ui5` segment since that repository's rename (`z2ui5_cl_a2ui5_context` → `z2ui5_cl_ui5_util_context`, `z2ui5_cl_a2ui5_http` → `z2ui5_cl_ui5_util_http`, `z2ui5_cx_a2ui5_error` → `z2ui5_cx_ui5_util_error`) — the same three objects under new names, so an older note written under the pre-rename names is describing the same code. A consumer renaming its copy is expected and costs nothing here; read the consumer's own AGENTS.md for the list that is current at sync time.

   **Two things next to a vendored copy are not sync sources.** A consumer may own classes in the same package that have no master here — abap2UI5's `z2ui5_cl_ui5_util_json_fl` is framework-owned and stays downstream. And abap2UI5's `src/99/01/` (`z2ui5_cl_util`, `z2ui5_cl_util_http`, `z2ui5_cx_util_error`, …) holds frozen pre-vendoring copies that receive no fixes; syncing from them would drag dead code back into the master. Both are excluded — check the consumer's own AGENTS.md for its current list.

   **The sync compares method *bodies*, not just method names.** A consumer that fixes a bug in a method it already has produces no missing method at all, so a name-level diff reports "in sync" while the master keeps shipping the broken implementation to every other consumer. Diff each shared method's body (normalizing the renamed class/exception prefixes), and treat a behavioral difference as a sync item exactly like a missing method. Pure formatting and comment-wording differences are expected — each consumer runs its own formatter config — and are not sync items.

   **A method the master has to keep wider than the consumer's is not drift.** A consumer trims its copy, so a symbol its trim dropped will show up as a body difference forever. Known and settled: `class_constructor` keeps `cv_char_util_charsize`, which abap2UI5 dropped because its trimmed copy has no caller for it and the catalogue has two (the XLSX column-width calculation). Also settled: `uuid_get_c32` keeps its `gv_uuid_failed` re-entrancy guard here, which abap2UI5 dropped (2026-10 full sync). Since the two exception classes of this catalog became one, the constructor of `zabaputil_cx_util_util_error` no longer asks for a uuid either - only the full report does, lazily - so the guard is a safety net now, not a necessity. Record such a case here when it is decided, or the next run re-opens it.

   **Decided in the 2026-11 review (the next sync must not re-open these):**
   - The table lookups of `boolean_check_by_data`, `rtti_check_class_exists`, `rtti_check_class_impl_intf` and `rtti_get_t_attri_by_any` stay `ASSIGN itab[ ... ]` here; abap2UI5 writes them as `READ TABLE ... REFERENCE INTO`, which this repository's lint forbids (`forbidden_statement`). Same behaviour, not a sync item.
   - `xml_srtti_descr` names the S-RTTI mirror by this repository's prefix (`zabaputil_cl_util_srt_type`); a consumer's own prefix there is a rename, not drift.
   - `zabaputil_cl_util_util_http=>client_request_cloud` / `client_execute_cloud` call the client, request and response objects by their interface names (`IF_WEB_HTTP_CLIENT~EXECUTE`, `IF_WEB_HTTP_REQUEST~SET_TEXT`, ...). abap2UI5's copy still uses the bare names, which resolve only where the implementing class declares aliases - the master is right, the copy is to be refreshed.
   - `_read_e070` fills `transport` with the request (STRKORR) and `task` with the task (TRKORR), and `bus_tr_add` writes to `task`. Before 2026-11 the two were swapped; a consumer copy that still swaps them is outdated, not ahead.
   - `lang_sap_to_iso` keeps the SAP language key case-sensitive (`c` Catalan, `C` Czech) - never upper-case it.
   - `conv_string_to_number`: with both separators the last one is the decimal separator, one kind several times is a thousands separator, a single separator is the decimal one (`1,000` is 1).
   - A CP row without `*` keeps rendering as the `*low*` token (`filter_get_token_t_by_range_t`), as the test `token_pattern_roundtrip` records - the round trip of such a row is a contains pattern.
   - The BAL methods raise `zabaputil_cx_util_util_error` when a log cannot be written, deleted or read; "no log matches" stays an empty result.
   - `conv_get_xstring_by_data_uri` reads the header: base64 only with `;base64` (or without any `data:...,` prefix), a percent-encoded payload otherwise (`conv_get_file_by_data_uri`). A consumer copy that base64-decodes every payload is outdated, not ahead.
   - A new row of `zabaputil_cl_util_util_db` gets an id derived from its handles (SHA-256 via `hash_string`), so two parallel saves of the same handles cannot insert two rows; a random UUID is only the fallback without a digest class. A consumer copy that always draws a UUID is outdated.
   - `itab_distinct`, `itab_group_sum_by` and `itab_count_by` write a value through a string template (`-5`, never `5-`), and `itab_sort_by` is stable (the row index is the last sort key).
   - A `WHILE` whose condition holds a table expression (`line_exists( ... )`) is written as `DO` with an `EXIT`: the 7.02 downport evaluates such a condition once in front of the loop, and the loop never ends.
   - Never `RETURNING` together with `EXPORTING` or `CHANGING` in one method: bad style, and it does not compile before 7.40 - the downport leaves the declaration and the functional call as they are. `mix_returning` (abaplint.jsonc) refuses the declaration, `parser_702_chaining` (abap_702.jsonc) the call; a method that hands back more than one thing exports all of it (`lock_call_function`).
   - The `<leer>` / `!<leer>` rows of `filter_get_token_range_mapping` are no leftover: the popups' range dialog offers them as "empty" / "not empty". `filter_get_range_by_token( '<leer>' )` reads the token as EQ an empty value.
   - `filter_get_multi_by_sql_where` raises `zabaputil_cx_util_util_error` for what a filter cannot say (an OR across fields, IS NULL, NOT in front, a subquery, text behind a literal) instead of dropping or rewriting it. A consumer copy that answers with fewer filters is outdated.
   - `bal_create`, `bal_update`, `bal_delete`, `bal_delete_before` and `mail_send` keep `COMMIT WORK` as the default and take `with_commit = abap_false` for callers that must not commit (RAP handlers). On-premise `bal_delete*` search with BAL_DB_SEARCH and delete the headers (BAL_DB_DELETE has no filter parameter); all keys initial deletes nothing.
   - `db_select_by_name` / `db_count_by_name` take `check_auth` (`auth_check_table_display`: plain name only, S_TABU_DIS for the TDDAT group or `&NC&`, then S_TABU_NAM - the check SE16 makes) and keep it **off** by default: an application reading its own tables must keep working for users without table display authorization. A caller that reads a table the user names (a table browser) switches it on. Taken over from abap2UI5-addons/sapgui (2026-11) together with `auth_check_tcode`, `job_get_log`, `param_get_profile` and `docu_read`.
   - Cloud-only APIs whose methods are interface methods (XCO, the cloud mail and lock APIs) are called through the private `dyn_call`, which finds `IF_...~NAME` on the object's interfaces and types the one importing argument - not by the bare name, which only works where the class declares an alias.
   - `dyn_call` types every input value of `t_param` like its formal parameter as well (`dyn_value`: a reference cast, a structure by component names, a table line by line, a generic parameter as it is) - a dynamic call does not convert, and a string for a CHAR parameter is a runtime error. Calls of released cloud APIs go through it; a getter whose shape differs by release (attribute or `GET_` method) is read with `dyn_text` and a list of names.
   - A type or class that may be missing is described with `rtti_describe_by_name` (raises `zabaputil_cx_util_util_error`), never with a functional `describe_by_name( ... )`: TYPE_NOT_FOUND is a classic exception that no CATCH sees.
   - The application log on ABAP Cloud: a date filter that cannot be set raises (a delete without it would hit every log), the user filter is compared on the header. `bal_create` / `bal_update` return the handle; `second_db_connection` writes and commits through a connection of their own and never commits the caller's work.
   - `bapi_set_material` and `bapi_refresh_buffers` moved to business-api (`zabaputil_cl_bus_ca_bapi=>set_material` / `=>refresh_buffers`, 2026-11): they know the logistics modules (material number fields, delivery/HU/serial buffers) and are no platform abstraction. They are business-api's own code, not a copy - a sync must not bring them back here. The other `bapi_*` methods (messages, LUW, `bapi_call_function`) and `conv_alpha_in` stay.
   - `currency_get_decimals` answers from ISO 4217 (`currency_iso_decimals`) where the currency table cannot be read - not released, not there (the transpiled runtime) - instead of two for every currency; a currency the table does not list keeps SAP's rule, two. Taken over from abap-cloud-gui (2026-12) together with `itab_sort_index` / `itab_sort_by_order` (a stable merge sort over several fields that compares the typed values - `SORT ... BY (otab)` sorts nothing in the transpiled runtime), `conv_string_to_time`, `text_edit_mask`, `c_html_to_text` and the public `csv_escape_cell`.
   - Written for app-basis-tools (2026-12), which makes no SAP call of its own: `ddic_get_table_info` (DD02L, TDDAT, TADIR), `ddic_find_tables`, `sys_get_client_settings` (T000), `bal_get_headers` (BALHDR), `bal_refresh`, `tr_add_table_keys` (E071 / E071K), `rtti_get_ddic_name` and the `owner` of `lock_call_function`. The reads that answer a question a caller asks on every target never raise and stay empty on ABAP Cloud (`ddic_get_table_info`, `sys_get_client_settings`, `bal_refresh`); the others are Standard ABAP only. The tables and fields are those the cockpit read on systems before - none of it can run in the transpiled runtime, so the tests cover the guards only.
   - XLSX: a date cell that is no day of the calendar raises (`31.02.2024`, `03/15/2024` read day first); `00000000` stays an empty date.
   - `bus_search_help_read` resolves the defaults of a search help as the SAP F4 does (`bus_search_help_default`: a quoted literal as it is, `SY-<field>` from the system field, anything else the user's parameter value from USR05 - `GET PARAMETER ID` is no ABAP Cloud statement), adds no default row for a field already restricted, and names the search help in SHLPNAME (abap2UI5-addons/ui-toolkit#37, 2026-12). A consumer copy that takes a default as a literal is outdated.

   **Extract methods with their pragmas.** A naive `METHOD <name>.` extractor silently skips `METHOD constructor ##ADT_SUPPRESS_GENERATION.` and every other declaration carrying a pragma or a pseudo-comment — the method then appears in neither the missing list nor the changed list, and a defect in it survives every sync run that has ever been made. The 2026-09 sync found two real changes hiding in exactly that method. Match the pragmas, and sanity-check the extracted method count against `grep -c '^  METHOD'` on both sides.
5. **Multi-environment compatibility is non-negotiable:** every method must work on NW 7.02, Standard ABAP, and ABAP Cloud, because any consumer may run on any of these targets. Environment-specific behavior is branched via `check_abap_cloud( )` and dynamic calls so the code compiles everywhere.

**Why the consumers need this at all:** in every consumer, *all* system- and environment-specific functionality is reached through a method of its context class — never by calling `cl_abap_*`, a function module, or an environment-specific API directly. That is what confines the dependency on SAP standard objects to one class per project and makes those projects portable across all three targets and transpilable to JS. This catalog exists to keep that one class from having to be written from scratch in every project.

## Naming: one prefix swap renames everything

Every object of this catalog is `zabaputil_<type>_util_<area>[_<name>]` - `util` is the catalog's segment, the area says what it is:

| Area | Objects | Package |
| --- | --- | --- |
| `util` | `zabaputil_cl_util_util_context`, `_http`, `_ai`, `_db`, `_log`, `_msg`, `_range`, `_xml`, `_xlsx`, `zabaputil_cx_util_util_error` | `src/` |
| `ajs` | ajson: `zabaputil_cl_util_ajs`, `zabaputil_if_util_ajs_types`, `zabaputil_cx_util_ajs_error`, ... | `src/00/01/` |
| `srt` | S-RTTI: `zabaputil_cl_util_srt_type`, `_data`, `_struct`, ..., `zabaputil_cx_util_srt` | `src/00/02/` |

**A copy is renamed by swapping the prefix `zabaputil_<type>_util_` for the consumer's `<prefix>_<type>_<segment>_`** - nothing else, no table: `zabaputil_cl_util_util_context` becomes `z2ui5_cl_ui5_util_context` in abap2UI5 (segment `ui5`), `z2ui5_cl_utk_util_context` in ui-toolkit (`utk`), `zabaputil_cl_util_ajs` becomes `z2ui5_cl_ui5_ajs`, `zabaputil_cl_util_srt_type` `z2ui5_cl_ui5_srt_type`. The one exception is the table `zabaputil_t_91`: a table name has 16 characters at most, so a consumer gives its copy a name of its own (`z2ui5_utk4`).

- **At most 30 characters.** The swap takes `zabaputil_cl_util_` (18) and puts `z2ui5_cl_ui5_` (13) in its place, so a copy has at most 25 - what a z2ui5 addon may use, since its own namespace rename adds up to five. The rename of this catalog itself (`npm run rename`, `build_rename`) is the same swap with the customer's prefix and no segment: `zabaputil_cl_util_util_context` becomes `zmyutil_cl_util_context`.
- **ajson and S-RTTI are taken from here, never from the mirrors.** The mirrors keep their own names (`zabaputil_cl_ajson`, `zabaputil_cl_srt_typedescr`); `.github/vendor-mirror.json` is the one table that turns them into catalog names (`vendor-mirror.mjs`, see the rules). A consumer copies them out of `src/00/01` and `src/00/02` like every other class and leaves out what it does not need. Both are the MIT-licensed work of others ([ajson](https://github.com/sbcgua/ajson), [S-RTTI](https://github.com/sandraros/S-RTTI)): their copyright notices and licences are in `LICENSES-THIRD-PARTY.txt`, and a consumer that copies the classes carries the same notices in a file of that name.
- **One segment per project**, so that copies of different projects with the same prefix never meet in one system: `util` this catalog, `ui5` abap2UI5, `utk` ui-toolkit (and the addons built on it), `bus` business-api. A new consumer takes a segment that is not in this list and adds it here.
- Until 2026-11 the names were `zabaputil_cl_util_context`, `zabaputil_cl_ajson`, `zabaputil_cl_srt_typedescr`, `zabaputil_cl_pdf` - a manifest or a note under those names describes the same objects.

## Repository Structure

```
src/
├── zabaputil_cl_util_util_context.clas.abap  # THE master utility façade (strings, JSON, XML, RTTI,
│                                             #   UUID, calendar, locks, BAL, transports, ...)
├── zabaputil_cl_util_util_http.clas.abap     # Unified HTTP abstraction (on-premise + cloud)
├── zabaputil_cl_util_util_ai.clas.abap       # Language models: Claude, OpenAI-compatible, ABAP AI SDK (ISLM)
├── zabaputil_cl_util_util_db.clas.abap       # Key/value persistence (table zabaputil_t_91)
├── zabaputil_cl_util_util_log.clas.abap      # Logging
├── zabaputil_cl_util_util_msg.clas.abap      # Message handling
├── zabaputil_cl_util_util_range.clas.abap    # Select-option range builders
├── zabaputil_cl_util_util_xml.clas.abap      # Fluent XML builder
├── zabaputil_cl_util_util_xlsx.clas.abap     # XLSX workbooks: internal tables to sheets and back
├── zabaputil_cx_util_util_error.clas.abap    # THE exception (no-check): text chain, full diagnostic report
├── 00/
│   ├── 01/                                   # ajson — DO NOT MODIFY (copied from abap-util/mirror-ajson)
│   └── 02/                                   # S-RTTI — DO NOT MODIFY (copied from abap-util/mirror-srtti)
```

Every class has a `.testclasses.abap` file. The master carries the **full** test suite — every method, all three targets — and is the only place where a vendored method is guaranteed to be covered. Consumers may additionally test their own copy (abap2UI5 does, for the subset it vendors); that does not replace the coverage here, and a method synced back from a consumer needs its tests written in this repository.

## API.md and the API page

[API.md](API.md) lists every public method with one line on what it does and its parameters with their types,
and the public types of every class. It is **generated** -
`npm run api` writes it from the ABAP Doc of the classes (`.github/scripts/api-doc.mjs`), the workflow `api` fails
while it is not current and publishes the same content as a page to GitHub Pages on every push to `main`.

The context class has more than 20,000 lines: to find a method, or to see whether one exists before writing it,
read `API.md` (one line per method, with the types of its parameters), then the class.

- **Every public method has ABAP Doc**, and its first sentence says what the method does - that
  sentence is the row. Details, parameters and examples follow behind it; they stay in the class.
- A new or changed public method: write the comment, run `npm run api`, commit `API.md` with the change.
- Never edit `API.md` by hand. Texts that are not in a class - the introduction, the text of a class without
  ABAP Doc of its own, the topics the methods of the context class are sorted into by prefix - are in `.github/api-doc.json`.
- The script is the same file in abap-util/technical-api and abap-util/business-api; change it in both.
- The README stays short: what the repository is, the copy-don't-depend model, the link to the API. Calls by
  topic are in [EXAMPLES.md](EXAMPLES.md).

## PDF: abap-util/abap-pdf

The PDF classes (`zabaputil_cl_util_pdf*`, `zabaputil_if_util_pdf_*`) were `src/01/` of this catalog until 2026-11 and are now [abap-util/abap-pdf](https://github.com/abap-util/abap-pdf), with their names, their tests and the validation by veraPDF and Mustang. abap-pdf is a consumer of this catalog: a trimmed copy of the context class (`zabaputil_cl_util_pdf_context`) and of the exception (`zabaputil_cx_util_pdf_error`), listed in its `.github/abap-util.json`. The methods the PDF classes call stay here and keep their tests here - `zlib_compress`, `hash_calculate_raw`, `uuid_get_c32`, `barcode_gs1_build`, the RTTI helpers - and a change to one of them is taken over by abap-pdf.

## Build & Validation

```bash
npm ci
npm run lint                  # Lint, Standard ABAP (v750)
npm run lint:cloud            # Lint, ABAP Cloud
npm run rename                # Rename check: zabaputil_<type>_util_ -> znamespace_<type>_ (the longest prefix allowed), 0 issues
npm run auto_transpile        # Transpile ABAP → JS
npm run unit                  # Run unit tests in Node.js
npm test                      # all of the above
npm run downport              # rewrites src/ to 7.02 syntax - never commit the result
```

CI runs on every pull request and on every push to `main`: the lints for Standard ABAP and ABAP Cloud (`ABAP_STANDARD.yaml`, `ABAP_CLOUD.yaml`), the rename check (`test_rename.yaml`) - consumers vendor renamed copies, so every class must still lint under another prefix - and the transpiled unit tests **twice** (`test_unit.yaml`): on the source as `main` ships it and on the same source after the downport, linted at v702. `auto_downport.yaml` pushes that downport to the branch `702` on every push to `main`, `ABAP_702.yaml` lints the branch. All must stay green — they guarantee that any subset of methods can be vendored into any consumer on any release.

Every action in `.github/workflows/` is pinned to a commit sha with the tag as a comment; `bump-deps.yaml` moves the pins and the npm dependencies once a month, in one pull request.

## XLSX: one class, the system behind the context class

`zabaputil_cl_util_util_xlsx` writes and reads `.xlsx` workbooks and names no SAP class itself: ZIP (`zip_pack`, `zip_unpack`), UTF-8 (`conv_get_xstring_by_string`), the XML reader (`xml_reader_create`, `xml_reader_next` - the sXML reader, token by token, no tree), escaping (`c_escape_xml`), RTTI (`rtti_get_t_attri_by_any`, `rtti_get_type_kind`, the `cv_typedescr_typekind_*` constants, `rtti_create_tab_by_names`) and the data element texts all come from `zabaputil_cl_util_util_context`. Keep it that way - it is what makes the class run unchanged on 7.02, Standard ABAP, ABAP Cloud and the transpiled runtime, and what a consumer copies along when it vendors the class.

- **No regex, no XSLT, no DDIC object.** Format codes, cell addresses and numbers are read character by character.
- **A table is rendered when it is added** (`add_sheet( )`, `add_table( )`), not kept as a reference to the caller's table - the table may be gone by `get_xlsx( )`. The sheet added last stays open for `set_cell( )`, `merge( )`, `set_row( )`, `add_validation( )`, ... until the next `add_sheet( )` or `get_xlsx( )`; until then its rows are kept as rendered text, one string per row of a table (`ty_s_seg`, sorted by row and column), never as an object per cell.
- **Styles go through one registry** (`style_get`): a combination of number format, font, fill, border and alignment is one `xf`, equal combinations share it, and fonts, fills and borders are listed once each.
- **A formula is written without a value, or with one worked out here** (the totals row adds up while the rows are written): `get_xlsx( )` then asks Excel to recalculate on load (`calcPr fullCalcOnLoad`). A totals formula is `SUBTOTAL( )` - over the column of the Excel table by name, over the cells where the sheet has no table.
- **Reading goes row by row** (`sheet_read_row`) and never builds the whole sheet in memory for `get_table( )`.
- **`xml_reader_create` sets no option on the sXML reader**: as it comes it reports a text of blanks only where it is all an element holds and leaves out the indentation between elements, and the transpiled runtime implements no `set_option`.
- **The reading tests are slow in the transpiled runtime by its XML parser** (it searches the document from the start for every token) - keep the workbooks of the tests small; a system parses in the kernel.
- `zabaputil_cl_util_util_context=>conv_get_xlsx_by_itab` stays as the one-sheet writer of a trimmed context copy (`zabaputil_cl_util_util_log` writes its log with it). `conv_get_itab_by_xlsx` is deprecated and stays a stub that raises, because the context class cannot call the class that calls it - decided in 2026-11: no consumer calls it (checked: abap2UI5, abap-cloud-gui, table-content-loader), removing it would only turn a runtime error into an activation error for an unknown caller. Read a workbook with the XLSX class.
- **The parts of a workbook that was read are unpacked when they are read** (`zip_load`, `zip_get` of the context class), not all at once: a sheet that is not read is never unpacked.

## One class per purpose

There is exactly one HTTP class (`zabaputil_cl_util_util_http`) and one exception class (`zabaputil_cx_util_util_error`). Until 2026-11 each had a twin (`zabaputil_cl_http`, a subset; `zabaputil_cx_error`, the superset with the chain rendering and the full report) and the consumers copied different ones. They were merged under the `util_` names with the superset's code. Do not add a second class for a purpose that has one - widen the one that is there.

## Checking a consumer's copies: `sync-check`

```bash
node .github/scripts/sync-check.mjs --consumer ../business-api            # exit 1 on a finding
node .github/scripts/sync-check.mjs --consumer ../business-api --report   # list only
```

A consumer describes its copies in `.github/abap-util.json`: the master commit they were taken from, the rename (copy name → master name) and, per copy, the master file, whether it is trimmed, and the differences that are decided (`settled`) or have no master (`own`), each with its reason. The method list is not written down - it is read from the copy. The script compares bodies and declarations after the rename, without comments and layout, and extracts methods with their pragmas (the two traps described above). It reports `changed`, `copy-only` (sync it back) and, for a copy that is not trimmed, `missing`.

Run it at the manifest's commit to see what the consumer changed since the copy was taken, and at `main` to see what a refresh would bring. It is the first step of every sync run; the decision what to merge stays with the reader.

The consumers with a manifest - each sync run goes through all of them:

| Consumer | Copies | Check in its CI (copies against the manifest's commit) |
| --- | --- | --- |
| business-api | context class (trimmed), exception | yes (`test.yaml`, job `sync`) |
| abap2UI5 | context class (trimmed), HTTP, exception; ajson and S-RTTI (`vendor-mirror.json`) | yes (`ci`, job `sync`) |
| ui-toolkit | context class (trimmed), XLSX, DB, HTTP, AI, exception; ajson and S-RTTI - for itself and for the addons built on it (abap-cloud-gui, app-sql-console, app-basis-tools), which keep no copies of their own | yes (`ci`, job `sync`) |
| abap-pdf | context class (trimmed), exception - for the PDF classes, which app-pdf-forms names directly | yes (`sync`) |
| lock-manager | context class (trimmed), exception | yes (`ci`, job `sync`) |
| abap-agent-runtime | ajson only (`vendor-mirror.json`) | - |

**Both directions are checked.** A consumer's own CI compares its copies with the master commit its manifest names: a fix or a method made in a copy and not synced back here fails it. The workflow `consumers.yaml` here compares every consumer's copies with `main` once a week (and by hand): a consumer whose copies are behind fails it - refresh them from `main` and move the manifest's `commit`.

The repositories `legacy-*` (layout-management, popups, range-filter, se16n, table-content-loader, table-maintenance) are no longer maintained: their manifests stay as they are, nobody syncs from or to them, and a sync run skips them. Their successor is ui-toolkit.

A consumer that vendors a class of this catalog without a manifest is compared by hand until it gets one; add it to the table when it does.

## Rules for AI Assistants

1. **Do not modify `src/00/01/` (ajson) and `src/00/02/` (S-RTTI)** — copied by `vendor-mirror.yaml` from this organization's mirror repositories ([mirror-ajson](https://github.com/abap-util/mirror-ajson), [mirror-srtti](https://github.com/abap-util/mirror-srtti)), which rename the upstream projects to `zabaputil_` and apply their local patches; `.github/scripts/vendor-mirror.mjs` gives every object its catalog name from the table `.github/vendor-mirror.json` (`--check` compares without writing). A change belongs in the mirror (upstream, or its `.github/scripts/patch.mjs`), a new upstream object in the table. Consumers take ajson and S-RTTI from here, not from the mirrors.
2. **Never break the master-catalog contract** (see above): this repository must remain the superset of all utility methods across all consumers — for *every* vendored class, not only the context class. Methods added downstream are merged back here by the periodic AI sync, and unit tests live here.
3. **Always run `npx abaplint`** before considering changes complete.
4. **Multi-environment compatibility** — code must work on NW 7.02, Standard ABAP, and ABAP Cloud. No direct use of on-premise-only or cloud-only APIs without a dynamic-call branch.
5. **String literals use backticks** (`` ` ``), not single quotes; `xsdbool()` for booleans; `NEW #()` instead of `CREATE OBJECT`.
6. **Public API stability:** downstream copies mirror method signatures, so default to additive changes — new methods and new optional parameters, not edits to what exists.

   A rename is possible, because nobody installs this repository as a dependency (every consumer runs its own renamed copy, so a rename here breaks no running system). But it only pays off if it lands everywhere at once: rename in this catalog **and** in every consumer's context class in the same coordinated change, or the next sync reports the signature as drift and reverts it. Before renaming, check each consumer for callers that pass the parameter **by name** — a consumer that cannot be edited blocks the rename outright. Concrete case: `rtti_create_sel_tab_type`'s `ir_tab` keeps its Hungarian name because abap2UI5's frozen `src/99` passes it as a named argument; the parameter is documented as such at the declaration in both repositories.
