---
parser: v2
auto_validation: true
primary_tag: technology-platform>sap-business-ai-platform--abap-environment
tags:
  - tutorial>advanced
  - technology-platform>sap-business-ai-platform--abap-environment
  - technology-platform>abap-platform
  - abap-development
  - abap-testing-and-analysis
time: 25
author_name: Thomas Jung
author_profile: https://github.com/jung-thomas
testedWith:
  "ABAP Release": "9.21 / 9.22 (2611 / 2702)"
  "ABAP Language Version": "5 (ABAP for Cloud Development)"
---

# Build Clean-Core Utilities and Introspection with the XCO Cloud Platform Library

<!-- description -->Use the released XCO Cloud Platform Library (XCO_CP_*) in your browser for fluent strings, PCRE regex, UUIDs, Base64, SHA-256, calendar time arithmetic, JSON, Excel (XLSX), BAL logs, and repository introspection.

## You will learn

- How to transform strings, string tables, and PCRE regular expressions fluently with **`XCO_CP_STRING`**, **`XCO_CP_STRINGS`**, and **`XCO_CP_REGULAR_EXPRESSION`**
- How to generate multi-format UUIDs, convert UTF-8/Base64 binary data, compute SHA-256 hashes, and map ISO-639 languages with **`XCO_CP_UUID`**, **`XCO_CP_BINARY`**, **`XCO_CP_HASH`**, and **`XCO_CP_LANGUAGE`**
- How to perform calendar-safe date/time arithmetic, Unix timestamp round-trips, and interval checks using **`XCO_CP_TIME`**
- How to build and transform CamelCase JSON payloads using **`XCO_CP_JSON`**
- How to generate and read Excel workbooks (**`XCO_CP_XLSX`**), write application logs (**`XCO_CP_BAL`**), inspect call stacks (**`XCO_CP_CALL_STACK`**), and introspect ABAP/DDIC/CDS objects (**`XCO_CP_ABAP`**, **`XCO_CP_ABAP_DICTIONARY`**, **`XCO_CP_CDS`**, **`XCO_CP_ABAP_REPOSITORY`**)

## Prerequisites

- Intermediate familiarity with ABAP Cloud classes, internal tables, and object references
- Any modern web browser with WebAssembly enabled

---

### Transform strings, lists, and PCRE regex with `XCO_CP_STRING` {time=3m}

The **XCO (eXtension Components) Cloud Platform Library** provides object-oriented, Tier-1 released APIs rooted at **`XCO_CP`**. Every transformation chains cleanly from left to right without temporary variables.

Click :ui[Run (F9)]{type=button} to convert snake_case identifiers into `PascalCase` and `camelCase`, reverse and join a string table, and extract digits via the XCO PCRE engine:

:::playground{title="Step 1: XCO_CP_STRING, XCO_CP_STRINGS & PCRE"}

```abap [zcl_xco_strings.abap]
" 1. Decompose snake_case and compose PascalCase / camelCase
FINAL(parts)  = xco_cp=>string( `flight_booking_service` )->decompose( xco_cp_string=>decomposition->underscore ).
FINAL(pascal) = parts->compose( xco_cp_string=>composition->pascal_case )->value.
FINAL(camel)  = parts->compose( xco_cp_string=>composition->camel_case )->value.

" 2. Fluent string-table pipeline (reverse + join)
FINAL(joined) = xco_cp=>strings( VALUE #( ( `cloud` ) ( `abap` ) ( `xco` ) ) )->reverse( )->join( ` / ` )->value.

" 3. PCRE validation & extraction via XCO_CP_REGULAR_EXPRESSION
FINAL(is_valid) = xco_cp=>string( `ABAP2027` )->matches(
  iv_regular_expression = `^[A-Z]+\d{4}$`
  io_engine             = xco_cp_regular_expression=>engine->pcre( ) ).
FINAL(extracted) = xco_cp=>string( `ticket-4092-confirmed` )->grep( `\d+` )->value.

out->write( |PascalCase={ pascal } \| camelCase={ camel }| ).
out->write( |Joined={ joined }| ).
out->write( |PCRE Match={ is_valid XSD = YES } \| Extracted={ extracted }| ).
```

:::

> [!RESULT]
> The console prints `PascalCase=FlightBookingService | camelCase=flightBookingService`, `Joined=xco / abap / cloud`, and `PCRE Match=true | Extracted=4092`.

---

### Handle UUIDs, Base64 encoding, SHA-256 hashes, and languages {time=3m}

Integration and security workflows routinely convert between text, UTF-8 byte streams (`xstring`), Base64 tokens, cryptographic digests, and ISO language codes. XCO consolidates all of these into cohesive fluent APIs (`XCO_CP_UUID`, `XCO_CP_CHARACTER`, `XCO_CP_BINARY`, `XCO_CP_HASH`, `XCO_CP_LANGUAGE`).

Click :ui[Run (F9)]{type=button} to generate a UUID in both `c36` and compact `c22` formats, Base64 round-trip a UTF-8 string, hash it with SHA-256, and map SAP language `'D'` to `'DE'`:

:::playground{title="Step 2: UUID, Base64, SHA-256 & ISO Languages"}

```abap [zcl_xco_crypto_uuid.abap]
" 1. UUID generation in multiple standard formats
FINAL(uuid) = xco_cp=>uuid( ).
FINAL(c36)  = uuid->as( xco_cp_uuid=>format->c36 )->value.
FINAL(c22)  = uuid->as( xco_cp_uuid=>format->c22 )->value.

" 2. UTF-8 <-> Base64 binary pipeline
FINAL(raw_bytes) = xco_cp=>string( `SAP ABAP Cloud` )->as_xstring( xco_cp_character=>code_page->utf_8 )->value.
FINAL(base64)    = xco_cp=>xstring( raw_bytes )->as_string( xco_cp_binary=>encoding->base64 )->value.
FINAL(decoded)   = xco_cp=>string( base64 )->as_xstring( xco_cp_binary=>encoding->base64 )->as_string( xco_cp_character=>code_page->utf_8 )->value.

" 3. Cryptographic SHA-256 digest & ISO-639 language conversion
FINAL(sha256)   = xco_cp_hash=>string( `SAP ABAP Cloud` )->as( xco_cp_hash=>algorithm->sha256 ).
FINAL(iso_lang) = xco_cp_language=>language( `D` )->as( xco_cp_language=>format->iso_639 ).

out->write( |UUID c36={ c36 } \| c22={ c22 }| ).
out->write( |Base64={ base64 } \| Decoded={ decoded }| ).
out->write( |SHA-256 (first 16)={ substring( val = sha256 len = 16 ) } \| Language 'D' -> { iso_lang }| ).
```

:::

> [!RESULT]
> The console displays the generated `c36`/`c22` UUIDs, `Base64=U0FQIEFCQVAgQ2xvdWQ= | Decoded=SAP ABAP Cloud`, the deterministic SHA-256 prefix `74B5E5D4C814AD51`, and `Language 'D' -> DE`.

---

### Perform calendar arithmetic, Unix timestamps, and intervals with `XCO_CP_TIME` {time=4m}

Raw ABAP `d`/`t` arithmetic treats dates as integer day offsets, making month-end clamping and Unix epoch conversion error-prone. **`XCO_CP_TIME`** models `date`, `time`, `moment`, `unix_timestamp`, and `interval` objects with built-in ISO-8601 formatting and calendar-aware `add( )` methods.

Click :ui[Run (F9)]{type=button} to add 1 month to January 31 (clamping cleanly to February 28), roll a time past midnight, round-trip a UTC moment through a Unix timestamp, and test interval containment:

:::playground{title="Step 3: XCO_CP_TIME Dates, Moments, Unix Epoch & Intervals"}

```abap [zcl_xco_time.abap]
" 1. Calendar-safe date arithmetic (Jan 31 + 1 month -> Feb 28)
FINAL(jan_end) = xco_cp_time=>date( iv_year = `2027` iv_month = `01` iv_day = `31` ).
FINAL(feb_end) = jan_end->add( iv_month = 1 ).

" 2. Time rollover past midnight
FINAL(departure) = xco_cp_time=>time( iv_hour = `23` iv_minute = `45` iv_second = `00` )->add( iv_minute = 30 ).

" 3. Moment <-> Unix timestamp round-trip
FINAL(moment)   = xco_cp_time=>moment(
  iv_year = `2027` iv_month = `06` iv_day = `15`
  iv_hour = `12`   iv_minute = `00` iv_second = `00` )->add( iv_hour = 2 ).
FINAL(unix_ts)  = moment->get_unix_timestamp( )->value.
FINAL(restored) = xco_cp_time=>unix_timestamp( unix_ts )->get_moment( xco_cp_time=>time_zone->utc )->as( xco_cp_time=>format->iso_8601_extended ).

" 4. Date interval containment check
FINAL(year_2027) = xco_cp_time=>interval(
  iv_lower_bound = xco_cp_time=>date( iv_year = `2027` iv_month = `01` iv_day = `01` )
  iv_upper_bound = xco_cp_time=>date( iv_year = `2027` iv_month = `12` iv_day = `31` ) ).

out->write( |Jan 31 + 1m = { feb_end->as( xco_cp_time=>format->iso_8601_extended ) }| ).
out->write( |23:45 + 30m = { departure->as( xco_cp_time=>format->iso_8601_extended ) }| ).
out->write( |Moment ISO  = { moment->as( xco_cp_time=>format->iso_8601_extended ) } \| Unix={ unix_ts } \| RoundTrip={ restored }| ).
out->write( |In 2027?    = { year_2027->contains( feb_end ) XSD = YES }| ).
```

:::

> [!RESULT]
> The console prints `Jan 31 + 1m = 2027-02-28`, `23:45 + 30m = 00:15:00`, the round-tripped UTC moment `2027-06-15T14:00:00`, and `In 2027? = true`.

---

### Build and transform JSON payloads with `XCO_CP_JSON` {time=4m}

**`XCO_CP_JSON`** offers both a streaming fluent **JSON builder** (`xco_cp_json=>data->builder( )`) and composable **ABAP-to-JSON transformations** (`underscore_to_camel_case`, `abap_bool_to_boolean`, `camel_case_to_underscore`) so external REST APIs receive idiomatic JSON without custom mapping code.

Click :ui[Run (F9)]{type=button} to construct a JSON object with the builder, serialize a snake_case ABAP structure with boolean conversion, and deserialize it back into `inbound`:

:::playground{title="Step 4: XCO_CP_JSON Fluent Builder & Transformations"}

```abap [zcl_xco_json.abap]
" 1. Build JSON programmatically with the fluent builder
FINAL(builder) = xco_cp_json=>data->builder( ).
builder->begin_object(
  )->add_member( `carrier` )->add_string( `LH`
  )->add_member( `seats` )->add_number( 310
  )->add_member( `active` )->add_boolean( abap_true
  )->end_object( ).
FINAL(built_data) = builder->get_data( ).
out->write( |Built JSON: { built_data->to_string( ) } \| carrier={ built_data->get( `carrier` ) }| ).

" 2. Transform ABAP snake_case + abap_bool to CamelCase JSON and back
TYPES: BEGIN OF flight_event,
         flight_code  TYPE string,
         total_seats  TYPE i,
         is_confirmed TYPE abap_bool,
       END OF flight_event.

FINAL(outbound) = VALUE flight_event(
  flight_code  = `LH0400`
  total_seats  = 310
  is_confirmed = abap_true ).

FINAL(json_payload) = xco_cp_json=>data->from_abap( outbound )->apply(
  VALUE #(
    ( xco_cp_json=>transformation->underscore_to_camel_case )
    ( xco_cp_json=>transformation->abap_bool_to_boolean )
  ) )->to_string( ).
out->write( data = json_payload name = 'Transformed JSON' ).

DATA inbound TYPE flight_event.
xco_cp_json=>data->from_string( json_payload )->apply(
  VALUE #(
    ( xco_cp_json=>transformation->camel_case_to_underscore )
  ) )->write_to( REF #( inbound ) ).
out->write( |Restored: { inbound-flight_code } \| Seats={ inbound-total_seats } \| Confirmed={ inbound-is_confirmed XSD = YES }| ).
```

:::

> [!RESULT]
> `outbound` serializes to `{"flightCode":"LH0400","isConfirmed":true,"totalSeats":310}` and deserializes cleanly back into `inbound`.

---

### Generate Excel workbooks, BAL logs, and call stacks (`XCO_CP_XLSX`, `BAL`, `CALL_STACK`) {time=4m}

Beyond string and JSON utilities, XCO includes enterprise operational APIs released for ABAP Cloud:

- **`XCO_CP_XLSX`** creates and parses real `.xlsx` workbooks via row streams (`write_from` / `write_to`).
- **`XCO_CP_BAL`** records structured Business Application Log entries.
- **`XCO_CP_CALL_STACK`** inspects the live ABAP call stack for diagnostics and tracing.

Click :ui[Run (F9)]{type=button} to export four `/dmo/carrier` rows into an in-memory Excel workbook, read the workbook back into a fresh table, write a BAL log message, and inspect the call stack:

:::playground{title="Step 5: XCO_CP_XLSX, XCO_CP_BAL & XCO_CP_CALL_STACK"}

```abap [zcl_xco_ops.clas.abap]
CLASS zcl_xco_ops DEFINITION PUBLIC FINAL CREATE PUBLIC.
  PUBLIC SECTION.
    INTERFACES if_oo_adt_classrun.
ENDCLASS.

CLASS zcl_xco_ops IMPLEMENTATION.
  METHOD if_oo_adt_classrun~main.
    " 1. XCO_CP_XLSX: export /DMO/CARRIER into an Excel workbook and read it back
    TYPES: BEGIN OF carrier_row,
             carrier_id    TYPE string,
             name          TYPE string,
             currency_code TYPE string,
           END OF carrier_row.
    DATA sheet_in TYPE STANDARD TABLE OF carrier_row WITH EMPTY KEY.

    SELECT FROM /dmo/carrier
      FIELDS carrier_id, name, currency_code
      ORDER BY carrier_id ASCENDING
      INTO TABLE @FINAL(carriers)
      UP TO 4 ROWS.

    LOOP AT carriers INTO FINAL(c).
      APPEND VALUE #( carrier_id = c-carrier_id name = c-name currency_code = c-currency_code ) TO sheet_in.
    ENDLOOP.

    FINAL(writer) = xco_cp_xlsx=>document->empty( )->write_access( ).
    writer->get_workbook( )->worksheet->at_position( 1 )->select( `A1:C4` )->row_stream( )->operation->write_from( REF #( sheet_in ) )->execute( ).
    FINAL(xlsx_bytes) = writer->get_file_content( ).

    DATA sheet_out TYPE STANDARD TABLE OF carrier_row WITH EMPTY KEY.
    FINAL(reader) = xco_cp_xlsx=>document->for_file_content( xlsx_bytes )->read_access( ).
    reader->get_workbook( )->worksheet->at_position( 1 )->select( `A1:C4` )->row_stream( )->operation->write_to( REF #( sheet_out ) )->execute( ).

    out->write( |XLSX size={ xstrlen( xlsx_bytes ) } bytes \| Rows read back={ lines( sheet_out ) }| ).
    out->write( data = sheet_out name = 'Read Back from XLSX' ).

    " 2. XCO_CP_BAL: structured Business Application Log
    FINAL(log) = xco_cp_bal=>for->database( )->log->create( ).
    log->add_free_text( iv_text = `Exported carrier workbook successfully` iv_type = `S` ).
    FINAL(messages) = log->get_messages( ).
    out->write( |BAL message count: { lines( messages ) }| ).

    " 3. XCO_CP_CALL_STACK: runtime stack inspection
    FINAL(stack_text) = xco_cp_call_stack=>current( )->as_text( ).
    out->write( |Call stack contains ZCL_XCO_OPS: { xsdbool( stack_text CS `ZCL_XCO_OPS` ) XSD = YES }| ).
  ENDMETHOD.
ENDCLASS.
```

:::

> [!RESULT]
> The console prints the generated XLSX size and the four carrier rows read back from the workbook, followed by `BAL message count: 1` and `Call stack contains ZCL_XCO_OPS: true`.

---

### Introspect ABAP classes, DDIC tables, and CDS views {time=3m}

Classic ABAP programs queried internal system tables (`TADIR`, `DD03L`, `SEOCLASS`) directly, which is blocked in ABAP Cloud. XCO replaces those table reads with clean metadata APIs: **`XCO_CP_ABAP`**, **`XCO_CP_ABAP_DICTIONARY`**, **`XCO_CP_CDS`**, and **`XCO_CP_ABAP_REPOSITORY`**.

Click :ui[Run (F9)]{type=button} to introspect `ZCL_XCO_INTROSPECT`, `/DMO/CARRIER`, `ZI_XCO_CARRIER`, and the classes registered in the playground repository:

:::playground{title="Step 6: XCO Metadata & Repository Introspection"}

```cds [zi_xco_carrier.ddls.asddls]
@AccessControl.authorizationCheck: #NOT_REQUIRED
@EndUserText.label: 'Carrier Directory View'
define view entity ZI_XCO_Carrier
  as select from /dmo/carrier
{
  key carrier_id    as CarrierId,
      name          as CarrierName,
      currency_code as CurrencyCode
}
```

```abap [zcl_xco_introspect.clas.abap]
CLASS zcl_xco_introspect DEFINITION PUBLIC FINAL CREATE PUBLIC.
  PUBLIC SECTION.
    INTERFACES if_oo_adt_classrun.
    METHODS ping RETURNING VALUE(ok) TYPE abap_bool.
ENDCLASS.

CLASS zcl_xco_introspect IMPLEMENTATION.
  METHOD ping.
    ok = abap_true.
  ENDMETHOD.

  METHOD if_oo_adt_classrun~main.
    " 1. ABAP Class introspection
    FINAL(cls)         = xco_cp_abap=>class( `ZCL_XCO_INTROSPECT` ).
    FINAL(pub_methods) = cls->definition->section->public->methods->all->get( ).

    " 2. ABAP Dictionary table introspection
    FINAL(tab)        = xco_cp_abap_dictionary=>database_table( `/DMO/CARRIER` ).
    FINAL(has_key)    = tab->field( `CARRIER_ID` )->exists( ).

    " 3. CDS View Entity introspection
    FINAL(cds_view)   = xco_cp_cds=>view_entity( `ZI_XCO_CARRIER` ).
    FINAL(cds_fields) = cds_view->fields->all->get( ).

    " 4. ABAP Repository class listing (in production systems, scope with a package filter)
    FINAL(repo_classes) = xco_cp_abap_repository=>objects->clas->all->get( ).

    out->write( |Class exists={ cls->exists( ) XSD = YES } \| Public methods={ lines( pub_methods ) }| ).
    out->write( |Table /DMO/CARRIER exists={ tab->exists( ) XSD = YES } \| Has CARRIER_ID={ has_key XSD = YES }| ).
    out->write( |CDS ZI_XCO_CARRIER exists={ cds_view->exists( ) XSD = YES } \| Fields={ lines( cds_fields ) }| ).
    out->write( |Repository classes returned: { lines( repo_classes ) }| ).
  ENDMETHOD.
ENDCLASS.
```

:::

> [!RESULT]
> The console confirms `Class exists=true | Public methods=2`, `Table /DMO/CARRIER exists=true | Has CARRIER_ID=true`, `CDS ZI_XCO_CARRIER exists=true | Fields=3`, and `Repository classes returned: 1` (the single custom class in this sandbox).

When using repository queries outside the sandbox, scope the query to avoid scanning the whole system:

> [!NOTE]
> On a full SAP BTP ABAP Environment tenant, calling `xco_cp_abap_repository=>objects->clas->all->get( )` returns every class visible to the tenant. Always add a package or name filter (`where( ... )`) in production code.

:ask[Why should ABAP Cloud code use XCO_CP_ABAP_DICTIONARY and XCO_CP_CDS instead of querying DD03L or TADIR directly?]

---

### Complete the signed XCO JSON envelope challenge {time=4m}

Combine `XCO_CP_STRING`, `XCO_CP_JSON`, and `XCO_CP_HASH` inside `lcl_xco_envelope=>build`:

- Keep the exact `signed_envelope` structure (`camel_name`, `json_body`, `sha256`) and `build( snake_name code )` signature.
- Convert `snake_name` into `camelCase` via `xco_cp=>string( snake_name )->decompose( xco_cp_string=>decomposition->underscore )->compose( xco_cp_string=>composition->camel_case )->value` and assign it to `result-camel_name`.
- Build a JSON object containing string members `"name"` (`result-camel_name`) and `"code"` (`code`) using `xco_cp_json=>data->builder( )`, and store its string form in `result-json_body`.
- Compute the SHA-256 hash of `result-json_body` with `xco_cp_hash=>string( result-json_body )->as( xco_cp_hash=>algorithm->sha256 )` and store it in `result-sha256`.

Complete the `TODO` in the sandbox and click :ui[Run (F9)]{type=button} to inspect the generated envelope:

:::playground{title="Step 7: Signed XCO JSON Envelope Challenge"}

```abap [zcl_xco_envelope.abap]
CLASS lcl_xco_envelope DEFINITION FINAL.
  PUBLIC SECTION.
    TYPES: BEGIN OF signed_envelope,
             camel_name TYPE string,
             json_body  TYPE string,
             sha256     TYPE string,
           END OF signed_envelope.

    CLASS-METHODS build
      IMPORTING snake_name    TYPE string
                code          TYPE string
      RETURNING VALUE(result) TYPE signed_envelope.
ENDCLASS.

CLASS lcl_xco_envelope IMPLEMENTATION.
  METHOD build.
    " TODO: Populate result-camel_name, result-json_body, and result-sha256 using XCO_CP APIs
    CLEAR result.
  ENDMETHOD.
ENDCLASS.

FINAL(env) = lcl_xco_envelope=>build( snake_name = `flight_status_check` code = `LH400` ).
out->write( |Camel={ env-camel_name } \| JSON={ env-json_body } \| SHA256={ env-sha256 }| ).
```

:::

Submit your finished `lcl_xco_envelope` class in the **Code Check** box below to verify the camelCase name, JSON payload, and SHA-256 digest.

:::hint
Chain ``builder->begin_object( )->add_member( `name` )->add_string( result-camel_name )->add_member( `code` )->add_string( code )->end_object( ).``, then read `builder->get_data( )->to_string( )` and hash it with `xco_cp_hash=>string( result-json_body )->as( xco_cp_hash=>algorithm->sha256 )`.
:::

:::solution

```abap
CLASS lcl_xco_envelope DEFINITION FINAL.
  PUBLIC SECTION.
    TYPES: BEGIN OF signed_envelope,
             camel_name TYPE string,
             json_body  TYPE string,
             sha256     TYPE string,
           END OF signed_envelope.

    CLASS-METHODS build
      IMPORTING snake_name    TYPE string
                code          TYPE string
      RETURNING VALUE(result) TYPE signed_envelope.
ENDCLASS.

CLASS lcl_xco_envelope IMPLEMENTATION.
  METHOD build.
    result-camel_name = xco_cp=>string( snake_name
      )->decompose( xco_cp_string=>decomposition->underscore
      )->compose( xco_cp_string=>composition->camel_case )->value.

    FINAL(builder) = xco_cp_json=>data->builder( ).
    builder->begin_object(
      )->add_member( `name` )->add_string( result-camel_name
      )->add_member( `code` )->add_string( code
      )->end_object( ).
    result-json_body = builder->get_data( )->to_string( ).
    result-sha256    = xco_cp_hash=>string( result-json_body )->as( xco_cp_hash=>algorithm->sha256 ).
  ENDMETHOD.
ENDCLASS.
```

:::

> [!TROUBLESHOOT] Empty `json_body` from `xco_cp_json=>data->builder( )`
> Always call `->end_object( )` on the builder before calling `->get_data( )->to_string( )`.
