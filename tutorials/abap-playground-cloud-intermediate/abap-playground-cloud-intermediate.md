---
parser: v2
auto_validation: true
primary_tag: technology-platform>sap-business-ai-platform--abap-environment
tags:
  - tutorial>intermediate
  - technology-platform>sap-business-ai-platform--abap-environment
  - technology-platform>abap-platform
  - abap-development
  - abap-testing-and-analysis
  - tutorial>sql
time: 25
author_name: Thomas Jung
author_profile: https://github.com/jung-thomas
testedWith:
  "ABAP Release": "9.21 / 9.22 (2611 / 2702)"
  "ABAP Language Version": "5 (ABAP for Cloud Development)"
---

# Master Modern ABAP Cloud Expressions, RTTI, JSON, and ABAP Unit

<!-- description -->Level up your ABAP Cloud skills in the browser playground with functional expressions (FILTER, REDUCE, LET), LOOP AT GROUP BY, hybrid internal-table SQL joins, RTTI, JSON, ZIP, PCRE regex, and CSV export.

## You will learn

- How to filter, aggregate, and transform internal tables declaratively with **`FILTER`**, **`REDUCE`**, **`VALUE ... FOR`**, and **`LET ... IN`**
- How to group and summarize rows in memory using **`LOOP AT ... GROUP BY`** and **`LOOP AT GROUP`**
- How to join an in-memory internal table (`@itab`) directly with database tables in **Hybrid ABAP SQL**
- How to inspect structures at runtime with **ABAP Cloud RTTI (`CL_ABAP_TYPEDESCR`)** and serialize CamelCase JSON & ZIP archives
- How to validate strings with **PCRE built-in functions** and export RFC 4180 CSV using **`CL_CSV_WRITER`**

## Prerequisites

- Completion of basic ABAP Cloud classes, internal tables, and `SELECT FROM` queries
- Any modern web browser with WebAssembly enabled

---

### Transform internal tables with `FILTER`, `REDUCE`, `VALUE`, and `LET` {time=4m}

Modern ABAP Cloud replaces multi-step accumulator loops with concise, expression-oriented constructs:

- **`FILTER`** extracts matching rows from a `SORTED` or `HASHED` table in one expression.
- **`REDUCE`** folds table rows into a single scalar or structure value.
- **`LET ... IN`** binds local read-only helper variables inside an expression.
- **`VALUE ... FOR`** maps one internal table into another without `APPEND` boilerplate.

1. Click :ui[Run (F9)]{type=button} to filter `EUR` flights, compute the total and average fare, and label each flight as `Premium` or `Standard`:

:::playground{title="Step 1: FILTER, REDUCE, LET & VALUE FOR"}

```abap [zcl_functional_expr.abap]
TYPES: BEGIN OF flight_item,
         carrier_id     TYPE c LENGTH 3,
         currency_code  TYPE c LENGTH 5,
         price          TYPE p LENGTH 8 DECIMALS 2,
         seats_occupied TYPE i,
       END OF flight_item.
TYPES sorted_flights TYPE SORTED TABLE OF flight_item
  WITH NON-UNIQUE KEY currency_code carrier_id.

SELECT FROM /dmo/flight
  FIELDS carrier_id, currency_code, price, seats_occupied
  INTO TABLE @FINAL(all_flights).

FINAL(indexed_flights) = CONV sorted_flights( all_flights ).
FINAL(eur_flights)     = FILTER sorted_flights( indexed_flights WHERE currency_code = 'EUR' ).

TYPES money TYPE p LENGTH 8 DECIMALS 2.
FINAL(total_eur_fare) = REDUCE money(
  INIT sum = CONV money( 0 )
  FOR row IN eur_flights
  NEXT sum = sum + row-price ).

FINAL(summary_line) = CONV string(
  LET count = lines( eur_flights )
      avg   = CONV money( total_eur_fare / count )
  IN |EUR flights: { count } \| Total: { total_eur_fare } EUR \| Avg: { avg } EUR| ).

FINAL(labels) = VALUE string_table(
  FOR row IN eur_flights
  ( |{ row-carrier_id }: { row-price } EUR ({ COND string( WHEN row-price >= '900.00' THEN `Premium` ELSE `Standard` ) })| ) ).

out->write( summary_line ).
out->write( data = labels name = 'Tagged EUR Flights' ).
```

:::

> [!RESULT]
> The console prints `EUR flights: 6 | Total: 5474.50 EUR | Avg: 912.42 EUR`, followed by the six tagged flight entries.

---

### Group and summarize internal tables with `LOOP AT ... GROUP BY` {time=4m}

When data is already in memory (for example, coming from an API payload or RAP buffer), **`LOOP AT ... GROUP BY`** partitions rows by any key expression, exposing built-in **`GROUP SIZE`** without manual control-level `AT NEW` / `AT END OF` sorting pitfalls.

1. Click :ui[Run (F9)]{type=button} to group `/dmo/flight` rows by `carrier_id` and compute flight count, occupied seats, and total fare per airline:

:::playground{title="Step 2: In-Memory Aggregation with LOOP AT GROUP BY"}

```abap [zcl_group_by.abap]
TYPES: BEGIN OF carrier_rollup,
         carrier_id   TYPE c LENGTH 3,
         flights      TYPE i,
         total_seats  TYPE i,
         total_amount TYPE p LENGTH 8 DECIMALS 2,
       END OF carrier_rollup.
TYPES carrier_rollups TYPE STANDARD TABLE OF carrier_rollup WITH EMPTY KEY.

SELECT FROM /dmo/flight
  FIELDS carrier_id, seats_occupied, price
  INTO TABLE @FINAL(flights).

DATA rollups   TYPE carrier_rollups.
DATA seats_sum TYPE i.
DATA price_sum TYPE p LENGTH 8 DECIMALS 2.

LOOP AT flights INTO FINAL(row)
  GROUP BY ( carrier_id = row-carrier_id size = GROUP SIZE )
  ASCENDING INTO FINAL(grp).

  CLEAR: seats_sum, price_sum.
  LOOP AT GROUP grp INTO FINAL(member).
    seats_sum += member-seats_occupied.
    price_sum += member-price.
  ENDLOOP.

  APPEND VALUE #(
    carrier_id   = grp-carrier_id
    flights      = grp-size
    total_seats  = seats_sum
    total_amount = price_sum ) TO rollups.
ENDLOOP.

out->write( data = rollups name = 'Grouped Carrier Rollup' ).
```

:::

> [!TIP]
> Declare accumulators (`seats_sum`, `price_sum`) outside the loop and reset them with `CLEAR` inside each group. In ABAP, `DATA` declarations are method-scoped, so `DATA ... VALUE 0` inside a loop is initialized only once per method call, not on every iteration.

---

### Join internal tables with database tables in Hybrid ABAP SQL {time=4m}

ABAP Cloud allows you to pass an in-memory internal table (`@promos`) directly as a data source in `SELECT FROM ... INNER JOIN @promos`. This avoids clunky `FOR ALL ENTRIES` limitations and lets you enrich database queries with transient configuration or request parameters in one round trip.

1. Click :ui[Run (F9)]{type=button} to join an in-memory promotion table with `/dmo/flight`:

:::playground{title="Step 3: Hybrid ABAP SQL (@itab INNER JOIN DB Table)"}

```abap [zcl_hybrid_sql.abap]
TYPES: BEGIN OF promo_discount,
         carrier_id  TYPE c LENGTH 3,
         promo_code  TYPE string,
         discount_pc TYPE i,
       END OF promo_discount.
DATA promos TYPE STANDARD TABLE OF promo_discount WITH EMPTY KEY.
promos = VALUE #(
  ( carrier_id = 'LH' promo_code = `CLOUD10` discount_pc = 10 )
  ( carrier_id = 'SQ' promo_code = `ASIA15`  discount_pc = 15 )
).

SELECT FROM /dmo/flight AS flight
  INNER JOIN @promos AS promo
    ON flight~carrier_id = promo~carrier_id
  FIELDS flight~carrier_id,
         flight~connection_id,
         flight~price,
         promo~promo_code,
         promo~discount_pc
  ORDER BY flight~price DESCENDING
  INTO TABLE @FINAL(discounted_flights)
  UP TO 5 ROWS.

out->write( data = discounted_flights name = 'Hybrid ITAB + DB SQL Join' ).
```

:::

> [!RESULT]
> The query returns the top five matching `SQ` and `LH` flights enriched with `ASIA15` (`15%`) and `CLOUD10` (`10%`) promotion metadata.

---

### Inspect structures with RTTI and package CamelCase JSON & ZIP {time=4m}

ABAP Cloud ships released Tier-1 standard library classes for runtime metadata, JSON integration, and compression:

- **`CL_ABAP_TYPEDESCR` / `CL_ABAP_STRUCTDESCR`** inspect field names and type kinds dynamically at runtime (RTTI).
- **`/UI2/CL_JSON`** converts ABAP snake_case structures to and from CamelCase JSON (`pretty_mode-camel_case`).
- **`CL_ABAP_CONV_CODEPAGE` & `CL_ABAP_ZIP`** convert UTF-8 strings to `xstring` and bundle files into standard ZIP archives.

1. Click :ui[Run (F9)]{type=button} to inspect `travel_payload` via RTTI, round-trip it through CamelCase JSON, and pack/unpack it inside an in-memory ZIP archive:

:::playground{title="Step 4: RTTI, /UI2/CL_JSON & CL_ABAP_ZIP"}

```abap [zcl_rtti_json_zip.abap]
TYPES: BEGIN OF travel_payload,
         travel_id    TYPE string,
         agency_name  TYPE string,
         total_amount TYPE p LENGTH 8 DECIMALS 2,
         is_confirmed TYPE abap_bool,
       END OF travel_payload.

FINAL(sample) = VALUE travel_payload(
  travel_id    = `TRV-2027-01`
  agency_name  = `Sunshine Travel`
  total_amount = '1450.00'
  is_confirmed = abap_true ).

" 1. RTTI structural introspection
FINAL(struct_descr) = CAST cl_abap_structdescr( cl_abap_typedescr=>describe_by_data( sample ) ).
FINAL(components)   = struct_descr->get_components( ).
out->write( |RTTI component count: { lines( components ) }| ).
LOOP AT components INTO FINAL(comp).
  out->write( |  Field: { comp-name } (kind={ comp-type->type_kind })| ).
ENDLOOP.

" 2. CamelCase JSON round-trip with /UI2/CL_JSON
FINAL(json_text) = /ui2/cl_json=>serialize(
  data        = sample
  pretty_name = /ui2/cl_json=>pretty_mode-camel_case ).
out->write( data = json_text name = 'CamelCase JSON' ).

DATA restored TYPE travel_payload.
/ui2/cl_json=>deserialize(
  EXPORTING json        = json_text
            pretty_name = /ui2/cl_json=>pretty_mode-camel_case
  CHANGING  data        = restored ).
out->write( |Restored agency: { restored-agency_name } \| Confirmed: { restored-is_confirmed XSD = YES }| ).

" 3. ZIP archive creation & read-back with CL_ABAP_ZIP
FINAL(zip) = NEW cl_abap_zip( ).
zip->add(
  name    = `travel.json`
  content = cl_abap_conv_codepage=>create_out( )->convert( json_text ) ).
FINAL(zip_bytes) = zip->save( ).

FINAL(reader_zip) = NEW cl_abap_zip( ).
reader_zip->load( zip_bytes ).
reader_zip->get( EXPORTING name = `travel.json` IMPORTING content = FINAL(unzipped) ).
out->write( |ZIP round-trip bytes: { xstrlen( zip_bytes ) } \| Restored len: { strlen( cl_abap_conv_codepage=>create_in( )->convert( unzipped ) ) }| ).
```

:::

> [!RESULT]
> The console prints all four RTTI fields (`TRAVEL_ID`, `AGENCY_NAME`, `TOTAL_AMOUNT`, `IS_CONFIRMED`), the serialized CamelCase JSON object, `Restored agency: Sunshine Travel | Confirmed: true`, and the round-tripped ZIP byte count.

---

### Validate text with PCRE built-ins and export RFC 4180 CSV {time=5m}

Classic POSIX `REGEX` is obsolete in ABAP Cloud; always use **PCRE** (`pcre = ...`) with built-in string functions (`matches`, `match`, `replace`). For tabular data exchange, ABAP Cloud 2611 introduces **`CL_CSV_WRITER`**, which handles headers, separators, and RFC 4180 quoting automatically.

1. Click :ui[Run (F9)]{type=button} to validate a normalized flight code with PCRE and export `/dmo/carrier` as CSV:

:::playground{title="Step 5: PCRE Built-Ins & CL_CSV_WRITER"}

```abap [zcl_regex_csv.abap]
" 1. PCRE validation and normalization
FINAL(raw_code)   = `  flight-lh-0400  `.
FINAL(clean_code) = to_upper( condense( raw_code ) ).
FINAL(is_valid)   = matches( val = clean_code pcre = `^FLIGHT-[A-Z]{2}-\d{4}$` ).
FINAL(route_num)  = match( val = clean_code pcre = `\d{4}` ).

out->write( |Normalized={ clean_code } \| Valid={ is_valid XSD = YES } \| FlightNo={ route_num }| ).

" 2. Export /DMO/CARRIER as RFC 4180 CSV with CL_CSV_WRITER
SELECT FROM /dmo/carrier
  FIELDS carrier_id, name, currency_code
  ORDER BY carrier_id ASCENDING
  INTO TABLE @FINAL(carriers).

FINAL(writer) = cl_csv_writer=>new( separator = ',' header = abap_true ).
writer->write_table( carriers ).
out->write( data = writer->get_csv( ) name = 'Carriers CSV' ).
```

:::

> [!RESULT]
> The console prints `Normalized=FLIGHT-LH-0400 | Valid=true | FlightNo=0400` followed by the comma-separated carrier CSV with header row `carrier_id,name,currency_code`.

:ask[Why did ABAP Cloud replace POSIX regular expressions with PCRE?]

---

### Complete the functional revenue rollup challenge {time=4m}

Combine `LOOP AT ... GROUP BY` with sorted target tables to implement `lcl_revenue_rollup=>summarize_by_carrier`:

- Keep all `PUBLIC SECTION` types (`money`, `booking_line`, `booking_lines`, `carrier_total`, `carrier_totals`) and the method signature `summarize_by_carrier`.
- Group `lines` by `carrier_id`, counting the rows (`bookings = grp-size`) and summing `amount` into `total`.
- Insert each summary row into the sorted `result` table (`INSERT VALUE #( ... ) INTO TABLE result.`).

Complete the `TODO` in the sandbox below and click :ui[Run (F9)]{type=button} to check that `LH` totals `500.00` (2 bookings) and `SQ` totals `750.00` (2 bookings):

:::playground{title="Step 6: Functional Revenue Rollup Challenge"}

```abap [zcl_revenue_rollup.abap]
CLASS lcl_revenue_rollup DEFINITION FINAL.
  PUBLIC SECTION.
    TYPES money TYPE p LENGTH 8 DECIMALS 2.
    TYPES: BEGIN OF booking_line,
             carrier_id TYPE c LENGTH 3,
             amount     TYPE money,
           END OF booking_line.
    TYPES booking_lines TYPE STANDARD TABLE OF booking_line WITH EMPTY KEY.

    TYPES: BEGIN OF carrier_total,
             carrier_id TYPE c LENGTH 3,
             bookings   TYPE i,
             total      TYPE money,
           END OF carrier_total.
    TYPES carrier_totals TYPE SORTED TABLE OF carrier_total WITH UNIQUE KEY carrier_id.

    CLASS-METHODS summarize_by_carrier
      IMPORTING lines         TYPE booking_lines
      RETURNING VALUE(result) TYPE carrier_totals.
ENDCLASS.

CLASS lcl_revenue_rollup IMPLEMENTATION.
  METHOD summarize_by_carrier.
    " TODO: Group lines by carrier_id and insert (carrier_id, bookings, total) into result
    CLEAR result.
  ENDMETHOD.
ENDCLASS.

FINAL(sample) = VALUE lcl_revenue_rollup=>booking_lines(
  ( carrier_id = 'SQ' amount = '500.00' )
  ( carrier_id = 'LH' amount = '320.50' )
  ( carrier_id = 'LH' amount = '179.50' )
  ( carrier_id = 'SQ' amount = '250.00' ) ).
out->write( data = lcl_revenue_rollup=>summarize_by_carrier( sample ) name = 'Carrier Totals' ).
```

:::

Submit your completed `lcl_revenue_rollup` class in the **Code Check** box below to validate your implementation against the unit tests.

:::hint
Because `carrier_totals` is a `SORTED TABLE WITH UNIQUE KEY carrier_id`, use `INSERT VALUE #( ... ) INTO TABLE result.` (rather than `APPEND`) so rows are always inserted in key order, and remember to `CLEAR sum.` for every group.
:::

:::solution

```abap
CLASS lcl_revenue_rollup DEFINITION FINAL.
  PUBLIC SECTION.
    TYPES money TYPE p LENGTH 8 DECIMALS 2.
    TYPES: BEGIN OF booking_line,
             carrier_id TYPE c LENGTH 3,
             amount     TYPE money,
           END OF booking_line.
    TYPES booking_lines TYPE STANDARD TABLE OF booking_line WITH EMPTY KEY.

    TYPES: BEGIN OF carrier_total,
             carrier_id TYPE c LENGTH 3,
             bookings   TYPE i,
             total      TYPE money,
           END OF carrier_total.
    TYPES carrier_totals TYPE SORTED TABLE OF carrier_total WITH UNIQUE KEY carrier_id.

    CLASS-METHODS summarize_by_carrier
      IMPORTING lines         TYPE booking_lines
      RETURNING VALUE(result) TYPE carrier_totals.
ENDCLASS.

CLASS lcl_revenue_rollup IMPLEMENTATION.
  METHOD summarize_by_carrier.
    DATA sum TYPE money.

    LOOP AT lines INTO FINAL(line)
      GROUP BY ( carrier_id = line-carrier_id size = GROUP SIZE )
      ASCENDING INTO FINAL(grp).

      CLEAR sum.
      LOOP AT GROUP grp INTO FINAL(member).
        sum += member-amount.
      ENDLOOP.

      INSERT VALUE #(
        carrier_id = grp-carrier_id
        bookings   = grp-size
        total      = sum ) INTO TABLE result.
    ENDLOOP.
  ENDMETHOD.
ENDCLASS.
```

:::

> [!TROUBLESHOOT] `APPEND` fails on a `SORTED TABLE`
> `APPEND` throws a runtime error when appending out-of-order keys to a `SORTED TABLE`. Always use `INSERT ... INTO TABLE result.` for sorted and hashed tables.
