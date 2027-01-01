---
parser: v2
auto_validation: true
primary_tag: technology-platform>sap-business-ai-platform--abap-environment
tags:
  - tutorial>beginner
  - technology-platform>sap-business-ai-platform--abap-environment
  - technology-platform>abap-platform
  - abap-development
  - tutorial>sql
time: 20
author_name: Thomas Jung
author_profile: https://github.com/jung-thomas
testedWith:
  "ABAP Release": "9.21 / 9.22 (2611 / 2702)"
  "ABAP Language Version": "5 (ABAP for Cloud Development)"
---

# Get Started with ABAP Cloud in Your Browser

<!-- description -->Write and run your first Clean-Core ABAP Cloud classes, internal tables, and ABAP SQL queries over the /DMO/ Flight Reference dataset directly in your browser using the WebAssembly ABAP Playground.

## You will learn

- How to write and execute an ABAP Cloud console class implementing `IF_OO_ADT_CLASSRUN`
- How to declare structures and sorted internal tables with `VALUE #( )` and perform safe table lookups
- How to query the pre-seeded `/DMO/` Flight Reference database with modern ABAP SQL (`SELECT FROM`, `INNER JOIN`, `GROUP BY`, and `HAVING`)
- How Clean-Core ABAP Cloud (Language Version 5) replaces classic R/3 statements with released APIs and expression-based syntax

## Prerequisites

- Any modern desktop or mobile web browser with WebAssembly enabled (no SAP BTP trial account or ADT installation required)

---

### Run your first ABAP Cloud class with `IF_OO_ADT_CLASSRUN` {time=3m}

In **ABAP Cloud** (Language Version 5, `abap_for_cloud_development`), classic executable `REPORT` programs and list-output `WRITE` statements are disallowed. Instead, runnable console entry points are global classes that implement the released interface **`IF_OO_ADT_CLASSRUN`** and write structured output through `out->write( )`.

Review the class below and click :ui[Run (F9)]{type=button} (or press :kbd[F9] inside the editor) to compile and execute it directly in your browser:

:::playground{title="Step 1: Your First ABAP Cloud Class"}

```abap [zcl_hello_cloud.clas.abap]
CLASS zcl_hello_cloud DEFINITION PUBLIC FINAL CREATE PUBLIC.
  PUBLIC SECTION.
    INTERFACES if_oo_adt_classrun.
ENDCLASS.

CLASS zcl_hello_cloud IMPLEMENTATION.
  METHOD if_oo_adt_classrun~main.
    FINAL(greeting) = |Hello from ABAP Cloud!|.
    FINAL(today)    = cl_abap_context_info=>get_system_date( ).
    FINAL(now)      = cl_abap_context_info=>get_system_time( ).

    out->write( greeting ).
    out->write( |System Date (ISO): { today DATE = ISO }| ).
    out->write( |System Time (ISO): { now TIME = ISO }| ).
  ENDMETHOD.
ENDCLASS.
```

:::

Notice three Clean ABAP Cloud habits demonstrated here:

1. **`FINAL(...)` inline declarations** create immutable variables whose static type is inferred from the right-hand expression.
2. **Released system APIs** such as `cl_abap_context_info=>get_system_date( )` replace direct reads of classic system fields like `sy-datum`.
3. **String templates** (`|...|`) support inline formatting options such as `DATE = ISO` and `TIME = ISO`.

> [!RESULT]
> The inline console prints `Hello from ABAP Cloud!`, followed by the formatted ISO system date and time.

---

### Work with structures, internal tables, and `VALUE #( )` {time=4m}

Internal tables are the core in-memory collection type in ABAP. In modern ABAP Cloud, you construct tables inline with **`VALUE #( )`**, iterate with **`LOOP AT ... INTO FINAL(...)`**, and read rows safely with **`VALUE #( table[ ... ] OPTIONAL )`** so missing keys return an initial structure instead of raising `CX_SY_ITAB_LINE_NOT_FOUND`.

Click :ui[Run (F9)]{type=button} to create a sorted flight table, print every route, and test both a matching and a missing key lookup:

:::playground{title="Step 2: Structures, Sorted Tables & Safe Lookups"}

```abap [zcl_tables_intro.abap]
TYPES: BEGIN OF flight_summary,
         carrier_id TYPE c LENGTH 3,
         route      TYPE string,
         fare_eur   TYPE p LENGTH 8 DECIMALS 2,
       END OF flight_summary.

TYPES flight_summaries TYPE SORTED TABLE OF flight_summary
  WITH UNIQUE KEY carrier_id route.

FINAL(routes) = VALUE flight_summaries(
  ( carrier_id = 'LH' route = `FRA -> JFK` fare_eur = '720.00' )
  ( carrier_id = 'SQ' route = `SIN -> FRA` fare_eur = '890.50' )
  ( carrier_id = 'UA' route = `SFO -> FRA` fare_eur = '640.00' )
).

LOOP AT routes INTO FINAL(entry).
  out->write( |{ entry-carrier_id }: { entry-route } ({ entry-fare_eur } EUR)| ).
ENDLOOP.

FINAL(sq_route) = VALUE #( routes[ carrier_id = 'SQ' route = `SIN -> FRA` ] OPTIONAL ).
FINAL(missing)  = VALUE #( routes[ carrier_id = 'AA' route = `JFK -> LHR` ] OPTIONAL ).

out->write( |Lookup SQ: { sq_route-fare_eur } EUR \| Lookup AA present: { xsdbool( missing IS NOT INITIAL ) XSD = YES }| ).
```

:::

Try adding a fourth tuple for carrier `'BA'` with route `` `LHR -> JFK` `` and pressing :kbd[F9]. Because `flight_summaries` is a `SORTED TABLE`, the new entry automatically appears first in alphabetical order.

> [!RESULT]
> The console lists the three sorted routes (`LH`, `SQ`, `UA`) followed by `Lookup SQ: 890.50 EUR | Lookup AA present: false`.

---

### Query the `/DMO/` Flight Reference database with ABAP SQL {time=4m}

The ABAP Playground comes pre-seeded with the public **`/DMO/` Flight Reference** schema (`/DMO/CARRIER`, `/DMO/CONNECTION`, `/DMO/FLIGHT`, `/DMO/TRAVEL`, `/DMO/BOOKING`, `/DMO/CUSTOMER`, `/DMO/AGENCY`).

Modern ABAP SQL puts **`SELECT FROM <source>`** first so code completion can immediately suggest column names in **`FIELDS`**, escapes host variables with **`@`**, and declares the target table inline with **`INTO TABLE @FINAL(...)`**.

1. Click :ui[Run (F9)]{type=button} to fetch the five highest-priced `EUR` flights, or click :ui[Data Preview (F8)]{type=button} to inspect the raw `/DMO/FLIGHT` table:

:::playground{title="Step 3: First ABAP SQL Query on /DMO/FLIGHT" entity="/DMO/FLIGHT"}

```abap [zcl_select_flights.abap]
SELECT FROM /dmo/flight
  FIELDS carrier_id, connection_id, flight_date, price, currency_code, seats_occupied, seats_max
  WHERE currency_code = 'EUR'
  ORDER BY price DESCENDING
  INTO TABLE @FINAL(eur_flights)
  UP TO 5 ROWS.

out->write( data = eur_flights name = 'Top 5 EUR Flights' ).
```

:::

> [!TIP]
> Change `WHERE currency_code = 'EUR'` to `WHERE currency_code = 'USD'` and press :kbd[F9] to compare USD-denominated routes.

---

### Join tables and aggregate KPIs with `INNER JOIN` and `GROUP BY` {time=3m}

Instead of fetching rows into ABAP and aggregating them in a `LOOP`, push joins and aggregations down to the database with **`INNER JOIN`**, **`GROUP BY`**, and **`HAVING`**. Use the tilde (`~`) separator to qualify columns on aliased tables (for example, `flight~carrier_id`).

Click :ui[Run (F9)]{type=button} to calculate flight counts, total passengers, and average fares for airlines operating at least two flights:

:::playground{title="Step 4: INNER JOIN & GROUP BY Aggregations"}

```abap [zcl_sql_join_kpi.abap]
SELECT FROM /dmo/flight AS flight
  INNER JOIN /dmo/carrier AS carrier
    ON flight~carrier_id = carrier~carrier_id
  FIELDS flight~carrier_id,
         carrier~name AS carrier_name,
         COUNT( * ) AS flight_count,
         SUM( flight~seats_occupied ) AS total_passengers,
         AVG( flight~price ) AS avg_fare
  GROUP BY flight~carrier_id, carrier~name
  HAVING COUNT( * ) >= 2
  ORDER BY total_passengers DESCENDING
  INTO TABLE @FINAL(carrier_kpis).

out->write( data = carrier_kpis name = 'Multi-Flight Airline KPIs' ).
```

:::

> [!RESULT]
> `HAVING COUNT( * ) >= 2` filters out single-flight carriers, leaving `LH` (Lufthansa, 4 flights) and `SQ` (Singapore Airlines, 2 flights) sorted by `total_passengers` descending.

---

### Apply Clean-Core rules with the ABAP Cloud Gatekeeper {time=3m}

ABAP Cloud (Language Version 5) blocks classic R/3 statements such as `WRITE` and `MOVE` at compile time, replaces direct reads of classic system fields like `sy-datum` with released APIs, and encourages concise expression-based branching with `COND` and `SWITCH`:

| Classic Pattern | Clean-Core ABAP Cloud Practice |
| --- | --- |
| `WRITE 'Hello'.` (blocked in v5) | `out->write( 'Hello' ).` via `if_oo_adt_classrun` |
| `MOVE source TO target.` (obsolete/blocked in v5) | `target = source.` |
| `sy-datum` (unreleased system field) | `cl_abap_context_info=>get_system_date( )` |
| Multi-branch `IF ... ELSEIF` assignment | `COND #( ... )` and `SWITCH #( ... )` expressions |

Click :ui[Run (F9)]{type=button} to evaluate `SWITCH` and `COND` expressions alongside `cl_abap_context_info=>get_system_date( )`:

:::playground{title="Step 5: Clean-Core Expressions (SWITCH & COND)"}

```abap [zcl_clean_core.abap]
DATA status_code TYPE c LENGTH 1 VALUE 'A'.
FINAL(status_label) = SWITCH string( status_code
  WHEN 'O' THEN `Open`
  WHEN 'A' THEN `Accepted`
  WHEN 'X' THEN `Canceled`
  ELSE          `Unknown` ).

DATA fare TYPE p LENGTH 8 DECIMALS 2 VALUE '650.00'.
FINAL(tier) = COND string(
  WHEN fare >= '800.00' THEN `Premium`
  WHEN fare >= '400.00' THEN `Standard`
  ELSE                       `Saver` ).

FINAL(today) = cl_abap_context_info=>get_system_date( ).

out->write( |Date={ today DATE = ISO } \| Status={ status_label } \| Fare Tier={ tier }| ).
```

:::

To see the playground's Clean-Core Gatekeeper in action, temporarily add `WRITE status_label.` at the bottom and press :kbd[F9]. The Gatekeeper flags the classic statement as a Language Version 5 violation and displays a quick-fix replacement using `out->write( ... )`.

:ask[Why does ABAP Cloud disallow classic statements like WRITE and MOVE?]

---

### Complete the airline seat utilization challenge {time=3m}

Implement the static method `lcl_flight_kpi=>utilization_pct` so it computes a flight's seat load factor as a percentage with two decimal places:

- Keep the exact `PUBLIC SECTION` signature (`TYPES percent TYPE p LENGTH 8 DECIMALS 2.` and `CLASS-METHODS utilization_pct IMPORTING occupied TYPE i max_seats TYPE i RETURNING VALUE(result) TYPE percent.`).
- Guard against division by zero: when `max_seats <= 0`, return `0`.
- Otherwise, return `( occupied * 100 ) / max_seats`.

Complete the `TODO` inside the sandbox below and click :ui[Run (F9)]{type=button} to verify your output (`75.00%` for 150 of 200 seats, and `0.00%` when `max_seats = 0`):

:::playground{title="Step 6: Seat Utilization Challenge"}

```abap [zcl_flight_kpi_solution.abap]
CLASS lcl_flight_kpi DEFINITION.
  PUBLIC SECTION.
    TYPES percent TYPE p LENGTH 8 DECIMALS 2.

    CLASS-METHODS utilization_pct
      IMPORTING occupied      TYPE i
                max_seats     TYPE i
      RETURNING VALUE(result) TYPE percent.
ENDCLASS.

CLASS lcl_flight_kpi IMPLEMENTATION.
  METHOD utilization_pct.
    " TODO: Return 0 when max_seats <= 0, otherwise ( occupied * 100 ) / max_seats
    result = 0.
  ENDMETHOD.
ENDCLASS.

out->write( |150/200 = { lcl_flight_kpi=>utilization_pct( occupied = 150 max_seats = 200 ) }%| ).
out->write( |10/0    = { lcl_flight_kpi=>utilization_pct( occupied = 10  max_seats = 0 ) }%| ).
```

:::

When your output matches, copy your `lcl_flight_kpi` definition and implementation into the **Code Check** box below to verify it against the ABAP Unit tests.

:::hint
Check `IF max_seats <= 0.` first, assign `result = 0.`, and exit early with `RETURN.`. Then assign `result = ( occupied * 100 ) / max_seats.`. ABAP converts the result to `percent` (`p LENGTH 8 DECIMALS 2`) automatically.
:::

:::solution

```abap
CLASS lcl_flight_kpi DEFINITION.
  PUBLIC SECTION.
    TYPES percent TYPE p LENGTH 8 DECIMALS 2.

    CLASS-METHODS utilization_pct
      IMPORTING occupied      TYPE i
                max_seats     TYPE i
      RETURNING VALUE(result) TYPE percent.
ENDCLASS.

CLASS lcl_flight_kpi IMPLEMENTATION.
  METHOD utilization_pct.
    IF max_seats <= 0.
      result = 0.
      RETURN.
    ENDIF.
    result = ( occupied * 100 ) / max_seats.
  ENDMETHOD.
ENDCLASS.
```

:::

> [!TROUBLESHOOT] Division by zero runtime exception (`CX_SY_ZERODIVIDE`)
> Always validate `max_seats <= 0` before dividing by `max_seats`. The automated grader includes a test case with `max_seats = 0` that expects `0.00`.
