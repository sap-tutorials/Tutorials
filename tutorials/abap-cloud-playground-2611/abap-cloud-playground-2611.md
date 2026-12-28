---
parser: v2
auto_validation: true
primary_tag: technology-platform>sap-business-ai-platform--abap-environment
tags:
  - tutorial>beginner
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

# Explore Modern ABAP Cloud, ABAP SQL, RAP, and 2611/2702 Syntax in Your Browser
<!-- description -->Run modern ABAP Cloud, ABAP CDS View Entities, Analytical ABAP SQL, Managed RAP, and next-generation ABAP 2611/2702 syntax directly in your browser using WebAssembly — with zero backend or trial system setup.

## You will learn
- How to run zero-boilerplate ABAP Cloud Scratchpad code, **ABAP 2611 Typed Literals**, and **ABAP 2702 Native Boolean (`TYPE b`) Value Expressions** in the browser
- How to write analytical ABAP SQL queries using Common Table Expressions (`WITH +cte`), Window Functions (`OVER( PARTITION BY ... )`), `CURRENCY_CONVERSION`, and `RANGE OF` selection tables over `/DMO/` Flight Reference data
- How to define an executable ABAP CDS View Entity with associations and inspect live results with `F8` Data Preview
- How to build generic APIs with **Polymorphic Structures (`TYPE ANY STRUCTURE CONTAINING`)**, type-safe linked lists & circular structure references, `DELETE DUPLICATES`, `CL_CSV_WRITER`, and CamelCase `CALL TRANSFORMATION id`
- How to inspect transactional change operations in Managed RAP using **`READ ENTITIES ... WITH CHANGES`** (`TYPE TABLE FOR READ CHANGES`, `%chg`, `if_abap_behv=>cop`)

## Prerequisites
- Any modern desktop or mobile web browser with WebAssembly enabled (no SAP BTP trial account or ADT installation required)

---

### Write ABAP 2611 typed literals and first-class Boolean expressions {time=4m}

In **SAP Business AI Platform, ABAP environment 2611 / 2702**, standard untyped literals gain **Typed Literals** (such as ``string`...` ``, ``d`20271231` ``, ``t`1253` ``, ``p`19.95` ``, and ``b`true` ``), alongside the native Boolean datatype **`TYPE b`** and **first-class Boolean Value Expressions** in all expression positions — without wrapping conditions in `xsdbool( )`.

1. Review the Scratchpad snippet below and click :ui[Run (F9)]{type=button} (or press :kbd[F9] inside the editor) to compile and execute it in client-side WebAssembly:

:::playground{title="Step 1 — Typed Literals & Native Boolean Expressions"}
```abap [step1_literals.abap]
" ABAP 2611 Typed Literals carry exact static ABAP types
FINAL(lv_banner)    = string`Welcome to ABAP Cloud 2611 / 2702!`.
FINAL(lv_departure) = d`20271231`.
FINAL(lv_boarding)  = t`1253`.
FINAL(lv_base_fare) = p`849.50`.

" ABAP 2702 Native Boolean `TYPE b` + Boolean Value Expressions without xsdbool( )
DATA  lv_active       TYPE b VALUE true.
FINAL(lv_is_longhaul) = lv_active AND lv_base_fare >= p`500.00`.

out->write( |{ lv_banner }| ).
out->write( |Date={ lv_departure } Time={ lv_boarding } LongHaul={ lv_is_longhaul }| ).
```
:::

2. Try changing `lv_base_fare` to ``p`320.00` ``, press :kbd[Shift+F1] (:ui[Pretty Printer]{type=button}), and press :kbd[F9] again to watch `LongHaul` update immediately.

> [!RESULT]
> The inline ADT Console prints `Welcome to ABAP Cloud 2611 / 2702!` followed by `Date=20271231 Time=125300 LongHaul=X`.

---

### Run analytical ABAP SQL with CTEs and window functions {time=5m}

The WebAssembly runtime includes a pre-seeded `/DMO/` Flight Reference database (`/DMO/CARRIER`, `/DMO/CONNECTION`, `/DMO/FLIGHT`, `/DMO/TRAVEL`, `/DMO/BOOKING`, `/DMO/CUSTOMER`, `/DMO/AGENCY`). You can combine `RANGE OF` selection tables, `WITH +cte` Common Table Expressions, `CURRENCY_CONVERSION`, and `OVER( PARTITION BY ... )` window functions in a single ABAP SQL query.

1. Click :ui[Run (F9)]{type=button} to rank flights within each airline after converting fares to `EUR`, or click :ui[Data Preview (F8)]{type=button} to inspect the underlying `/DMO/FLIGHT` table:

:::playground{title="Step 2 — CTE + Window Functions + Currency Conversion" entity="/DMO/FLIGHT"}
```abap [zcl_sql_analytics.abap]
DATA lr_carriers TYPE RANGE OF /dmo/carrier_id.
lr_carriers = VALUE #(
  ( sign = 'I' option = 'EQ' low = 'LH' )
  ( sign = 'I' option = 'EQ' low = 'SQ' )
  ( sign = 'I' option = 'EQ' low = 'UA' )
).

WITH +eur_flights AS (
  SELECT FROM /dmo/flight
    FIELDS carrier_id,
           connection_id,
           flight_date,
           CURRENCY_CONVERSION(
             amount             = price,
             source_currency    = currency_code,
             target_currency    = 'EUR',
             exchange_rate_date = flight_date ) AS price_eur
    WHERE carrier_id IN @lr_carriers
)
SELECT FROM +eur_flights
  FIELDS carrier_id,
         connection_id,
         price_eur,
         ROW_NUMBER( ) OVER( PARTITION BY carrier_id ORDER BY price_eur DESCENDING ) AS rank_in_carrier,
         SUM( price_eur ) OVER( PARTITION BY carrier_id ) AS carrier_total_eur
  ORDER BY carrier_id ASCENDING, rank_in_carrier ASCENDING
  INTO TABLE @FINAL(lt_ranked).

out->write( data = lt_ranked name = 'Ranked Airline Fares in EUR' ).
```
:::

2. Click :ui[Open in Full IDE ↗]{type=button} if you want to inspect every `/dmo/*` dictionary table side by side in the standalone SAP Fiori Horizon Web IDE (`/abap-playground/`).

---

### Model a multi-file ABAP CDS View Entity with associations {time=4m}

In ABAP Cloud, domain data models are expressed as **ABAP CDS View Entities (`DEFINE VIEW ENTITY`)**. When an ABAP SQL query or `F8` Data Preview traverses a CDS association such as `_Customer.last_name`, the relational engine automatically lowers the path expression into an on-demand `LEFT OUTER JOIN`.

1. Switch between the `zi_accepted_travel.ddls.asddls` and `zcl_cds_reader.abap` tabs below, then click :ui[Data Preview (F8)]{type=button} and :ui[Run (F9)]{type=button}:

:::playground{title="Step 3 — Multi-File CDS View Entity + ABAP SQL" entity="ZI_Accepted_Travel"}
```cds [zi_accepted_travel.ddls.asddls]
@AccessControl.authorizationCheck: #NOT_REQUIRED
@EndUserText.label: 'Accepted Travels with Customer'
define view entity ZI_Accepted_Travel
  as select from /dmo/travel as Travel
  association [0..1] to /dmo/customer as _Customer
    on $projection.CustomerId = _Customer.customer_id
{
  key Travel.travel_id     as TravelId,
      Travel.customer_id   as CustomerId,
      _Customer.last_name  as CustomerLastName,
      Travel.total_price   as TotalPrice,
      Travel.currency_code as CurrencyCode
}
where Travel.overall_status = 'A'
```

```abap [zcl_cds_reader.abap]
SELECT FROM ZI_Accepted_Travel
  FIELDS TravelId, CustomerLastName, TotalPrice, CurrencyCode
  WHERE CurrencyCode = c`EUR`
  ORDER BY TotalPrice DESCENDING
  INTO TABLE @FINAL(lt_accepted).

out->write( data = lt_accepted name = 'Accepted EUR Travels' ).
```
:::

> [!TIP]
> Try removing `WHERE CurrencyCode = c`EUR`` in `zcl_cds_reader.abap` and re-running with :kbd[F9] to include `USD` travels as well.

---

### Use polymorphic structures, recursive references, CSV, and CamelCase JSON {time=5m}

Next-generation ABAP Cloud introduces four major productivity upgrades for clean-core framework and integration code:
- **Polymorphic Structures (`TYPE ANY STRUCTURE CONTAINING`)**: Pass any structure containing the required components (regardless of component order!) while keeping all extra fields intact.
- **Recursive & Circular Structure References**: Build type-safe linked lists and graphs (`next TYPE REF TO ty_node`) without untyped `REF TO data`.
- **`DELETE DUPLICATES FROM itab`**: Deduplicate an internal table in a single pass without sorting first.
- **`CL_CSV_WRITER` & `CALL TRANSFORMATION id OPTIONS name_handling = 'lower_camel_case'`**: Fast kernel RFC 4180 CSV generation and built-in CamelCase JSON serialization.

1. Click :ui[Run (F9)]{type=button} to execute all four features together:

:::playground{title="Step 4 — Polymorphic Structures, Linked Lists, CSV & CamelCase JSON"}
```abap [zcl_2611_features.clas.abap]
CLASS zcl_2611_features DEFINITION PUBLIC FINAL CREATE PUBLIC.
  PUBLIC SECTION.
    INTERFACES if_oo_adt_classrun.

    TYPES ty_taxable TYPE ANY STRUCTURE CONTAINING
      net_amount TYPE i
      tax_amount TYPE i.

    CLASS-METHODS calc_gross
      IMPORTING is_doc TYPE ty_taxable
      RETURNING VALUE(rv_gross) TYPE i.
ENDCLASS.

CLASS zcl_2611_features IMPLEMENTATION.
  METHOD calc_gross.
    rv_gross = is_doc-net_amount + is_doc-tax_amount.
  ENDMETHOD.

  METHOD if_oo_adt_classrun~main.
    " 1. Polymorphic structure (components in reversed order + extra fields!)
    TYPES: BEGIN OF ty_invoice,
             invoice_no TYPE string,
             tax_amount TYPE i,
             currency   TYPE c LENGTH 3,
             net_amount TYPE i,
           END OF ty_invoice.

    FINAL(ls_inv) = VALUE ty_invoice(
      invoice_no = string`INV-2027-001`
      net_amount = 1000
      tax_amount = 190
      currency   = c`EUR` ).

    out->write( |Gross={ calc_gross( ls_inv ) } Compatible={ ls_inv IS COMPATIBLE WITH ty_taxable }| ).

    " 2. Self-recursive structure reference (linked list)
    TYPES: BEGIN OF ty_node,
             step TYPE i,
             next TYPE REF TO ty_node,
           END OF ty_node.

    FINAL(lr_head) = NEW ty_node( step = 1 next = NEW ty_node( step = 2 next = NEW ty_node( step = 3 ) ) ).
    out->write( |Chain: { lr_head->step } -> { lr_head->next->step } -> { lr_head->next->next->step }| ).

    " 3. Unsorted DELETE DUPLICATES + CL_CSV_WRITER
    TYPES: BEGIN OF ty_hub,
             carrid TYPE c LENGTH 3,
             hub    TYPE string,
           END OF ty_hub.
    DATA lt_hubs TYPE STANDARD TABLE OF ty_hub WITH KEY carrid.
    lt_hubs = VALUE #(
      ( carrid = 'SQ' hub = `Singapore, Changi` )
      ( carrid = 'LH' hub = `Frankfurt "Main"` )
      ( carrid = 'SQ' hub = `Duplicate Entry` )
    ).
    DELETE DUPLICATES FROM lt_hubs COMPARING carrid.

    FINAL(lo_csv) = cl_csv_writer=>new( separator = ',' header = abap_true ).
    lo_csv->write_table( lt_hubs ).
    out->write( data = lo_csv->get_csv( ) name = 'RFC 4180 CSV Output' ).

    " 4. CamelCase CALL TRANSFORMATION id
    DATA lv_json TYPE string.
    CALL TRANSFORMATION id
      OPTIONS name_handling = `lower_camel_case`
      SOURCE invoice_payload = ls_inv
      RESULT JSON lv_json.
    out->write( data = lv_json name = 'CamelCase JSON' ).
  ENDMETHOD.
ENDCLASS.
```
:::

---

### Inspect RAP transactional changes with `READ ENTITIES ... WITH CHANGES` {time=4m}

In Managed RAP Business Objects, the **`WITH CHANGES`** addition on `READ ENTITIES ... IN LOCAL MODE` returns a `TYPE TABLE FOR READ CHANGES` table containing:
- **`%chg`**: The accumulated change operation in the current RAP LUW (`if_abap_behv=>cop-create`, `cop-update`, `cop-delete`, `cop-recreate`, or initial for unmodified instances).
- **`%control`**: Flags (`'01'`) indicating which fields were modified.
- **Deleted instances** appear directly in `RESULT` (with `%tky` and `%chg = 'D'`) rather than `FAILED`.

1. Click :ui[Run (F9)]{type=button} to execute a create, an update, and a delete in one RAP transaction and inspect `lt_changes`:

:::playground{title="Step 5 — Managed RAP + READ ENTITIES WITH CHANGES" entity="ZI_RAP_Travel"}
```cds [zi_rap_travel.ddls.asddls]
@AccessControl.authorizationCheck: #NOT_REQUIRED
define root view entity ZI_RAP_Travel
  as select from /dmo/travel
{
  key travel_id      as TravelId,
      agency_id      as AgencyId,
      customer_id    as CustomerId,
      begin_date     as BeginDate,
      end_date       as EndDate,
      total_price    as TotalPrice,
      currency_code  as CurrencyCode,
      description    as Description,
      overall_status as OverallStatus
}
```

```bdef [zi_rap_travel.bdef.asbdef]
managed implementation in class zbp_i_rap_travel unique;
strict ( 2 );

define behavior for ZI_RAP_Travel alias Travel
persistent table /dmo/travel
lock master
authorization master ( instance )
{
  create;
  update;
  delete;
  field ( readonly, numbering : managed ) TravelId;
  determination setInitialStatus on modify { create; }
  mapping for /dmo/travel
  {
    TravelId      = travel_id;
    AgencyId      = agency_id;
    CustomerId    = customer_id;
    BeginDate     = begin_date;
    EndDate       = end_date;
    TotalPrice    = total_price;
    CurrencyCode  = currency_code;
    Description   = description;
    OverallStatus = overall_status;
  }
}
```

```abap [zbp_i_rap_travel.clas.abap]
CLASS lhc_travel DEFINITION INHERITING FROM cl_abap_behavior_handler.
  PRIVATE SECTION.
    METHODS setInitialStatus FOR DETERMINE ON MODIFY
      IMPORTING keys FOR Travel~setInitialStatus.
ENDCLASS.

CLASS lhc_travel IMPLEMENTATION.
  METHOD setInitialStatus.
    MODIFY ENTITIES OF ZI_RAP_Travel IN LOCAL MODE
      ENTITY Travel
      UPDATE FIELDS ( OverallStatus )
      WITH VALUE #( FOR k IN keys ( %tky = k-%tky OverallStatus = 'O' ) ).
  ENDMETHOD.
ENDCLASS.
```

```abap [zcl_rap_changes_demo.abap]
MODIFY ENTITIES OF ZI_RAP_Travel
  ENTITY Travel
  CREATE FIELDS ( AgencyId CustomerId BeginDate EndDate TotalPrice CurrencyCode Description )
    WITH VALUE #( ( %cid = 'NEW1' AgencyId = '070001' CustomerId = '000001' BeginDate = '20270901' EndDate = '20270908' TotalPrice = '1250.00' CurrencyCode = 'EUR' Description = `TechEd Demo` ) )
  UPDATE FIELDS ( Description )
    WITH VALUE #( ( TravelId = '00000002' Description = `Updated Itinerary` ) )
  DELETE FROM VALUE #( ( TravelId = '00000005' ) )
  MAPPED FINAL(ls_mapped).

FINAL(lv_new_id) = ls_mapped-travel[ 1 ]-TravelId.
DATA lt_changes TYPE TABLE FOR READ CHANGES ZI_RAP_Travel.

READ ENTITIES OF ZI_RAP_Travel IN LOCAL MODE
  ENTITY Travel
  WITH CHANGES
  ALL FIELDS WITH VALUE #(
    ( TravelId = lv_new_id )
    ( TravelId = '00000002' )
    ( TravelId = '00000005' )
  )
  RESULT lt_changes.

LOOP AT lt_changes INTO FINAL(ls_chg).
  out->write( |Travel={ ls_chg-TravelId } %chg={ ls_chg-%chg } DescCtrl={ ls_chg-%control-Description }| ).
ENDLOOP.
```
:::

---

### Complete the polymorphic fare calculator challenge {time=3m}

Put your ABAP Cloud 2611/2702 skills to the test! Implement a local class `lcl_fare_calc` that uses a **Polymorphic Structure** (`TYPE ANY STRUCTURE CONTAINING`) so any flight or booking structure containing `base_fare` and `surcharge` can be priced cleanly.

1. Use the sandbox below to test your implementation of `lcl_fare_calc=>total_with_tax`:
   - Define `TYPES ty_money TYPE p LENGTH 8 DECIMALS 2.` and `TYPES ty_fare_input TYPE ANY STRUCTURE CONTAINING base_fare TYPE ty_money surcharge TYPE ty_money.` in the `PUBLIC SECTION` of `lcl_fare_calc`.
   - Define `CLASS-METHODS total_with_tax IMPORTING is_fare TYPE ty_fare_input RETURNING VALUE(rv_total) TYPE ty_money.`
   - Compute `( is_fare-base_fare + is_fare-surcharge ) * p`1.19`` so commercial rounding to 2 decimal places applies automatically.

:::playground{title="Step 6 — Sandbox for Your Solution"}
```abap [zcl_solution.abap]
CLASS lcl_fare_calc DEFINITION.
  PUBLIC SECTION.
    TYPES ty_money TYPE p LENGTH 8 DECIMALS 2.
    TYPES ty_fare_input TYPE ANY STRUCTURE CONTAINING
      base_fare TYPE ty_money
      surcharge TYPE ty_money.

    CLASS-METHODS total_with_tax
      IMPORTING is_fare TYPE ty_fare_input
      RETURNING VALUE(rv_total) TYPE ty_money.
ENDCLASS.

CLASS lcl_fare_calc IMPLEMENTATION.
  METHOD total_with_tax.
    " Compute ( base_fare + surcharge ) * 1.19
    rv_total = ( is_fare-base_fare + is_fare-surcharge ) * p`1.19`.
  ENDMETHOD.
ENDCLASS.

TYPES: BEGIN OF ty_sample_booking,
         carrid    TYPE c LENGTH 3,
         surcharge TYPE lcl_fare_calc=>ty_money,
         base_fare TYPE lcl_fare_calc=>ty_money,
       END OF ty_sample_booking.

FINAL(ls_sample) = VALUE ty_sample_booking( carrid = 'LH' base_fare = p`100.00` surcharge = p`20.00` ).
out->write( |Total with 19% VAT: { lcl_fare_calc=>total_with_tax( ls_sample ) }| ).
```
:::

2. Paste your `lcl_fare_calc` `CLASS ... DEFINITION` and `CLASS ... IMPLEMENTATION` into the **Code Check** box below to run the automated ABAP Unit verification suite!

> [!HINT]
> Make sure your code uses clean ABAP Cloud syntax (no classic `WRITE` or `MOVE` statements) and multiplies `( is_fare-base_fare + is_fare-surcharge )` by ``p`1.19` `` (or `'1.19'`).

> [!TROUBLESHOOT] Classic `WRITE` statement rejected by Gatekeeper
> In ABAP Cloud (`abap_for_cloud_development`), classic list output (`WRITE lv_x.`) is forbidden. Always use `out->write( ... )` via `if_oo_adt_classrun`, or return the result from your method parameter `rv_total`.
