---
parser: v2
auto_validation: true
primary_tag: technology-platform>sap-business-ai-platform--abap-environment
tags:
  - tutorial>intermediate
  - technology-platform>sap-business-ai-platform--abap-environment
  - technology-platform>abap-platform
  - abap-development
  - tutorial>sql
time: 25
author_name: Thomas Jung
author_profile: https://github.com/jung-thomas
testedWith:
  "ABAP Release": "9.21 / 9.22 (2611 / 2702)"
  "ABAP Language Version": "5 (ABAP for Cloud Development)"
---

# Model and Query ABAP CDS View Entities, Associations, and Access Controls

<!-- description -->Author multi-file ABAP CDS View Entities with calculated fields, associations, parameters, parent-child compositions, and DCL access controls directly in the browser ABAP Playground.

## You will learn

- How to define a semantic **ABAP CDS View Entity (`DEFINE VIEW ENTITY`)** and inspect it with `F8` Data Preview
- How to compute derived fields with **`CASE`**, arithmetic expressions, and explicit **`CAST`** types
- How to link entities with **CDS associations** (`$projection`) and expose fields via on-demand path expressions
- How to build **aggregated and parameterized CDS View Entities** (`with parameters`, `group by`) and pass parameters from ABAP SQL
- How to model **parent-child compositions** (`composition [0..*] of` / `association to parent`) and enforce row-level security with **CDS Access Controls (`DEFINE ROLE`)**

## Prerequisites

- Basic familiarity with ABAP SQL (`SELECT FROM`, `FIELDS`, `WHERE`, `GROUP BY`)
- Any modern web browser with WebAssembly enabled

---

### Create a CDS View Entity and run `F8` Data Preview {time=4m}

In ABAP Cloud, **CDS View Entities** (`define view entity`) replace legacy DDIC CDS views (`@AbapCatalog.sqlViewName`). They expose clean CamelCase element aliases, semantic annotations, and strict syntax checking while remaining directly queryable from ABAP SQL and OData services.

1. Inspect the two tabs (`zi_carrier_flight.ddls.asddls` and `zcl_cds_step1.abap`), then click :ui[Data Preview (F8)]{type=button} to inspect the CDS view directly and :ui[Run (F9)]{type=button} to query it from ABAP SQL:

:::playground{title="Step 1: Basic CDS View Entity + ABAP SQL Consumer" entity="ZI_Carrier_Flight"}

```cds [zi_carrier_flight.ddls.asddls]
@AccessControl.authorizationCheck: #NOT_REQUIRED
@EndUserText.label: 'Flight Schedule Projection'
define view entity ZI_Carrier_Flight
  as select from /dmo/flight as Flight
{
  key Flight.carrier_id     as CarrierId,
  key Flight.connection_id  as ConnectionId,
  key Flight.flight_date    as FlightDate,
      Flight.price          as Price,
      Flight.currency_code  as CurrencyCode,
      Flight.seats_occupied as SeatsOccupied,
      Flight.seats_max      as SeatsMax
}
```

```abap [zcl_cds_step1.abap]
SELECT FROM ZI_Carrier_Flight
  FIELDS CarrierId, ConnectionId, FlightDate, Price, CurrencyCode
  WHERE CarrierId = 'LH'
  ORDER BY FlightDate ASCENDING
  INTO TABLE @FINAL(flights).

out->write( data = flights name = 'Lufthansa Flights via CDS' ).
```

:::

> [!RESULT]
> `F8` displays every row of `ZI_Carrier_Flight` with CamelCase column headers, while `F9` lists the four Lufthansa flights ordered by `FlightDate`.

---

### Compute derived columns with `CASE`, arithmetic, and `CAST` {time=4m}

CDS View Entities let you push calculations directly into the database view so every consumer sees consistent business logic. When a `CASE` expression returns string literals of differing lengths (such as `'HIGH'`, `'MEDIUM'`, and `'LOW'`), wrap the expression in **`cast( ... as abap.char( 8 ) )`** so the column width is large enough for the longest branch and never truncates `'MEDIUM'`.

1. Click :ui[Run (F9)]{type=button} (or :ui[Data Preview (F8)]{type=button}) to evaluate `SeatsAvailable` and `OccupancyTier`:

:::playground{title="Step 2: Calculated Fields, CASE & CAST" entity="ZI_Flight_Occupancy"}

```cds [zi_flight_occupancy.ddls.asddls]
@AccessControl.authorizationCheck: #NOT_REQUIRED
@EndUserText.label: 'Flight Occupancy Tiers'
define view entity ZI_Flight_Occupancy
  as select from /dmo/flight as Flight
{
  key Flight.carrier_id     as CarrierId,
  key Flight.connection_id  as ConnectionId,
  key Flight.flight_date    as FlightDate,
      Flight.seats_occupied as SeatsOccupied,
      Flight.seats_max      as SeatsMax,
      Flight.seats_max - Flight.seats_occupied as SeatsAvailable,
      cast(
        case
          when Flight.seats_occupied * 100 >= Flight.seats_max * 90 then 'HIGH'
          when Flight.seats_occupied * 100 >= Flight.seats_max * 70 then 'MEDIUM'
          else 'LOW'
        end as abap.char( 8 )
      )                     as OccupancyTier
}
```

```abap [zcl_cds_step2.abap]
SELECT FROM ZI_Flight_Occupancy
  FIELDS CarrierId, ConnectionId, SeatsOccupied, SeatsMax, SeatsAvailable, OccupancyTier
  ORDER BY SeatsAvailable ASCENDING
  INTO TABLE @FINAL(occupancy).

out->write( data = occupancy name = 'Flight Occupancy Tiers' ).
```

:::

> [!TIP]
> Multiplying both sides of the percentage comparison (`seats_occupied * 100 >= seats_max * 90`) avoids floating-point division and protects against integer truncation.

---

### Connect entities with CDS associations and path expressions {time=4m}

**CDS associations** declare reusable relationships between entities using `$projection.<Element>` in the `ON` condition. Unlike eager SQL joins, an association is lowered into a **`LEFT OUTER JOIN`** only when a path expression (such as `_Carrier.name` or `_Connection.airport_from_id`) is actually projected or queried.

1. Explore `zi_flight_details.ddls.asddls` and click :ui[Run (F9)]{type=button} to enrich `/dmo/flight` rows with airline names and departure/arrival airports:

:::playground{title="Step 3: Multi-Association CDS View Entity" entity="ZI_Flight_Details"}

```cds [zi_flight_details.ddls.asddls]
@AccessControl.authorizationCheck: #NOT_REQUIRED
@EndUserText.label: 'Enriched Flight with Associations'
define view entity ZI_Flight_Details
  as select from /dmo/flight as Flight
  association [0..1] to /dmo/carrier    as _Carrier
    on $projection.CarrierId = _Carrier.carrier_id
  association [0..1] to /dmo/connection as _Connection
    on  $projection.CarrierId    = _Connection.carrier_id
    and $projection.ConnectionId = _Connection.connection_id
{
  key Flight.carrier_id           as CarrierId,
  key Flight.connection_id        as ConnectionId,
  key Flight.flight_date          as FlightDate,
      _Carrier.name               as CarrierName,
      _Connection.airport_from_id as AirportFrom,
      _Connection.airport_to_id   as AirportTo,
      Flight.price                as Price,
      Flight.currency_code        as CurrencyCode,
      _Carrier,
      _Connection
}
```

```abap [zcl_cds_step3.abap]
SELECT FROM ZI_Flight_Details
  FIELDS CarrierId, CarrierName, AirportFrom, AirportTo, Price, CurrencyCode
  WHERE CurrencyCode = 'EUR'
  ORDER BY Price DESCENDING
  INTO TABLE @FINAL(details)
  UP TO 5 ROWS.

out->write( data = details name = 'Enriched EUR Flights' ).
```

:::

> [!RESULT]
> The output joins `/dmo/carrier` and `/dmo/connection` automatically, showing routes such as `SQ` (`Singapore Airlines`, `FRA` to `SIN`, `1150.00 EUR`) and `JL` (`Japan Airlines`, `FRA` to `NRT`, `1120.00 EUR`).

---

### Aggregate data with `GROUP BY` and parameterized CDS views {time=5m}

When an analytical view requires a mandatory filter (such as reporting currency or key date), declare **`with parameters`** on the view entity and reference them via **`$parameters.<name>`**. Combine this with **`count( * )`**, **`sum( ... )`**, and **`group by`** to publish reusable database-level KPI views.

1. Click :ui[Run (F9)]{type=button} to invoke `ZI_Agency_Revenue( p_currency = 'EUR' )` from ABAP SQL:

:::playground{title="Step 4: Parameterized & Aggregated CDS View Entity" entity="ZI_Agency_Revenue"}

```cds [zi_agency_revenue.ddls.asddls]
@AccessControl.authorizationCheck: #NOT_REQUIRED
@EndUserText.label: 'Agency Revenue by Currency'
define view entity ZI_Agency_Revenue
  with parameters
    p_currency : abap.cuky( 5 )
  as select from /dmo/travel as Travel
{
  key Travel.agency_id          as AgencyId,
  key Travel.overall_status     as OverallStatus,
      count( * )                as TravelCount,
      sum( Travel.total_price ) as TotalRevenue
}
where Travel.currency_code = $parameters.p_currency
group by Travel.agency_id, Travel.overall_status
```

```abap [zcl_param_cds.abap]
SELECT FROM ZI_Agency_Revenue( p_currency = 'EUR' )
  FIELDS AgencyId, OverallStatus, TravelCount, TotalRevenue
  ORDER BY TotalRevenue DESCENDING
  INTO TABLE @FINAL(revenue_rows).

out->write( data = revenue_rows name = 'EUR Agency Revenue' ).
```

:::

> [!RESULT]
> The query groups EUR travels by `AgencyId` and `OverallStatus`, printing four summary rows led by agency `070004` (`2360.00`).

Try changing `p_currency = 'EUR'` to `p_currency = 'USD'` in `zcl_param_cds.abap` and pressing :kbd[F9] to re-aggregate on USD travels.

---

### Model parent-child compositions and CDS Access Control (DCL) {time=4m}

In RAP and Clean-Core domain modeling, two features turn plain CDS views into enterprise-ready business models:

- **Compositions (`composition [0..*] of` + `association to parent`)** express strict parent-child ownership (such as `ZI_Travel_Secured` owning `ZI_Booking_Child`).
- **CDS Access Control (`.dcls.asdcls`)** enforces row-level authorization automatically whenever `@AccessControl.authorizationCheck: #CHECK` is set on the view entity.

1. Inspect all four tabs below (root view, child view, DCL role, and ABAP consumer) and click :ui[Run (F9)]{type=button} to see only rows satisfying the DCL rule (`OverallStatus = 'A' or OverallStatus = 'O'`):

:::playground{title="Step 5: Composition Hierarchy & CDS Access Control (DCL)" entity="ZI_Travel_Secured"}

```cds [zi_travel_secured.ddls.asddls]
@AccessControl.authorizationCheck: #CHECK
@EndUserText.label: 'Secured Travel Root with Bookings'
define root view entity ZI_Travel_Secured
  as select from /dmo/travel as Travel
  composition [0..*] of ZI_Booking_Child as _Booking
{
  key Travel.travel_id      as TravelId,
      Travel.agency_id      as AgencyId,
      Travel.customer_id    as CustomerId,
      Travel.total_price    as TotalPrice,
      Travel.currency_code  as CurrencyCode,
      Travel.overall_status as OverallStatus,
      _Booking
}
```

```cds [zi_booking_child.ddls.asddls]
@AccessControl.authorizationCheck: #NOT_REQUIRED
@EndUserText.label: 'Travel Booking Child'
define view entity ZI_Booking_Child
  as select from /dmo/booking as Booking
  association to parent ZI_Travel_Secured as _Travel
    on $projection.TravelId = _Travel.TravelId
{
  key Booking.travel_id     as TravelId,
  key Booking.booking_id    as BookingId,
      Booking.carrier_id    as CarrierId,
      Booking.flight_price  as FlightPrice,
      Booking.currency_code as CurrencyCode,
      _Travel
}
```

```dcls [zi_travel_secured.dcls.asdcls]
@EndUserText.label: 'Restrict Travel to Accepted or Open Rows'
@MappingRole: true
define role ZI_Travel_Secured {
  grant select on ZI_Travel_Secured
    where OverallStatus = 'A' or OverallStatus = 'O';
}
```

```abap [zcl_cds_dcl_reader.abap]
SELECT FROM ZI_Travel_Secured
  FIELDS TravelId, AgencyId, TotalPrice, CurrencyCode, OverallStatus
  ORDER BY TravelId ASCENDING
  INTO TABLE @FINAL(visible_travels).

out->write( data = visible_travels name = 'DCL-Filtered Travels (Status A or O)' ).
```

:::

:ask[What is the difference between a CDS association and a CDS composition?]

---

### Complete the currency flight KPI query challenge {time=4m}

Apply the same database pushdown aggregation pattern in an ABAP Cloud helper class `lcl_route_analytics`:

- Keep the exact `PUBLIC SECTION` types (`currency_code`, `route_kpi`, `route_kpis`) and method signature `CLASS-METHODS summarize_by_currency IMPORTING currency TYPE currency_code RETURNING VALUE(result) TYPE route_kpis.`.
- Query `/dmo/flight` filtering by `WHERE currency_code = @currency`.
- Aggregate `COUNT( * ) AS flight_count` and `SUM( seats_occupied ) AS seats_occupied` grouped by `carrier_id`, ordered by `seats_occupied DESCENDING`, `INTO TABLE @result`.

Complete the `TODO` in the sandbox and click :ui[Run (F9)]{type=button} to verify that `LH` ranks first for `'EUR'`:

:::playground{title="Step 6: Flight KPI Pushdown Challenge"}

```abap [zcl_route_analytics.abap]
CLASS lcl_route_analytics DEFINITION FINAL.
  PUBLIC SECTION.
    TYPES currency_code TYPE c LENGTH 5.
    TYPES: BEGIN OF route_kpi,
             carrier_id     TYPE c LENGTH 3,
             flight_count   TYPE i,
             seats_occupied TYPE i,
           END OF route_kpi.
    TYPES route_kpis TYPE STANDARD TABLE OF route_kpi WITH EMPTY KEY.

    CLASS-METHODS summarize_by_currency
      IMPORTING currency      TYPE currency_code
      RETURNING VALUE(result) TYPE route_kpis.
ENDCLASS.

CLASS lcl_route_analytics IMPLEMENTATION.
  METHOD summarize_by_currency.
    " TODO: SELECT FROM /dmo/flight grouped by carrier_id for @currency,
    " ordered by seats_occupied DESCENDING into @result
    CLEAR result.
  ENDMETHOD.
ENDCLASS.

out->write( data = lcl_route_analytics=>summarize_by_currency( 'EUR' ) name = 'EUR Flight KPIs' ).
```

:::

Copy your finished `lcl_route_analytics` class into the **Code Check** box below to run the ABAP Unit verification.

:::hint
Select `carrier_id`, `COUNT( * ) AS flight_count`, and `SUM( seats_occupied ) AS seats_occupied` from `/dmo/flight`, filter with `WHERE currency_code = @currency`, group with `GROUP BY carrier_id`, and sort with `ORDER BY seats_occupied DESCENDING`.
:::

:::solution

```abap
CLASS lcl_route_analytics DEFINITION FINAL.
  PUBLIC SECTION.
    TYPES currency_code TYPE c LENGTH 5.
    TYPES: BEGIN OF route_kpi,
             carrier_id     TYPE c LENGTH 3,
             flight_count   TYPE i,
             seats_occupied TYPE i,
           END OF route_kpi.
    TYPES route_kpis TYPE STANDARD TABLE OF route_kpi WITH EMPTY KEY.

    CLASS-METHODS summarize_by_currency
      IMPORTING currency      TYPE currency_code
      RETURNING VALUE(result) TYPE route_kpis.
ENDCLASS.

CLASS lcl_route_analytics IMPLEMENTATION.
  METHOD summarize_by_currency.
    SELECT FROM /dmo/flight
      FIELDS carrier_id,
             COUNT( * ) AS flight_count,
             SUM( seats_occupied ) AS seats_occupied
      WHERE currency_code = @currency
      GROUP BY carrier_id
      ORDER BY seats_occupied DESCENDING
      INTO TABLE @result.
  ENDMETHOD.
ENDCLASS.
```

:::

> [!TROUBLESHOOT] Empty result when passing `'EUR'`
> Make sure the `currency` importing parameter keeps `TYPE currency_code` (`c LENGTH 5`) rather than generic `TYPE c`, which truncates literals to 1 character.
