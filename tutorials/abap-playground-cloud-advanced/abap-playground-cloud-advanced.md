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
  - tutorial>sql
time: 30
author_name: Thomas Jung
author_profile: https://github.com/jung-thomas
testedWith:
  "ABAP Release": "9.21 / 9.22 (2611 / 2702)"
  "ABAP Language Version": "5 (ABAP for Cloud Development)"
---

# Build Managed RAP Business Objects and OData V4 Services in ABAP Cloud

<!-- description -->Build complete Managed RAP Business Objects in your browser with strict(2) Behavior Definitions, determinations, validations, instance actions, parent-child compositions, EML, DCL access controls, and OData V4 Service Definitions.

## You will learn

- How to define a **Managed RAP Root View Entity** and **`strict ( 2 )` Behavior Definition** with managed numbering and table field mapping
- How to implement **`ON MODIFY` determinations** and **`ON SAVE` validations** inside an ABAP Behavior Pool (`CL_ABAP_BEHAVIOR_HANDLER`)
- How to declare and invoke transactional **instance actions** (`acceptTravel`, `rejectTravel`) via Entity Manipulation Language (**EML**)
- How to model **parent-child RAP compositions** (`Travel -> Booking`) and execute **`CREATE BY \_Booking`**
- How to expose a RAP Business Object through a **CDS Service Definition (`SRVD`)** and **Access Control (`DCL`)** for OData V4 consumption

## Prerequisites

- Familiarity with ABAP CDS View Entities, ABAP OO, and modern ABAP Cloud expressions
- Any modern web browser with WebAssembly enabled

---

### Define a Managed RAP Root View Entity and `strict ( 2 )` Behavior Definition {time=5m}

The **ABAP RESTful Application Programming Model (RAP)** separates data modeling (**CDS Root View Entity**), transactional contract (**Behavior Definition / BDEF**), and custom business logic (**Behavior Pool**). With **`managed`** and **`strict ( 2 )`**, the RAP runtime handles standard CRUD persistence, managed key numbering (`numbering : managed`), and transactional buffering automatically.

1. Explore the three tabs below (`zi_rap_basic.ddls.asddls`, `zi_rap_basic.bdef.asbdef`, and `zcl_rap_crud.abap`) and click :ui[Run (F9)]{type=button} to create a new travel instance via EML, read it from the buffer, and persist it with `COMMIT ENTITIES`:

:::playground{title="Step 1: Managed RAP BO + EML CREATE & COMMIT" entity="ZI_RAP_Basic"}

```cds [zi_rap_basic.ddls.asddls]
@AccessControl.authorizationCheck: #NOT_REQUIRED
@EndUserText.label: 'Managed RAP Travel Root'
define root view entity ZI_RAP_Basic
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

```bdef [zi_rap_basic.bdef.asbdef]
managed;
strict ( 2 );

define behavior for ZI_RAP_Basic alias Travel
persistent table /dmo/travel
lock master
authorization master ( global )
{
  create;
  update;
  delete;
  field ( readonly, numbering : managed ) TravelId;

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

```abap [zcl_rap_crud.abap]
MODIFY ENTITIES OF ZI_RAP_Basic
  ENTITY Travel
  CREATE FIELDS ( AgencyId CustomerId BeginDate EndDate TotalPrice CurrencyCode Description OverallStatus )
  WITH VALUE #( (
    %cid          = 'TRIP1'
    AgencyId      = '070001'
    CustomerId    = '000001'
    BeginDate     = '20270810'
    EndDate       = '20270815'
    TotalPrice    = '1320.00'
    CurrencyCode  = 'EUR'
    Description   = `Managed RAP Quickstart`
    OverallStatus = 'O'
  ) )
  MAPPED FINAL(mapped_rows).

FINAL(new_id) = mapped_rows-travel[ 1 ]-TravelId.

COMMIT ENTITIES RESPONSE OF ZI_RAP_Basic FAILED FINAL(commit_failed).

SELECT FROM /dmo/travel
  FIELDS travel_id, description, total_price, overall_status
  WHERE travel_id = @new_id
  INTO TABLE @FINAL(persisted).

out->write( |Committed TravelId={ new_id } \| Failed={ lines( commit_failed-travel ) }| ).
out->write( data = persisted name = 'Persisted in /DMO/TRAVEL' ).
```

:::

> [!RESULT]
> RAP assigns the next managed `TravelId`, persists the row into `/DMO/TRAVEL` during `COMMIT ENTITIES`, and displays it in the console.

Keep one production detail in mind when moving this pattern to a full SAP BTP ABAP Environment tenant:

> [!NOTE]
> For simplicity, the browser playground allows `numbering : managed` on `/dmo/travel-travel_id` (`NUMC(8)`). On a full SAP BTP ABAP Environment system, `numbering : managed` applies to `RAW(16)` UUID keys; numeric keys use `early numbering` with a `FOR NUMBERING` handler or `late numbering`.

---

### Implement determinations and validations in the Behavior Pool {time=5m}

To enforce business rules inside a Managed RAP BO, declare **`determination`** and **`validation`** clauses in the BDEF and implement their handler methods inside a local handler class inheriting from **`CL_ABAP_BEHAVIOR_HANDLER`**:

- **`determination setInitialStatus on modify { create; }`** automatically sets `OverallStatus = 'O'` during `CREATE` using `IN LOCAL MODE`.
- **`validation validateDates on save { create; update; field BeginDate, EndDate; }`** runs during `COMMIT ENTITIES`, appending failing keys to `failed-travel` and user messages (`new_message_with_text( )`) to `reported-travel` when `EndDate < BeginDate`.

1. Click :ui[Run (F9)]{type=button} to test both the automatic status determination and the save-sequence date validation:

:::playground{title="Step 2: Determinations, Validations & Instance Actions" entity="ZI_Adv_Travel"}

```cds [zi_adv_travel.ddls.asddls]
@AccessControl.authorizationCheck: #NOT_REQUIRED
define root view entity ZI_Adv_Travel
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

```bdef [zi_adv_travel.bdef.asbdef]
managed implementation in class zbp_i_adv_travel unique;
strict ( 2 );

define behavior for ZI_Adv_Travel alias Travel
persistent table /dmo/travel
lock master
authorization master ( global )
{
  create;
  update;
  delete;
  field ( readonly, numbering : managed ) TravelId;

  determination setInitialStatus on modify { create; }
  validation validateDates on save { create; update; field BeginDate, EndDate; }
  action acceptTravel result [1] $self;
  action rejectTravel result [1] $self;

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

```abap [zbp_i_adv_travel.clas.abap]
CLASS lhc_travel DEFINITION INHERITING FROM cl_abap_behavior_handler.
  PRIVATE SECTION.
    METHODS setInitialStatus FOR DETERMINE ON MODIFY
      IMPORTING keys FOR Travel~setInitialStatus.
    METHODS validateDates FOR VALIDATE ON SAVE
      IMPORTING keys FOR Travel~validateDates.
    METHODS acceptTravel FOR MODIFY
      IMPORTING keys FOR ACTION Travel~acceptTravel RESULT result.
    METHODS rejectTravel FOR MODIFY
      IMPORTING keys FOR ACTION Travel~rejectTravel RESULT result.
ENDCLASS.

CLASS lhc_travel IMPLEMENTATION.
  METHOD setInitialStatus.
    MODIFY ENTITIES OF ZI_Adv_Travel IN LOCAL MODE
      ENTITY Travel
      UPDATE FIELDS ( OverallStatus )
      WITH VALUE #( FOR key IN keys ( %tky = key-%tky OverallStatus = 'O' ) ).
  ENDMETHOD.

  METHOD validateDates.
    READ ENTITIES OF ZI_Adv_Travel IN LOCAL MODE
      ENTITY Travel
      FIELDS ( BeginDate EndDate ) WITH CORRESPONDING #( keys )
      RESULT FINAL(travels).

    LOOP AT travels INTO FINAL(travel).
      IF travel-EndDate < travel-BeginDate.
        APPEND VALUE #( %tky = travel-%tky ) TO failed-travel.
        APPEND VALUE #(
          %tky = travel-%tky
          %msg = new_message_with_text( text = `EndDate must not precede BeginDate` )
        ) TO reported-travel.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD acceptTravel.
    MODIFY ENTITIES OF ZI_Adv_Travel IN LOCAL MODE
      ENTITY Travel
      UPDATE FIELDS ( OverallStatus )
      WITH VALUE #( FOR key IN keys ( %tky = key-%tky OverallStatus = 'A' ) ).

    READ ENTITIES OF ZI_Adv_Travel IN LOCAL MODE
      ENTITY Travel
      ALL FIELDS WITH CORRESPONDING #( keys )
      RESULT FINAL(updated).

    result = VALUE #( FOR row IN updated ( %tky = row-%tky %param = row ) ).
  ENDMETHOD.

  METHOD rejectTravel.
    MODIFY ENTITIES OF ZI_Adv_Travel IN LOCAL MODE
      ENTITY Travel
      UPDATE FIELDS ( OverallStatus )
      WITH VALUE #( FOR key IN keys ( %tky = key-%tky OverallStatus = 'X' ) ).

    READ ENTITIES OF ZI_Adv_Travel IN LOCAL MODE
      ENTITY Travel
      ALL FIELDS WITH CORRESPONDING #( keys )
      RESULT FINAL(updated).

    result = VALUE #( FOR row IN updated ( %tky = row-%tky %param = row ) ).
  ENDMETHOD.
ENDCLASS.
```

```abap [zcl_rap_full_demo.abap]
" 1. Create a valid travel (setInitialStatus sets OverallStatus = 'O')
MODIFY ENTITIES OF ZI_Adv_Travel
  ENTITY Travel
  CREATE FIELDS ( AgencyId CustomerId BeginDate EndDate TotalPrice CurrencyCode Description )
  WITH VALUE #( (
    %cid         = 'T1'
    AgencyId     = '070001'
    CustomerId   = '000001'
    BeginDate    = '20270910'
    EndDate      = '20270918'
    TotalPrice   = '1450.00'
    CurrencyCode = 'EUR'
    Description  = `ABAP Cloud Summit`
  ) )
  MAPPED FINAL(mapped_create).

FINAL(new_id) = mapped_create-travel[ 1 ]-TravelId.

" 2. Execute the instance action acceptTravel
MODIFY ENTITIES OF ZI_Adv_Travel
  ENTITY Travel
  EXECUTE acceptTravel FROM VALUE #( ( TravelId = new_id ) )
  RESULT FINAL(accepted).

out->write( |Created Travel={ new_id } \| Status after acceptTravel={ accepted[ 1 ]-%param-OverallStatus }| ).

" 3. Trigger validateDates by updating EndDate < BeginDate and committing
MODIFY ENTITIES OF ZI_Adv_Travel
  ENTITY Travel
  UPDATE FIELDS ( EndDate )
  WITH VALUE #( ( TravelId = new_id EndDate = '20270901' ) ).

COMMIT ENTITIES
  RESPONSE OF ZI_Adv_Travel
  FAILED FINAL(commit_failed)
  REPORTED FINAL(commit_reported).

out->write( |Validation failed count={ lines( commit_failed-travel ) } \| Reported count={ lines( commit_reported-travel ) }| ).
```

:::

> [!RESULT]
> `acceptTravel` transitions the created travel to `A`, and the subsequent `COMMIT ENTITIES` catches the inverted date range with `Validation failed count=1 | Reported count=1`.

---

### Understand the RAP interaction and save phases {time=4m}

Review how the operations you just ran flow through the RAP Logical Unit of Work (LUW):

:::walkthrough

```abap
" Interaction Phase: all writes stay inside the transactional buffer
MODIFY ENTITIES OF ZI_Adv_Travel
  ENTITY Travel
  CREATE FIELDS ( ... ) WITH VALUE #( ( %cid = 'T1' ... ) )
  MAPPED FINAL(mapped_create).
" -> ON MODIFY determination (setInitialStatus) runs immediately

MODIFY ENTITIES OF ZI_Adv_Travel
  ENTITY Travel
  EXECUTE acceptTravel FROM VALUE #( ( TravelId = new_id ) )
  RESULT FINAL(accepted).
" -> Action updates buffer and returns $self in %param

" Save Sequence: validations guard persistence before DB commit
COMMIT ENTITIES
  RESPONSE OF ZI_Adv_Travel
  FAILED FINAL(commit_failed)
  REPORTED FINAL(commit_reported).
" -> ON SAVE validation (validateDates) blocks commit when failed-travel is populated
```

1. {2-6} `MODIFY ENTITIES` writes only to the transactional buffer and immediately fires `ON MODIFY` determinations.
2. {8-12} Instance actions mutate buffered state in local mode and return updated instances (`result [1] $self`) via `%param`.
3. {15-19} `COMMIT ENTITIES` enters the Save Sequence, runs `ON SAVE` validations, and aborts database writes whenever `failed` is non-empty.

:::

> [!TIP]
> To inspect accumulated `%chg` and `%control` deltas inside a RAP transaction, also explore :tutorial[abap-cloud-playground-2611] (Step 5: `READ ENTITIES ... WITH CHANGES`).

---

### Model parent-child RAP compositions (`Travel -> Booking`) {time=5m}

Real enterprise business objects span multiple tables. In Managed RAP, declare a CDS **`composition [0..*] of`** on the root entity, **`association to parent`** on the child entity, and **`association _Booking { create; }`** with **`lock dependent by _Travel`** in the BDEF. Callers can then insert parent and child records atomically in a single EML statement using **`CREATE BY \_Booking`** and **`%cid_ref`**.

1. Click :ui[Run (F9)]{type=button} to create one `Travel` root and two `Booking` children atomically and read them back via `ENTITY Travel BY \_Booking`:

:::playground{title="Step 4: Managed RAP Composition & CREATE BY Association" entity="ZI_Comp_Travel"}

```cds [zi_comp_travel.ddls.asddls]
@AccessControl.authorizationCheck: #NOT_REQUIRED
define root view entity ZI_Comp_Travel
  as select from /dmo/travel
  composition [0..*] of ZI_Comp_Booking as _Booking
{
  key travel_id      as TravelId,
      agency_id      as AgencyId,
      customer_id    as CustomerId,
      begin_date     as BeginDate,
      end_date       as EndDate,
      total_price    as TotalPrice,
      currency_code  as CurrencyCode,
      description    as Description,
      overall_status as OverallStatus,
      _Booking
}
```

```cds [zi_comp_booking.ddls.asddls]
@AccessControl.authorizationCheck: #NOT_REQUIRED
define view entity ZI_Comp_Booking
  as select from /dmo/booking
  association to parent ZI_Comp_Travel as _Travel
    on $projection.TravelId = _Travel.TravelId
{
  key travel_id      as TravelId,
  key booking_id     as BookingId,
      booking_date   as BookingDate,
      customer_id    as CustomerId,
      carrier_id     as CarrierId,
      connection_id  as ConnectionId,
      flight_date    as FlightDate,
      flight_price   as FlightPrice,
      currency_code  as CurrencyCode,
      booking_status as BookingStatus,
      _Travel
}
```

```bdef [zi_comp_travel.bdef.asbdef]
managed;
strict ( 2 );

define behavior for ZI_Comp_Travel alias Travel
persistent table /dmo/travel
lock master
authorization master ( global )
{
  create;
  update;
  delete;
  field ( readonly, numbering : managed ) TravelId;
  association _Booking { create; }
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

define behavior for ZI_Comp_Booking alias Booking
persistent table /dmo/booking
lock dependent by _Travel
authorization dependent by _Travel
{
  update;
  delete;
  field ( readonly ) TravelId;
  association _Travel;
  mapping for /dmo/booking
  {
    TravelId      = travel_id;
    BookingId     = booking_id;
    BookingDate   = booking_date;
    CustomerId    = customer_id;
    CarrierId     = carrier_id;
    ConnectionId  = connection_id;
    FlightDate    = flight_date;
    FlightPrice   = flight_price;
    CurrencyCode  = currency_code;
    BookingStatus = booking_status;
  }
}
```

```abap [zcl_rap_comp_demo.abap]
MODIFY ENTITIES OF ZI_Comp_Travel
  ENTITY Travel
  CREATE FIELDS ( AgencyId CustomerId BeginDate EndDate TotalPrice CurrencyCode Description OverallStatus )
    WITH VALUE #( (
      %cid = 'ROOT1' AgencyId = '070001' CustomerId = '000001'
      BeginDate = '20271001' EndDate = '20271005'
      TotalPrice = '1200.00' CurrencyCode = 'EUR'
      Description = `Composition Trip` OverallStatus = 'O'
    ) )
  CREATE BY \_Booking
    FIELDS ( BookingId BookingDate CustomerId CarrierId ConnectionId FlightDate FlightPrice CurrencyCode BookingStatus )
    WITH VALUE #( (
      %cid_ref = 'ROOT1'
      %target  = VALUE #(
        ( %cid = 'B1' BookingId = '0001' BookingDate = '20270915' CustomerId = '000001'
          CarrierId = 'LH' ConnectionId = '0400' FlightDate = '20271001'
          FlightPrice = '850.00' CurrencyCode = 'EUR' BookingStatus = 'N' )
        ( %cid = 'B2' BookingId = '0002' BookingDate = '20270915' CustomerId = '000001'
          CarrierId = 'SQ' ConnectionId = '0026' FlightDate = '20271005'
          FlightPrice = '350.00' CurrencyCode = 'EUR' BookingStatus = 'N' )
      )
    ) )
  MAPPED FINAL(mapped_comp).

FINAL(root_id) = mapped_comp-travel[ 1 ]-TravelId.

READ ENTITIES OF ZI_Comp_Travel
  ENTITY Travel BY \_Booking
  ALL FIELDS WITH VALUE #( ( TravelId = root_id ) )
  RESULT FINAL(child_bookings).

out->write( |Parent TravelId={ root_id } \| Child Bookings={ lines( child_bookings ) }| ).
out->write( data = child_bookings name = 'Created Child Bookings' ).
```

:::

> [!RESULT]
> RAP links both child bookings (`0001` on `LH` and `0002` on `SQ`) to the newly generated parent `TravelId` automatically via `%cid_ref = 'ROOT1'`.

---

### Expose a RAP BO as an OData V4 Service Definition (`SRVD`) with DCL {time=5m}

The final layer of RAP is the **Business Service**: a **Service Definition (`*.srvd.assrvd`)** chooses which CDS entities are exposed and under which public entity set aliases, while the **CDS Access Control (`*.dcls.asdcls`)** enforces row-level authorization across both ABAP SQL and OData V4 endpoints.

Review all five tabs below (`zi_travel_svc.ddls.asddls`, `zi_travel_svc.dcls.asdcls`, `zi_travel_svc.bdef.asbdef`, `zui_travel_v4.srvd.assrvd`, and `zcl_srvd_preview.abap`) and click :ui[Run (F9)]{type=button} to query the DCL-filtered entities:

:::playground{title="Step 5: RAP OData V4 Service Definition (SRVD) + DCL" entity="ZI_Travel_Svc"}

```cds [zi_travel_svc.ddls.asddls]
@AccessControl.authorizationCheck: #CHECK
@EndUserText.label: 'Published Travel Service Entity'
define root view entity ZI_Travel_Svc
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

```dcls [zi_travel_svc.dcls.asdcls]
@EndUserText.label: 'Allow non-canceled travels'
@MappingRole: true
define role ZI_Travel_Svc {
  grant select on ZI_Travel_Svc
    where OverallStatus <> 'X';
}
```

```bdef [zi_travel_svc.bdef.asbdef]
managed;
strict ( 2 );

define behavior for ZI_Travel_Svc alias Travel
persistent table /dmo/travel
lock master
authorization master ( global )
{
  create;
  update;
  delete;
  field ( readonly, numbering : managed ) TravelId;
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

```srvd [zui_travel_v4.srvd.assrvd]
@EndUserText.label: 'OData V4 Travel Service'
define service ZUI_Travel_V4 {
  expose ZI_Travel_Svc as Travel;
}
```

```abap [zcl_srvd_preview.abap]
" Read active rows exposed by ZUI_Travel_V4 (subject to DCL OverallStatus <> 'X')
SELECT FROM ZI_Travel_Svc
  FIELDS TravelId, Description, TotalPrice, CurrencyCode, OverallStatus
  ORDER BY TotalPrice DESCENDING
  INTO TABLE @FINAL(active_travels)
  UP TO 4 ROWS.

out->write( data = active_travels name = 'Active Travels Exposed via ZUI_Travel_V4' ).
```

:::

> [!RESULT]
> The console displays the top four non-canceled travels (`OverallStatus` `'A'` or `'O'`), confirming that the DCL rule filters out canceled (`'X'`) rows automatically.

Click :ui[Open in Full IDE ↗]{type=button} to open this exact workspace in `/abap-playground/` and test live OData V4 requests such as `GET /odata/v4/ZUI_Travel_V4/Travel?$top=3&$orderby=TotalPrice desc` or `POST /odata/v4/ZUI_Travel_V4/Travel`.

:ask[How does a RAP Service Definition (SRVD) differ from a Service Binding (SRVB)?]

---

### Complete the RAP transactional status-transition challenge {time=6m}

Implement a reusable RAP validation helper class `lcl_travel_guard` that encapsulates both date and status-transition rules cleanly for a Behavior Pool:

- Keep the exact `PUBLIC SECTION` types (`status_code`, `check_result`) and method signature `validate_transition( current_status target_status begin_date end_date )`.
- Return `is_valid = abap_false` if `end_date < begin_date`.
- Return `is_valid = abap_false` if `current_status <> 'O'` (only Open travels may transition).
- Return `is_valid = abap_false` if `target_status <> 'A' AND target_status <> 'X'`.
- Otherwise return ``VALUE #( is_valid = abap_true reason = `OK` )``.

Implement the `TODO` in the sandbox below and click :ui[Run (F9)]{type=button} to verify both valid and rejected transitions:

:::playground{title="Step 6: RAP Validation Guard Challenge"}

```abap [zcl_travel_guard.abap]
CLASS lcl_travel_guard DEFINITION FINAL.
  PUBLIC SECTION.
    TYPES status_code TYPE c LENGTH 1.
    TYPES: BEGIN OF check_result,
             is_valid TYPE abap_bool,
             reason   TYPE string,
           END OF check_result.

    CLASS-METHODS validate_transition
      IMPORTING current_status TYPE status_code
                target_status  TYPE status_code
                begin_date     TYPE d
                end_date       TYPE d
      RETURNING VALUE(result)  TYPE check_result.
ENDCLASS.

CLASS lcl_travel_guard IMPLEMENTATION.
  METHOD validate_transition.
    " TODO: Enforce end_date >= begin_date, current_status = 'O', and target_status IN ('A', 'X')
    result = VALUE #( is_valid = abap_false reason = `Not implemented` ).
  ENDMETHOD.
ENDCLASS.

FINAL(ok) = lcl_travel_guard=>validate_transition(
  current_status = 'O' target_status = 'A'
  begin_date = '20270901' end_date = '20270905' ).
FINAL(bad) = lcl_travel_guard=>validate_transition(
  current_status = 'A' target_status = 'X'
  begin_date = '20270901' end_date = '20270905' ).

out->write( |Valid O->A: { ok-is_valid XSD = YES } ({ ok-reason })| ).
out->write( |Valid A->X: { bad-is_valid XSD = YES } ({ bad-reason })| ).
```

:::

Copy your finished `lcl_travel_guard` class into the **Code Check** box below to verify all four transition rules.

:::hint
Use three guard `IF ... RETURN. ENDIF.` clauses in order: `end_date < begin_date`, `current_status <> 'O'`, and `target_status <> 'A' AND target_status <> 'X'`.
:::

:::solution

```abap
CLASS lcl_travel_guard DEFINITION FINAL.
  PUBLIC SECTION.
    TYPES status_code TYPE c LENGTH 1.
    TYPES: BEGIN OF check_result,
             is_valid TYPE abap_bool,
             reason   TYPE string,
           END OF check_result.

    CLASS-METHODS validate_transition
      IMPORTING current_status TYPE status_code
                target_status  TYPE status_code
                begin_date     TYPE d
                end_date       TYPE d
      RETURNING VALUE(result)  TYPE check_result.
ENDCLASS.

CLASS lcl_travel_guard IMPLEMENTATION.
  METHOD validate_transition.
    IF end_date < begin_date.
      result = VALUE #( is_valid = abap_false reason = `End date precedes begin date` ).
      RETURN.
    ENDIF.

    IF current_status <> 'O'.
      result = VALUE #( is_valid = abap_false reason = `Only Open travels can change status` ).
      RETURN.
    ENDIF.

    IF target_status <> 'A' AND target_status <> 'X'.
      result = VALUE #( is_valid = abap_false reason = `Target status must be A or X` ).
      RETURN.
    ENDIF.

    result = VALUE #( is_valid = abap_true reason = `OK` ).
  ENDMETHOD.
ENDCLASS.
```

:::

> [!TROUBLESHOOT] Validation unexpectedly accepts `'A' -> 'X'`
> Check that you verify both `current_status <> 'O'` and `target_status <> 'A' AND target_status <> 'X'` before returning `is_valid = abap_true`.
