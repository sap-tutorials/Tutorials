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
time: 25
author_name: Thomas Jung
author_profile: https://github.com/jung-thomas
testedWith:
  "ABAP Release": "9.21 / 9.22 (2611 / 2702)"
  "ABAP Language Version": "5 (ABAP for Cloud Development)"
---

# Design Clean-Core Object-Oriented ABAP Cloud Applications

<!-- description -->Build encapsulated, testable Object-Oriented ABAP Cloud applications in your browser using interfaces, abstract classes, static factories, checked exceptions, and ABAP Unit test doubles.

## You will learn

- How to model immutable domain objects with `READ-ONLY` attributes, constructors, and `NEW` expressions
- How to decouple business rules with **interfaces** and polymorphic collections
- How to share behavior safely with **abstract base classes**, inheritance, and `REDEFINITION`
- How to enforce invariants using **`CREATE PRIVATE` static factories** and custom **`CX_STATIC_CHECK`** exceptions
- How to isolate business logic in **ABAP Unit** tests using constructor dependency injection and test doubles

## Prerequisites

- Basic familiarity with ABAP Cloud syntax, internal tables, and `IF_OO_ADT_CLASSRUN`
- Any modern web browser with WebAssembly enabled

---

### Encapsulate domain state with constructors and read-only attributes {time=4m}

Clean Object-Oriented ABAP favors small, self-validating classes whose attributes are declared **`READ-ONLY`** (or kept `PRIVATE`) and initialized once in **`constructor`**. Using explicit named `TYPES` (such as `TYPES code TYPE c LENGTH 3.`) prevents accidental truncation from generic `TYPE c` parameters.

Click :ui[Run (F9)]{type=button} to instantiate a `lcl_flight_segment` value object with `NEW` and invoke its instance methods:

:::playground{title="Step 1: Encapsulation & Read-Only Value Object"}

```abap [zcl_oo_encapsulation.abap]
CLASS lcl_flight_segment DEFINITION FINAL.
  PUBLIC SECTION.
    TYPES code TYPE c LENGTH 3.

    DATA carrier_id   TYPE code READ-ONLY.
    DATA airport_from TYPE code READ-ONLY.
    DATA airport_to   TYPE code READ-ONLY.
    DATA distance_km  TYPE i    READ-ONLY.

    METHODS constructor
      IMPORTING carrier_id   TYPE code
                airport_from TYPE code
                airport_to   TYPE code
                distance_km  TYPE i.

    METHODS describe
      RETURNING VALUE(result) TYPE string.

    METHODS is_long_haul
      RETURNING VALUE(result) TYPE abap_bool.
ENDCLASS.

CLASS lcl_flight_segment IMPLEMENTATION.
  METHOD constructor.
    me->carrier_id   = carrier_id.
    me->airport_from = airport_from.
    me->airport_to   = airport_to.
    me->distance_km  = distance_km.
  ENDMETHOD.

  METHOD describe.
    result = |{ carrier_id }: { airport_from } -> { airport_to } ({ distance_km } km)|.
  ENDMETHOD.

  METHOD is_long_haul.
    result = xsdbool( distance_km >= 3000 ).
  ENDMETHOD.
ENDCLASS.

FINAL(segment) = NEW lcl_flight_segment(
  carrier_id   = 'LH'
  airport_from = 'FRA'
  airport_to   = 'JFK'
  distance_km  = 6200 ).

out->write( segment->describe( ) ).
out->write( |Long haul: { segment->is_long_haul( ) XSD = YES }| ).
```

:::

> [!RESULT]
> The console prints `LH: FRA -> JFK (6200 km)` and `Long haul: true`.

---

### Program to interfaces for loose coupling and polymorphism {time=4m}

In Clean ABAP, callers depend on **interfaces** rather than concrete classes. Storing references in a `STANDARD TABLE OF REF TO lif_pricing_rule` lets you compose any number of pricing rules without changing the calculation loop.

Click :ui[Run (F9)]{type=button} to chain two completely different `lif_pricing_rule` implementations over a base fare:

:::playground{title="Step 2: Interfaces & Polymorphic Pricing Pipeline"}

```abap [zcl_oo_interfaces.abap]
INTERFACE lif_pricing_rule.
  TYPES amount TYPE p LENGTH 8 DECIMALS 2.
  METHODS describe RETURNING VALUE(result) TYPE string.
  METHODS apply
    IMPORTING fare          TYPE amount
    RETURNING VALUE(result) TYPE amount.
ENDINTERFACE.

CLASS lcl_early_bird_rule DEFINITION FINAL.
  PUBLIC SECTION.
    INTERFACES lif_pricing_rule.
ENDCLASS.

CLASS lcl_early_bird_rule IMPLEMENTATION.
  METHOD lif_pricing_rule~describe.
    result = `Early Bird (10% off)`.
  ENDMETHOD.

  METHOD lif_pricing_rule~apply.
    result = fare * 90 / 100.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_lounge_fee_rule DEFINITION FINAL.
  PUBLIC SECTION.
    INTERFACES lif_pricing_rule.
ENDCLASS.

CLASS lcl_lounge_fee_rule IMPLEMENTATION.
  METHOD lif_pricing_rule~describe.
    result = `Airport Lounge Pass (+45.00)`.
  ENDMETHOD.

  METHOD lif_pricing_rule~apply.
    result = fare + CONV lif_pricing_rule=>amount( '45.00' ).
  ENDMETHOD.
ENDCLASS.

TYPES pricing_rules TYPE STANDARD TABLE OF REF TO lif_pricing_rule WITH EMPTY KEY.

FINAL(rules) = VALUE pricing_rules(
  ( NEW lcl_early_bird_rule( ) )
  ( NEW lcl_lounge_fee_rule( ) )
).

DATA current_fare TYPE lif_pricing_rule=>amount VALUE '600.00'.
out->write( |Base fare: { current_fare } EUR| ).

LOOP AT rules INTO FINAL(rule).
  current_fare = rule->apply( current_fare ).
  out->write( |After { rule->describe( ) }: { current_fare } EUR| ).
ENDLOOP.
```

:::

> [!RESULT]
> The fare drops from `600.00 EUR` to `540.00 EUR` after the Early Bird rule, then rises to `585.00 EUR` after the Airport Lounge Pass fee.

---

### Share workflow skeletons with abstract classes and `REDEFINITION` {time=4m}

When multiple subclasses share a fixed algorithm structure while customizing specific hooks, use an **`ABSTRACT`** base class (the Template Method pattern). Marking `send` as **`FINAL`** locks in the envelope workflow while subclasses override `format_envelope` and `channel_prefix` via **`REDEFINITION`**.

Click :ui[Run (F9)]{type=button} to dispatch the same message through both `lcl_email_channel` and `lcl_sms_channel`:

:::playground{title="Step 3: Abstract Base Class & Method Redefinition"}

```abap [zcl_oo_inheritance.abap]
CLASS lcl_notification_channel DEFINITION ABSTRACT.
  PUBLIC SECTION.
    METHODS send FINAL
      IMPORTING recipient     TYPE string
                message       TYPE string
      RETURNING VALUE(result) TYPE string.

    METHODS format_envelope ABSTRACT
      IMPORTING recipient     TYPE string
                message       TYPE string
      RETURNING VALUE(result) TYPE string.

    METHODS channel_prefix
      RETURNING VALUE(result) TYPE string.
ENDCLASS.

CLASS lcl_notification_channel IMPLEMENTATION.
  METHOD send.
    result = |[{ channel_prefix( ) }] { format_envelope( recipient = recipient message = message ) }|.
  ENDMETHOD.

  METHOD channel_prefix.
    result = `GENERIC`.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_email_channel DEFINITION INHERITING FROM lcl_notification_channel FINAL.
  PUBLIC SECTION.
    METHODS format_envelope REDEFINITION.
    METHODS channel_prefix  REDEFINITION.
ENDCLASS.

CLASS lcl_email_channel IMPLEMENTATION.
  METHOD channel_prefix.
    result = `EMAIL`.
  ENDMETHOD.

  METHOD format_envelope.
    result = |To: { recipient } \| Body: { message }|.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_sms_channel DEFINITION INHERITING FROM lcl_notification_channel FINAL.
  PUBLIC SECTION.
    METHODS format_envelope REDEFINITION.
    METHODS channel_prefix  REDEFINITION.
ENDCLASS.

CLASS lcl_sms_channel IMPLEMENTATION.
  METHOD channel_prefix.
    result = `SMS`.
  ENDMETHOD.

  METHOD format_envelope.
    result = |@{ recipient }: { message }|.
  ENDMETHOD.
ENDCLASS.

DATA channels TYPE STANDARD TABLE OF REF TO lcl_notification_channel WITH EMPTY KEY.
channels = VALUE #( ( NEW lcl_email_channel( ) ) ( NEW lcl_sms_channel( ) ) ).

LOOP AT channels INTO FINAL(channel).
  out->write( channel->send( recipient = `pilot@airline.example` message = `Gate B12 boarding now` ) ).
ENDLOOP.
```

:::

> [!TIP]
> Prefer **composition over inheritance**: use interfaces whenever implementations do not share a strict "is-a" template workflow.

---

### Enforce invariants with static factories and `CX_STATIC_CHECK` {time=5m}

Marking a class **`CREATE PRIVATE`** prevents callers from constructing invalid objects directly with `NEW`. Instead, expose a static factory method (`CLASS-METHODS create`) that validates arguments and raises a typed exception class inheriting from **`CX_STATIC_CHECK`**, forcing callers to handle or propagate the error explicitly in **`TRY ... CATCH`**.

Click :ui[Run (F9)]{type=button} to create one valid reservation and catch a rejected reservation of 12 seats:

:::playground{title="Step 4: Static Factory & Checked Exceptions"}

```abap [zcl_oo_factory_exception.abap]
CLASS lcx_booking_error DEFINITION INHERITING FROM cx_static_check FINAL.
  PUBLIC SECTION.
    DATA reason TYPE string READ-ONLY.

    METHODS constructor
      IMPORTING reason TYPE string.
ENDCLASS.

CLASS lcx_booking_error IMPLEMENTATION.
  METHOD constructor.
    super->constructor( ).
    me->reason = reason.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_seat_reservation DEFINITION FINAL CREATE PRIVATE.
  PUBLIC SECTION.
    DATA flight_code TYPE string READ-ONLY.
    DATA seats       TYPE i      READ-ONLY.

    CLASS-METHODS create
      IMPORTING flight_code   TYPE string
                seats         TYPE i
      RETURNING VALUE(result) TYPE REF TO lcl_seat_reservation
      RAISING   lcx_booking_error.
  PRIVATE SECTION.
    METHODS constructor
      IMPORTING flight_code TYPE string
                seats       TYPE i.
ENDCLASS.

CLASS lcl_seat_reservation IMPLEMENTATION.
  METHOD create.
    IF seats <= 0 OR seats > 9.
      RAISE EXCEPTION NEW lcx_booking_error(
        reason = |Seat count { seats } must be between 1 and 9.| ).
    ENDIF.
    result = NEW lcl_seat_reservation( flight_code = flight_code seats = seats ).
  ENDMETHOD.

  METHOD constructor.
    me->flight_code = flight_code.
    me->seats       = seats.
  ENDMETHOD.
ENDCLASS.

TRY.
    FINAL(ok_res) = lcl_seat_reservation=>create( flight_code = `LH400` seats = 2 ).
    out->write( |Confirmed: { ok_res->flight_code } x{ ok_res->seats }| ).

    FINAL(bad_res) = lcl_seat_reservation=>create( flight_code = `LH400` seats = 12 ).
    out->write( bad_res->flight_code ).
  CATCH lcx_booking_error INTO FINAL(booking_error).
    out->write( |Rejected: { booking_error->reason }| ).
ENDTRY.
```

:::

> [!RESULT]
> The console prints `Confirmed: LH400 x2`, followed by `Rejected: Seat count 12 must be between 1 and 9.`.

---

### Write ABAP Unit tests with constructor injection and test doubles {time=4m}

Because `lcl_fare_service` accepts `lif_fare_repository` through its constructor rather than querying the database directly, your **ABAP Unit** test class (`FOR TESTING DURATION SHORT RISK LEVEL HARMLESS`) can inject an in-memory `lcl_fake_repo` double for fast, deterministic assertions.

Click :ui[Run (F9)]{type=button} to execute both ABAP Unit methods in the browser (this playground block has `unit=true` enabled, so running it executes the `FOR TESTING` class automatically):

:::playground{title="Step 5: ABAP Unit & Dependency Injection" unit=true}

```abap [zcl_oo_unit_di.clas.abap]
INTERFACE lif_fare_repository.
  METHODS get_base_fare
    IMPORTING carrier_id    TYPE string
    RETURNING VALUE(result) TYPE i.
ENDINTERFACE.

CLASS lcl_fare_service DEFINITION FINAL.
  PUBLIC SECTION.
    METHODS constructor
      IMPORTING repository TYPE REF TO lif_fare_repository.

    METHODS quote_with_tax
      IMPORTING carrier_id    TYPE string
      RETURNING VALUE(result) TYPE i.
  PRIVATE SECTION.
    DATA repository TYPE REF TO lif_fare_repository.
ENDCLASS.

CLASS lcl_fare_service IMPLEMENTATION.
  METHOD constructor.
    me->repository = repository.
  ENDMETHOD.

  METHOD quote_with_tax.
    FINAL(base) = repository->get_base_fare( carrier_id ).
    result = base + ( base * 20 ) / 100.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_fake_repo DEFINITION FINAL.
  PUBLIC SECTION.
    INTERFACES lif_fare_repository.
ENDCLASS.

CLASS lcl_fake_repo IMPLEMENTATION.
  METHOD lif_fare_repository~get_base_fare.
    result = SWITCH i( carrier_id WHEN `LH` THEN 500 WHEN `SQ` THEN 800 ELSE 300 ).
  ENDMETHOD.
ENDCLASS.

CLASS ltcl_fare_service DEFINITION FINAL FOR TESTING
  DURATION SHORT RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    METHODS quotes_lufthansa_with_20pct_tax FOR TESTING.
    METHODS quotes_fallback_carrier FOR TESTING.
ENDCLASS.

CLASS ltcl_fare_service IMPLEMENTATION.
  METHOD quotes_lufthansa_with_20pct_tax.
    FINAL(cut) = NEW lcl_fare_service( NEW lcl_fake_repo( ) ).
    cl_abap_unit_assert=>assert_equals( act = cut->quote_with_tax( `LH` ) exp = 600 ).
  ENDMETHOD.

  METHOD quotes_fallback_carrier.
    FINAL(cut) = NEW lcl_fare_service( NEW lcl_fake_repo( ) ).
    cl_abap_unit_assert=>assert_equals( act = cut->quote_with_tax( `ZZ` ) exp = 360 ).
  ENDMETHOD.
ENDCLASS.
```

:::

> [!RESULT]
> Both ABAP Unit methods (`QUOTES_LUFTHANSA_WITH_20PCT_TAX` and `QUOTES_FALLBACK_CARRIER`) pass in the test runner panel.

To see a failing assertion diff, try editing one of the expected values:

> [!TIP]
> Change `exp = 600` to `exp = 550` in `quotes_lufthansa_with_20pct_tax` and press :kbd[F9] to observe how ABAP Unit reports an expected-versus-actual assertion failure.

:ask[When should I use constructor injection with an interface instead of calling a static helper method?]

---

### Complete the polymorphic discount strategy challenge {time=4m}

Combine interfaces, constructors, and polymorphism into a reusable discount engine:

- Keep `INTERFACE lif_discount_policy` (`TYPES money TYPE p LENGTH 8 DECIMALS 2.` and `METHODS discount IMPORTING amount TYPE money RETURNING VALUE(result) TYPE money.`).
- Implement `lcl_flat_discount` so `lif_discount_policy~discount` subtracts `off_amount` from `amount`, clamping to `0` so the fare never becomes negative.
- Implement `lcl_percent_discount` so `lif_discount_policy~discount` returns `amount * ( 100 - percent ) / 100`.
- Implement `lcl_price_engine=>apply_all` so it starts with `result = base_amount` and applies every rule in `rules` sequentially.

Fill in the three `TODO` methods below and click :ui[Run (F9)]{type=button} to confirm the chained result is `400.00`:

:::playground{title="Step 6: Discount Strategy Challenge"}

```abap [zcl_discount_solution.abap]
INTERFACE lif_discount_policy.
  TYPES money TYPE p LENGTH 8 DECIMALS 2.
  METHODS discount
    IMPORTING amount        TYPE money
    RETURNING VALUE(result) TYPE money.
ENDINTERFACE.

CLASS lcl_flat_discount DEFINITION FINAL.
  PUBLIC SECTION.
    INTERFACES lif_discount_policy.
    METHODS constructor IMPORTING off_amount TYPE lif_discount_policy=>money.
  PRIVATE SECTION.
    DATA off_amount TYPE lif_discount_policy=>money.
ENDCLASS.

CLASS lcl_flat_discount IMPLEMENTATION.
  METHOD constructor.
    me->off_amount = off_amount.
  ENDMETHOD.

  METHOD lif_discount_policy~discount.
    " TODO: Subtract off_amount from amount, clamping at 0
    result = amount.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_percent_discount DEFINITION FINAL.
  PUBLIC SECTION.
    INTERFACES lif_discount_policy.
    METHODS constructor IMPORTING percent TYPE i.
  PRIVATE SECTION.
    DATA percent TYPE i.
ENDCLASS.

CLASS lcl_percent_discount IMPLEMENTATION.
  METHOD constructor.
    me->percent = percent.
  ENDMETHOD.

  METHOD lif_discount_policy~discount.
    " TODO: Return amount * ( 100 - percent ) / 100
    result = amount.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_price_engine DEFINITION FINAL.
  PUBLIC SECTION.
    TYPES policies TYPE STANDARD TABLE OF REF TO lif_discount_policy WITH EMPTY KEY.
    CLASS-METHODS apply_all
      IMPORTING base_amount   TYPE lif_discount_policy=>money
                rules         TYPE policies
      RETURNING VALUE(result) TYPE lif_discount_policy=>money.
ENDCLASS.

CLASS lcl_price_engine IMPLEMENTATION.
  METHOD apply_all.
    " TODO: Apply every rule in rules in order starting from base_amount
    result = base_amount.
  ENDMETHOD.
ENDCLASS.

FINAL(rules) = VALUE lcl_price_engine=>policies(
  ( NEW lcl_percent_discount( 10 ) )
  ( NEW lcl_flat_discount( '50.00' ) ) ).
out->write( |Final fare: { lcl_price_engine=>apply_all( base_amount = '500.00' rules = rules ) }| ).
```

:::

Submit your completed `lif_discount_policy`, `lcl_flat_discount`, `lcl_percent_discount`, and `lcl_price_engine` code in the **Code Check** panel below to verify both test cases.

:::hint
In `lcl_flat_discount`, use `result = COND #( WHEN amount > off_amount THEN amount - off_amount ELSE 0 ).` to avoid negative amounts.
:::

:::solution

```abap
INTERFACE lif_discount_policy.
  TYPES money TYPE p LENGTH 8 DECIMALS 2.
  METHODS discount
    IMPORTING amount        TYPE money
    RETURNING VALUE(result) TYPE money.
ENDINTERFACE.

CLASS lcl_flat_discount DEFINITION FINAL.
  PUBLIC SECTION.
    INTERFACES lif_discount_policy.
    METHODS constructor IMPORTING off_amount TYPE lif_discount_policy=>money.
  PRIVATE SECTION.
    DATA off_amount TYPE lif_discount_policy=>money.
ENDCLASS.

CLASS lcl_flat_discount IMPLEMENTATION.
  METHOD constructor.
    me->off_amount = off_amount.
  ENDMETHOD.

  METHOD lif_discount_policy~discount.
    result = COND #( WHEN amount > off_amount THEN amount - off_amount ELSE 0 ).
  ENDMETHOD.
ENDCLASS.

CLASS lcl_percent_discount DEFINITION FINAL.
  PUBLIC SECTION.
    INTERFACES lif_discount_policy.
    METHODS constructor IMPORTING percent TYPE i.
  PRIVATE SECTION.
    DATA percent TYPE i.
ENDCLASS.

CLASS lcl_percent_discount IMPLEMENTATION.
  METHOD constructor.
    me->percent = percent.
  ENDMETHOD.

  METHOD lif_discount_policy~discount.
    result = amount * ( 100 - percent ) / 100.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_price_engine DEFINITION FINAL.
  PUBLIC SECTION.
    TYPES policies TYPE STANDARD TABLE OF REF TO lif_discount_policy WITH EMPTY KEY.
    CLASS-METHODS apply_all
      IMPORTING base_amount   TYPE lif_discount_policy=>money
                rules         TYPE policies
      RETURNING VALUE(result) TYPE lif_discount_policy=>money.
ENDCLASS.

CLASS lcl_price_engine IMPLEMENTATION.
  METHOD apply_all.
    result = base_amount.
    LOOP AT rules INTO FINAL(rule).
      result = rule->discount( result ).
    ENDLOOP.
  ENDMETHOD.
ENDCLASS.
```

:::

> [!TROUBLESHOOT] Missing interface method implementation
> Every class that declares `INTERFACES lif_discount_policy.` must implement `METHOD lif_discount_policy~discount.` inside its `CLASS ... IMPLEMENTATION.` block.
