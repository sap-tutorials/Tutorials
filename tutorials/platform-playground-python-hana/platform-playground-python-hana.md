---
parser: v2
auto_validation: true
primary_tag: technology-platform>sap-hana-cloud
tags:
  - tutorial>beginner
  - technology-platform>sap-hana-cloud
  - business-development>sap-business-ai-platform
  - python
  - tutorial>sql
  - tutorial>hana
time: 20
author_name: Thomas Jung
author_profile: https://github.com/jung-thomas
testedWith:
  Python: "3.12 (Pure-Rust WASM Sandbox)"
  "SAP HANA Cloud": "hdbcli / hana_ml mock shims"
---

# Query SAP HANA Cloud with Python, hdbcli, and hana_ml in Your Browser

<!-- description -->Connect to SAP HANA Cloud from Python using `cfenv`, `sap.cf_logging`, `hdbcli.dbapi`, and `hana_ml.dataframe` to run parameterized SQL, DML, lazy DataFrame pipelines, and multi-file analytics exports directly in your browser.

## You will learn

- How to read `VCAP_SERVICES` bindings with `cfenv` and emit JSON logs for **SAP Application Logging service on SAP platform** using `sap.cf_logging`
- How to connect to **SAP HANA Cloud** with `hdbcli.dbapi` context managers and execute parameterized SQL queries over `/DMO/FLIGHT`
- How to push down `GROUP BY` aggregations and persist results with `CREATE TABLE`, `INSERT`, `UPDATE`, and `commit()`
- How to build lazy, SQL-pushed analytics pipelines using `hana_ml.dataframe.ConnectionContext`
- How to organize multi-file Python modules and export KPI summaries as JSON and CSV

## Prerequisites

- Any modern desktop or mobile web browser with WebAssembly enabled (no SAP HANA Cloud trial account or local Python installation required)
- Basic familiarity with Python 3 syntax and relational SQL

---

### Read `VCAP_SERVICES` with `cfenv` and emit structured logs with `sap.cf_logging` {time=3m}

Applications deployed to the **Cloud Foundry runtime on SAP platform** never hardcode database hostnames or passwords in source code. Instead, the platform injects bound service credentials into the `VCAP_SERVICES` environment variable, which Python apps parse cleanly with **`cfenv.AppEnv`**. For observability, **`sap.cf_logging`** writes structured JSON log records that **SAP Application Logging service on SAP platform** indexes automatically.

Review the script below and click :ui[Run Python (F9)]{type=button} (or press :kbd[F9] inside the editor) to inspect the pre-configured sandbox service bindings and emit a structured log entry:

:::playground{runtime="python" title="Step 1: Cloud Foundry Bindings (cfenv) & Structured Logging"}

```python [main.py]
from cfenv import AppEnv
from sap.cf_logging import cf_logging

cf_logging.init()
logger = cf_logging.get_logger("flight-analytics")

env = AppEnv()
print(f"App: {env.name} | Space: {env.space} | Port: {env.port}")
print("Bound services:", [f"{s.name} ({s.label}/{s.plan})" for s in env.services])

hana = env.get_service(label="hana")
creds = hana.credentials
print(
    f"SAP HANA Cloud target: {creds['host']}:{creds['port']} "
    f"(schema={creds['schema']}, user={creds['user']})"
)

logger.info(
    "Loaded SAP HANA Cloud binding from VCAP_SERVICES",
    service=hana.name,
    schema=creds["schema"],
)
```

:::

Notice three production-ready habits on **SAP Business AI Platform**:

1. **`AppEnv().get_service(label="hana")`** locates your bound **SAP HANA Cloud** instance dynamically without relying on hard-coded instance names or environment-specific endpoints.
2. **Never log `creds["password"]`**: print only non-sensitive metadata (`host`, `port`, `schema`, `user`) when diagnosing connectivity.
3. **Structured keyword fields** passed to `logger.info(...)` (such as `service=` and `schema=`) become searchable JSON attributes in **SAP Application Logging service on SAP platform**.

> [!RESULT]
> The console prints:
> - `App: sap-python-playground-app | Space: dev | Port: 8080`
> - `Bound services: ['sap-ai-core-sandbox (aicore/extended)', 'sap-hana-cloud-sandbox (hana/hdi-shared)', 'sap-xsuaa-sandbox (xsuaa/application)']`
> - `SAP HANA Cloud target: sandbox.hana.cloud.sap.internal:443 (schema=SAP_PLAYGROUND, user=DBADMIN)`
> - A JSON log line from `flight-analytics` containing `"level":"INFO"`, `"runtime":"Cloud Foundry runtime on SAP platform"`, `"service":"sap-hana-cloud-sandbox"`, and `"schema":"SAP_PLAYGROUND"`.

> [!TIP]
> Try changing `env.get_service(label="hana")` to `env.get_service(label="xsuaa")` (or `"aicore"`) and pressing :kbd[F9] to inspect the other pre-seeded service bindings in the sandbox.

---

### Connect to SAP HANA Cloud with `hdbcli.dbapi` and run parameterized SQL {time=3m}

The official Python driver for **SAP HANA Cloud** is **`hdbcli.dbapi`**, which implements Python DB-API 2.0 (`connect`, `cursor`, `execute`, `fetchall`, `fetchone`, and `cursor.description`). Always open connections and cursors using Python **`with`** context managers so resources close reliably, and pass filter values through **`?` positional placeholders** instead of string interpolation to prevent SQL injection and maximize SQL plan cache reuse.

Click :ui[Run Python (F9)]{type=button} to query the pre-seeded `/DMO/FLIGHT` table for Lufthansa (`LH`) flights priced at `650.0` or higher:

:::playground{runtime="python" title="Step 2: Parameterized SQL over /DMO/FLIGHT with hdbcli"}

```python [main.py]
from cfenv import AppEnv
from hdbcli import dbapi

env = AppEnv()
creds = env.get_service(label="hana").credentials

with dbapi.connect(
    address=creds["host"],
    port=int(creds["port"]),
    user=creds["user"],
    password=creds["password"],
) as conn:
    with conn.cursor() as cur:
        cur.execute(
            "SELECT CARRIER_ID, CONNECTION_ID, FLIGHT_DATE, PRICE, CURRENCY_CODE "
            "FROM /DMO/FLIGHT WHERE CARRIER_ID = ? AND PRICE >= ? ORDER BY PRICE DESC",
            ("LH", 650.0),
        )
        columns = [col[0] for col in cur.description]
        rows = cur.fetchall()

print("Columns:", ", ".join(columns))
print(f"Matched rows: {len(rows)}")
for carrier, conn_id, flight_date, price, curr in rows:
    print(f"  {carrier}-{conn_id} on {flight_date}: {price:.2f} {curr}")
```

:::

Look closely at how DB-API metadata works:

1. **`cur.description`** returns a tuple of 7-element column descriptors where index `0` (`col[0]`) is each projected column name.
2. **`cur.fetchall()`** returns a list of row tuples matching the exact column order in your `SELECT` list, making tuple unpacking clean and readable.
3. **`int(creds["port"])`** safely converts the `VCAP_SERVICES` string port (`"443"`) to an integer before calling `dbapi.connect(...)`.

> [!RESULT]
> The console prints:
> ```text
> Columns: CARRIER_ID, CONNECTION_ID, FLIGHT_DATE, PRICE, CURRENCY_CODE
> Matched rows: 2
>   LH-0402 on 2027-03-01: 745.00 EUR
>   LH-0400 on 2027-02-14: 680.00 EUR
> ```

:ask[Why should I use ? placeholders in hdbcli instead of Python f-strings for SQL queries?]

---

### Aggregate flight revenue with SQL `GROUP BY` and perform `INSERT`/`UPDATE` DML {time=4m}

**SAP HANA Cloud** is designed to push aggregations down to the database engine rather than transferring raw rows to Python. You can compute carrier-level flight counts, total passengers, and estimated revenue in a single `GROUP BY` query, materialize the results into a new table with `CREATE TABLE` and parameterized `INSERT`, apply targeted `UPDATE` adjustments, and finalize the transaction with **`conn.commit()`**.

Click :ui[Run Python (F9)]{type=button} to aggregate `/DMO/FLIGHT` revenue by carrier, persist the summary into `CARRIER_REVENUE_SUMMARY`, and apply a 5% seasonal adjustment to carrier `UA`:

:::playground{runtime="python" title="Step 3: Aggregations & In-Memory Table DML"}

```python [main.py]
from cfenv import AppEnv
from hdbcli import dbapi

creds = AppEnv().get_service(label="hana").credentials

with dbapi.connect(
    address=creds["host"],
    port=int(creds["port"]),
    user=creds["user"],
    password=creds["password"],
) as conn:
    with conn.cursor() as cur:
        cur.execute(
            "SELECT CARRIER_ID, COUNT(*) AS FLIGHT_COUNT, SUM(SEATS_OCCUPIED) AS TOTAL_PAX, "
            "ROUND(SUM(PRICE * SEATS_OCCUPIED), 2) AS EST_REVENUE "
            "FROM /DMO/FLIGHT GROUP BY CARRIER_ID ORDER BY EST_REVENUE DESC"
        )
        summary_rows = cur.fetchall()

        cur.execute(
            "CREATE TABLE CARRIER_REVENUE_SUMMARY ("
            "CARRIER_ID NVARCHAR(3), FLIGHT_COUNT INTEGER, TOTAL_PAX INTEGER, EST_REVENUE DOUBLE)"
        )
        for row in summary_rows:
            cur.execute(
                "INSERT INTO CARRIER_REVENUE_SUMMARY "
                "(CARRIER_ID, FLIGHT_COUNT, TOTAL_PAX, EST_REVENUE) VALUES (?, ?, ?, ?)",
                row,
            )

        # Apply a 5% seasonal revenue adjustment for carrier UA
        cur.execute(
            "UPDATE CARRIER_REVENUE_SUMMARY SET EST_REVENUE = ROUND(EST_REVENUE * ?, 2) "
            "WHERE CARRIER_ID = ?",
            (1.05, "UA"),
        )
        updated = cur.rowcount
        conn.commit()

        cur.execute(
            "SELECT CARRIER_ID, FLIGHT_COUNT, TOTAL_PAX, EST_REVENUE "
            "FROM CARRIER_REVENUE_SUMMARY ORDER BY EST_REVENUE DESC"
        )
        final_rows = cur.fetchall()

print(f"Updated rows: {updated}")
for carrier, count, pax, rev in final_rows:
    print(f"  {carrier}: flights={count}, passengers={pax}, est_revenue={rev:.2f}")
```

:::

> [!RESULT]
> The console confirms `Updated rows: 1` and displays the committed summary table sorted by estimated revenue:
> ```text
> Updated rows: 1
>   LH: flights=2, passengers=605, est_revenue=431550.00
>   SQ: flights=1, passengers=342, est_revenue=424080.00
>   UA: flights=1, passengers=215, est_revenue=200917.50
> ```

> [!TIP]
> Check `cur.rowcount` right after any `INSERT`, `UPDATE`, or `DELETE` statement to verify how many rows were affected before calling `conn.commit()`. If an exception occurs before `commit()`, you can call `conn.rollback()` to discard uncommitted changes.

---

### Build lazy analytics pipelines with `hana_ml.dataframe.ConnectionContext` {time=4m}

When building analytics and machine learning workflows against **SAP HANA Cloud**, the Python Machine Learning Client (**`hana_ml`**) lets you compose DataFrame transformations without pulling large tables into Python memory. Methods such as `.table()`, `.filter()`, `.select()`, and `.sort()` build a **lazy** SQL specification that stays inside **SAP HANA Cloud** until you explicitly invoke an action like `.count()` or `.collect()`.

Walk through how each stage of a `hana_ml` pipeline translates to server-side execution:

:::walkthrough
```python
from cfenv import AppEnv
from hana_ml.dataframe import ConnectionContext

creds = AppEnv().get_service(label="hana").credentials

with ConnectionContext(
    address=creds["host"],
    port=int(creds["port"]),
    user=creds["user"],
    password=creds["password"],
) as cc:
    flights_df = cc.table("/DMO/FLIGHT")
    high_fare_df = (
        flights_df
        .filter("PRICE >= 700")
        .select("CARRIER_ID", "CONNECTION_ID", "FLIGHT_DATE", "PRICE", "CURRENCY_CODE")
        .sort("PRICE", desc=True)
    )
    print("Matching flights in SAP HANA Cloud:", high_fare_df.count())
    pdf = high_fare_df.collect()
```
1. {1-4} Import `ConnectionContext` from `hana_ml.dataframe` and retrieve **SAP HANA Cloud** credentials dynamically from `VCAP_SERVICES` via `cfenv`.
2. {6-11} Open a `ConnectionContext` with a `with` block so the underlying database session closes automatically when the block exits.
3. {12} Bind a lazy `hana_ml` DataFrame reference to `/DMO/FLIGHT`—no rows are fetched yet.
4. {13-18} Chain `.filter(...)`, `.select(...)`, and `.sort(..., desc=True)` to compose a single pushed-down SQL query (`SELECT ... WHERE ... ORDER BY ...`).
5. {19-20} Trigger execution with `.count()` to check the matching row count in **SAP HANA Cloud**, then call `.collect()` to materialize only the filtered, projected rows into a client-side DataFrame.
:::

Now click :ui[Run Python (F9)]{type=button} to execute the complete `hana_ml` pipeline and inspect the collected table shape and output:

:::playground{runtime="python" title="Step 4: hana_ml DataFrame Filtering, Sorting & Collect"}

```python [main.py]
from cfenv import AppEnv
from hana_ml.dataframe import ConnectionContext

creds = AppEnv().get_service(label="hana").credentials

with ConnectionContext(
    address=creds["host"],
    port=int(creds["port"]),
    user=creds["user"],
    password=creds["password"],
) as cc:
    flights_df = cc.table("/DMO/FLIGHT")
    high_fare_df = (
        flights_df
        .filter("PRICE >= 700")
        .select("CARRIER_ID", "CONNECTION_ID", "FLIGHT_DATE", "PRICE", "CURRENCY_CODE")
        .sort("PRICE", desc=True)
    )

    print("Projected columns:", high_fare_df.columns)
    print("Matching flights in SAP HANA Cloud:", high_fare_df.count())

    pdf = high_fare_df.collect()
    print("Collected shape:", pdf.shape)
    print(pdf)
```

:::

> [!RESULT]
> Only the three flights with `PRICE >= 700` are materialized into Python (`shape: (3, 5)`), sorted from highest to lowest fare:
> ```text
> Projected columns: ['CARRIER_ID', 'CONNECTION_ID', 'FLIGHT_DATE', 'PRICE', 'CURRENCY_CODE']
> Matching flights in SAP HANA Cloud: 3
> Collected shape: (3, 5)
> CARRIER_ID | CONNECTION_ID | FLIGHT_DATE | PRICE  | CURRENCY_CODE
> -----------+---------------+-------------+--------+--------------
> SQ         | 0012          | 2027-02-20  | 1240.0 | SGD
> UA         | 0059          | 2027-02-25  | 890.0  | USD
> LH         | 0402          | 2027-03-01  | 745.0  | EUR
> ```

:ask[What is the difference between a lazy hana_ml DataFrame and the DataFrame returned by .collect()?]

---

### Structure multi-file Python modules and export analytics as JSON & CSV {time=3m}

Production analytics services on **Cloud Foundry runtime on SAP platform** separate database queries from reusable KPI math and serialization helpers. Putting pure functions in a dedicated module such as `kpi_utils.py` makes your statistical calculations and export formatters easy to reuse and unit-test independently of **SAP HANA Cloud**.

Switch between the **`kpi_utils.py`** and **`main.py`** tabs below, then click :ui[Run Python (F9)]{type=button} to compute fare statistics with Python's `statistics` module and export the dataset as both pretty-printed JSON and CSV:

:::playground{runtime="python" title="Step 5: Multi-File Python Modules (kpi_utils.py + main.py)"}

```python [kpi_utils.py]
import json
import statistics


def summarize_fares(records):
    fares = [r["price"] for r in records]
    return {
        "flight_count": len(fares),
        "mean_fare": round(statistics.mean(fares), 2),
        "median_fare": round(statistics.median(fares), 2),
        "stdev_fare": round(statistics.stdev(fares), 2),
        "max_fare": max(fares),
    }


def export_json(summary, records):
    return json.dumps({"summary": summary, "flights": records}, indent=2)


def export_csv(records, columns):
    lines = [",".join(columns)]
    for rec in records:
        lines.append(",".join(str(rec[col]) for col in columns))
    return "\n".join(lines)
```

```python [main.py]
from cfenv import AppEnv
from hdbcli import dbapi
from kpi_utils import summarize_fares, export_json, export_csv

creds = AppEnv().get_service(label="hana").credentials

with dbapi.connect(
    address=creds["host"],
    port=int(creds["port"]),
    user=creds["user"],
    password=creds["password"],
) as conn:
    with conn.cursor() as cur:
        cur.execute(
            "SELECT CARRIER_ID, CONNECTION_ID, PRICE, CURRENCY_CODE, SEATS_OCCUPIED, SEATS_MAX "
            "FROM /DMO/FLIGHT ORDER BY PRICE DESC"
        )
        rows = cur.fetchall()

records = [
    {
        "carrier_id": r[0],
        "connection_id": r[1],
        "price": r[2],
        "currency": r[3],
        "load_pct": round((r[4] / r[5]) * 100, 2),
    }
    for r in rows
]

summary = summarize_fares(records)
print("=== JSON Export ===")
print(export_json(summary, records))
print("\n=== CSV Export ===")
print(export_csv(records, ["carrier_id", "connection_id", "price", "currency", "load_pct"]))
```

:::

> [!RESULT]
> The console outputs a pretty-printed JSON payload whose `summary` reports `flight_count: 4`, `mean_fare: 888.75`, `median_fare: 817.5`, `stdev_fare: 250.08`, and `max_fare: 1240.0`, followed by the 5-column CSV export:
> ```text
> === CSV Export ===
> carrier_id,connection_id,price,currency,load_pct
> SQ,0012,1240.0,SGD,90.0
> UA,0059,890.0,USD,74.14
> LH,0402,745.0,EUR,93.94
> LH,0400,680.0,EUR,89.39
> ```

> [!TIP]
> Edit `kpi_utils.py` to add `"min_fare": min(fares)` to `summarize_fares` and press :kbd[F9]—the sandbox automatically reloads local workspace modules on every run.

---

### Complete the Carrier Load-Factor Analytics Challenge {time=3m}

Put your **SAP HANA Cloud** SQL and Python skills together by implementing two functions that identify high-utilization airlines in `/DMO/FLIGHT`:

1. **`calc_load_factor(seats_occupied, seats_max)`**: guard against division by zero by returning `0.0` when `seats_max <= 0`; otherwise return `round((seats_occupied / seats_max) * 100, 2)`.
2. **`get_high_load_carriers(conn, min_load_pct=80.0)`**: query `/DMO/FLIGHT` with `SELECT CARRIER_ID, SUM(SEATS_OCCUPIED), SUM(SEATS_MAX) FROM /DMO/FLIGHT GROUP BY CARRIER_ID`, calculate each carrier's `load_factor_pct` using `calc_load_factor`, keep only carriers where `load_factor_pct >= min_load_pct`, and return a list of dictionaries (`carrier_id`, `seats_occupied`, `seats_max`, `load_factor_pct`) sorted by `load_factor_pct` descending.

Complete both `TODO` blocks in the editor below and click :ui[Run Python (F9)]{type=button} to verify your output (`Zero-capacity guard: 0.0`, followed by `LH` at `91.67%` and `SQ` at `90.0%`, with `UA` at `74.14%` filtered out):

:::playground{runtime="python" title="Step 6: Carrier Load-Factor Challenge"}

```python [main.py]
import json
from cfenv import AppEnv
from hdbcli import dbapi


def calc_load_factor(seats_occupied, seats_max):
    # TODO: Return 0.0 when seats_max <= 0, otherwise round((seats_occupied / seats_max) * 100, 2)
    return 0.0


def get_high_load_carriers(conn, min_load_pct=80.0):
    # TODO: Query /DMO/FLIGHT grouped by CARRIER_ID, compute load_factor_pct,
    # filter carriers with load_factor_pct >= min_load_pct, and sort descending.
    return []


creds = AppEnv().get_service(label="hana").credentials
with dbapi.connect(
    address=creds["host"],
    port=int(creds["port"]),
    user=creds["user"],
    password=creds["password"],
) as conn:
    print("Zero-capacity guard:", calc_load_factor(10, 0))
    print("High-load carriers:", json.dumps(get_high_load_carriers(conn, 80.0)))
```

:::

When your output matches the expected result, paste your completed `calc_load_factor` and `get_high_load_carriers` functions into the **Code Check** box below to submit your solution.

:::hint
Inside `get_high_load_carriers`, open a cursor with `with conn.cursor() as cur:`, run `SELECT CARRIER_ID, SUM(SEATS_OCCUPIED), SUM(SEATS_MAX) FROM /DMO/FLIGHT GROUP BY CARRIER_ID`, and sort the filtered dictionaries with `sorted(results, key=lambda r: r["load_factor_pct"], reverse=True)`.
:::

:::solution

```python
import json
from cfenv import AppEnv
from hdbcli import dbapi


def calc_load_factor(seats_occupied, seats_max):
    if seats_max <= 0:
        return 0.0
    return round((seats_occupied / seats_max) * 100, 2)


def get_high_load_carriers(conn, min_load_pct=80.0):
    with conn.cursor() as cur:
        cur.execute(
            "SELECT CARRIER_ID, SUM(SEATS_OCCUPIED), SUM(SEATS_MAX) "
            "FROM /DMO/FLIGHT GROUP BY CARRIER_ID"
        )
        rows = cur.fetchall()

    results = []
    for carrier_id, occupied, max_seats in rows:
        load_pct = calc_load_factor(occupied, max_seats)
        if load_pct >= min_load_pct:
            results.append({
                "carrier_id": carrier_id,
                "seats_occupied": occupied,
                "seats_max": max_seats,
                "load_factor_pct": load_pct,
            })

    return sorted(results, key=lambda r: r["load_factor_pct"], reverse=True)


creds = AppEnv().get_service(label="hana").credentials
with dbapi.connect(
    address=creds["host"],
    port=int(creds["port"]),
    user=creds["user"],
    password=creds["password"],
) as conn:
    print("Zero-capacity guard:", calc_load_factor(10, 0))
    print("High-load carriers:", json.dumps(get_high_load_carriers(conn, 80.0)))
```

:::

> [!RESULT]
> With both functions implemented, the console prints:
> ```text
> Zero-capacity guard: 0.0
> High-load carriers: [{"carrier_id":"LH","load_factor_pct":91.67,"seats_max":660,"seats_occupied":605},{"carrier_id":"SQ","load_factor_pct":90.0,"seats_max":380,"seats_occupied":342}]
> ```

> [!TROUBLESHOOT] `ZeroDivisionError` or unsorted carrier results
> Make sure `calc_load_factor` checks `if seats_max <= 0: return 0.0` before dividing, and pass `reverse=True` to `sorted(...)` so the highest load-factor carrier (`LH` at `91.67%`) appears before `SQ` (`90.0%`).
