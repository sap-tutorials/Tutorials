---
parser: v2
auto_validation: true
primary_tag: business-development>sap-business-ai-platform
tags:
  - tutorial>advanced
  - business-development>sap-business-ai-platform
  - sap-cloud-application-programming-model
  - technology-platform>sap-business-ai-platform--abap-environment
  - python
  - node-js
  - odata
time: 30
author_name: Thomas Jung
author_profile: https://github.com/jung-thomas
testedWith:
  "@sap/cds": "10.x"
  Python: "3.12 (Pure-Rust WASM Sandbox)"
  "ABAP Cloud": "/DMO/ Flight RAP OData V4"
---

# Build an End-to-End Side-by-Side Extension on the Virtual SAP Business AI Platform Mesh

<!-- description -->Trace and build a zero-trust, multi-runtime side-by-side extension connecting OAuth 2.0 (XSUAA), AppRouter, Destination service, CAP Node.js, ABAP Cloud `/DMO/FLIGHT` RAP OData V4, and Python SAP HANA Cloud Vector Engine with SAP Generative AI Hub directly in your browser.

## You will learn

- How zero-trust requests traverse **OAuth 2.0 service on SAP platform** (XSUAA), **AppRouter** (`xs-app.json`), and **Destination service on SAP platform** into **CAP Node.js**
- How to bridge a CAP Node.js handler to **ABAP Cloud** `/DMO/FLIGHT` RAP OData V4 using `cds.connect.to('abap-flight-rap')` and inspect the live 6-hop Mesh trace
- How to route and invoke a **Python** microservice backed by **SAP HANA Cloud** Vector Engine (`SAP_DOCS_VECTORS`) and **SAP Generative AI Hub** over the Virtual Mesh
- How a Python worker consumes live **CAP OData V4** endpoints using `requests.get` and summarizes inventory with `gen_ai_hub`
- How to package all modules and managed services in `mta.yaml` and export the complete Multi-Target Application to **SAP Business Application Studio** or **Visual Studio Code**

## Prerequisites

- Any modern desktop or mobile web browser with WebAssembly enabled (no cloud trial account or local SDK installation required)
- Optional: complete :tutorial[platform-playground-cap-handlers]{label="Implement CAP Node.js Service Handlers, RBAC, and CAP 10 Clean-Core Rules in Your Browser"}
- Optional: complete :tutorial[platform-playground-python-genai-rag]{label="Build a Semantic RAG Pipeline with SAP HANA Cloud Vector Engine and SAP Generative AI Hub"}
- Optional: complete :tutorial[platform-playground-simulator]{label="Simulate SAP Business AI Platform Accounts, AppRouter, OAuth 2.0, and MTA Deploys in Your Browser"}

---

### Trace a zero-trust request through OAuth 2.0 (XSUAA) and AppRouter into CAP {time=5m}

Every production side-by-side extension on **SAP Business AI Platform** starts at an **Application Router** (`xs-app.json`) backed by **OAuth 2.0 service on SAP platform** (`xs-security.json`) and **Destination service on SAP platform**. Instead of exposing your CAP Node.js backend directly to the internet, AppRouter authenticates the caller, verifies OAuth 2.0 scopes, rewrites the URL path, and forwards the exchanged token to the target destination.

In the sandbox below, `xs-app.json` protects `/api/catalog/*` with HTTP-method scopes (`GET` allows `Viewer` or `Admin`, while `POST` requires `Admin`) and reserves `/api/admin/*` strictly for `Admin`. Inside CAP, `srv/cat-service.cds` applies defense-in-depth with `requires: 'authenticated-user'` and `@restrict`.

1. Click :ui[Run Mesh Trace (F9)]{type=button} (or press :kbd[F9]) with the default `admin` persona on `GET /api/catalog/Books` to watch all four hops execute.
2. Switch the persona selector to `anonymous` and press :kbd[F9] — AppRouter blocks the unauthenticated caller at Hop 2 with **HTTP 401 Unauthorized** before CAP is ever reached.
3. Switch the persona selector to `viewer` and press :kbd[F9] on `GET /api/catalog/Books` (**HTTP 200 OK**). Then change the request to `GET /api/admin/Books` or `POST /api/catalog/Books` and press :kbd[F9] — AppRouter rejects the request at Hop 2 with **HTTP 403 Forbidden** because the `viewer` JWT lacks `bookshop-mesh.Admin`.

:::playground{runtime="mesh" title="Step 1: AppRouter -> OAuth 2.0 -> Destination -> CAP" request="GET /api/catalog/Books" persona="admin"}

```json [xs-app.json]
{
  "welcomeFile": "/index.html",
  "authenticationMethod": "route",
  "routes": [
    {
      "source": "^/api/admin/(.*)$",
      "target": "/odata/v4/catalog/$1",
      "destination": "cap-bookshop",
      "authenticationType": "xsuaa",
      "scope": "$XSAPPNAME.Admin"
    },
    {
      "source": "^/api/catalog/(.*)$",
      "target": "/odata/v4/catalog/$1",
      "destination": "cap-bookshop",
      "authenticationType": "xsuaa",
      "scope": {
        "GET": ["$XSAPPNAME.Viewer", "$XSAPPNAME.Admin"],
        "POST": "$XSAPPNAME.Admin"
      }
    }
  ]
}
```

```json [xs-security.json]
{
  "xsappname": "bookshop-mesh",
  "tenant-mode": "dedicated",
  "scopes": [
    { "name": "$XSAPPNAME.Viewer", "description": "Read Bookshop catalog" },
    { "name": "$XSAPPNAME.Admin", "description": "Manage Bookshop catalog" }
  ],
  "role-templates": [
    { "name": "Viewer", "scope-references": ["$XSAPPNAME.Viewer"] },
    { "name": "Admin", "scope-references": ["$XSAPPNAME.Viewer", "$XSAPPNAME.Admin"] }
  ],
  "oauth2-configuration": {
    "redirect-uris": ["https://*.cfapps.eu10.hana.ondemand.com/**"]
  }
}
```

```cds [db/schema.cds]
namespace my.bookshop;

entity Books {
  key ID : Integer;
  title  : String(111);
  stock  : Integer;
  price  : Decimal(9,2);
}
```

```cds [srv/cat-service.cds]
using { my.bookshop as my } from '../db/schema';

service CatalogService @(path: '/odata/v4/catalog', requires: 'authenticated-user') {
  @restrict: [
    { grant: ['READ'], to: 'viewer' },
    { grant: '*', to: 'admin' }
  ]
  entity Books as projection on my.Books;
}
```

:::

> [!IMPORTANT]
> Enforcing scopes at **both** AppRouter (`xs-app.json`) and CAP (`@requires` / `@restrict`) gives you zero-trust defense in depth. Even if an internal service calls CAP directly without traversing AppRouter, CAP still validates the bearer JWT before executing any CQL query.

> [!RESULT]
> With `admin` on `GET /api/catalog/Books`, the Mesh Hop Trace records **4 hops** and returns **HTTP 200** with 5 seeded `Books` rows (starting with `Wuthering Heights` and `Jane Eyre`):
> 1. **OAuth 2.0 service on SAP platform (XSUAA)** — mints JWT for `admin@sap.example` with scopes `[bookshop-mesh.Admin, bookshop-mesh.Viewer, openid, uaa.user]`
> 2. **AppRouter (`xs-app.json`)** — matches `^/api/catalog/(.*)$` and rewrites to `/odata/v4/catalog/Books`
> 3. **Destination service on SAP platform** — resolves `cap-bookshop` using `OAuth2UserTokenExchange`
> 4. **CAP Node.js Runtime** — serves `GET /odata/v4/catalog/Books` (`HTTP 200`)
>
> Switching to `anonymous` stops at Hop 2 with **HTTP 401** (`APPROUTER_UNAUTHORIZED`). Switching to `viewer` returns **HTTP 200** on `GET /api/catalog/Books` (4 hops) and stops at Hop 2 with **HTTP 403** (`APPROUTER_FORBIDDEN`) on `GET /api/admin/Books` or `POST /api/catalog/Books`.

:ask[How does OAuth2UserTokenExchange differ from OAuth2ClientCredentials in Destination service on SAP platform?]

---

### Bridge CAP Node.js to ABAP Cloud `/DMO/FLIGHT` RAP OData V4 via `cds.connect.to` {time=6m}

Clean-core side-by-side extensions keep custom orchestration outside the core ERP system and consume released **ABAP Cloud** OData V4 APIs over destinations. In CAP Node.js, you call `await cds.connect.to('abap-flight-rap')` inside a custom `this.on('READ', ...)` handler, fetch remote rows from `/DMO/FLIGHT`, and compute derived fields (such as `SEATS_FREE`) before returning a clean OData V4 payload to the caller.

Notice two architectural details in the workspace below:

1. `mta.yaml` declares the **Cloud Foundry runtime on SAP platform** modules (`flight-ext-approuter` and `flight-ext-srv`) and binds them to `xsuaa` and `destination` managed services.
2. `xs-app.json` maps `^/api/flights/(.*)$` to `/odata/v4/ext/$1` on destination `cap-bookshop` with scope `$XSAPPNAME.Admin`, while `srv/flight-ext.js` reaches across the Virtual Mesh to `abap-flight-rap` via `abap.get('/odata/v4/dmo/FLIGHT?$top=3')`.

Click :ui[Run Mesh Trace (F9)]{type=button} to execute the full **6-hop** side-by-side extension from AppRouter through CAP Node.js into ABAP Cloud `/DMO/FLIGHT`:

:::playground{runtime="mesh" title="Step 2: 6-Hop Side-by-Side Extension (AppRouter -> CAP -> ABAP /DMO/FLIGHT)" request="GET /api/flights/TopFlights" persona="admin"}

```yaml [mta.yaml]
_schema-version: "3.3.0"
ID: flight-extension-mta
version: 1.0.0
description: Side-by-side CAP extension bridging ABAP Cloud /DMO/FLIGHT on SAP Business AI Platform
modules:
  - name: flight-ext-approuter
    type: approuter.nodejs
    path: router
    build-parameters:
      builder: npm
    requires:
      - name: flight-ext-xsuaa
      - name: flight-ext-destination
      - name: flight-ext-srv-api
        group: destinations
        properties:
          name: cap-bookshop
          forwardAuthToken: true
  - name: flight-ext-srv
    type: nodejs
    path: srv
    build-parameters:
      builder: npm-ci
    parameters:
      memory: 512M
    provides:
      - name: flight-ext-srv-api
    requires:
      - name: flight-ext-xsuaa
      - name: flight-ext-destination
resources:
  - name: flight-ext-xsuaa
    type: org.cloudfoundry.managed-service
    parameters:
      service: xsuaa
      service-plan: application
      path: ./xs-security.json
  - name: flight-ext-destination
    type: org.cloudfoundry.managed-service
    parameters:
      service: destination
      service-plan: lite
```

```json [xs-app.json]
{
  "welcomeFile": "/index.html",
  "authenticationMethod": "route",
  "routes": [
    {
      "source": "^/api/flights/(.*)$",
      "target": "/odata/v4/ext/$1",
      "destination": "cap-bookshop",
      "authenticationType": "xsuaa",
      "scope": "$XSAPPNAME.Admin"
    }
  ]
}
```

```json [xs-security.json]
{
  "xsappname": "flight-extension-mta",
  "tenant-mode": "dedicated",
  "scopes": [
    { "name": "$XSAPPNAME.Viewer", "description": "Read flight extension catalog" },
    { "name": "$XSAPPNAME.Admin", "description": "Query ABAP Cloud /DMO/FLIGHT RAP OData V4" }
  ],
  "role-templates": [
    { "name": "Viewer", "scope-references": ["$XSAPPNAME.Viewer"] },
    { "name": "Admin", "scope-references": ["$XSAPPNAME.Viewer", "$XSAPPNAME.Admin"] }
  ]
}
```

```cds [srv/flight-ext.cds]
service FlightExtService @(path: '/odata/v4/ext', requires: 'admin') {
  @cds.persistence.skip
  entity TopFlights {
    key CARRIER_ID     : String(3);
    key CONNECTION_ID  : String(4);
    key FLIGHT_DATE    : String(10);
        PRICE          : Decimal(9,2);
        CURRENCY_CODE  : String(3);
        SEATS_MAX      : Integer;
        SEATS_OCCUPIED : Integer;
        SEATS_FREE     : Integer;
  }
}
```

```js [srv/flight-ext.js]
const cds = require('@sap/cds');

module.exports = cds.service.impl(async function () {
  this.on('READ', 'TopFlights', async () => {
    const abap = await cds.connect.to('abap-flight-rap');
    const result = await abap.get('/odata/v4/dmo/FLIGHT?$top=3');
    const flights = result.value || [];
    console.log(`Bridged ${flights.length} flight(s) from ABAP Cloud /DMO/FLIGHT`);
    return flights.map((row) => ({
      CARRIER_ID: row.CARRIER_ID,
      CONNECTION_ID: row.CONNECTION_ID,
      FLIGHT_DATE: row.FLIGHT_DATE,
      PRICE: row.PRICE,
      CURRENCY_CODE: row.CURRENCY_CODE,
      SEATS_MAX: row.SEATS_MAX,
      SEATS_OCCUPIED: row.SEATS_OCCUPIED,
      SEATS_FREE: (row.SEATS_MAX || 0) - (row.SEATS_OCCUPIED || 0)
    }));
  });
});
```

:::

> [!RESULT]
> Running as `admin` returns **HTTP 200** with 3 enriched `/DMO/FLIGHT` rows (`LH 0400` with `SEATS_FREE: 35`, `LH 0402` with `SEATS_FREE: 20`, and `SQ 0012` with `SEATS_FREE: 38`) and a **6-hop Mesh Trace**:
> 1. **OAuth 2.0 service on SAP platform (XSUAA)** — mints `admin` JWT (`flight-extension-mta.Admin`)
> 2. **AppRouter (`xs-app.json`)** — rewrites `GET /api/flights/TopFlights` to `/odata/v4/ext/TopFlights`
> 3. **Destination service on SAP platform** — resolves `cap-bookshop` (`OAuth2UserTokenExchange`)
> 4. **CAP Node.js Runtime** — invokes `on('READ', 'TopFlights')` in `srv/flight-ext.js`
> 5. **Destination service on SAP platform** — resolves `abap-flight-rap` (`OAuth2ClientCredentials`)
> 6. **ABAP Cloud RAP OData V4** — serves 3 rows from `/DMO/FLIGHT` for `GET /odata/v4/dmo/FLIGHT?$top=3`
>
> Switching to `viewer` stops at Hop 2 with **HTTP 403 Forbidden** because `viewer` lacks `flight-extension-mta.Admin`.

---

### Call a Python SAP HANA Vector & Generative AI Hub microservice from CAP {time=5m}

Enterprise extensions frequently pair a CAP OData V4 service layer with a dedicated **Python** microservice for semantic retrieval and generative AI synthesis. On **SAP Business AI Platform**, the Python service runs alongside CAP, binds to **SAP HANA Cloud** and **SAP Generative AI Hub**, and is exposed through the `python-ai-svc` destination so either AppRouter (`xs-app.json`) or a CAP handler (`await cds.connect.to('python-ai-svc')`) can call it over the Mesh.

In the workspace below, `ai_enrich.py` performs a complete Retrieval-Augmented Generation (RAG) pass:

1. Reads the incoming Mesh request metadata from `MESH_REQUEST_JSON` (including caller identity and optional `?topic=...` query parameter).
2. Embeds the topic via `gen_ai_hub.proxy.native.openai.embeddings` (`text-embedding-3-small`).
3. Queries `SAP_DOCS_VECTORS` in **SAP HANA Cloud** using `COSINE_SIMILARITY(EMBEDDING, TO_REAL_VECTOR(?))` to retrieve the top 2 grounded snippets.
4. Synthesizes a structured JSON recommendation with **SAP Generative AI Hub** (`gpt-4o`) and prints it to `stdout`, which the Virtual Mesh returns as `application/json`.

Click :ui[Run Mesh Trace (F9)]{type=button} to invoke `GET /api/ai/recommend` as the `developer` persona:

:::playground{runtime="mesh" title="Step 3: CAP Calling Python AI Microservice over the Mesh" request="GET /api/ai/recommend" persona="developer"}

```json [xs-app.json]
{
  "welcomeFile": "/index.html",
  "authenticationMethod": "route",
  "routes": [
    {
      "source": "^/api/ai/(.*)$",
      "target": "/ai/$1",
      "destination": "python-ai-svc",
      "authenticationType": "xsuaa",
      "scope": ["$XSAPPNAME.Developer", "$XSAPPNAME.Admin"]
    }
  ]
}
```

```json [xs-security.json]
{
  "xsappname": "ai-enrichment-mesh",
  "tenant-mode": "dedicated",
  "scopes": [
    { "name": "$XSAPPNAME.Developer", "description": "Invoke Python AI & SAP HANA Vector enrichment" },
    { "name": "$XSAPPNAME.Admin", "description": "Administer AI enrichment service" }
  ],
  "role-templates": [
    { "name": "Developer", "scope-references": ["$XSAPPNAME.Developer"] },
    { "name": "Admin", "scope-references": ["$XSAPPNAME.Developer", "$XSAPPNAME.Admin"] }
  ]
}
```

```python [ai_enrich.py]
import json
import os
from hdbcli import dbapi
from gen_ai_hub.proxy.native.openai import embeddings, chat

mesh_req = json.loads(os.environ.get("MESH_REQUEST_JSON", "{}"))
topic = mesh_req.get("query", {}).get(
    "topic",
    "How do side-by-side extensions connect CAP, ABAP Cloud, and SAP HANA Cloud Vector Engine?",
)

emb = embeddings.create(model_name="text-embedding-3-small", input=topic)
query_vec = emb.data[0].embedding

with dbapi.connect(address="sandbox.hana.cloud.sap.internal", port=443, user="DBADMIN", password="pw") as conn:
    cur = conn.cursor()
    cur.execute(
        "SELECT TITLE, CONTENT, COSINE_SIMILARITY(EMBEDDING, TO_REAL_VECTOR(?)) AS SCORE "
        "FROM SAP_DOCS_VECTORS ORDER BY SCORE DESC LIMIT 2",
        (json.dumps(query_vec),),
    )
    hits = cur.fetchall()

sources = [
    {"title": title, "score": round(float(score), 4), "snippet": content}
    for title, content, score in hits
]
context = "\n".join([f"- {s['title']}: {s['snippet']}" for s in sources])

completion = chat.completions.create(
    model_name="gpt-4o",
    messages=[
        {"role": "system", "content": "Recommend clean-core architecture guidance grounded in SAP HANA Cloud vectors."},
        {"role": "user", "content": f"Context:\n{context}\n\nQuestion: {topic}"},
    ],
    temperature=0.0,
)

payload = {
    "service": "python-ai-svc",
    "caller": mesh_req.get("user", "developer@sap.example"),
    "topic": topic,
    "groundedSources": sources,
    "recommendation": completion.choices[0].message.content,
}
print(json.dumps(payload))
```

:::

> [!TIP]
> You can invoke this exact same `python-ai-svc` destination from inside a CAP Node.js service handler with `const ai = await cds.connect.to('python-ai-svc'); const tip = await ai.get('/ai/recommend');` — you will combine both CAP-to-ABAP and CAP-to-Python calls in Step 5.

> [!RESULT]
> Running as `developer` returns **HTTP 200** with structured JSON containing `"service": "python-ai-svc"`, `"caller": "developer@sap.example"`, 2 ranked `groundedSources` from `SAP_DOCS_VECTORS` (`SAP HANA Cloud Vector Engine` and `Multi-Target Applications on Cloud Foundry`), and a grounded `recommendation` from **SAP Generative AI Hub** (`gpt-4o`). The Mesh Hop Trace records **4 hops**:
> 1. **OAuth 2.0 service on SAP platform (XSUAA)** — mints `developer` JWT (`ai-enrichment-mesh.Developer`)
> 2. **AppRouter (`xs-app.json`)** — rewrites `GET /api/ai/recommend` to `/ai/recommend`
> 3. **Destination service on SAP platform** — resolves `python-ai-svc` (`OAuth2ClientCredentials`)
> 4. **Python SAP AI & HANA Runtime** — executes `ai_enrich.py` and returns the JSON payload

---

### Consume live CAP OData V4 from Python using `requests` over the Virtual Mesh {time=5m}

Cross-runtime communication works in both directions. Analytics jobs, scheduled AI workers, and agentic pipelines written in Python often need live transactional data from a CAP OData V4 service without bypassing CAP's domain model, calculated fields, or `@restrict` authorization rules.

Inside the Virtual **SAP Business AI Platform** Mesh, Python's `requests.get('http://cap-bookshop/odata/v4/catalog/Books')` resolves the hostname `cap-bookshop` through **Destination service on SAP platform**, forwards the caller context, and dispatches directly into the CAP Node.js runtime.

Walk through how `briefing.py` bridges Python to CAP OData V4 and summarizes inventory with **SAP Generative AI Hub**:

:::walkthrough

```python
import json
import requests
from gen_ai_hub.proxy.native.openai import chat

resp = requests.get("http://cap-bookshop/odata/v4/catalog/Books")
books = resp.json().get("value", [])

total_units = sum(int(b.get("stock", 0)) for b in books)
low_stock = [b["title"] for b in books if int(b.get("stock", 0)) < 20]
catalog_lines = [f"{b['title']} (stock={b['stock']}, price={b['price']})" for b in books]

completion = chat.completions.create(
    model_name="gpt-4o",
    messages=[
        {"role": "system", "content": "Summarize live CAP Bookshop inventory for operations."},
        {"role": "user", "content": "Books: " + "; ".join(catalog_lines)},
    ],
    temperature=0.0,
)

briefing = {
    "source": "briefing.py -> http://cap-bookshop/odata/v4/catalog/Books",
    "httpStatus": resp.status_code,
    "bookCount": len(books),
    "totalUnitsInStock": total_units,
    "lowStockTitles": low_stock,
    "executiveSummary": completion.choices[0].message.content,
}
print(json.dumps(briefing))
```

1. {1-3} Import standard `json`, the Virtual Mesh `requests` client, and the **SAP Generative AI Hub** OpenAI-compatible `chat` proxy.
2. {5-6} Call `requests.get("http://cap-bookshop/odata/v4/catalog/Books")` over the Virtual Mesh — Destination service resolves `cap-bookshop` and CAP returns the live OData V4 `value` array.
3. {8-10} Compute deterministic inventory KPIs in Python (`total_units`, titles with stock under 20, and compact catalog lines) before sending context to the LLM.
4. {12-19} Pass the live CAP snapshot to `chat.completions.create` (`gpt-4o`, `temperature=0.0`) to synthesize an operations summary.
5. {21-29} Emit a single structured JSON object containing both verified numeric KPIs and the generated `executiveSummary`.

:::

Click :ui[Run Mesh Trace (F9)]{type=button} to trace `GET /ai/bookshop-brief` from AppRouter into Python and back across the Mesh into CAP OData V4:

:::playground{runtime="mesh" title="Step 4: Python Worker Querying CAP OData V4 via requests" request="GET /ai/bookshop-brief" persona="developer"}

```json [xs-app.json]
{
  "welcomeFile": "/index.html",
  "authenticationMethod": "route",
  "routes": [
    {
      "source": "^/ai/(.*)$",
      "target": "/ai/$1",
      "destination": "python-ai-svc",
      "authenticationType": "xsuaa",
      "scope": "$XSAPPNAME.Developer"
    }
  ]
}
```

```json [xs-security.json]
{
  "xsappname": "bookshop-briefing-mesh",
  "tenant-mode": "dedicated",
  "scopes": [
    { "name": "$XSAPPNAME.Developer", "description": "Run Python briefing worker" },
    { "name": "$XSAPPNAME.Viewer", "description": "Read Bookshop catalog" }
  ],
  "role-templates": [
    { "name": "Developer", "scope-references": ["$XSAPPNAME.Developer", "$XSAPPNAME.Viewer"] },
    { "name": "Viewer", "scope-references": ["$XSAPPNAME.Viewer"] }
  ]
}
```

```cds [db/schema.cds]
namespace my.bookshop;

entity Books {
  key ID : Integer;
  title  : String(111);
  descr  : String(500);
  stock  : Integer;
  price  : Decimal(9,2);
}
```

```cds [srv/cat-service.cds]
using { my.bookshop as my } from '../db/schema';

service CatalogService @(path: '/odata/v4/catalog') {
  entity Books as projection on my.Books;
}
```

```python [briefing.py]
import json
import requests
from gen_ai_hub.proxy.native.openai import chat

resp = requests.get("http://cap-bookshop/odata/v4/catalog/Books")
books = resp.json().get("value", [])

total_units = sum(int(b.get("stock", 0)) for b in books)
low_stock = [b["title"] for b in books if int(b.get("stock", 0)) < 20]
catalog_lines = [f"{b['title']} (stock={b['stock']}, price={b['price']})" for b in books]

completion = chat.completions.create(
    model_name="gpt-4o",
    messages=[
        {"role": "system", "content": "Summarize live CAP Bookshop inventory for operations."},
        {"role": "user", "content": "Books: " + "; ".join(catalog_lines)},
    ],
    temperature=0.0,
)

briefing = {
    "source": "briefing.py -> http://cap-bookshop/odata/v4/catalog/Books",
    "httpStatus": resp.status_code,
    "bookCount": len(books),
    "totalUnitsInStock": total_units,
    "lowStockTitles": low_stock,
    "executiveSummary": completion.choices[0].message.content,
}
print(json.dumps(briefing))
```

:::

> [!RESULT]
> Running as `developer` returns **HTTP 200** with `"bookCount": 5`, `"totalUnitsInStock": 933`, `"lowStockTitles": ["Wuthering Heights", "Jane Eyre"]`, and a grounded `executiveSummary` across **6 Mesh hops**:
> 1. **OAuth 2.0 service on SAP platform (XSUAA)** — mints `developer` JWT (`bookshop-briefing-mesh.Developer`, `bookshop-briefing-mesh.Viewer`)
> 2. **AppRouter (`xs-app.json`)** — routes `GET /ai/bookshop-brief` to destination `python-ai-svc`
> 3. **Destination service on SAP platform** — resolves `python-ai-svc` (`OAuth2ClientCredentials`)
> 4. **Python SAP AI & HANA Runtime** — runs `briefing.py` and invokes `requests.get("http://cap-bookshop/odata/v4/catalog/Books")`
> 5. **Destination service on SAP platform** — resolves `cap-bookshop` (`OAuth2UserTokenExchange`)
> 6. **CAP Node.js Runtime** — serves `GET /odata/v4/catalog/Books` (`HTTP 200`) back to Python

:ask[Why should a Python AI microservice read CAP OData V4 APIs instead of querying CAP database tables directly?]

---

### Package the full multi-runtime extension with `mta.yaml` and export to SAP Business Application Studio / VS Code {time=4m}

Now bring all four layers together into a single deployable **Multi-Target Application (MTA)** for **Cloud Foundry runtime on SAP platform**:

- **`mesh-approuter`** (`approuter.nodejs`) terminates incoming traffic, enforces `xs-security.json` scopes via `xs-app.json`, and binds destinations for both `mesh-cap-srv` (`cap-bookshop`) and `mesh-python-ai` (`python-ai-svc`) with `forwardAuthToken: true`.
- **`mesh-cap-srv`** (`nodejs`) hosts `FlightExtService`, whose `on('READ', 'TopFlights')` handler calls **both** `abap-flight-rap` (`/DMO/FLIGHT`) and `python-ai-svc` (`/ai/recommend`) in a single orchestrated request.
- **`mesh-python-ai`** (`python`) queries `SAP_DOCS_VECTORS` in **SAP HANA Cloud** and synthesizes an `AI_NOTE` via **SAP Generative AI Hub**.
- **Shared resources** (`mesh-hana`, `mesh-xsuaa`, `mesh-destination`) wire service bindings deterministically during `mbt build` and `cf deploy`.

1. Click :ui[Run Mesh Trace (F9)]{type=button} on `GET /api/flights/TopFlights` as `admin` to observe all **8 hops** across OAuth 2.0, AppRouter, Destination service, CAP Node.js, ABAP Cloud `/DMO/FLIGHT`, and Python SAP AI & HANA Runtime.
2. Click :ui[Open in Full SAP Business AI Platform Playground]{type=button} in the sandbox toolbar to inspect the full `mta.yaml` dependency graph, `VCAP_SERVICES` bindings, and interactive `mbt`/`cf` CLI simulator side by side.
3. Click :ui[Export .zip]{type=button} to download the complete multi-file MTA archive and open it directly in **SAP Business Application Studio** or **Visual Studio Code** for deployment with `mbt build` and `cf deploy`.

:::playground{runtime="mesh" title="Step 5: Complete Multi-Runtime MTA Extension" request="GET /api/flights/TopFlights" persona="admin"}

```yaml [mta.yaml]
_schema-version: "3.3.0"
ID: sap-mesh-extension
version: 1.0.0
description: Multi-runtime side-by-side extension combining AppRouter, CAP Node.js, Python AI, and ABAP Cloud
modules:
  - name: mesh-approuter
    type: approuter.nodejs
    path: router
    build-parameters:
      builder: npm
    requires:
      - name: mesh-xsuaa
      - name: mesh-destination
      - name: mesh-cap-api
        group: destinations
        properties:
          name: cap-bookshop
          forwardAuthToken: true
      - name: mesh-python-api
        group: destinations
        properties:
          name: python-ai-svc
          forwardAuthToken: true
  - name: mesh-cap-srv
    type: nodejs
    path: srv
    build-parameters:
      builder: npm-ci
    parameters:
      memory: 512M
    provides:
      - name: mesh-cap-api
    requires:
      - name: mesh-hana
      - name: mesh-xsuaa
      - name: mesh-destination
  - name: mesh-python-ai
    type: python
    path: ai
    build-parameters:
      builder: custom
      commands:
        - pip install -r requirements.txt
    parameters:
      memory: 512M
    provides:
      - name: mesh-python-api
    requires:
      - name: mesh-hana
      - name: mesh-xsuaa
resources:
  - name: mesh-hana
    type: com.sap.xs.hdi-container
    parameters:
      service: hana
      service-plan: hdi-shared
  - name: mesh-xsuaa
    type: org.cloudfoundry.managed-service
    parameters:
      service: xsuaa
      service-plan: application
      path: ./xs-security.json
  - name: mesh-destination
    type: org.cloudfoundry.managed-service
    parameters:
      service: destination
      service-plan: lite
```

```json [xs-app.json]
{
  "welcomeFile": "/index.html",
  "authenticationMethod": "route",
  "routes": [
    {
      "source": "^/api/flights/(.*)$",
      "target": "/odata/v4/ext/$1",
      "destination": "cap-bookshop",
      "authenticationType": "xsuaa",
      "scope": "$XSAPPNAME.Admin"
    },
    {
      "source": "^/api/ai/(.*)$",
      "target": "/ai/$1",
      "destination": "python-ai-svc",
      "authenticationType": "xsuaa",
      "scope": ["$XSAPPNAME.Developer", "$XSAPPNAME.Admin"]
    }
  ]
}
```

```json [xs-security.json]
{
  "xsappname": "sap-mesh-extension",
  "tenant-mode": "dedicated",
  "scopes": [
    { "name": "$XSAPPNAME.Developer", "description": "Invoke Python AI enrichment" },
    { "name": "$XSAPPNAME.Admin", "description": "Access ABAP Cloud /DMO/FLIGHT extension and AI enrichment" }
  ],
  "role-templates": [
    { "name": "Developer", "scope-references": ["$XSAPPNAME.Developer"] },
    { "name": "Admin", "scope-references": ["$XSAPPNAME.Developer", "$XSAPPNAME.Admin"] }
  ],
  "oauth2-configuration": {
    "redirect-uris": ["https://*.cfapps.eu10.hana.ondemand.com/**"]
  }
}
```

```cds [srv/flight-ext.cds]
service FlightExtService @(path: '/odata/v4/ext', requires: 'admin') {
  @cds.persistence.skip
  entity TopFlights {
    key CARRIER_ID    : String(3);
    key CONNECTION_ID : String(4);
    key FLIGHT_DATE   : String(10);
        PRICE         : Decimal(9,2);
        CURRENCY_CODE : String(3);
        AI_NOTE       : String(500);
  }
}
```

```js [srv/flight-ext.js]
const cds = require('@sap/cds');

module.exports = cds.service.impl(async function () {
  this.on('READ', 'TopFlights', async () => {
    const abap = await cds.connect.to('abap-flight-rap');
    const ai = await cds.connect.to('python-ai-svc');

    const abapRes = await abap.get('/odata/v4/dmo/FLIGHT?$top=3');
    const aiRes = await ai.get('/ai/recommend');
    const aiNote = aiRes.recommendation || 'Enriched via SAP Generative AI Hub';

    console.log(`Combined ${(abapRes.value || []).length} ABAP Cloud flights with Python AI guidance`);
    return (abapRes.value || []).map((row) => ({
      CARRIER_ID: row.CARRIER_ID,
      CONNECTION_ID: row.CONNECTION_ID,
      FLIGHT_DATE: row.FLIGHT_DATE,
      PRICE: row.PRICE,
      CURRENCY_CODE: row.CURRENCY_CODE,
      AI_NOTE: aiNote
    }));
  });
});
```

```python [ai_enrich.py]
import json
from hdbcli import dbapi
from gen_ai_hub.proxy.native.openai import embeddings, chat

query = "Best practices for multi-runtime CAP and ABAP Cloud extensions"
emb = embeddings.create(model_name="text-embedding-3-small", input=query)
query_vec = emb.data[0].embedding

with dbapi.connect(address="sandbox.hana.cloud.sap.internal", port=443, user="DBADMIN", password="pw") as conn:
    cur = conn.cursor()
    cur.execute(
        "SELECT TITLE, CONTENT, COSINE_SIMILARITY(EMBEDDING, TO_REAL_VECTOR(?)) AS SCORE "
        "FROM SAP_DOCS_VECTORS ORDER BY SCORE DESC LIMIT 2",
        (json.dumps(query_vec),),
    )
    hits = cur.fetchall()

context = "\n".join([f"- {t}: {c}" for t, c, _ in hits])
completion = chat.completions.create(
    model_name="gpt-4o",
    messages=[
        {"role": "system", "content": "Give one concise extension insight grounded in SAP HANA Cloud vectors."},
        {"role": "user", "content": f"Context:\n{context}\n\nQuestion: {query}"},
    ],
    temperature=0.0,
)

print(json.dumps({
    "service": "python-ai-svc",
    "sources": [t for t, _, _ in hits],
    "recommendation": completion.choices[0].message.content,
}))
```

:::

> [!IMPORTANT]
> Setting `forwardAuthToken: true` on `mesh-approuter`'s destination bindings in `mta.yaml` ensures AppRouter propagates the caller's OAuth 2.0 JWT to `mesh-cap-srv` and `mesh-python-ai` so downstream `@requires` checks and audit logs preserve the original user identity.

> [!RESULT]
> Running `GET /api/flights/TopFlights` as `admin` validates `mta.yaml` with zero warnings, returns **HTTP 200** with 3 ABAP Cloud flights each enriched with an `AI_NOTE` from **SAP Generative AI Hub**, and records an **8-hop Mesh Trace**:
> 1. **OAuth 2.0 service on SAP platform (XSUAA)** — mints `admin` JWT
> 2. **AppRouter (`xs-app.json`)** — rewrites to `/odata/v4/ext/TopFlights`
> 3. **Destination service on SAP platform** — resolves `cap-bookshop` (`OAuth2UserTokenExchange`)
> 4. **CAP Node.js Runtime** — executes `FlightExtService` `on('READ', 'TopFlights')`
> 5. **Destination service on SAP platform** — resolves `abap-flight-rap` (`OAuth2ClientCredentials`)
> 6. **ABAP Cloud RAP OData V4** — serves 3 rows from `/DMO/FLIGHT`
> 7. **Destination service on SAP platform** — resolves `python-ai-svc` (`OAuth2ClientCredentials`)
> 8. **Python SAP AI & HANA Runtime** — runs `ai_enrich.py` against `SAP_DOCS_VECTORS` and **SAP Generative AI Hub**

---

### Complete the Full-Stack Side-by-Side Extension Challenge {time=5m}

Put everything together by completing the CAP Node.js handler in `srv/flight-ext.js` so `GET /api/flights/LufthansaFlights` returns only Lufthansa (`CARRIER_ID eq 'LH'`) flights from **ABAP Cloud** `/DMO/FLIGHT`:

- Connect to the `abap-flight-rap` destination using `await cds.connect.to('abap-flight-rap')`.
- Query `"/odata/v4/dmo/FLIGHT?$filter=CARRIER_ID eq 'LH'"` using `await abap.get(...)`.
- Return an array of objects containing `CARRIER_ID`, `CONNECTION_ID`, `FLIGHT_DATE`, `PRICE`, and `CURRENCY_CODE`.

1. Edit `srv/flight-ext.js` in the sandbox below to replace the `TODO` placeholder and click :ui[Run Mesh Trace (F9)]{type=button} as `admin`.
2. Verify that the Mesh Hop Trace expands from 4 hops to **6 hops** (reaching **ABAP Cloud RAP OData V4** `/DMO/FLIGHT`) and returns exactly 2 rows (`LH 0400` at `680 EUR` and `LH 0402` at `745 EUR`).
3. Switch to `viewer` (expect **HTTP 403**) and `anonymous` (expect **HTTP 401**) to confirm zero-trust protection remains intact, then paste your completed `srv/flight-ext.js` into the **Code Check** box below.

:::playground{runtime="mesh" title="Step 6: Authorized Carrier Filter Extension Challenge" request="GET /api/flights/LufthansaFlights" persona="admin"}

```json [xs-app.json]
{
  "welcomeFile": "/index.html",
  "authenticationMethod": "route",
  "routes": [
    {
      "source": "^/api/flights/(.*)$",
      "target": "/odata/v4/ext/$1",
      "destination": "cap-bookshop",
      "authenticationType": "xsuaa",
      "scope": "$XSAPPNAME.Admin"
    }
  ]
}
```

```json [xs-security.json]
{
  "xsappname": "carrier-filter-ext",
  "tenant-mode": "dedicated",
  "scopes": [
    { "name": "$XSAPPNAME.Viewer", "description": "Read public catalog" },
    { "name": "$XSAPPNAME.Admin", "description": "Query authorized Lufthansa flights from ABAP Cloud" }
  ],
  "role-templates": [
    { "name": "Viewer", "scope-references": ["$XSAPPNAME.Viewer"] },
    { "name": "Admin", "scope-references": ["$XSAPPNAME.Viewer", "$XSAPPNAME.Admin"] }
  ]
}
```

```cds [srv/flight-ext.cds]
service FlightExtService @(path: '/odata/v4/ext', requires: 'admin') {
  @cds.persistence.skip
  entity LufthansaFlights {
    key CARRIER_ID    : String(3);
    key CONNECTION_ID : String(4);
    key FLIGHT_DATE   : String(10);
        PRICE         : Decimal(9,2);
        CURRENCY_CODE : String(3);
  }
}
```

```js [srv/flight-ext.js]
const cds = require('@sap/cds');

module.exports = cds.service.impl(async function () {
  this.on('READ', 'LufthansaFlights', async () => {
    // TODO: Connect to 'abap-flight-rap' via cds.connect.to(...)
    // and query "/odata/v4/dmo/FLIGHT?$filter=CARRIER_ID eq 'LH'"
    return [{
      CARRIER_ID: 'TODO',
      CONNECTION_ID: '0000',
      FLIGHT_DATE: '2027-01-01',
      PRICE: 0,
      CURRENCY_CODE: 'EUR'
    }];
  });
});
```

:::

:::hint
Use double quotes around the OData V4 path so the single-quoted `'LH'` literal stays valid inside `$filter`:
`const result = await abap.get("/odata/v4/dmo/FLIGHT?$filter=CARRIER_ID eq 'LH'");`
Then map `(result.value || [])` to return `CARRIER_ID`, `CONNECTION_ID`, `FLIGHT_DATE`, `PRICE`, and `CURRENCY_CODE`.
:::

:::solution

```js
const cds = require('@sap/cds');

module.exports = cds.service.impl(async function () {
  this.on('READ', 'LufthansaFlights', async () => {
    const abap = await cds.connect.to('abap-flight-rap');
    const result = await abap.get("/odata/v4/dmo/FLIGHT?$filter=CARRIER_ID eq 'LH'");
    const flights = result.value || [];
    console.log(`Loaded ${flights.length} Lufthansa (LH) flight(s) from ABAP Cloud /DMO/FLIGHT`);
    return flights.map((row) => ({
      CARRIER_ID: row.CARRIER_ID,
      CONNECTION_ID: row.CONNECTION_ID,
      FLIGHT_DATE: row.FLIGHT_DATE,
      PRICE: row.PRICE,
      CURRENCY_CODE: row.CURRENCY_CODE
    }));
  });
});
```

:::

> [!RESULT]
> With the solution in place and `persona="admin"`, `GET /api/flights/LufthansaFlights` returns **HTTP 200** across **6 hops** (OAuth 2.0 -> AppRouter -> Destination `cap-bookshop` -> CAP Node.js -> Destination `abap-flight-rap` -> ABAP Cloud `/DMO/FLIGHT`) with 2 Lufthansa rows: `LH 0400` (`2027-02-14`, `680 EUR`) and `LH 0402` (`2027-03-01`, `745 EUR`).

> [!TROUBLESHOOT] Response returns `value: []` or misses the ABAP Cloud hop
> Check three common mistakes:
> 1. Ensure the destination name passed to `cds.connect.to(...)` is `'abap-flight-rap'` (exact lowercase spelling).
> 2. In OData V4 `$filter`, string literals require single quotes and the `eq` operator (`CARRIER_ID eq 'LH'`), not `=` or double quotes.
> 3. Unwrap the OData V4 collection from `result.value` before mapping or returning rows; returning the raw `{ "@odata.context": ..., "value": [...] }` envelope directly causes CAP to miss individual entity rows.

:ask[How do I migrate this browser-verified MTA extension into a production Cloud Foundry runtime on SAP platform space?]
