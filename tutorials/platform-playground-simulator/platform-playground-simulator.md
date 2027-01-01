---
parser: v2
auto_validation: true
primary_tag: business-development>sap-business-ai-platform
tags:
  - tutorial>intermediate
  - business-development>sap-business-ai-platform
  - technology-platform>sap-btp--cloud-foundry-runtime-and-environment
  - technology-platform>sap-btp--kyma-runtime
time: 25
author_name: Thomas Jung
author_profile: https://github.com/jung-thomas
testedWith:
  "btp CLI": "2.x (WASM Simulator)"
  "cf CLI": "8.x (WASM Simulator)"
  "mbt": "1.2.x (WASM Simulator)"
---

# Simulate SAP Business AI Platform Accounts, AppRouter, OAuth 2.0, and MTA Deploys in Your Browser

<!-- description -->Simulate SAP Business AI Platform account topology, btp and cf CLI workflows, OAuth 2.0 JWT scopes, AppRouter route debugging, OnPremise Cloud Connector destinations, and Multi-Target Application deployments directly in your browser using WebAssembly.

## You will learn

- How to create subaccounts, assign entitlements, provision services, and inspect live `VCAP_SERVICES` bindings with the `btp` and `cf` CLIs
- How to define `$XSAPPNAME` scopes, role templates, and role collections in `xs-security.json` and inspect minted JWT claims across security personas
- How to debug Application Router (`xs-app.json`) regex capture rewrites and `200`, `401`, and `403` authorization decisions step by step
- How to contrast `Internet` and `OnPremise` entries in **Destination service on SAP platform** and trace Cloud Connector virtual-to-internal host resolution with `PrincipalPropagation`
- How to lint `mta.yaml`, compute the topological deployment graph, and execute simulated `mbt build` and `cf deploy` workflows in milliseconds
- How to harden an exposed administrative AppRouter route with zero-trust scope enforcement

## Prerequisites

- Any modern desktop or mobile web browser with WebAssembly enabled — zero cloud account provisioning, local CLI installation, or trial setup required
- Familiarity with JSON, YAML, and HTTP status codes (`200`, `401`, `403`, `404`)

---

### Provision subaccounts, entitlements, and Cloud Foundry services with `btp` & `cf` CLI {time=4m}

On **SAP Business AI Platform**, workloads are organized hierarchically from a **Global Account** down through **Directories** and **Subaccounts**, each hosting runtimes such as **Cloud Foundry environment on SAP platform** (with orgs, spaces, apps, and service bindings) and **Kyma runtime on SAP platform** (with Kubernetes namespaces and service bindings).

The browser-based simulator starts with a pre-seeded developer global account (`sap-dev-global`), a `dev-sandbox` subaccount in region `eu10` (with Cloud Foundry org `sap-dev-org`, space `dev`, and a `default` namespace on **Kyma runtime on SAP platform**), and bound instances of **SAP HANA Cloud**, **OAuth 2.0 service on SAP platform**, **Destination service on SAP platform**, **SAP Credential Store**, and **SAP Event Mesh**.

1. Click :ui[Run CLI (F9)]{type=button} (or press :kbd[F9]) to execute `btp list accounts/subaccount` against the live in-memory topology.
2. Open the `commands.sh` tab and paste any combination of the commands below into the `CLI:` bar (chained with `&&` or one by one) — for example, create an `AI Lab` subaccount in `us10`, assign **PostgreSQL service on SAP platform** entitlements, provision **PostgreSQL service on SAP platform** (`orders-pg`) and **SAP Application Logging service on SAP platform** (`orders-logs`), push `orders-api`, bind both services, and inspect `cf env orders-api`:

:::playground{runtime="platform" title="Step 1: Interactive btp & cf CLI Topology" command="btp list accounts/subaccount"}

```sh [commands.sh]
# 1. Create a new subaccount and assign PostgreSQL entitlements
btp create accounts/subaccount --display-name "AI Lab" --region us10 --subdomain ai-lab-us10
btp assign accounts/entitlement --to-subaccount ai-lab --for-service postgresql-db --plan development --amount 2
btp list accounts/subaccount
btp list accounts/entitlement --for-subaccount ai-lab

# 2. Provision Cloud Foundry services, push an app, bind services, and inspect VCAP_SERVICES
cf create-service postgresql-db development orders-pg
cf create-service application-logs lite orders-logs
cf push orders-api -m 512M
cf bind-service orders-api orders-pg
cf bind-service orders-api orders-logs
cf env orders-api
```

:::

Notice how the simulator mirrors real **Cloud Foundry runtime on SAP platform** behavior without provisioning external infrastructure:

1. `btp assign accounts/entitlement` updates the `ai-lab` subaccount quota with display name **PostgreSQL service on SAP platform** (`postgresql-db`, plan `development`, assigned `2`).
2. `cf bind-service` wires `orders-pg` and `orders-logs` to `orders-api`, and `cf env orders-api` immediately synthesizes `VCAP_SERVICES` JSON containing clearly marked sandbox credentials (`simulated-sandbox-pg-user-orders-pg` and `simulated-sandbox-client-orders-logs`).
3. When authoring real `cf push` commands for `cf` CLI v8, declare routes and `no-route: true` inside `manifest.yml` rather than legacy v7 command-line flags such as `--hostname`, `--no-hostname`, or `--no-route` — the simulator automatically flags those deprecated flags with warning diagnostics and one-click Quick Fixes.

> [!RESULT]
> Running the default `btp list accounts/subaccount` prints the pre-seeded `dev-sandbox` (`Developer Sandbox (EU10)`, region `eu10`) subaccount. Running the full `commands.sh` sequence succeeds (`ok: true`), adds the `ai-lab` (`us10`) subaccount, starts `orders-api` (`512M`), and populates `VCAP_SERVICES` with `postgresql-db` (`orders-pg`) and `application-logs` (`orders-logs`) entries alongside the pre-seeded space services.

> [!TIP]
> Click :ui[Open in Full SAP Business AI Platform Playground ↗]{type=button} to browse the interactive account tree, **Kyma runtime on SAP platform** namespace (`default` / `ai-orchestrator`), **SAP Event Mesh** topics, and live audit log side by side.

---

### Define scopes and role collections in `xs-security.json` and inspect minted JWTs {time=4m}

**OAuth 2.0 service on SAP platform** (XSUAA) issues JSON Web Tokens (JWTs) whose `scope` claim drives authorization across Application Router and downstream microservices. You declare your application's authorization model in **`xs-security.json`**:

| Property | Purpose |
| --- | --- |
| `xsappname` | Unique application identifier (no spaces) substituted wherever `$XSAPPNAME` appears |
| `tenant-mode` | Isolation mode: `dedicated` (single-tenant), `shared` (multitenant SaaS), or `external` |
| `scopes` | Fine-grained permissions prefixed with `$XSAPPNAME.` (for example, `$XSAPPNAME.Viewer`) |
| `role-templates` | Bundles of `scope-references` that administrators assign to users |
| `role-collections` | Named collections referencing one or more `role-templates` for subaccount onboarding |
| `oauth2-configuration.redirect-uris` | Allowlisted OAuth callback URLs — never use overly broad wildcards like `https://*` |

1. Review `xs-security.json` and `xs-app.json` in the playground below.
2. Click :ui[Test AppRouter Route]{type=button} with `Persona: admin` selected to mint a simulated JWT (`alg: "HS256-SIM"`) and evaluate `GET /odata/v4/catalog/Books`.
3. Switch the persona dropdown to `Persona: viewer` and click :ui[Test AppRouter Route]{type=button} again, then repeat with `Persona: anonymous`.

:::playground{runtime="platform" title="Step 2: OAuth 2.0 / XSUAA (xs-security.json) & Persona JWTs" request="GET /odata/v4/catalog/Books" persona="admin"}

```json [xs-security.json]
{
  "xsappname": "bookshop-security",
  "tenant-mode": "dedicated",
  "description": "Security descriptor for Bookshop on SAP Business AI Platform",
  "scopes": [
    {
      "name": "$XSAPPNAME.Viewer",
      "description": "Read catalog books and authors"
    },
    {
      "name": "$XSAPPNAME.Admin",
      "description": "Create, update, and delete catalog books"
    }
  ],
  "role-templates": [
    {
      "name": "BookshopViewer",
      "description": "Read-only catalog access",
      "scope-references": ["$XSAPPNAME.Viewer"]
    },
    {
      "name": "BookshopAdmin",
      "description": "Full catalog administration",
      "scope-references": ["$XSAPPNAME.Viewer", "$XSAPPNAME.Admin"]
    }
  ],
  "role-collections": [
    {
      "name": "Bookshop_Viewer_RC",
      "description": "Standard read-only users",
      "role-template-references": ["$XSAPPNAME.BookshopViewer"]
    },
    {
      "name": "Bookshop_Admin_RC",
      "description": "Catalog administrators",
      "role-template-references": ["$XSAPPNAME.BookshopAdmin"]
    }
  ],
  "oauth2-configuration": {
    "redirect-uris": ["https://*.cfapps.eu10.hana.ondemand.com/**"]
  }
}
```

```json [xs-app.json]
{
  "welcomeFile": "/index.html",
  "authenticationMethod": "route",
  "routes": [
    {
      "source": "^/odata/v4/catalog/(.*)$",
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

:::

Try introducing a deliberate mistake in `xs-security.json` — for example, change `"tenant-mode"` to `"invalid"`, reference an undeclared `"$XSAPPNAME.Ghost"` scope in a role template, or set `"redirect-uris": ["https://*"]` — and click :ui[Test AppRouter Route]{type=button}. The validator immediately reports structured diagnostics (`XSUAA003`, `XSUAA006`, `XSUAA008`) with Quick Fix suggestions.

> [!RESULT]
> With valid descriptors (`ok: true`, zero diagnostics):
> - **`admin`**: Mints a JWT containing `bookshop-security.Admin`, `bookshop-security.Viewer`, `openid`, and `uaa.user` (`iss: "https://sandbox.authentication.sap.example/oauth/token"`), returning `200 Forward`.
> - **`viewer`**: Mints a JWT containing `bookshop-security.Viewer`, `openid`, and `uaa.user` (without `Admin`), returning `200 Forward` on `GET /odata/v4/catalog/Books` and `403 Forbidden` if you change the route bar to `POST /odata/v4/catalog/Books`.
> - **`anonymous`**: Emits an unauthenticated context (`anonymous: true`, empty scope list) and returns `401 Unauthorized`.

:ask[When should I choose tenant-mode "dedicated" versus "shared" in xs-security.json?]

---

### Debug AppRouter routes (`xs-app.json`) across `200`, `401`, and `403` decisions {time=5m}

Application Router (`@sap/approuter`) sits in front of your applications on **Cloud Foundry runtime on SAP platform** as the single entry point for OAuth 2.0 login, CSRF protection, path rewriting, and destination forwarding. It evaluates `routes` in **`xs-app.json`** strictly **from top to bottom** and stops at the first matching `source` regular expression.

Examine how a single protected route combines regex capture rewriting, authentication, and method-level scope guards:

:::walkthrough
```json
{
  "source": "^/api/catalog/(.*)$",
  "target": "/odata/v4/catalog/$1",
  "destination": "cap-bookshop",
  "authenticationType": "xsuaa",
  "csrfProtection": true,
  "scope": {
    "GET": ["$XSAPPNAME.Viewer", "$XSAPPNAME.Admin"],
    "POST": "$XSAPPNAME.Admin"
  }
}
```
1. {2} Match incoming paths under `/api/catalog/` and capture everything after the prefix into regex group `$1`.
2. {3} Expand `$1` into the upstream OData V4 target path `/odata/v4/catalog/$1`.
3. {4} Forward the rewritten request through the `cap-bookshop` entry in **Destination service on SAP platform**.
4. {5-6} Require a valid JWT from **OAuth 2.0 service on SAP platform** (`xsuaa`) and enforce CSRF token checks on state-changing requests.
5. {7-10} Apply per-method scope rules: `GET` succeeds if the caller holds either `Viewer` or `Admin` (OR semantics), whereas `POST` requires `Admin`.
:::

Now trace all three HTTP authorization outcomes live in the debugger below:

1. Click :ui[Test AppRouter Route]{type=button} with `GET /api/catalog/Books` and `Persona: admin` — observe Route #0 (`^/public/(.*)$`) skipped and Route #1 (`^/api/catalog/(.*)$`) matched with capture `["Books"]` rewritten to `/odata/v4/catalog/Books` (`200 Forward`).
2. Change the route input to `POST /api/catalog/Books`, switch to `Persona: viewer`, and click :ui[Test AppRouter Route]{type=button} — observe `403 Forbidden` with `missingScopes: ["bookshop-router.Admin"]`.
3. Switch to `Persona: anonymous` and test both `GET /api/catalog/Books` (`401 Unauthorized`) and `GET /public/logo.svg` (`200 Forward` served from `localDir: "resources"` because `authenticationType` is `"none"`).

:::playground{runtime="platform" title="Step 3: AppRouter Route Debugger & Capture Rewrites" request="GET /api/catalog/Books" persona="admin"}

```json [xs-app.json]
{
  "welcomeFile": "/public/index.html",
  "authenticationMethod": "route",
  "routes": [
    {
      "source": "^/public/(.*)$",
      "target": "/static/$1",
      "localDir": "resources",
      "authenticationType": "none"
    },
    {
      "source": "^/api/catalog/(.*)$",
      "target": "/odata/v4/catalog/$1",
      "destination": "cap-bookshop",
      "authenticationType": "xsuaa",
      "csrfProtection": true,
      "scope": {
        "GET": ["$XSAPPNAME.Viewer", "$XSAPPNAME.Admin"],
        "POST": "$XSAPPNAME.Admin",
        "DELETE": "$XSAPPNAME.Admin"
      }
    }
  ]
}
```

```json [xs-security.json]
{
  "xsappname": "bookshop-router",
  "tenant-mode": "dedicated",
  "scopes": [
    { "name": "$XSAPPNAME.Viewer", "description": "Read Bookshop catalog" },
    { "name": "$XSAPPNAME.Admin", "description": "Modify Bookshop catalog" }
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

:::

> [!RESULT]
> - `GET /api/catalog/Books` as **`admin`**: `200 Forward`, matched Route #1, rewritten target `/odata/v4/catalog/Books`, forwarded to `cap-bookshop` (`https://dev-sandbox-bookshop-srv.cfapps.eu10.hana.ondemand.com/odata/v4/catalog/Books`).
> - `POST /api/catalog/Books` as **`viewer`**: `403 Forbidden`, missing scope `bookshop-router.Admin`.
> - `GET /api/catalog/Books` as **`anonymous`**: `401 Unauthorized` (authentication check fails before scope check).
> - `GET /public/logo.svg` as **`anonymous`**: `200 Forward`, matched Route #0, rewritten target `/static/logo.svg` from `localDir: "resources"`.

> [!TIP]
> Route order is critical in `xs-app.json`. Always place specific routes (such as `^/api/admin/(.*)$`) **above** broader catch-all patterns (such as `^/api/(.*)$`), otherwise the broad route shadows the stricter rule.

---

### Resolve `Internet` vs `OnPremise` Destinations and Cloud Connector mappings {time=4m}

**Destination service on SAP platform** decouples outbound URLs and authentication strategies from application code. Two `ProxyType` modes cover cloud and hybrid landscapes:

- **`Internet`**: Routes directly over HTTPS to public or cloud-hosted endpoints (such as a CAP OData V4 service on **Cloud Foundry runtime on SAP platform**) using authentication modes like `OAuth2UserTokenExchange` or `OAuth2ClientCredentials`.
- **`OnPremise`**: Routes through **Connectivity service on SAP platform** and **Cloud Connector** using a **virtual host and port** (for example, `http://s4hana.virtual:44300`) and optional `CloudConnectorLocationId` (`EU_HQ`). Cloud Connector translates that virtual host to the internal corporate endpoint (`https://s4prod.corp.internal:44300`) and propagates the logged-in user identity via **`PrincipalPropagation`** (short-lived X.509 certificate).

1. Click :ui[Test AppRouter Route]{type=button} to trace `GET /s4/flight/Bookings` as `Persona: developer`.
2. Inspect the destination resolution trace showing `ProxyType: OnPremise`, `Auth strategy: PrincipalPropagation`, and the Cloud Connector tunnel rewrite from `http://s4hana.virtual:44300` to `https://s4prod.corp.internal:44300`.
3. Next, change the route bar to `GET /cloud/Books` and click :ui[Test AppRouter Route]{type=button} to compare direct `ProxyType: Internet` routing with `OAuth2UserTokenExchange`.

:::playground{runtime="platform" title="Step 4: Destination Service & Cloud Connector Virtual Hosts" request="GET /s4/flight/Bookings" persona="developer"}

```json [xs-app.json]
{
  "welcomeFile": "/index.html",
  "authenticationMethod": "route",
  "routes": [
    {
      "source": "^/s4/(.*)$",
      "target": "/sap/opu/odata4/dmo/$1",
      "destination": "s4-flight-onprem",
      "authenticationType": "xsuaa",
      "scope": "$XSAPPNAME.ErpRead"
    },
    {
      "source": "^/cloud/(.*)$",
      "target": "/odata/v4/catalog/$1",
      "destination": "cap-bookshop-internet",
      "authenticationType": "xsuaa",
      "scope": "$XSAPPNAME.ErpRead"
    }
  ]
}
```

```json [destinations.json]
[
  {
    "Name": "s4-flight-onprem",
    "URL": "http://s4hana.virtual:44300",
    "ProxyType": "OnPremise",
    "Authentication": "PrincipalPropagation",
    "CloudConnectorLocationId": "EU_HQ",
    "Description": "SAP S/4HANA on-premise Flight gateway via Cloud Connector"
  },
  {
    "Name": "cap-bookshop-internet",
    "URL": "https://dev-sandbox-bookshop-srv.cfapps.eu10.hana.ondemand.com",
    "ProxyType": "Internet",
    "Authentication": "OAuth2UserTokenExchange",
    "Description": "CAP Bookshop OData V4 service on Cloud Foundry runtime on SAP platform"
  }
]
```

```json [xs-security.json]
{
  "xsappname": "erp-gateway",
  "tenant-mode": "dedicated",
  "scopes": [
    { "name": "$XSAPPNAME.ErpRead", "description": "Read SAP S/4HANA and CAP OData V4 APIs" }
  ],
  "role-templates": [
    { "name": "ErpDeveloper", "scope-references": ["$XSAPPNAME.ErpRead"] },
    { "name": "ErpAdmin", "scope-references": ["$XSAPPNAME.ErpRead"] }
  ],
  "oauth2-configuration": {
    "redirect-uris": ["https://*.cfapps.eu10.hana.ondemand.com/**"]
  }
}
```

:::

Try changing `"CloudConnectorLocationId"` from `"EU_HQ"` to `"US_WEST"` in `destinations.json` and re-testing `GET /s4/flight/Bookings`: the resolver immediately reports `cloudConnectorMatched: false` with a clear warning that no tunnel mapping exists for that location ID.

> [!RESULT]
> - `GET /s4/flight/Bookings` as **`developer`**: `200 Forward`, rewritten target `/sap/opu/odata4/dmo/flight/Bookings`, `proxyType: "OnPremise"`, `authentication: "PrincipalPropagation"`, `cloudConnectorMatched: true`, resolved internal URL `https://s4prod.corp.internal:44300`, forwarding to `https://s4prod.corp.internal:44300/sap/opu/odata4/dmo/flight/Bookings`.
> - `GET /cloud/Books` as **`developer`**: `200 Forward`, rewritten target `/odata/v4/catalog/Books`, `proxyType: "Internet"`, `authentication: "OAuth2UserTokenExchange"`, `cloudConnectorMatched: false`, routing directly to `https://dev-sandbox-bookshop-srv.cfapps.eu10.hana.ondemand.com/odata/v4/catalog/Books`.

:ask[How does PrincipalPropagation work between Destination service on SAP platform and Cloud Connector?]

---

### Lint `mta.yaml`, visualize the dependency graph, and run simulated `mbt build` + `cf deploy` {time=4m}

A **Multi-Target Application (`mta.yaml`)** packages your modules (`approuter.nodejs`, `nodejs`, `java`, `python`, `html5`) and managed platform resources (**SAP HANA Cloud**, **OAuth 2.0 service on SAP platform**, **Destination service on SAP platform**) into a single versioned archive (`.mtar`) deployed atomically to **Cloud Foundry runtime on SAP platform**.

In real cloud pipelines, a typo in a `requires:` reference, a missing `build-parameters` block, a deprecated buildpack (`sap_java_buildpack` instead of `sap_java_buildpack_jakarta`), or a circular `provides`/`requires` cycle often fails **8 minutes into a deployment**. The browser simulator parses `mta.yaml`, runs Kahn's topological sort, and flags those issues (`MTA006`, `MTA007`, `MTA008`, `MTA009`) in milliseconds:

1. Click :ui[Run CLI (F9)]{type=button} to execute `mbt build` and inspect the dependency graph and topological deployment order (`mtaGraph.deployOrder`).
2. Paste `mbt build && cf deploy mta_archives/bookshop-mta_1.0.0.mtar && cf apps && cf services` into the `CLI:` bar (or copy from `commands.sh`) and click :ui[Run CLI (F9)]{type=button} to run the full simulated deployment.
3. Experiment by renaming `- name: bookshop-hana` inside `bookshop-srv`'s `requires:` list to `- name: missing-db` (or creating a cycle between `bookshop-srv` and `bookshop-approuter`) and clicking :ui[Lint mta.yaml]{type=button} to see `MTA006` / `MTA009` caught immediately.

:::playground{runtime="platform" title="Step 5: MTA Dependency Graph, Linting & Simulated Deploy" command="mbt build"}

```yaml [mta.yaml]
_schema-version: "3.3.0"
ID: bookshop-mta
version: 1.0.0
description: CAP Bookshop on Cloud Foundry runtime on SAP platform
modules:
  - name: bookshop-approuter
    type: approuter.nodejs
    path: router
    build-parameters:
      builder: npm
    requires:
      - name: bookshop-xsuaa
      - name: bookshop-destination
      - name: bookshop-srv-api
        group: destinations
        properties:
          name: cap-bookshop
          forwardAuthToken: true
  - name: bookshop-srv
    type: nodejs
    path: srv
    build-parameters:
      builder: npm-ci
    parameters:
      memory: 512M
    provides:
      - name: bookshop-srv-api
    requires:
      - name: bookshop-hana
      - name: bookshop-xsuaa
resources:
  - name: bookshop-hana
    type: com.sap.xs.hdi-container
    parameters:
      service: hana
      service-plan: hdi-shared
  - name: bookshop-xsuaa
    type: org.cloudfoundry.managed-service
    parameters:
      service: xsuaa
      service-plan: application
      path: ./xs-security.json
  - name: bookshop-destination
    type: org.cloudfoundry.managed-service
    parameters:
      service: destination
      service-plan: lite
```

```sh [commands.sh]
# Build the MTA archive and deploy it to Cloud Foundry runtime on SAP platform
mbt build
cf deploy mta_archives/bookshop-mta_1.0.0.mtar
cf apps
cf services
cf env bookshop-srv
```

:::

> [!RESULT]
> - **`mbt build`** succeeds (`ok: true`, zero diagnostics) and generates `mta_archives/bookshop-mta_1.0.0.mtar`.
> - **`mtaGraph`** contains **5 nodes** (3 resources: `bookshop-hana`, `bookshop-xsuaa`, `bookshop-destination`; 2 modules: `bookshop-approuter`, `bookshop-srv`), `hasCycle: false`, and topological `deployOrder`: `["bookshop-hana", "bookshop-xsuaa", "bookshop-destination", "bookshop-srv", "bookshop-approuter"]` — resources provision first, then `bookshop-srv`, then `bookshop-approuter`.
> - Running `cf deploy mta_archives/bookshop-mta_1.0.0.mtar` updates/provisions all three managed services, starts both modules, wires the `destinations` environment variable on `bookshop-approuter`, records an `mta.deploy` audit log entry, and publishes a `sap/platform/mta/deployed/v1` event on **SAP Event Mesh**.

---

### Complete the Zero-Trust AppRouter & MTA Security Challenge {time=4m}

An audit portal's `xs-app.json` exposes `/admin/audit` to forward compliance logs from `cap-bookshop`. Currently, the `/admin/(.*)` route requires login (`authenticationType: "xsuaa"`), **but it is missing an `Admin` scope guard** — meaning any authenticated `viewer` can read sensitive audit records!

Your goal:

1. Switch the persona selector to `Persona: viewer` and click :ui[Test AppRouter Route]{type=button} for `GET /admin/audit`. Confirm the vulnerability: `viewer` currently receives `200 Forward`!
2. Edit `xs-app.json` so the `^/admin/(.*)$` route enforces `"scope": "$XSAPPNAME.Admin"` while keeping `"authenticationType": "xsuaa"`, `"csrfProtection": true`, `"target": "/odata/v4/$1"`, and `"destination": "cap-bookshop"`.
3. Re-test `GET /admin/audit` across all three personas to verify zero-trust enforcement:
- `Persona: anonymous` -> **`401 Unauthorized`**
- `Persona: viewer` -> **`403 Forbidden`** (missing `audit-portal.Admin`)
- `Persona: admin` -> **`200 Forward`** (rewritten target `/odata/v4/audit`)

:::playground{runtime="platform" title="Step 6: Secure Admin Route Challenge" request="GET /admin/audit" persona="admin"}

```json [xs-app.json]
{
  "welcomeFile": "/index.html",
  "authenticationMethod": "route",
  "routes": [
    {
      "source": "^/admin/(.*)$",
      "target": "/odata/v4/$1",
      "destination": "cap-bookshop",
      "authenticationType": "xsuaa",
      "csrfProtection": true
    },
    {
      "source": "^/api/(.*)$",
      "target": "/odata/v4/catalog/$1",
      "destination": "cap-bookshop",
      "authenticationType": "xsuaa",
      "scope": ["$XSAPPNAME.Viewer", "$XSAPPNAME.Admin"]
    }
  ]
}
```

```json [xs-security.json]
{
  "xsappname": "audit-portal",
  "tenant-mode": "dedicated",
  "scopes": [
    { "name": "$XSAPPNAME.Viewer", "description": "Read standard catalog APIs" },
    { "name": "$XSAPPNAME.Admin", "description": "Access restricted compliance audit endpoints" }
  ],
  "role-templates": [
    { "name": "Viewer", "scope-references": ["$XSAPPNAME.Viewer"] },
    { "name": "Admin", "scope-references": ["$XSAPPNAME.Viewer", "$XSAPPNAME.Admin"] }
  ],
  "role-collections": [
    { "name": "Audit_Viewer_RC", "role-template-references": ["$XSAPPNAME.Viewer"] },
    { "name": "Audit_Admin_RC", "role-template-references": ["$XSAPPNAME.Admin"] }
  ],
  "oauth2-configuration": {
    "redirect-uris": ["https://*.cfapps.eu10.hana.ondemand.com/**"]
  }
}
```

:::

When all three personas return the expected status codes (`401`, `403`, and `200`), paste your secured `xs-app.json` into the **Code Check** box below to complete the tutorial.

:::hint
Add `"scope": "$XSAPPNAME.Admin"` inside the first route object (`"source": "^/admin/(.*)$"`) in `xs-app.json`. Remember to place a comma after `"csrfProtection": true` so the JSON remains valid.
:::

:::solution

```json
{
  "welcomeFile": "/index.html",
  "authenticationMethod": "route",
  "routes": [
    {
      "source": "^/admin/(.*)$",
      "target": "/odata/v4/$1",
      "destination": "cap-bookshop",
      "authenticationType": "xsuaa",
      "csrfProtection": true,
      "scope": "$XSAPPNAME.Admin"
    },
    {
      "source": "^/api/(.*)$",
      "target": "/odata/v4/catalog/$1",
      "destination": "cap-bookshop",
      "authenticationType": "xsuaa",
      "scope": ["$XSAPPNAME.Viewer", "$XSAPPNAME.Admin"]
    }
  ]
}
```

:::

> [!TROUBLESHOOT] Route still returns `200 Forward` for `viewer` or `APPROUTER001` JSON syntax error
> 1. Verify you added `"scope": "$XSAPPNAME.Admin"` on the **first** route (`^/admin/(.*)$`), not only on `^/api/(.*)$`, and that `$XSAPPNAME.Admin` uses the exact uppercase `$XSAPPNAME.` prefix.
> 2. If you see diagnostic `APPROUTER001`, check for a missing comma after `"csrfProtection": true` or a trailing comma after `"scope": "$XSAPPNAME.Admin"`.
> 3. Confirm that `^/admin/(.*)$` stays above any broader `^/(.*)$` route so AppRouter matches the admin rule first.
