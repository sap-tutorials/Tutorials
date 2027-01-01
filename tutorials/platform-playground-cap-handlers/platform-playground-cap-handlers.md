---
parser: v2
auto_validation: true
primary_tag: sap-cloud-application-programming-model
tags:
  - tutorial>intermediate
  - sap-cloud-application-programming-model
  - business-development>sap-business-ai-platform
  - node-js
  - odata
time: 25
author_name: Thomas Jung
author_profile: https://github.com/jung-thomas
testedWith:
  "@sap/cds": "10.x"
  node: "22"
---

# Implement CAP Node.js Service Handlers, RBAC, and CAP 10 Clean-Core Rules in Your Browser

<!-- description -->Build custom CAP Node.js event handlers (`before`, `on`, `after`), transactional CQL actions, `@requires`/`@restrict` role-based access control, and CAP 10 clean-core validation rules directly in your browser using the WebAssembly SAP Business AI Platform Playground.

## You will learn

- How to enrich OData V4 query results with `this.after('READ', ...)` handlers in `srv/cat-service.js`
- How to implement transactional custom actions (`submitOrder`) with CQL `SELECT`, `UPDATE`, `INSERT`, and `req.reject(...)`
- How to structure modern ESM CAP services with `export default class ... extends cds.ApplicationService`, `this.before('CREATE', ...)`, and `req.info(...)`
- How to enforce declarative `@requires` and `@restrict` role-based access control and test `anonymous`, `viewer`, and `admin` personas live
- How CAP 10 enforces `@assert.notNull` (`ASSERT_NOT_NULL`) and `@assert.range` (`ASSERT_RANGE`) and flags deprecated compatibility flags with Clean-Core linter Quick Fixes

## Prerequisites

- Optional: complete :tutorial[platform-playground-cap-beginner]{label="Build Your First CAP CDS Data Model and OData V4 Service in Your Browser"} first
- Any modern desktop or mobile web browser with WebAssembly enabled (no local Node.js setup or cloud account required)

---

### Enrich OData responses with `this.after('READ', ...)` handlers {time=4m}

Every CAP service automatically serves generic CRUD operations (`CREATE`, `READ`, `UPDATE`, `DELETE`) out of the box. To layer domain logic on top without replacing the generic database query, register lifecycle handlers in a matching JavaScript file (`srv/cat-service.js` for `srv/cat-service.cds`) across three phases:

| Phase | Registration | Typical Responsibility |
| --- | --- | --- |
| **`before`** | `this.before('CREATE', 'Orders', ...)` | Validate input payloads, enrich `req.data`, or abort with `req.reject(...)` |
| **`on`** | `this.on('submitOrder', ...)` | Implement custom actions/functions or override default persistence |
| **`after`** | `this.after('READ', 'Books', ...)` | Enrich, mask, or compute virtual fields on rows already read from the database |

In an `after('READ', 'Books', (each) => ...)` handler, CAP invokes your callback once per returned entity row so you can modify fields in place.

1. Review `srv/cat-service.js` below and notice how `const { Books } = this.entities;` destructures the service's reflected entity definition.
2. Click :ui[Run OData Request (F9)]{type=button} (or press :kbd[F9] inside the editor) to run `GET /odata/v4/catalog/Books` as the `viewer` persona.

:::playground{runtime="cap" title="Step 1: after('READ') Discount Enrichment" request="GET /odata/v4/catalog/Books" persona="viewer"}

```js [srv/cat-service.js]
const cds = require('@sap/cds');

module.exports = cds.service.impl(async function() {
  const { Books } = this.entities;

  this.after('READ', Books, (each) => {
    if (each.stock > 111) {
      each.title += ' -- 11% discount!';
    }
  });
});
```

```cds [srv/cat-service.cds]
using { my.bookshop as my } from '../db/schema';

service CatalogService @(path: '/odata/v4/catalog') {
  entity Books as projection on my.Books;
  @readonly entity Authors as projection on my.Authors;
}
```

```cds [db/schema.cds]
namespace my.bookshop;
using { managed, Currency } from '@sap/cds/common';

entity Authors : managed {
  key ID  : Integer;
  name    : String(111) @assert.notNull;
  country : String(3);
  books   : Association to many Books on books.author = $self;
}

entity Books : managed {
  key ID   : Integer;
  title    : String(111) @assert.notNull;
  descr    : String(500);
  author   : Association to Authors;
  stock    : Integer default 0 @assert.range: [0, 10000];
  price    : Decimal(9,2);
  currency : Currency;
}
```

:::

Try changing the threshold `111` to `20` and pressing :kbd[F9] — `Catweazle` (`stock: 22`) also receives the discount suffix on the fly without modifying the underlying database row.

> [!RESULT]
> The playground returns **HTTP 200** with all 5 pre-seeded books. Both overstocked titles — `The Raven -- 11% discount!` (`ID: 251`, `stock: 333`) and `Eleonora -- 11% discount!` (`ID: 252`, `stock: 555`) — display the discount suffix, while `Wuthering Heights` (`stock: 12`), `Jane Eyre` (`stock: 11`), and `Catweazle` (`stock: 22`) remain unchanged.

---

### Implement transactional custom actions (`submitOrder`) with CQL `SELECT` and `UPDATE` {time=4m}

When a business operation touches multiple entities or enforces domain invariants (such as reserving inventory and recording an order atomically), expose an OData V4 **`action`** in CDS and handle it with `this.on(...)` using CAP's fluent **CDS Query Language (CQL)**:

- `SELECT.one.from(Books).where({ ID: book })` reads a single record without hardcoding SQL dialects.
- `UPDATE(Books).set({ stock: { '-=': quantity } }).where({ ID: book })` decrements inventory atomically.
- `INSERT.into(Orders).entries({ ... })` creates the corresponding order row using `req.user.id` from the caller's security context.
- `req.reject(400, ...)` or `req.reject(404, ...)` aborts the request and returns a structured OData V4 error payload.

1. Notice that :ui[HTTP method]{type=field} is pre-selected as `POST` on `/odata/v4/catalog/submitOrder`, which reveals the :ui[JSON request body]{type=field} box in the request bar.
2. Enter `{"book": 201, "quantity": 3}` in :ui[JSON request body]{type=field} and click :ui[Run OData Request (F9)]{type=button} (or press :kbd[F9]).
3. Next, test the inventory guard by changing the JSON body to `{"book": 201, "quantity": 999}` and clicking :ui[Run OData Request (F9)]{type=button} again.

:::playground{runtime="cap" title="Step 2: Custom Action submitOrder with CQL" request="POST /odata/v4/catalog/submitOrder" persona="admin"}

```js [srv/cat-service.js]
const cds = require('@sap/cds');

module.exports = cds.service.impl(async function() {
  const { Books, Orders } = this.entities;

  this.on('submitOrder', async (req) => {
    const { book, quantity } = req.data;
    if (!quantity || quantity < 1) {
      return req.reject(400, 'Order quantity must be at least 1');
    }

    const found = await SELECT.one.from(Books).where({ ID: book });
    if (!found) {
      return req.reject(404, `Book ${book} not found`);
    }
    if (quantity > found.stock) {
      return req.reject(
        400,
        `Insufficient stock: requested ${quantity}, available ${found.stock}`
      );
    }

    await UPDATE(Books).set({ stock: { '-=': quantity } }).where({ ID: book });

    const total = Math.round(found.price * quantity * 100) / 100;
    await INSERT.into(Orders).entries({
      book_ID: book,
      quantity,
      buyer: req.user.id,
      total
    });

    const updated = await SELECT.one.from(Books).where({ ID: book });
    console.log(`Ordered ${quantity}x ${found.title}; remaining stock=${updated.stock}`);
    return { stock: updated.stock };
  });
});
```

```cds [srv/cat-service.cds]
using { my.bookshop as my } from '../db/schema';

service CatalogService @(path: '/odata/v4/catalog') {
  entity Books as projection on my.Books;
  @readonly entity Authors as projection on my.Authors;
  entity Orders as projection on my.Orders;

  action submitOrder(book: Integer, quantity: Integer) returns { stock: Integer };
}
```

```cds [db/schema.cds]
namespace my.bookshop;
using { cuid, managed, Currency } from '@sap/cds/common';

entity Authors : managed {
  key ID  : Integer;
  name    : String(111) @assert.notNull;
  country : String(3);
  books   : Association to many Books on books.author = $self;
}

entity Books : managed {
  key ID   : Integer;
  title    : String(111) @assert.notNull;
  descr    : String(500);
  author   : Association to Authors;
  stock    : Integer default 0 @assert.range: [0, 10000];
  price    : Decimal(9,2);
  currency : Currency;
}

entity Orders : cuid, managed {
  book     : Association to Books;
  quantity : Integer @assert.notNull @assert.range: [1, 100];
  buyer    : String(111);
  total    : Decimal(9,2);
}
```

:::

> [!IMPORTANT]
> Always use CQL (`SELECT`, `UPDATE`, `INSERT`, `DELETE`) instead of raw SQL strings so the exact same Node.js handler runs cleanly against local SQLite during development and SAP HANA Cloud in production on **SAP Business AI Platform**. Note that each click of :ui[Run OData Request (F9)]{type=button} executes deterministically against a fresh snapshot of the pre-seeded Bookshop dataset (`Wuthering Heights` starts at `stock: 12`).

> [!RESULT]
> - With `{"book": 201, "quantity": 3}`, the playground returns **HTTP 200** with `{"@odata.context": "$metadata#submitOrder", "stock": 9}` and prints `Ordered 3x Wuthering Heights; remaining stock=9` in the console.
> - With `{"book": 201, "quantity": 999}`, the handler aborts with **HTTP 400** and error message `Insufficient stock: requested 999, available 12`.

---

### Use ESM `class ... extends cds.ApplicationService` and `before('CREATE', ...)` validation {time=4m}

Modern CAP Node.js applications on Node.js 22+ prefer standard **ES Modules (ESM)** and the **`cds.ApplicationService`** base class over CommonJS `module.exports = cds.service.impl(...)`. Subclassing `cds.ApplicationService` gives you clean `async init()` lifecycle wiring, natural method organization, and seamless TypeScript support.

Walk through the ESM service class below to see how `before('CREATE', 'Orders', ...)` validates incoming `POST /odata/v4/catalog/Orders` requests, derives server-side `buyer` and `total` fields, and attaches a non-blocking `req.info(...)` message before CAP persists the entity:

:::walkthrough

```js
import cds from '@sap/cds';

export default class CatalogService extends cds.ApplicationService {
  async init() {
    const { Books, Orders } = this.entities;

    this.after('READ', 'Books', (each) => {
      if (each.stock > 111) {
        each.title += ' -- 11% discount!';
      }
    });

    this.before('CREATE', 'Orders', async (req) => {
      const { book_ID, quantity } = req.data;
      const book = await SELECT.one.from(Books).where({ ID: book_ID });
      if (!book) return req.reject(404, `Book ${book_ID} not found`);
      if (quantity > book.stock) {
        return req.reject(400, `Insufficient stock: requested ${quantity}, available ${book.stock}`);
      }
      await UPDATE(Books).set({ stock: { '-=': quantity } }).where({ ID: book_ID });
      req.data.buyer = req.user.id;
      req.data.total = Math.round(book.price * quantity * 100) / 100;
      req.info(`Validated order for ${quantity}x ${book.title} (total: ${req.data.total})`);
    });

    await super.init();
  }
}
```

1. {1} Import `@sap/cds` using native ES Module syntax instead of CommonJS `require(...)`.
2. {3-5} Export a subclass of `cds.ApplicationService` and destructure the service's reflected entities inside `async init()`.
3. {7-11} Keep `after('READ', 'Books')` enrichment so catalog reads still append the discount tag for high-stock books.
4. {13-19} Intercept `CREATE` on `Orders` in a `before` handler, look up the referenced book via CQL `SELECT.one`, and reject missing books (`404`) or oversized quantities (`400`) before any row is inserted.
5. {20-23} Decrement stock atomically with CQL `UPDATE`, stamp server-trusted `req.data.buyer` and `req.data.total` values (so clients cannot spoof order totals), and emit an informational log via `req.info(...)`.
6. {26} Call `await super.init()` at the end of `init()` so CAP registers its built-in generic CRUD handlers.

:::

1. Click :ui[Run OData Request (F9)]{type=button} to confirm the ESM class initializes cleanly and serves `GET /odata/v4/catalog/Books`.
2. Switch :ui[HTTP method]{type=field} to `POST`, change :ui[Request path]{type=field} to `/odata/v4/catalog/Orders`, enter `{"book_ID": 201, "quantity": 2}` in :ui[JSON request body]{type=field}, and press :kbd[F9].
3. Change `"quantity"` to `50` and press :kbd[F9] again to watch `before('CREATE', 'Orders')` reject the request before persistence.

:::playground{runtime="cap" title="Step 3: ESM ApplicationService & before('CREATE') Guard" request="GET /odata/v4/catalog/Books" persona="admin"}

```js [srv/cat-service.js]
import cds from '@sap/cds';

export default class CatalogService extends cds.ApplicationService {
  async init() {
    const { Books, Orders } = this.entities;

    this.after('READ', 'Books', (each) => {
      if (each.stock > 111) {
        each.title += ' -- 11% discount!';
      }
    });

    this.before('CREATE', 'Orders', async (req) => {
      const { book_ID, quantity } = req.data;
      if (!book_ID) {
        return req.reject(400, 'book_ID is required');
      }
      const book = await SELECT.one.from(Books).where({ ID: book_ID });
      if (!book) {
        return req.reject(404, `Book ${book_ID} not found`);
      }
      if (quantity > book.stock) {
        return req.reject(
          400,
          `Insufficient stock: requested ${quantity}, available ${book.stock}`
        );
      }
      await UPDATE(Books).set({ stock: { '-=': quantity } }).where({ ID: book_ID });
      req.data.buyer = req.user.id;
      req.data.total = Math.round(book.price * quantity * 100) / 100;
      req.info(`Validated order for ${quantity}x ${book.title} (total: ${req.data.total})`);
    });

    await super.init();
  }
}
```

```cds [srv/cat-service.cds]
using { my.bookshop as my } from '../db/schema';

service CatalogService @(path: '/odata/v4/catalog') {
  entity Books as projection on my.Books;
  @readonly entity Authors as projection on my.Authors;
  entity Orders as projection on my.Orders;
}
```

```cds [db/schema.cds]
namespace my.bookshop;
using { cuid, managed, Currency } from '@sap/cds/common';

entity Authors : managed {
  key ID  : Integer;
  name    : String(111) @assert.notNull;
  country : String(3);
  books   : Association to many Books on books.author = $self;
}

entity Books : managed {
  key ID   : Integer;
  title    : String(111) @assert.notNull;
  descr    : String(500);
  author   : Association to Authors;
  stock    : Integer default 0 @assert.range: [0, 10000];
  price    : Decimal(9,2);
  currency : Currency;
}

entity Orders : cuid, managed {
  book     : Association to Books;
  quantity : Integer @assert.notNull @assert.range: [1, 100];
  buyer    : String(111);
  total    : Decimal(9,2);
}
```

:::

> [!RESULT]
> - `GET /odata/v4/catalog/Books` returns **HTTP 200** with the discount-enriched book list.
> - `POST /odata/v4/catalog/Orders` with `{"book_ID": 201, "quantity": 2}` returns **HTTP 201** with an auto-generated `ID` UUID, `buyer: "admin@sap.example"`, `total: 22.22`, managed audit timestamps, and the console info line `Validated order for 2x Wuthering Heights (total: 22.22)`.
> - `POST /odata/v4/catalog/Orders` with `{"book_ID": 201, "quantity": 50}` returns **HTTP 400** (`Insufficient stock: requested 50, available 12`).

:ask[When should I put validation logic in a before handler versus an on handler in CAP?]

---

### Enforce `@requires` and `@restrict` authorization with live Persona switching {time=4m}

In CAP, security is declared right in your CDS service model rather than scattered across hand-written `if` checks in JavaScript:

- **`@requires`** guards an entire service or entity by requiring authentication (`'authenticated-user'`) or a specific role (`'admin'`). Unauthenticated callers receive **HTTP 401**, while authenticated callers lacking the role receive **HTTP 403**.
- **`@restrict`** defines fine-grained event-level grants (`grant: ['READ']`, `grant: '*'`, `grant: ['WRITE']`) per role on individual entities or actions.

The workspace below defines two services side by side so you can compare coarse-grained `@requires` against fine-grained `@restrict`:

| Endpoint & Method | `Persona: anonymous` | `Persona: viewer` | `Persona: admin` |
| --- | --- | --- | --- |
| `GET /odata/v4/admin/Books` (`@requires: 'admin'`) | **401** `UNAUTHORIZED` | **403** `FORBIDDEN` | **200** OK |
| `GET /odata/v4/catalog/Books` (`@restrict` READ → `viewer`) | **401** `UNAUTHORIZED` | **200** OK | **200** OK |
| `POST /odata/v4/catalog/Books` (`@restrict` `*` → `admin`) | **401** `UNAUTHORIZED` | **403** `FORBIDDEN` | **201** Created |

1. Click :ui[Run OData Request (F9)]{type=button} with the default `Persona: admin` on `GET /odata/v4/admin/Books` to verify **HTTP 200**.
2. Switch the inline :ui[Persona]{type=field} dropdown to `Persona: viewer` and press :kbd[F9] — `AdminService` blocks the request with **HTTP 403** (`Access to 'AdminService' requires one of roles [admin]`).
3. Switch :ui[Persona]{type=field} to `Persona: anonymous` and press :kbd[F9] — unauthenticated access is rejected with **HTTP 401**.
4. Now change :ui[Request path]{type=field} to `/odata/v4/catalog/Books` and test `Persona: viewer` again: `GET` returns **HTTP 200**, while changing :ui[HTTP method]{type=field} to `POST` with `{"ID": 901, "title": "Clean Core Guide", "stock": 25, "price": 29.99}` returns **HTTP 403** for `viewer` and **HTTP 201** for `admin`.

:::playground{runtime="cap" title="Step 4: @requires & @restrict Role-Based Access Control" request="GET /odata/v4/admin/Books" persona="admin"}

```cds [srv/admin-service.cds]
using { my.bookshop as my } from '../db/schema';

@requires: 'admin'
service AdminService @(path: '/odata/v4/admin') {
  entity Books as projection on my.Books;
  entity Orders as projection on my.Orders;
}

service CatalogService @(path: '/odata/v4/catalog', requires: 'authenticated-user') {
  @restrict: [
    { grant: ['READ'], to: 'viewer' },
    { grant: '*', to: 'admin' }
  ]
  entity Books as projection on my.Books;
}
```

```cds [db/schema.cds]
namespace my.bookshop;
using { cuid, managed } from '@sap/cds/common';

entity Books : managed {
  key ID : Integer;
  title  : String(111) @assert.notNull;
  stock  : Integer default 0 @assert.range: [0, 1000];
  price  : Decimal(9,2);
}

entity Orders : cuid, managed {
  book     : Association to Books;
  quantity : Integer @assert.notNull @assert.range: [1, 100];
  buyer    : String(111);
  total    : Decimal(9,2);
}
```

:::

> [!IMPORTANT]
> In **CAP 10** on **SAP Business AI Platform**, service-level `@requires` and `@restrict` annotations are enforced unconditionally — the legacy `service_level_restrictions` compatibility flag has been removed. Never read `req.user` in custom handlers without declaring `@requires` on the service first.

> [!RESULT]
> Flipping the Persona selector on `/odata/v4/admin/Books` produces **HTTP 200** (`admin`), **HTTP 403** (`viewer`), and **HTTP 401** (`anonymous`). On `/odata/v4/catalog/Books`, `viewer` receives **HTTP 200** for `GET` and **HTTP 403** for `POST`, while `admin` receives **HTTP 201** on `POST`.

:ask[What is the difference between @requires and @restrict in SAP CAP?]

---

### Apply CAP 10 validation (`@assert.notNull` and `@assert.range`) and Clean-Core linting {time=4m}

CAP 10 standardizes declarative input validation in CDS and removes legacy compatibility flags so services stay lean and upgrade-safe on **SAP Business AI Platform**:

- **`@assert.notNull`** enforces mandatory values on `CREATE` and explicit `null` checks on `UPDATE`. In CAP 10, violations emit error code **`ASSERT_NOT_NULL`** (replacing the deprecated `ASSERT_MANDATORY` code).
- **`@assert.range: [min, max]`** rejects numeric payloads outside the inclusive bounds with error code **`ASSERT_RANGE`**.

1. Click :ui[Run OData Request (F9)]{type=button} to confirm `GET /odata/v4/catalog/Books` returns **HTTP 200** with zero linter diagnostics.
2. Switch :ui[HTTP method]{type=field} to `POST`, enter `{"ID": 902, "stock": 10, "price": 19.99}` (intentionally omitting `title`) in :ui[JSON request body]{type=field}, and press :kbd[F9] to trigger **HTTP 400** with code `ASSERT_NOT_NULL`.
3. Next, enter `{"ID": 902, "title": "Clean Core CAP 10", "stock": 5000, "price": 19.99}` and press :kbd[F9] to trigger **HTTP 400** with code `ASSERT_RANGE` (`stock` exceeds `[0, 1000]`).
4. Finally, change `"stock"` to `25` and press :kbd[F9] to see **HTTP 201** succeed cleanly.

:::playground{runtime="cap" title="Step 5: CAP 10 Constraints & Clean-Core Diagnostics" request="GET /odata/v4/catalog/Books" persona="admin"}

```cds [db/schema.cds]
namespace my.bookshop;
using { managed } from '@sap/cds/common';

entity Books : managed {
  key ID : Integer;
  title  : String(111) @assert.notNull;
  stock  : Integer default 0 @assert.range: [0, 1000];
  price  : Decimal(9,2) @assert.range: [0.01, 9999.99];
}
```

```cds [srv/cat-service.cds]
using { my.bookshop as my } from '../db/schema';

service CatalogService @(path: '/odata/v4/catalog') {
  entity Books as projection on my.Books;
}
```

```json [package.json]
{
  "name": "cap-clean-core-bookshop",
  "version": "1.0.0",
  "dependencies": {
    "@sap/cds": "^10"
  },
  "cds": {
    "requires": {
      "db": "sqlite"
    }
  }
}
```

:::

**Try the built-in CAP 10 Clean-Core linter:**

Click :ui[Compile CDS (SQL/EDMX)]{type=button} to inspect the generated SQLite DDL, SAP HANA Cloud DDL, OData V4 EDMX, and static Clean-Core diagnostics. The playground's CAP 10 linter automatically flags deprecated patterns and offers 1-click Quick Fixes in the full workbench:

| Linter Code | Deprecated Pattern Detected | Clean-Core CAP 10 Replacement |
| --- | --- | --- |
| `CAP10_REMOVED_FLAG` | Removed feature flags in `package.json` (`compat_save_drafts`, `compat_assert_not_null`, `service_level_restrictions`, `calc_elements`) | Remove the flag — CAP 10 enables modern behavior unconditionally |
| `CAP10_ASSERT_MANDATORY` | Checking legacy error code `'ASSERT_MANDATORY'` in JS/CDS/JSON | Replace with `'ASSERT_NOT_NULL'` |
| `CAP10_RAW_SQL` | Executing raw SQL strings via `db.run('SELECT ...')` | Use CQL fluent builders (`SELECT.from(...)`) |

To see the linter fire live, open the `package.json` tab, temporarily add `"features": { "compat_save_drafts": true }` inside `"cds"`, and click :ui[Compile CDS (SQL/EDMX)]{type=button}. A warning diagnostic `[CAP10_REMOVED_FLAG]` appears immediately pinpointing the exact file and line.

> [!RESULT]
> - `POST` without `title` returns **HTTP 400** with `code: "ASSERT_NOT_NULL"` (`Value is required for mandatory element 'Books.title' (ASSERT_NOT_NULL)`).
> - `POST` with `stock: 5000` returns **HTTP 400** with `code: "ASSERT_RANGE"` (`Value 5000 for 'Books.stock' is outside allowed range [0, 1000]`).
> - `POST` with `{"ID": 902, "title": "Clean Core CAP 10", "stock": 25, "price": 29.99}` returns **HTTP 201**.
> - Compiling the unmodified workspace produces zero warnings; adding `compat_save_drafts` emits `[CAP10_REMOVED_FLAG]`.

:ask[What changed with @assert.notNull and compatibility flags in CAP 10?]

---

### Complete the Inventory Restock Handler Challenge {time=5m}

Put your handler and CQL skills together by implementing the **`restockBook`** custom action in `srv/cat-service.js`:

- Destructure `const { book, amount } = req.data;`.
- Validate that `amount` is an integer between `1` and `500`; otherwise abort with `return req.reject(400, 'Restock amount must be between 1 and 500');`.
- Query the target book with `SELECT.one.from(Books).where({ ID: book })`; if it does not exist, abort with `return req.reject(404, \`Book ${book} not found\`);`.
- Increment stock atomically with `await UPDATE(Books).set({ stock: { '+=': amount } }).where({ ID: book });`.
- Re-read the updated book and return `{ ID: updated.ID, title: updated.title, stock: updated.stock }`.

1. Click :ui[Run OData Request (F9)]{type=button} first on `GET /odata/v4/catalog/Books` to spot which books are flagged `[LOW STOCK]` (`Wuthering Heights` at `stock: 12` and `Jane Eyre` at `stock: 11`).
2. Replace the `TODO` inside `this.on('restockBook', ...)` in `srv/cat-service.js`.
3. Switch :ui[HTTP method]{type=field} to `POST`, set :ui[Request path]{type=field} to `/odata/v4/catalog/restockBook`, and test all three cases in :ui[JSON request body]{type=field}:
   - Valid restock: `{"book": 201, "amount": 25}` → **HTTP 200** with `{"ID": 201, "title": "Wuthering Heights", "stock": 37}`
   - Out-of-bounds amount: `{"book": 201, "amount": 600}` → **HTTP 400** (`Restock amount must be between 1 and 500`)
   - Missing book: `{"book": 999, "amount": 10}` → **HTTP 404** (`Book 999 not found`)

:::playground{runtime="cap" title="Step 6: Restock Handler Challenge" request="GET /odata/v4/catalog/Books" persona="admin"}

```js [srv/cat-service.js]
const cds = require('@sap/cds');

module.exports = cds.service.impl(async function() {
  const { Books } = this.entities;

  this.after('READ', 'Books', (each) => {
    if (each.stock < 15) {
      each.title += ' [LOW STOCK]';
    }
  });

  this.on('restockBook', async (req) => {
    const { book, amount } = req.data;
    // TODO:
    // 1. Reject with 400 if !amount || amount < 1 || amount > 500
    // 2. Fetch the book via SELECT.one.from(Books).where({ ID: book }); reject with 404 if missing
    // 3. Increment stock using UPDATE(Books).set({ stock: { '+=': amount } }).where({ ID: book })
    // 4. Re-read the updated row and return { ID: updated.ID, title: updated.title, stock: updated.stock }
    return req.reject(501, 'TODO: implement restockBook');
  });
});
```

```cds [srv/cat-service.cds]
using { my.bookshop as my } from '../db/schema';

service CatalogService @(path: '/odata/v4/catalog') {
  entity Books as projection on my.Books;

  action restockBook(book: Integer, amount: Integer) returns {
    ID    : Integer;
    title : String;
    stock : Integer;
  };
}
```

```cds [db/schema.cds]
namespace my.bookshop;
using { managed } from '@sap/cds/common';

entity Books : managed {
  key ID : Integer;
  title  : String(111) @assert.notNull;
  stock  : Integer default 0 @assert.range: [0, 10000];
  price  : Decimal(9,2);
}
```

:::

When all three test cases pass, paste your completed `srv/cat-service.js` into the **Code Check** box below to verify your solution.

:::hint
Use `{ '+=': amount }` inside `UPDATE(Books).set({ stock: { '+=': amount } }).where({ ID: book })` to add to the existing stock value atomically. Always `return req.reject(...)` so execution stops immediately on invalid input or missing books.
:::

:::solution

```js
const cds = require('@sap/cds');

module.exports = cds.service.impl(async function() {
  const { Books } = this.entities;

  this.after('READ', 'Books', (each) => {
    if (each.stock < 15) {
      each.title += ' [LOW STOCK]';
    }
  });

  this.on('restockBook', async (req) => {
    const { book, amount } = req.data;
    if (!amount || amount < 1 || amount > 500) {
      return req.reject(400, 'Restock amount must be between 1 and 500');
    }

    const found = await SELECT.one.from(Books).where({ ID: book });
    if (!found) {
      return req.reject(404, `Book ${book} not found`);
    }

    await UPDATE(Books).set({ stock: { '+=': amount } }).where({ ID: book });
    const updated = await SELECT.one.from(Books).where({ ID: book });
    console.log(`Restocked ${found.title} by +${amount}; new stock=${updated.stock}`);
    return { ID: updated.ID, title: updated.title, stock: updated.stock };
  });
});
```

:::

> [!TROUBLESHOOT] Handler still returns `501` or updates stock without returning the new value
> - Make sure you removed the starter `return req.reject(501, ...)` line and saved your edits in the `srv/cat-service.js` tab before pressing :kbd[F9].
> - Remember to `await` both `UPDATE(Books)...` and the follow-up `SELECT.one.from(Books)...`, and return `{ ID: updated.ID, title: updated.title, stock: updated.stock }` so the OData action response contains the incremented `stock` count.
