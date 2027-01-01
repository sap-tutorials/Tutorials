---
parser: v2
auto_validation: true
primary_tag: sap-cloud-application-programming-model
tags:
  - tutorial>beginner
  - sap-cloud-application-programming-model
  - business-development>sap-business-ai-platform
  - node-js
  - odata
time: 20
author_name: Thomas Jung
author_profile: https://github.com/jung-thomas
testedWith:
  "@sap/cds": "10.x"
  node: "22"
---

# Build Your First CAP CDS Data Model and OData V4 Service in Your Browser

<!-- description -->Author a clean-core SAP Cloud Application Programming Model (CAP) CDS domain model, seed CSV test data, expose an OData V4 service with associations, compositions, and Fiori UI annotations, and run live queries directly in your browser using the WebAssembly Playground on SAP Business AI Platform.

## You will learn

- How to define a CAP Core Data Services (CDS) domain model with reusable aspects (`cuid`, `managed`, `Currency`) and compile it to CSN JSON, SQLite DDL, SAP HANA Cloud DDL, and OData V4 EDMX
- How to seed in-memory tables with CSV files under `db/data/` and query an OData V4 service endpoint
- How to filter, sort, project, count, and paginate OData V4 collections with `$filter`, `$orderby`, `$select`, `$count`, `$top`, and `$skip`
- How to model CDS `Association` and `Composition` relationships and retrieve nested records with `$expand`
- How to annotate projections with `@UI.LineItem`, `@Common.Label`, and `@readonly`, and test OData V4 `$search`, `POST`, and `PATCH` operations

## Prerequisites

- Any modern desktop or mobile web browser with WebAssembly enabled — zero cloud account, trial setup, or local Node.js installation required
- Optional: open the full [SAP Business AI Platform Playground](/platform-playground/) in a separate tab if you want to experiment with multi-request CRUD sessions beyond the inline sandboxes

---

### Define a CDS domain model with aspects (`cuid`, `managed`) and compile to SQL/EDMX {time=3m}

In the **SAP Cloud Application Programming Model (CAP)**, you model your domain declaratively in **Core Data Services (CDS)** under `db/schema.cds` and expose clean service projections under `srv/`. Reusable aspects from `@sap/cds/common` eliminate boilerplate:

- **`cuid`** adds a canonical UUID primary key (`key ID : UUID`).
- **`managed`** adds audit columns (`createdAt`, `createdBy`, `modifiedAt`, `modifiedBy`).
- **`Currency`** creates a managed association to ISO currency codes backed by a `currency_code` foreign-key column.

Review the two tabs (`db/schema.cds` and `srv/cat-service.cds`) in the inline sandbox below:

1. Click :ui[Compile CDS (SQL/EDMX)]{type=button} to inspect the compiled **CSN JSON**, **SQLite DDL**, **SAP HANA Cloud DDL**, and **OData V4 EDMX `$metadata`** produced from your CDS files.
2. Click :ui[Run OData Request (F9)]{type=button} (or press :kbd[F9] inside the editor) to serve the live `GET /odata/v4/catalog/$metadata` document directly in WebAssembly:

:::playground{runtime="cap" title="Step 1: CDS Schema & Compiler" request="GET /odata/v4/catalog/$metadata"}

```cds [db/schema.cds]
namespace my.bookshop;
using { cuid, managed, Currency } from '@sap/cds/common';

entity Books : managed {
  key ID   : Integer;
  title    : String(111) @assert.notNull;
  descr    : String(500);
  stock    : Integer default 0 @assert.range: [0, 10000];
  price    : Decimal(9,2);
  currency : Currency;
}

entity Orders : cuid, managed {
  book_ID  : Integer @assert.notNull;
  quantity : Integer @assert.notNull @assert.range: [1, 100];
  buyer    : String(111);
}
```

```cds [srv/cat-service.cds]
using { my.bookshop as my } from '../db/schema';

service CatalogService @(path: '/odata/v4/catalog') {
  entity Books as projection on my.Books;
  entity Orders as projection on my.Orders;
}
```

:::

Notice how `CatalogService` projects `my.Books` and `my.Orders` onto `/odata/v4/catalog` without duplicating field definitions. Because `Orders` inherits `cuid` and `managed`, the compiler automatically generates the `ID` UUID key and all four audit fields in both SQLite and SAP HANA Cloud DDL.

> [!RESULT]
> :ui[Compile CDS (SQL/EDMX)]{type=button} displays zero diagnostics alongside generated CSN JSON, `CREATE TABLE` statements for SQLite and SAP HANA Cloud, and the OData V4 EDMX XML. :ui[Run OData Request (F9)]{type=button} returns HTTP `200` with the `<edmx:Edmx Version="4.0">` schema for `CatalogService`.

> [!TIP]
> Compare the **SQLite DDL** and **SAP HANA Cloud DDL** tabs after clicking :ui[Compile CDS (SQL/EDMX)]{type=button} to see how CAP maps `String(111)` to `NVARCHAR(111)` and `Timestamp` to `TIMESTAMP` for SAP HANA Cloud on SAP Business AI Platform.

---

### Seed in-memory data with CSV and query OData V4 {time=3m}

CAP automatically loads initial development data from CSV files placed in `db/data/`. Match the CSV filename to your entity name (for example, `db/data/Books.csv` or `db/data/my.bookshop-Books.csv`) and use column headers that correspond to the entity's flattened elements — including `currency_code` for the `Currency` association.

Inspect the `db/data/Books.csv` tab below and click :ui[Run OData Request (F9)]{type=button} (or press :kbd[F9]) to fetch every seeded book as an OData V4 JSON collection:

:::playground{runtime="cap" title="Step 2: CSV Data Seeding & OData GET" request="GET /odata/v4/catalog/Books"}

```cds [db/schema.cds]
namespace my.bookshop;
using { managed, Currency } from '@sap/cds/common';

entity Books : managed {
  key ID   : Integer;
  title    : String(111) @assert.notNull;
  descr    : String(500);
  stock    : Integer default 0 @assert.range: [0, 10000];
  price    : Decimal(9,2);
  currency : Currency;
}
```

```csv [db/data/Books.csv]
ID,title,descr,stock,price,currency_code
201,Wuthering Heights,Gothic Yorkshire moors novel,12,11.99,GBP
207,Jane Eyre,Coming-of-age classic,28,14.50,GBP
251,The Raven,Narrative poem,45,9.99,USD
252,Eleonora,Romantic short story,10,16.25,USD
271,Catweazle,Time-travel fantasy adventure,22,19.95,EUR
```

```cds [srv/cat-service.cds]
using { my.bookshop as my } from '../db/schema';

service CatalogService @(path: '/odata/v4/catalog') {
  entity Books as projection on my.Books;
}
```

:::

Try appending a sixth line to `db/data/Books.csv` — such as `299,Clean Core Handbook,CAP modeling guide,30,24.00,EUR` — and pressing :kbd[F9]. The WebAssembly CAP runtime recompiles your workspace and returns the new row immediately.

> [!RESULT]
> HTTP `200` returns a JSON payload containing `@odata.context: "$metadata#Books"` and a `value` array with all five seeded books (`201`, `207`, `251`, `252`, and `271`).

---

### Filter, sort, project, and paginate with OData V4 query options {time=3m}

Without writing a single line of JavaScript or SQL, your CAP OData V4 service supports standard OData V4 system query options that CAP pushes down to database queries:

| Query Option | Purpose | Example |
| --- | --- | --- |
| `$filter` | Filter rows using comparison (`eq`, `ne`, `gt`, `ge`, `lt`, `le`) and logical operators (`and`, `or`) | `$filter=stock gt 15` |
| `$orderby` | Sort results ascending (`asc`) or descending (`desc`) | `$orderby=price desc` |
| `$select` | Project only the columns your UI needs to shrink payload size | `$select=ID,title,stock,price` |
| `$count=true` | Include `@odata.count` with the total matching row count | `$count=true` |
| `$top` / `$skip` | Paginate large collections into fixed-size pages | `$top=2&$skip=1` |

Click :ui[Run OData Request (F9)]{type=button} to execute a combined `$filter`, `$orderby`, `$select`, and `$count=true` query against `Books`:

:::playground{runtime="cap" title="Step 3: OData V4 $filter, $orderby, $select & $count" request="GET /odata/v4/catalog/Books?$filter=stock gt 15&$orderby=price desc&$select=ID,title,stock,price&$count=true"}

```cds [db/schema.cds]
namespace my.bookshop;
using { managed, Currency } from '@sap/cds/common';

entity Books : managed {
  key ID   : Integer;
  title    : String(111) @assert.notNull;
  descr    : String(500);
  stock    : Integer default 0 @assert.range: [0, 10000];
  price    : Decimal(9,2);
  currency : Currency;
}
```

```csv [db/data/Books.csv]
ID,title,descr,stock,price,currency_code
201,Wuthering Heights,Gothic Yorkshire moors novel,12,11.99,GBP
207,Jane Eyre,Coming-of-age classic,28,14.50,GBP
251,The Raven,Narrative poem,45,9.99,USD
252,Eleonora,Romantic short story,10,16.25,USD
271,Catweazle,Time-travel fantasy adventure,22,19.95,EUR
```

```cds [srv/cat-service.cds]
using { my.bookshop as my } from '../db/schema';

service CatalogService @(path: '/odata/v4/catalog') {
  entity Books as projection on my.Books;
}
```

:::

> [!RESULT]
> HTTP `200` returns `"@odata.count": 3` and three projected rows ordered by `price desc`: **Catweazle** (`19.95`, stock `22`), **Jane Eyre** (`14.5`), and **The Raven** (`9.99`). Books with `stock <= 15` (*Wuthering Heights* and *Eleonora*) are filtered out, and `descr` is excluded by `$select`.

> [!TIP]
> Append `&$top=2&$skip=1` in the request bar and press :kbd[F9] to fetch page 2 while keeping `"@odata.count": 3` as the total matching count.

---

### Model Associations and Compositions and query with `$expand` {time=4m}

Real-world business models connect related entities. CAP distinguishes two relationship types in CDS:

1. **Managed `Association to`:** Models a loose reference between independent entities. Adding `author : Association to Authors;` on `Books` automatically creates the foreign-key column `author_ID`, and adding `books : Association to many Books on books.author = $self;` on `Authors` defines the back-link.
2. **`Composition of many`:** Models strict parent-child ownership where child records cannot exist independently of their parent — such as `reviews : Composition of many Reviews on reviews.book = $self;` on `Books`.

Review `db/schema.cds`, `db/data/Authors.csv`, `db/data/Books.csv`, and `srv/cat-service.cds`, then click :ui[Run OData Request (F9)]{type=button} to expand each book's `author` inline and cap the result to three rows with `$top=3`:

:::playground{runtime="cap" title="Step 4: Associations, Compositions & $expand" request="GET /odata/v4/catalog/Books?$expand=author&$top=3"}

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
  reviews  : Composition of many Reviews on reviews.book = $self;
}

entity Reviews {
  key ID   : Integer;
  book     : Association to Books;
  reviewer : String(80);
  rating   : Integer @assert.range: [1, 5];
  comment  : String(300);
}
```

```csv [db/data/Authors.csv]
ID,name,country
101,Emily Bronte,GB
107,Charlotte Bronte,GB
150,Edgar Allan Poe,US
170,Richard Carpenter,US
```

```csv [db/data/Books.csv]
ID,title,descr,author_ID,stock,price,currency_code
201,Wuthering Heights,Gothic Yorkshire moors novel,101,12,11.99,GBP
207,Jane Eyre,Coming-of-age classic,107,28,14.50,GBP
251,The Raven,Narrative poem,150,45,9.99,USD
252,Eleonora,Romantic short story,150,10,16.25,USD
271,Catweazle,Time-travel fantasy adventure,170,22,19.95,EUR
```

```csv [db/data/Reviews.csv]
ID,book_ID,reviewer,rating,comment
1,201,Clara,5,Haunting atmosphere and unforgettable characters.
2,201,Devon,4,Timeless classic.
3,207,Priya,5,Compelling first-person narrative.
```

```cds [srv/cat-service.cds]
using { my.bookshop as my } from '../db/schema';

service CatalogService @(path: '/odata/v4/catalog') {
  entity Books as projection on my.Books;
  @readonly entity Authors as projection on my.Authors;
  entity Reviews as projection on my.Reviews;
}
```

:::

:ask[What is the difference between a CDS Association and a Composition?]

> [!RESULT]
> HTTP `200` returns three books (`201`, `207`, `251`), each embedding its resolved `"author"` object (for example, `{"ID": 101, "name": "Emily Bronte", "country": "GB"}` on *Wuthering Heights*).

> [!TIP]
> Change the request path to `GET /odata/v4/catalog/Books(201)?$expand=author,reviews` and press :kbd[F9] to expand both the `Association` (`author`) and the child `Composition` (`reviews`) in one OData V4 call.

---

### Add Fiori UI annotations (`@UI.LineItem`, `@Common.Label`) and CRUD mutations (`POST`/`PATCH`) {time=4m}

CAP separates UI metadata from persistence schemas using **`annotate`** blocks. SAP Fiori elements reads `@UI.LineItem` and `@Common.Label` annotations straight from OData V4 metadata to generate List Report columns and localized field labels with zero manual frontend boilerplate. Meanwhile, **`@readonly`** protects reference entities like `Authors` from unintended write operations.

Explore how `srv/cat-service.cds` layers `@readonly`, `@UI.LineItem`, and `@Common.Label` onto `CatalogService`:

:::walkthrough
```cds
using { my.bookshop as my } from '../db/schema';

service CatalogService @(path: '/odata/v4/catalog') {
  entity Books as projection on my.Books;
  @readonly entity Authors as projection on my.Authors;
}

annotate CatalogService.Books with @(
  UI.LineItem: [
    { Value: title, Label: 'Title' },
    { Value: stock, Label: 'In Stock' },
    { Value: price, Label: 'Price' }
  ]
) {
  title @Common.Label: 'Book Title';
  stock @Common.Label: 'Available Stock';
  price @Common.Label: 'Unit Price';
};
```
1. {3-6} Mount `CatalogService` at `/odata/v4/catalog`, keeping `Books` writable for OData CRUD (`POST`/`PATCH`/`DELETE`) while marking `Authors` as `@readonly` so write attempts return HTTP `405`.
2. {8-14} Attach `@UI.LineItem` to `CatalogService.Books` to declare the default table columns for an SAP Fiori elements List Report.
3. {15-18} Assign human-readable `@Common.Label` texts to individual fields; click :ui[Compile CDS (SQL/EDMX)]{type=button} to verify them in the compiled CSN JSON.
:::

Now run the sandbox below:

1. Click :ui[Run OData Request (F9)]{type=button} to execute `GET /odata/v4/catalog/Books?$search=Bronte` and perform a case-insensitive full-text search across book fields.
2. Click :ui[Compile CDS (SQL/EDMX)]{type=button} and inspect `CatalogService.Books` in the CSN output to verify `@UI.LineItem` and `@Common.Label`.

:::playground{runtime="cap" title="Step 5: UI Annotations & OData V4 CRUD" request="GET /odata/v4/catalog/Books?$search=Bronte"}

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

```csv [db/data/Authors.csv]
ID,name,country
101,Emily Bronte,GB
107,Charlotte Bronte,GB
150,Edgar Allan Poe,US
```

```csv [db/data/Books.csv]
ID,title,descr,author_ID,stock,price,currency_code
201,Wuthering Heights,Gothic Yorkshire moors classic by Emily Bronte,101,12,11.99,GBP
207,Jane Eyre,Coming-of-age classic by Charlotte Bronte,107,28,14.50,GBP
251,The Raven,Narrative poem by Edgar Allan Poe,150,45,9.99,USD
```

```cds [srv/cat-service.cds]
using { my.bookshop as my } from '../db/schema';

service CatalogService @(path: '/odata/v4/catalog') {
  entity Books as projection on my.Books;
  @readonly entity Authors as projection on my.Authors;
}

annotate CatalogService.Books with @(
  UI.LineItem: [
    { Value: title, Label: 'Title' },
    { Value: stock, Label: 'In Stock' },
    { Value: price, Label: 'Price' }
  ]
) {
  title @Common.Label: 'Book Title';
  stock @Common.Label: 'Available Stock';
  price @Common.Label: 'Unit Price';
};
```

:::

You can also test OData V4 CRUD mutations right in the inline request bar — or open the full [SAP Business AI Platform Playground](/platform-playground/) to chain `POST`, `PATCH`, and `GET` calls in a persistent workbench session:

- **Create (`POST /odata/v4/catalog/Books`):** Send `{"ID": 301, "title": "Agnes Grey", "descr": "Novel by Anne Bronte", "author_ID": 101, "stock": 18, "price": 13.50, "currency_code": "GBP"}` to receive HTTP `201 Created`.
- **Update (`PATCH /odata/v4/catalog/Books(201)`):** Send `{"stock": 25}` to update stock and receive HTTP `200 OK` with the patched entity.
- **Read-only guard (`POST /odata/v4/catalog/Authors`):** Send `{"ID": 199, "name": "New Author", "country": "GB"}` to confirm `@readonly` rejects writes with HTTP `405 Method Not Allowed`.

:ask[How do SAP Fiori elements apps consume @UI.LineItem and @Common.Label annotations from CAP?]

> [!RESULT]
> `GET /odata/v4/catalog/Books?$search=Bronte` returns HTTP `200` with the two matching Bronte classics (*Wuthering Heights* and *Jane Eyre*), while *The Raven* is excluded.

> [!TIP]
> Because `Books.stock` declares `@assert.range: [0, 10000]`, trying to `POST` a book with `"stock": 99999` is automatically rejected with HTTP `400` and error code `ASSERT_RANGE` before touching the database.

---

### Complete the Product Catalog CDS Modeling Challenge {time=3m}

Put everything you learned together by completing the `my.store` Product Catalog model and `StoreService`:

- In `db/schema.cds`, add a managed association **`category : Association to Categories;`** to `Products` (matching `category_ID` in `db/data/Products.csv`) and a reverse to-many association **`products : Association to many Products on products.category = $self;`** to `Categories`.
- In `srv/store-service.cds`, mark `Categories` as **`@readonly`** and add an `annotate StoreService.Products with` block defining **`@UI.LineItem`** (for `name`, `stock`, `price`) and **`@Common.Label`** on `name` (`'Product Name'`) and `price` (`'Unit Price'`).

Complete the `TODO` comments below, click :ui[Compile CDS (SQL/EDMX)]{type=button} to verify zero diagnostics and CSN annotations, and click :ui[Run OData Request (F9)]{type=button} to confirm each product expands its nested `category` object:

:::playground{runtime="cap" title="Step 6: Product Catalog CDS Challenge" request="GET /odata/v4/store/Products?$expand=category"}

```cds [db/schema.cds]
namespace my.store;
using { managed, Currency } from '@sap/cds/common';

entity Categories : managed {
  key ID   : Integer;
  name     : String(80) @assert.notNull;
  // TODO: Add products : Association to many Products on products.category = $self;
}

entity Products : managed {
  key ID   : Integer;
  name     : String(100) @assert.notNull;
  stock    : Integer default 0 @assert.range: [0, 5000];
  price    : Decimal(9,2);
  currency : Currency;
  // TODO: Add category : Association to Categories;
}
```

```csv [db/data/Categories.csv]
ID,name
1,Hardware
2,Cloud Books
```

```csv [db/data/Products.csv]
ID,name,category_ID,stock,price,currency_code
101,USB-C Docking Station,1,35,89.99,EUR
102,CAP Clean-Core Guide,2,18,39.50,EUR
103,Mechanical Keyboard,1,12,129.00,USD
```

```cds [srv/store-service.cds]
using { my.store as store } from '../db/schema';

service StoreService @(path: '/odata/v4/store') {
  entity Products as projection on store.Products;
  // TODO: Mark Categories as @readonly
  entity Categories as projection on store.Categories;
}

// TODO: Annotate StoreService.Products with UI.LineItem and @Common.Label for name and price
```

:::

When `GET /odata/v4/store/Products?$expand=category` returns each product with its expanded `"category"` object (`Hardware` or `Cloud Books`), paste your completed `db/schema.cds` and `srv/store-service.cds` into the **Code Check** box below to verify your solution.

:::hint
In `db/schema.cds`, add `category : Association to Categories;` inside `entity Products` and `products : Association to many Products on products.category = $self;` inside `entity Categories`. In `srv/store-service.cds`, prefix `entity Categories` with `@readonly` and add an `annotate StoreService.Products with @( UI.LineItem: [ ... ] ) { ... };` block.
:::

:::solution

```cds [db/schema.cds]
namespace my.store;
using { managed, Currency } from '@sap/cds/common';

entity Categories : managed {
  key ID   : Integer;
  name     : String(80) @assert.notNull;
  products : Association to many Products on products.category = $self;
}

entity Products : managed {
  key ID   : Integer;
  name     : String(100) @assert.notNull;
  stock    : Integer default 0 @assert.range: [0, 5000];
  price    : Decimal(9,2);
  currency : Currency;
  category : Association to Categories;
}
```

```cds [srv/store-service.cds]
using { my.store as store } from '../db/schema';

service StoreService @(path: '/odata/v4/store') {
  entity Products as projection on store.Products;
  @readonly entity Categories as projection on store.Categories;
}

annotate StoreService.Products with @(
  UI.LineItem: [
    { Value: name, Label: 'Product' },
    { Value: stock, Label: 'Stock' },
    { Value: price, Label: 'Price' }
  ]
) {
  name  @Common.Label: 'Product Name';
  price @Common.Label: 'Unit Price';
};
```

:::

> [!TROUBLESHOOT] Expanded `category` object is missing from the OData response
> Verify that the element name in `Products` is spelled `category` (lowercase) so it matches both `?$expand=category` and the `category_ID` foreign-key column in `db/data/Products.csv`, and check that `Categories` is exposed in `StoreService`.
