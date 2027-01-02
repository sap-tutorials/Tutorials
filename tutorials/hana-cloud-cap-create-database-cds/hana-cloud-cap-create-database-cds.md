---
parser: v2
auto_validation: true
time: 15
author_name: Thomas Jung
author_profile: https://github.com/jung-thomas
primary_tag: technology-platform>sap-hana-cloud
tags:
  - tutorial>beginner
  - sap-cloud-application-programming-model
  - technology-platform>sap-business-application-studio
  - technology-platform>sap-hana
  - business-development>sap-business-ai-platform
video:
  url: https://www.youtube.com/watch?v=uS_vT-gHYMo
  title: Create Database Artifacts Using Core Data Services (CDS) for SAP HANA Cloud
testedWith:
  "@sap/cds": "10.x"
  node: "22"
  "SAP Business AI Platform Playground": "WASM"
syncGroups:
  env:
    label: Execution Environment
    values: [SAP Business Application Studio, Browser Playground]
---

# Create Database Artifacts Using Core Data Services (CDS) for SAP HANA Cloud

<!-- description --> Use SAP Cloud Application Programming Model (CAP) and Core Data Services (CDS) to generate, deploy, seed, and query SAP HANA Cloud database artifacts.

## You will learn

- How to use SAP Cloud Application Programming Model (CAP) Core Data Services (CDS) to define database entities with reusable aspects
- How to expose persistence entities through an OData V4 service projection and compile SAP HANA Cloud DDL artifacts
- How to deploy an HDI container, load CSV sample data, and verify records with SQL in SAP Business Application Studio or directly in the WebAssembly Browser Playground

## Prerequisites

- **SAP Business Application Studio path:** This tutorial targets SAP HANA Cloud (not SAP HANA on premise or SAP HANA, express edition) and requires a CAP project from :tutorial[hana-cloud-cap-create-project]
- **Browser Playground path:** Any modern desktop or mobile web browser with WebAssembly enabled — no cloud account, trial setup, or local installation required

---

### Create database entities {time=3m}

The SAP Cloud Application Programming Model (CAP) uses Core Data Services (CDS) to define persistence artifacts in the `db` module. Because CDS models are database-agnostic — working across SAP HANA Cloud, SQLite, and PostgreSQL — you start by defining two clean entities (`Headers` and `Items`) using standard scalar types and reusable aspects from `@sap/cds/common`.

Walk through the `db/interactions.cds` model line by line before creating it:

:::walkthrough
```cds
namespace app.interactions;

using {
    Country,
    Currency,
    cuid,
    managed
} from '@sap/cds/common';

type BusinessKey : String(10);
type Price       : Decimal(10, 2);
type Text        : String(1024);

entity Headers : cuid, managed {
    items   : Composition of many Items
                  on items.interaction = $self;
    partner : BusinessKey;
    country : Country;
};

entity Items : cuid {
    interaction : Association to Headers;
    text        : localized Text;
    date        : DateTime;
    @Semantics.amount.currencyCode: 'currency'
    price       : Price;
    currency    : Currency;
};
```

1. {1} Declares the `app.interactions` namespace, which prefixes all physical database tables generated from this file (for example, `app_interactions_Headers`).
2. {3-8} Imports reusable aspects and code-list types from `@sap/cds/common`: `cuid` adds a `UUID` primary key (`ID`), `managed` adds audit columns (`createdAt`, `createdBy`, `modifiedAt`, `modifiedBy`), and `Country` / `Currency` generate managed associations backed by `country_code` and `currency_code` columns.
3. {10-12} Defines custom scalar types (`BusinessKey`, `Price`, `Text`) to enforce consistent column lengths and decimal precision across entities.
4. {14-19} Declares the `Headers` entity with a `Composition of many Items` relationship so child items share the lifecycle of their parent header.
5. {21-28} Declares the `Items` entity with a back-association to `Headers`, a `localized Text` element (which automatically generates the companion `app_interactions_Items_texts` table for translations), and an amount/currency pair linked by `@Semantics.amount.currencyCode`.
:::

:ask[How does CAP translate a localized CDS element into SAP HANA Cloud database tables?]

[OPTION BEGIN [SAP Business Application Studio] sync=env]

1. In the `db` folder, right-click and choose :ui[New File]{type=button}.

    ![New File](new_file.png)

2. Name the file `interactions.cds`.

    ![Interactions.cds](interactions_cds.png)

3. Add the following CDS definitions to `db/interactions.cds`:

    ```cds
    namespace app.interactions;

    using {
        Country,
        Currency,
        cuid,
        managed
    } from '@sap/cds/common';

    type BusinessKey : String(10);
    type Price       : Decimal(10, 2);
    type Text        : String(1024);

    entity Headers : cuid, managed {
        items   : Composition of many Items
                      on items.interaction = $self;
        partner : BusinessKey;
        country : Country;
    };

    entity Items : cuid {
        interaction : Association to Headers;
        text        : localized Text;
        date        : DateTime;
        @Semantics.amount.currencyCode: 'currency'
        price       : Price;
        currency    : Currency;
    };
    ```

    > [!NOTE]
    > You are declaring two related design-time entities. When built and deployed, CAP converts these declarations into physical runtime tables (`app_interactions_Headers`, `app_interactions_Items`, and `app_interactions_Items_texts`) in SAP HANA Cloud.

4. Because the model references SAP's reusable code-list content (lists of countries, currencies, and languages), install `@sap/cds-common-content` from the integrated terminal:

    ```console
    $ npm install @sap/cds-common-content
    ```

[OPTION END]

[OPTION BEGIN [Browser Playground] sync=env]

1. Review `db/interactions.cds` in the inline sandbox below.
2. Click :ui[Compile CDS (SQL/EDMX)]{type=button} and open the **SAP HANA Cloud DDL** tab to inspect the generated physical table definitions for `app_interactions_Headers`, `app_interactions_Items`, and `app_interactions_Items_texts`:

:::playground{runtime="cap" title="Step 1: Define db/interactions.cds & Compile SAP HANA Cloud DDL"}

```cds [db/interactions.cds]
namespace app.interactions;

using {
    Country,
    Currency,
    cuid,
    managed
} from '@sap/cds/common';

type BusinessKey : String(10);
type Price       : Decimal(10, 2);
type Text        : String(1024);

entity Headers : cuid, managed {
    items   : Composition of many Items
                  on items.interaction = $self;
    partner : BusinessKey;
    country : Country;
};

entity Items : cuid {
    interaction : Association to Headers;
    text        : localized Text;
    date        : DateTime;
    @Semantics.amount.currencyCode: 'currency'
    price       : Price;
    currency    : Currency;
};
```

:::

> [!RESULT]
> :ui[Compile CDS (SQL/EDMX)]{type=button} succeeds with zero diagnostics and produces SAP HANA Cloud `CREATE COLUMN TABLE` statements for `app_interactions_Headers` (including `cuid` and `managed` columns), `app_interactions_Items`, `app_interactions_Items_texts` (generated automatically from `localized Text`), and the referenced `sap.common` code-list tables.

> [!TIP]
> The Browser Playground pre-bundles `@sap/cds/common` and standard SAP code lists in WebAssembly, so you do not need to run `npm install @sap/cds-common-content` here.

[OPTION END]

### Create service interface {time=3m}

Next, expose your persistence entities through a CAP service definition in `srv/interaction_srv.cds`. Separating the `srv` layer from `db` lets you publish clean OData V4 projections — including read-only code lists like `sap.common.Languages` — without exposing raw table structures directly.

:ask[Why does CAP separate service projections in srv/ from persistence entities in db/?]

[OPTION BEGIN [SAP Business Application Studio] sync=env]

1. In the `srv` (**not `src`!**) folder, create a new file named `interaction_srv.cds`.

    ![interaction_srv.cds](interactions_srv.png)

2. Add the following service definition to `srv/interaction_srv.cds`:

    ```cds
    using app.interactions from '../db/interactions';
    using {sap} from '@sap/cds-common-content';

    service CatalogService {

        @odata.draft.enabled: true
        entity Interactions_Header as projection on interactions.Headers;

        entity Interactions_Items  as projection on interactions.Items;

        @readonly
        entity Languages           as projection on sap.common.Languages;
    }
    ```

3. Save all files (:kbd[Mod+S]).

    > [!NOTE]
    > `CatalogService` exposes `Headers`, `Items`, and `sap.common.Languages` as OData V4 entity projections, with `@odata.draft.enabled: true` on `Interactions_Header` for Fiori Elements draft editing and `@readonly` protecting the `Languages` code list.

4. Run the production CDS build from the terminal:

    ```console
    $ cds build --production
    ```

    ![cds build](cds_build.png)

5. Review the console output and scroll up to see all generated artifacts.

    ![cds build log](cds_build_log.png)

[OPTION END]

[OPTION BEGIN [Browser Playground] sync=env]

1. Open the `srv/interaction_srv.cds` tab in the sandbox below and inspect how `CatalogService @(path: '/odata/v4/catalog')` projects `Interactions_Header`, `Interactions_Items`, and `Languages` (from `sap.common.Languages`).
2. Click :ui[Compile CDS (SQL/EDMX)]{type=button} to inspect the generated **SAP HANA Cloud DDL** and **OData V4 EDMX**.
3. Click :ui[Run OData Request (F9)]{type=button} (or press :kbd[F9]) to fetch the live `GET /odata/v4/catalog/$metadata` document:

:::playground{runtime="cap" title="Step 2: Expose CatalogService & Inspect OData V4 $metadata" request="GET /odata/v4/catalog/$metadata"}

```cds [db/interactions.cds]
namespace app.interactions;

using {
    Country,
    Currency,
    cuid,
    managed
} from '@sap/cds/common';

type BusinessKey : String(10);
type Price       : Decimal(10, 2);
type Text        : String(1024);

entity Headers : cuid, managed {
    items   : Composition of many Items
                  on items.interaction = $self;
    partner : BusinessKey;
    country : Country;
};

entity Items : cuid {
    interaction : Association to Headers;
    text        : localized Text;
    date        : DateTime;
    @Semantics.amount.currencyCode: 'currency'
    price       : Price;
    currency    : Currency;
};
```

```cds [srv/interaction_srv.cds]
using app.interactions from '../db/interactions';
using { sap } from '@sap/cds/common';

service CatalogService @(path: '/odata/v4/catalog') {

    @odata.draft.enabled: true
    entity Interactions_Header as projection on interactions.Headers;

    entity Interactions_Items  as projection on interactions.Items;

    @readonly
    entity Languages           as projection on sap.common.Languages;
}
```

:::

> [!RESULT]
> :ui[Run OData Request (F9)]{type=button} returns HTTP `200` with the `<edmx:Edmx Version="4.0">` schema exposing `Interactions_Header`, `Interactions_Items`, and `Languages` along with their navigation properties and key annotations.

[OPTION END]

### Explore generated design-time artifacts and deploy HDI container {time=3m}

When `cds build --production` runs, CAP compiles your database-agnostic `.cds` entities into SAP HANA Cloud `.hdbtable` and `.hdbview` design-time artifacts. Those artifacts are then deployed into an **SAP HANA Deployment Infrastructure (HDI)** container, which isolates your project's database schema and runtime objects.

[OPTION BEGIN [SAP Business Application Studio] sync=env]

1. Inspect the build log in the console and open the newly generated `/gen/db/src/gen` folder to view the `.hdbtable` and `.hdbview` files generated from your CDS model.

    ![Results of cds build](generated_objects.png)

2. Expand the **SAP HANA Projects** view in the sidebar to prepare deployment to SAP HANA Cloud.

    ![SAP HANA Projects view](hana_projects_view.png)

3. Click the :ui[Bind]{type=button} icon next to **Database Connections** to bind your project to an HDI container instance.

    ![Bind Project](start_bind.png)

4. If either warning dialog appears, choose :ui[Continue]{type=button} (nothing is deleted because you are creating a new HDI container instance) and :ui[Enable]{type=button} (automatic undeploy keeps development schemas clean when artifacts are removed).

    ![Binding Warning #1](warning1.png)

    ![Binding Warning #2](warning2.png)

5. Follow the command palette wizard at the top of SAP Business Application Studio. Confirm your Cloud Foundry endpoint and credentials if prompted.

    ![Confirm Credentials](confirm_credentials.png)

6. For the binding option, select :ui[Bind to an HDI container]{type=button}.

    ![Bind to an HDI container](bind_hdi.png)

7. Choose :ui[Create a new service instance]{type=button}.

    ![Create a new service instance](create_Service_instance.png)

8. Shorten the generated service instance name to `MyHANAApp-dev` (append a group number or your initials if you are working in a shared workshop environment so your container remains unique, and use that name in subsequent steps).

    ![Generated Service Name](generated_service_name.png)

9. Wait a minute or two while the HDI container service instance is provisioned in SAP HANA Cloud.

    ![Service Creation Progress](progress.png)

    > [!TROUBLESHOOT] HDI container binding fails due to a timing issue
    > Sometimes the initial bind times out while the HDI container finishes provisioning. Repeat the bind wizard, and this time select the existing `MyHANAApp-dev` HDI container instead of creating a new one.

10. Once completed, **Database Connections** displays your project bound to the newly created HDI container instance.

    ![Bound Connection](bound_connection.png)

11. Before deploying, increase the integrated terminal scrollback buffer so you can inspect the full deployment log: select :menu[File > Preferences > Settings], search for `Terminal › Integrated: Scrollback`, and set the value to `10000`.

12. Click the :ui[Deploy]{type=button} (rocket) button at the `db` folder level in the **SAP HANA Projects** view.

    ![Deploy](deploy.png)

13. Scroll up in the terminal console to review the deployed runtime tables and views.

> [!DETAILS] What is going on behind the scenes?
> CDS (Core Data Services) lets you declare both persistence and services using a single declarative language (see the [SAP Help Portal CDS documentation](https://help.sap.com/viewer/65de2977205c403bbc107264b8eccf4b/Cloud/en-US/855e00bd559742a3b8276fbed4af1008.html) and [this explanatory video](https://www.youtube.com/watch?v=UuXURLt1IQE&list=PL6RpkC85SLQAPHYG1x6IEu_exE5pa0UK_&index=7)).
>
> 1. You declared design-time entities and services in `.cds` files:
>    ![Build database module](cds1.png)
> 2. `cds build --production` translated your `.cds` files into SAP HANA-specific `.hdbtable` SQLDDL design-time artifacts:
>    ![Build database module](cds2.png)
> 3. HDI deployment converted those `.hdbtable` files into physical runtime tables inside your SAP HANA Cloud database:
>    ![Build database module](cds3.png)
> 4. Checking services in your Cloud Foundry space shows the provisioned [HDI container](https://help.sap.com/viewer/4505d0bdaf4948449b7f7379d24d0f0d/latest/en-US/e28abca91a004683845805efc2bf967c.html) instance:
>    ![Build database module](console.png)

[OPTION END]

[OPTION BEGIN [Browser Playground] sync=env]

1. Click :ui[Run CLI (F9)]{type=button} (or press :kbd[F9]) in the simulated terminal below to execute `cds build --production` and generate the SAP HANA Cloud deployment artifacts.
2. Run the remaining commands from `commands.sh` in the terminal (one by one or chained with `&&`) to provision the `MyHANAApp-dev` HDI container (`hana` service, `hdi-shared` plan), list your Cloud Foundry services, and check SAP HANA Cloud connection status with `hana-cli status`:

:::playground{runtime="platform" mode="terminal" title="Step 3: Build CDS & Provision HDI Container (MyHANAApp-dev)" command="cds build --production"}

```sh [commands.sh]
# 1. Compile CDS models into SAP HANA Cloud production artifacts
cds build --production

# 2. Provision an SAP HANA Cloud HDI container service instance
cf create-service hana hdi-shared MyHANAApp-dev

# 3. Verify the provisioned HDI container in your Cloud Foundry space
cf services

# 4. Inspect SAP HANA Cloud / HDI container status
hana-cli status
```

:::

> [!RESULT]
> `cds build --production` reports the generated database artifacts, `cf create-service hana hdi-shared MyHANAApp-dev` provisions the HDI container instance in the sandbox space, `cf services` lists `MyHANAApp-dev` with plan `hdi-shared`, and `hana-cli status` confirms the active SAP HANA Cloud connection context.

[OPTION END]

### Check the Database Explorer {time=2m}

Now verify the runtime tables, columns, and code-list views created from your CDS model.

[OPTION BEGIN [SAP Business Application Studio] sync=env]

1. In the **SAP HANA Projects** view, click the :ui[Open HDI Container]{type=button} button.

    ![Press Open HDI Container](open_hdi_container.png)

2. SAP HANA Database Explorer opens in a new browser tab with your project's HDI container automatically selected.

3. Navigate to **Tables** and click the `APP_INTERACTIONS_HEADERS` (`Headers`) table to inspect its columns and types.

    ![Open Table Definition](db_explorer1.png)

4. Notice how the physical table name matches the generated `.hdbtable` artifact and sits inside the isolated physical schema managed by your HDI container.

    > [!NOTE]
    > Unless a schema name is explicitly configured during deployment, HDI containers generate unique schema names per container instance so multiple developers can safely work on parallel versions in the same SAP HANA Cloud database.
    >
    > ![Build database module](8.png)

[OPTION END]

[OPTION BEGIN [Browser Playground] sync=env]

1. Click :ui[Compile CDS (SQL/EDMX)]{type=button} and review the **SAP HANA Cloud DDL** tab to inspect the generated physical `CREATE COLUMN TABLE` definitions for `app_interactions_Headers`, `app_interactions_Items`, and `app_interactions_Items_texts` — notice how `cuid` (`ID NVARCHAR(36)`), `managed` (`createdAt`, `createdBy`, `modifiedAt`, `modifiedBy`), and foreign-key columns (`country_code`, `currency_code`, `interaction_ID`) are materialized.
2. Click :ui[Run OData Request (F9)]{type=button} (or press :kbd[F9]) to execute `GET /odata/v4/catalog/Languages` and inspect the pre-seeded `sap.common.Languages` code list:

:::playground{runtime="cap" title="Step 4: Inspect Generated SAP HANA Cloud Tables & Languages Code List" request="GET /odata/v4/catalog/Languages"}

```cds [db/interactions.cds]
namespace app.interactions;

using {
    Country,
    Currency,
    cuid,
    managed
} from '@sap/cds/common';

type BusinessKey : String(10);
type Price       : Decimal(10, 2);
type Text        : String(1024);

entity Headers : cuid, managed {
    items   : Composition of many Items
                  on items.interaction = $self;
    partner : BusinessKey;
    country : Country;
};

entity Items : cuid {
    interaction : Association to Headers;
    text        : localized Text;
    date        : DateTime;
    @Semantics.amount.currencyCode: 'currency'
    price       : Price;
    currency    : Currency;
};
```

```cds [srv/interaction_srv.cds]
using app.interactions from '../db/interactions';
using { sap } from '@sap/cds/common';

service CatalogService @(path: '/odata/v4/catalog') {

    @odata.draft.enabled: true
    entity Interactions_Header as projection on interactions.Headers;

    entity Interactions_Items  as projection on interactions.Items;

    @readonly
    entity Languages           as projection on sap.common.Languages;
}
```

:::

> [!RESULT]
> The **SAP HANA Cloud DDL** tab displays the physical table definitions matching your CDS entities, and `GET /odata/v4/catalog/Languages` returns HTTP `200` with the seeded ISO language code-list entries from `sap.common.Languages`.

[OPTION END]

### Load data into your tables {time=2m}

Now populate your `Headers` (4 rows), `Items` (6 rows), and `Items.texts` (4 localized rows) tables with sample customer interaction data.

[OPTION BEGIN [SAP Business Application Studio] sync=env]

1. Download the three sample CSV files to your local file system: [app.interactions-Headers.csv](https://raw.githubusercontent.com/SAP-samples/hana-opensap-cloud-2020/main/tutorial/app.interactions-Headers.csv), [app.interactions-Items.csv](https://raw.githubusercontent.com/SAP-samples/hana-opensap-cloud-2020/main/tutorial/app.interactions-Items.csv), and [app.interactions-Items.texts.csv](https://raw.githubusercontent.com/SAP-samples/hana-opensap-cloud-2020/main/tutorial/app.interactions-Items.texts.csv).

2. In SAP HANA Database Explorer, right-click the `Headers` table and choose :ui[Import Data]{type=button}.

    ![Import data](10.png)

3. Select :ui[Import Data]{type=button} and click :ui[Step 2]{type=button}.

    ![Import data](10_1.png)

4. Choose :ui[Local]{type=field} for **Import Data From**, browse for `app.interactions-Headers.csv`, and click :ui[Step 3]{type=button}.

    ![Import data](11.png)

5. Keep the default import target and click :ui[Step 4]{type=button}.

    ![Import data](12.png)

6. Keep the default table mapping and click :ui[Step 5]{type=button}.

    ![Import data](13.png)

7. Keep the default error handling settings and click :ui[Review]{type=button}.

    ![Import data](14.png)

8. Click :ui[Import into Database]{type=button}.

    ![Import data](15.png)

9. Confirm that 4 records were imported successfully.

    ![Import data](16.png)

10. Repeat the import wizard for `app.interactions-Items.csv` (into the `ITEMS` table) and `app.interactions-Items.texts.csv` (into the `ITEMS_TEXTS` table).

    ![Import data](17.png)

[OPTION END]

[OPTION BEGIN [Browser Playground] sync=env]

1. Inspect the three CSV tabs under `db/data/` (`app.interactions-Headers.csv`, `app.interactions-Items.csv`, and `app.interactions-Items.texts.csv`) in the sandbox below — CAP automatically loads initial data from CSV files named `<namespace>-<Entity>.csv`.
2. Click :ui[Run OData Request (F9)]{type=button} (or press :kbd[F9]) to execute `GET /odata/v4/catalog/Interactions_Header?$expand=items` and inspect all 4 headers expanded with their 6 nested items:

:::playground{runtime="cap" title="Step 5: Seed CSV Data into Headers, Items & Localized Texts" request="GET /odata/v4/catalog/Interactions_Header?$expand=items"}

```cds [db/interactions.cds]
namespace app.interactions;

using {
    Country,
    Currency,
    cuid,
    managed
} from '@sap/cds/common';

type BusinessKey : String(10);
type Price       : Decimal(10, 2);
type Text        : String(1024);

entity Headers : cuid, managed {
    items   : Composition of many Items
                  on items.interaction = $self;
    partner : BusinessKey;
    country : Country;
};

entity Items : cuid {
    interaction : Association to Headers;
    text        : localized Text;
    date        : DateTime;
    @Semantics.amount.currencyCode: 'currency'
    price       : Price;
    currency    : Currency;
};
```

```cds [srv/interaction_srv.cds]
using app.interactions from '../db/interactions';
using { sap } from '@sap/cds/common';

service CatalogService @(path: '/odata/v4/catalog') {

    @odata.draft.enabled: true
    entity Interactions_Header as projection on interactions.Headers;

    entity Interactions_Items  as projection on interactions.Items;

    @readonly
    entity Languages           as projection on sap.common.Languages;
}
```

```csv [db/data/app.interactions-Headers.csv]
ID,createdAt,createdBy,modifiedAt,modifiedBy,partner,country_code
45fc6542-c57b-4ea9-9554-9b40dd46f93b,2024-04-03 18:24:50,User_0,2024-04-03 19:24:50,User_1,0100000000,CA
7528b7b3-f654-4dd1-ae28-0a925bd8eca3,2024-04-02 18:24:50,User_1,2024-04-02 19:24:50,User_2,0100000002,US
afad7147-a2c8-4357-92ad-60e37dc6b92c,2024-04-01 18:24:50,User_2,2024-04-01 19:24:50,User_3,0100000003,DE
968c0474-08bc-4f43-82d3-0e9e6166c722,2024-03-31 18:24:50,User_3,2024-03-31 19:24:50,User_4,0100000004,FR
```

```csv [db/data/app.interactions-Items.csv]
ID,interaction_ID,text,date,price,currency_code
2e1a82e7-1f39-4748-85cc-6675292a55cc,45fc6542-c57b-4ea9-9554-9b40dd46f93b,Customer loves the product. Wants to try it before purchasing.,2024-04-03 18:24:50,100,USD
9dec3516-8212-491f-95e2-5184870dba6d,45fc6542-c57b-4ea9-9554-9b40dd46f93b,Quality is essential to the product.,2024-04-03 18:24:50,250,USD
fc0d764b-952e-49a2-824f-183dbfb732a9,7528b7b3-f654-4dd1-ae28-0a925bd8eca3,She is the decision maker. The customer is happy about the trial.,2024-04-03 18:24:50,310,EUR
2aede967-316a-4ca2-862b-160d2beb13a4,7528b7b3-f654-4dd1-ae28-0a925bd8eca3,Customer is happy about the features.,2024-04-03 18:24:50,100,EUR
ab6345d7-6519-40be-882b-8ad1a0210672,afad7147-a2c8-4357-92ad-60e37dc6b92c,The customer will make the decision based on recommendations and features.,2024-04-03 18:24:50,110,USD
47a090b0-a0c4-4f1d-9df5-0f1e02caaaa4,968c0474-08bc-4f43-82d3-0e9e6166c722,,2024-04-03 18:24:50,500,EUR
```

```csv [db/data/app.interactions-Items.texts.csv]
locale,ID,text
de,47a090b0-a0c4-4f1d-9df5-0f1e02caaaa4,"Er liebt es, sich mit anderen auszutauschen und gemeinsam das Leben zu genießen"
fr,2e1a82e7-1f39-4748-85cc-6675292a55cc,"Le client adore le produit. Il veut l'essayer avant de l'acheter."
de,2e1a82e7-1f39-4748-85cc-6675292a55cc,"Der Kunde liebt das Produkt. Er möchte es ausprobieren, bevor er es kauft."
de,9dec3516-8212-491f-95e2-5184870dba6d,"Qualität ist für das Produkt wesentlich."
```

:::

> [!RESULT]
> HTTP `200` returns a JSON collection containing all 4 `Interactions_Header` records (`CA`, `US`, `DE`, `FR`), each expanded with its matching child records from the 6 seeded `Interactions_Items` rows.

[OPTION END]

### Check data loaded into the tables {time=2m}

Query the loaded `Items` rows with a `LIKE '%happy%'` filter and count the matching records to complete the validation check below.

[OPTION BEGIN [SAP Business Application Studio] sync=env]

1. In SAP HANA Database Explorer, right-click the `Items` table and click :ui[Generate Select Statement]{type=button}.

    ![Generate select statement](18.png)

2. Append the following `WHERE` clause to the generated `SELECT` statement and execute it:

    ```sql
    WHERE "TEXT" LIKE '%happy%';
    ```

3. Count how many rows appear in the query output and answer the validation question below.

[OPTION END]

[OPTION BEGIN [Browser Playground] sync=env]

1. In the CAP Interactive REPL (`cds >`) below, execute the following SQL query against the seeded `app_interactions_Items` table:

    ```js
    await cds.run('SELECT ID, text, price, currency_code FROM app_interactions_Items WHERE "TEXT" LIKE \'%happy%\'')
    ```

2. Optionally, run `await SELECT.from('app.interactions.Items')` to view all 6 seeded rows and compare them with your filtered query output.

:::playground{runtime="cap" mode="repl" title="Step 6: Query Loaded Items with SQL LIKE '%happy%'"}

```cds [db/interactions.cds]
namespace app.interactions;

using {
    Country,
    Currency,
    cuid,
    managed
} from '@sap/cds/common';

type BusinessKey : String(10);
type Price       : Decimal(10, 2);
type Text        : String(1024);

entity Headers : cuid, managed {
    items   : Composition of many Items
                  on items.interaction = $self;
    partner : BusinessKey;
    country : Country;
};

entity Items : cuid {
    interaction : Association to Headers;
    text        : localized Text;
    date        : DateTime;
    @Semantics.amount.currencyCode: 'currency'
    price       : Price;
    currency    : Currency;
};
```

```cds [srv/interaction_srv.cds]
using app.interactions from '../db/interactions';
using { sap } from '@sap/cds/common';

service CatalogService @(path: '/odata/v4/catalog') {

    @odata.draft.enabled: true
    entity Interactions_Header as projection on interactions.Headers;

    entity Interactions_Items  as projection on interactions.Items;

    @readonly
    entity Languages           as projection on sap.common.Languages;
}
```

```csv [db/data/app.interactions-Headers.csv]
ID,createdAt,createdBy,modifiedAt,modifiedBy,partner,country_code
45fc6542-c57b-4ea9-9554-9b40dd46f93b,2024-04-03 18:24:50,User_0,2024-04-03 19:24:50,User_1,0100000000,CA
7528b7b3-f654-4dd1-ae28-0a925bd8eca3,2024-04-02 18:24:50,User_1,2024-04-02 19:24:50,User_2,0100000002,US
afad7147-a2c8-4357-92ad-60e37dc6b92c,2024-04-01 18:24:50,User_2,2024-04-01 19:24:50,User_3,0100000003,DE
968c0474-08bc-4f43-82d3-0e9e6166c722,2024-03-31 18:24:50,User_3,2024-03-31 19:24:50,User_4,0100000004,FR
```

```csv [db/data/app.interactions-Items.csv]
ID,interaction_ID,text,date,price,currency_code
2e1a82e7-1f39-4748-85cc-6675292a55cc,45fc6542-c57b-4ea9-9554-9b40dd46f93b,Customer loves the product. Wants to try it before purchasing.,2024-04-03 18:24:50,100,USD
9dec3516-8212-491f-95e2-5184870dba6d,45fc6542-c57b-4ea9-9554-9b40dd46f93b,Quality is essential to the product.,2024-04-03 18:24:50,250,USD
fc0d764b-952e-49a2-824f-183dbfb732a9,7528b7b3-f654-4dd1-ae28-0a925bd8eca3,She is the decision maker. The customer is happy about the trial.,2024-04-03 18:24:50,310,EUR
2aede967-316a-4ca2-862b-160d2beb13a4,7528b7b3-f654-4dd1-ae28-0a925bd8eca3,Customer is happy about the features.,2024-04-03 18:24:50,100,EUR
ab6345d7-6519-40be-882b-8ad1a0210672,afad7147-a2c8-4357-92ad-60e37dc6b92c,The customer will make the decision based on recommendations and features.,2024-04-03 18:24:50,110,USD
47a090b0-a0c4-4f1d-9df5-0f1e02caaaa4,968c0474-08bc-4f43-82d3-0e9e6166c722,,2024-04-03 18:24:50,500,EUR
```

```csv [db/data/app.interactions-Items.texts.csv]
locale,ID,text
de,47a090b0-a0c4-4f1d-9df5-0f1e02caaaa4,"Er liebt es, sich mit anderen auszutauschen und gemeinsam das Leben zu genießen"
fr,2e1a82e7-1f39-4748-85cc-6675292a55cc,"Le client adore le produit. Il veut l'essayer avant de l'acheter."
de,2e1a82e7-1f39-4748-85cc-6675292a55cc,"Der Kunde liebt das Produkt. Er möchte es ausprobieren, bevor er es kauft."
de,9dec3516-8212-491f-95e2-5184870dba6d,"Qualität ist für das Produkt wesentlich."
```

:::

3. Count how many rows appear in the output and submit your answer in the validation check below.

> [!TIP]
> You can also switch to the OData request bar and run `GET /odata/v4/catalog/Interactions_Items?$filter=contains(text,'happy')` to verify that the OData V4 filter returns the exact same matching rows.

[OPTION END]
