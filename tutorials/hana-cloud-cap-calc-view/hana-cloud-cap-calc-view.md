---
parser: v2
primary_tag: technology-platform>sap-hana-cloud
tags:
  - tutorial>beginner
  - sap-cloud-application-programming-model
  - technology-platform>sap-business-application-studio
  - technology-platform>sap-hana
  - business-development>sap-business-ai-platform
  - odata
  - node-js
time: 20
author_name: Thomas Jung
author_profile: https://github.com/jung-thomas
video:
  url: https://www.youtube.com/watch?v=zKsx91qicwU
  title: Create Calculation View and Expose via CAP (SAP HANA Cloud)
testedWith:
  "@sap/cds": "10.x"
  node: "22"
  "SAP Business AI Platform Playground": "WASM"
syncGroups:
  env:
    label: Execution Environment
    values: [SAP Business Application Studio, Browser Playground]
---

# Create Calculation View and Expose via CAP (SAP HANA Cloud)

<!-- description -->Learn how to combine SAP HANA Cloud native artifacts, such as calculation views, with SAP Cloud Application Programming Model (CAP) and expose them via OData V4.

## You will learn

- The basics of creating SAP HANA native artifacts inside an SAP Cloud Application Programming Model (CAP) project
- How to model and deploy an SAP HANA calculation view that joins CAP-generated tables
- How to expose SAP HANA calculation views to CAP using `@cds.persistence.exists` and `@cds.persistence.calcview` proxy entities

## Prerequisites

- This tutorial is designed for SAP HANA Cloud on SAP Business AI Platform (it is not designed for SAP HANA on premise or SAP HANA, express edition)
- ::requires[hana-cloud-cap-create-database-cds]{optional}
- Choose your execution environment in the picker above: **SAP Business Application Studio** (with an SAP HANA Cloud instance bound to your Cloud Foundry runtime on SAP platform) or **Browser Playground** (any modern browser with WebAssembly enabled — zero cloud setup required)

---

### Create calculation view {time=5m}

With the **SAP Cloud Application Programming Model (CAP)** and its implementation of Core Data Services (CDS), you do not directly import a calculation view or other native database artifact into your CDS model. Exposing native database objects via OData V4 services, however, requires a corresponding CDS entity or view.

CDS solves this with the `@cds.persistence.exists` annotation, which lets you declare a proxy entity for an existing database object so that CAP does not attempt to create or alter it during deployment. Instead, CAP assumes the object already exists in SAP HANA Cloud with the exact same name, columns, and compatible data types.

> [!NOTE]
> Calculation views and other SAP HANA native artifacts let you leverage database-specific optimizations such as pushdown aggregation, joins, and filtering across large datasets. In this tutorial, you build a simple join calculation view over our small dataset so you can focus on the integration mechanics between SAP HANA Cloud and CAP. For advanced features such as view parameters and quoted identifiers, see the [CAP documentation on native SAP HANA objects](https://cap.cloud.sap/docs/advanced/hana#create-sap-hana-native-object). :ask[When should I use an SAP HANA calculation view instead of a standard CDS view in CAP?]

[OPTION BEGIN [SAP Business Application Studio] sync=env]

1. Open the Command Palette via :menu[View > Command Palette] and select **SAP HANA: Create SAP HANA Database Artifact**.

    ![New calculation view](new_db_artifact.png)

2. Create a calculation view named `V_INTERACTION` with **Data Category** set to `DIMENSION` and **Dimension Type** set to `STANDARD`, then click :ui[Create]{type=button}.

    ![Create calculation view](create_calc_view.png)

3. Verify that the new artifact is created in the `/db/src` folder. Storing native artifacts under `db/src` lets a single SAP HANA HDI container hold both SAP HANA native content and CAP-generated artifacts.

    ![View created in the /db/src folder](folder_view.png)

4. Click `V_INTERACTION.hdbcalculationview` to open the graphical calculation view editor.

    ![Calculation View editor](calc_view_editor.png)

[OPTION END]

[OPTION BEGIN [Browser Playground] sync=env]

In SAP HANA Cloud, `.hdbcalculationview` files are modeled visually rather than edited as raw XML. Clicking `db/src/V_INTERACTION.hdbcalculationview` opens the **Graphical Calculation View Editor** directly in your browser — matching the visual editor in **SAP Business Application Studio** and `hana-cli` — so you never need to edit the underlying XML by hand. Placing native artifacts under `db/src/` lets a single HDI container combine calculation views with CAP-generated tables.

1. Select the `db/src/V_INTERACTION.hdbcalculationview` tab in the inline playground below to open the **Graphical Calculation View Editor** (available both inline here and in the full Platform Playground IDE).
2. Click the :ui[Semantics]{type=button} node on the graphical canvas and verify that **Data Category** is set to `DIMENSION` and **Dimension Type** is `STANDARD`, and notice `APP_INTERACTIONS_HEADERS` and `APP_INTERACTIONS_ITEMS` (from `db/interactions.cds`) available as workspace **Data Sources**.
3. Switch to `db/interactions.cds` and `srv/interaction_srv.cds`, which still hold the pre-calculation-view CDS model from :tutorial[hana-cloud-cap-create-database-cds].
4. Click :ui[Run OData Request (F9)]{type=button} (or press :kbd[F9]) to fetch `GET /odata/v4/catalog/$metadata` and confirm that `V_Interaction` is **not** exposed in the OData V4 service yet.

:::playground{runtime="cap" title="Step 1: Open V_INTERACTION in the Graphical Calculation View Editor" request="GET /odata/v4/catalog/$metadata"}

```xml [db/src/V_INTERACTION.hdbcalculationview]
<?xml version="1.0" encoding="UTF-8"?>
<Calculation:scenario xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance" xmlns:Calculation="http://www.sap.com/ndb/BiModelCalculation.ecore" id="V_INTERACTION" dataCategory="DIMENSION" dimensionType="STANDARD" outputViewType="Projection">
  <dataSources/>
  <calculationViews>
    <calculationView xsi:type="Calculation:ProjectionView" id="Projection_1">
      <viewAttributes/>
    </calculationView>
  </calculationViews>
  <logicalModel id="Projection_1">
    <attributes/>
  </logicalModel>
</Calculation:scenario>
```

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
}

entity Items : cuid {
    interaction : Association to Headers;
    text        : localized Text;
    date        : DateTime;
    @Semantics.amount.currencyCode: 'currency'
    price       : Price;
    currency    : Currency;
}
```

```cds [srv/interaction_srv.cds]
using app.interactions from '../db/interactions';
using { sap } from '@sap/cds/common';

service CatalogService @(path: '/odata/v4/catalog') {
    @odata.draft.enabled: true
    entity Interactions_Header as projection on app.interactions.Headers;

    entity Interactions_Items  as projection on app.interactions.Items;

    @readonly
    entity Languages           as projection on sap.common.Languages;
}
```

:::

> [!RESULT]
> The OData V4 `$metadata` document returns HTTP `200` with `Interactions_Header`, `Interactions_Items`, and `Languages`. Because CAP does not automatically import native `.hdbcalculationview` artifacts, `V_INTERACTION` is not exposed until you declare a proxy entity in Step 3.

[OPTION END]

---

### Model the join relationship {time=7m}

Now you connect `APP_INTERACTIONS_HEADERS` and `APP_INTERACTIONS_ITEMS` in an inner `1..n` join on `ID = INTERACTION_ID`, map the six business columns (`PARTNER`, `COUNTRY_CODE`, `TEXT`, `DATE`, `PRICE`, `CURRENCY_CODE`) to the output, and inspect the live joined records.

[OPTION BEGIN [SAP Business Application Studio] sync=env]

1. Drop a `Join` node into the modeling canvas.

    ![Join Node](join_node.png)

2. Click the ![plus sign](plus.png) icon to add tables as data sources to the join node.

    ![Add data source](add_data_source.png)

3. Enter `HEADER` in the search box, select the table generated earlier via CDS (`APP_INTERACTIONS_HEADERS`), and click :ui[Finish]{type=button}.

    ![Add header table](header_table.png)

4. Repeat the process to add `APP_INTERACTIONS_ITEMS` to the same join node so that both tables appear inside the node.

    ![Both tables in join](both_in_join.png)

5. Double-click the join node to open the configuration panel on the right.

    ![Join Definition on the right](join_definition.png)

6. Drag and drop the `ID` field from `APP_INTERACTIONS_HEADERS` onto the `INTERACTION_ID` field of `APP_INTERACTIONS_ITEMS`.

    ![Create Join](create_join.png)

7. Set the join cardinality to `1..n`.

    ![Cardinality](cardinality.png)

8. Open the :ui[Mapping]{type=tab} tab and add all columns except the `ID*` columns as output columns.

    ![Mapping](mapping.png)

9. Connect the join node to the **Projection** node using the ![arrow](arrow.png) connector.

    ![Connect to Projection #1](connect_projection1.png)

    ![Connect to Projection #2](connect_projection2.png)

10. Click the **Projection** node and double-click the join parent to add all mapped columns to the output, then press :kbd[Mod+S] to save.

    ![Projection Join](projection_join.png)

11. In the **SAP HANA Projects** view, click :ui[Deploy]{type=button}.

    ![Deploy](deploy.png)

12. Check the deployment log to confirm that `V_INTERACTION` was created without errors in the HDI container.

    ![Check Log](check_log.png)

13. Open the HDI container in the **SAP HANA Database Explorer**.

    ![Open Database Explorer](open_db_explorer.png)

14. Under **Column Views**, locate `V_INTERACTION` and choose :ui[Open Data]{type=button}.

    ![Test Calculation View](open_data.png)

15. Switch to the :ui[Raw Data]{type=tab} tab to verify that the header and item records are joined together.

    ![Raw Data of view](raw_data.png)

[OPTION END]

[OPTION BEGIN [Browser Playground] sync=env]

The **Graphical Calculation View Editor** renders the 2-stage calculation view visually right in your browser (`APP_INTERACTIONS_HEADERS` + `APP_INTERACTIONS_ITEMS` → **`Join_1`** (`inner · 1..N`) → **`Projection_1`** → **`Semantics`**), mirroring the exact canvas in SAP Business Application Studio. Behind the scenes, the WebAssembly runtime executes your visually modeled join live against the seeded CSV tables in memory.

1. Open the `db/src/V_INTERACTION.hdbcalculationview` tab and click the :ui[Join_1]{type=button} node on the visual canvas to open its **Join Definition** panel. Confirm that `APP_INTERACTIONS_HEADERS` (`ID`) is joined to `APP_INTERACTIONS_ITEMS` (`INTERACTION_ID`) with **Join Type** `inner` and **Cardinality** `1..N`.
2. Switch to the :ui[Mapping]{type=tab} tab to inspect the six mapped output columns (`PARTNER`, `COUNTRY_CODE`, `TEXT`, `DATE`, `PRICE`, `CURRENCY_CODE`, excluding the `ID*` columns). Try unchecking and re-checking a column and clicking :ui[Propagate to Semantics]{type=button} to see the visual graph update automatically without editing XML.
3. Click :ui[Projection_1]{type=button} and :ui[Semantics]{type=button} on the canvas to review the final projected attributes flowing to the calculation view output.
4. Click :ui[Data Preview]{type=button} (or :ui[Run OData Request (F9)]{type=button} / :kbd[F9]) to execute the visually modeled Calculation View live against the seeded CSV data (`db/data/app.interactions-Headers.csv` and `db/data/app.interactions-Items.csv`) and inspect all 6 joined header-and-item rows.
5. Experiment by editing the request URL to filter or sort the live calculation view — for example, `GET /odata/v4/catalog/V_Interaction?$filter=COUNTRY_CODE eq 'DE'` or `GET /odata/v4/catalog/V_Interaction?$orderby=PRICE desc` — and press :kbd[F9] again.

:::playground{runtime="cap" title="Step 2: Model & Preview the Join in the Graphical Calculation View Editor" request="GET /odata/v4/catalog/V_Interaction"}

```xml [db/src/V_INTERACTION.hdbcalculationview]
<?xml version="1.0" encoding="UTF-8"?>
<Calculation:scenario xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance" xmlns:Calculation="http://www.sap.com/ndb/BiModelCalculation.ecore" id="V_INTERACTION" dataCategory="DIMENSION" dimensionType="STANDARD" outputViewType="Projection">
  <dataSources>
    <DataSource id="APP_INTERACTIONS_HEADERS">
      <resourceUri>APP_INTERACTIONS_HEADERS</resourceUri>
    </DataSource>
    <DataSource id="APP_INTERACTIONS_ITEMS">
      <resourceUri>APP_INTERACTIONS_ITEMS</resourceUri>
    </DataSource>
  </dataSources>
  <calculationViews>
    <calculationView xsi:type="Calculation:JoinView" id="Join_1" joinType="inner" cardinality="C1_N">
      <viewAttributes>
        <viewAttribute id="PARTNER"/>
        <viewAttribute id="COUNTRY_CODE"/>
        <viewAttribute id="TEXT"/>
        <viewAttribute id="DATE"/>
        <viewAttribute id="PRICE"/>
        <viewAttribute id="CURRENCY_CODE"/>
      </viewAttributes>
      <input node="#APP_INTERACTIONS_HEADERS">
        <mapping xsi:type="Calculation:AttributeMapping" target="ID" source="ID"/>
        <mapping xsi:type="Calculation:AttributeMapping" target="PARTNER" source="PARTNER"/>
        <mapping xsi:type="Calculation:AttributeMapping" target="COUNTRY_CODE" source="COUNTRY_CODE"/>
      </input>
      <input node="#APP_INTERACTIONS_ITEMS">
        <mapping xsi:type="Calculation:AttributeMapping" target="ID" source="INTERACTION_ID"/>
        <mapping xsi:type="Calculation:AttributeMapping" target="TEXT" source="TEXT"/>
        <mapping xsi:type="Calculation:AttributeMapping" target="DATE" source="DATE"/>
        <mapping xsi:type="Calculation:AttributeMapping" target="PRICE" source="PRICE"/>
        <mapping xsi:type="Calculation:AttributeMapping" target="CURRENCY_CODE" source="CURRENCY_CODE"/>
      </input>
      <joinAttribute name="ID"/>
    </calculationView>
    <calculationView xsi:type="Calculation:ProjectionView" id="Projection_1">
      <viewAttributes>
        <viewAttribute id="PARTNER"/>
        <viewAttribute id="COUNTRY_CODE"/>
        <viewAttribute id="TEXT"/>
        <viewAttribute id="DATE"/>
        <viewAttribute id="PRICE"/>
        <viewAttribute id="CURRENCY_CODE"/>
      </viewAttributes>
      <input node="#Join_1">
        <mapping xsi:type="Calculation:AttributeMapping" target="PARTNER" source="PARTNER"/>
        <mapping xsi:type="Calculation:AttributeMapping" target="COUNTRY_CODE" source="COUNTRY_CODE"/>
        <mapping xsi:type="Calculation:AttributeMapping" target="TEXT" source="TEXT"/>
        <mapping xsi:type="Calculation:AttributeMapping" target="DATE" source="DATE"/>
        <mapping xsi:type="Calculation:AttributeMapping" target="PRICE" source="PRICE"/>
        <mapping xsi:type="Calculation:AttributeMapping" target="CURRENCY_CODE" source="CURRENCY_CODE"/>
      </input>
    </calculationView>
  </calculationViews>
  <logicalModel id="Projection_1">
    <attributes>
      <attribute id="PARTNER" keyMapping="PARTNER"/>
      <attribute id="COUNTRY_CODE" keyMapping="COUNTRY_CODE"/>
      <attribute id="TEXT" keyMapping="TEXT"/>
      <attribute id="DATE" keyMapping="DATE"/>
      <attribute id="PRICE" keyMapping="PRICE"/>
      <attribute id="CURRENCY_CODE" keyMapping="CURRENCY_CODE"/>
    </attributes>
  </logicalModel>
</Calculation:scenario>
```

```cds [db/interactions.cds]
using {
    Country,
    Currency,
    cuid,
    managed
} from '@sap/cds/common';

context app.interactions {
    type BusinessKey : String(10);
    type Price       : Decimal(10, 2);
    type Text        : String(1024);

    entity Headers : cuid, managed {
        items   : Composition of many Items
                      on items.interaction = $self;
        partner : BusinessKey;
        country : Country;
    }

    entity Items : cuid {
        interaction : Association to Headers;
        text        : localized Text;
        date        : DateTime;
        @Semantics.amount.currencyCode: 'currency'
        price       : Price;
        currency    : Currency;
    }
}

@cds.persistence.exists
@cds.persistence.calcview
entity V_INTERACTION {
    key PARTNER       : String(10)     @title: 'PARTNER: PARTNER';
        COUNTRY_CODE  : String(3)      @title: 'COUNTRY_CODE: COUNTRY_CODE';
        TEXT          : String(1024)   @title: 'TEXT: TEXT';
        DATE          : DateTime       @title: 'DATE: DATE';
        PRICE         : Decimal(10, 2) @title: 'PRICE: PRICE';
        CURRENCY_CODE : String(3)      @title: 'CURRENCY_CODE: CURRENCY_CODE';
}
```

```cds [srv/interaction_srv.cds]
using { app.interactions, V_INTERACTION } from '../db/interactions';
using { sap } from '@sap/cds/common';

service CatalogService @(path: '/odata/v4/catalog') {
    @odata.draft.enabled: true
    entity Interactions_Header as projection on app.interactions.Headers;

    entity Interactions_Items  as projection on app.interactions.Items;

    @readonly
    entity Languages           as projection on sap.common.Languages;

    @readonly
    entity V_Interaction       as projection on V_INTERACTION;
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

:::

> [!RESULT]
> The live join returns HTTP `200` with all 6 joined records combining `PARTNER` and `COUNTRY_CODE` from `APP_INTERACTIONS_HEADERS` with `TEXT`, `DATE`, `PRICE`, and `CURRENCY_CODE` from `APP_INTERACTIONS_ITEMS`. Filtering by `COUNTRY_CODE eq 'DE'` returns the single record for partner `0100000003` (`110 USD`).

[OPTION END]

---

### Create calculation view proxy entity {time=8m}

To expose `V_INTERACTION` through CAP's service layer, you add a matching proxy entity in `db/interactions.cds`. Because our calculation view is named `V_INTERACTION` without a namespace prefix, we refactor the file-level `namespace app.interactions;` into a `context app.interactions { ... }` block and place `V_INTERACTION` outside the context.

Review how the refactored `db/interactions.cds` works line by line:

:::walkthrough
```cds
using {
    Country,
    Currency,
    cuid,
    managed
} from '@sap/cds/common';

context app.interactions {
    type BusinessKey : String(10);
    type Price       : Decimal(10, 2);
    type Text        : String(1024);

    entity Headers : cuid, managed {
        items   : Composition of many Items
                      on items.interaction = $self;
        partner : BusinessKey;
        country : Country;
    }

    entity Items : cuid {
        interaction : Association to Headers;
        text        : localized Text;
        date        : DateTime;
        @Semantics.amount.currencyCode: 'currency'
        price       : Price;
        currency    : Currency;
    }
}

@cds.persistence.exists
@cds.persistence.calcview
entity V_INTERACTION {
    key PARTNER       : String(10)     @title: 'PARTNER: PARTNER';
        COUNTRY_CODE  : String(3)      @title: 'COUNTRY_CODE: COUNTRY_CODE';
        TEXT          : String(1024)   @title: 'TEXT: TEXT';
        DATE          : DateTime       @title: 'DATE: DATE';
        PRICE         : Decimal(10, 2) @title: 'PRICE: PRICE';
        CURRENCY_CODE : String(3)      @title: 'CURRENCY_CODE: CURRENCY_CODE';
}
```
1. {1-6} Import reusable aspects (`cuid`, `managed`) and code-list types (`Country`, `Currency`) from `@sap/cds/common`.
2. {8-28} Wrap the existing types and entities in `context app.interactions` instead of a file-wide `namespace`, preserving the physical `APP_INTERACTIONS_HEADERS` and `APP_INTERACTIONS_ITEMS` table names while allowing unprefixed entities in the same file.
3. {30} `@cds.persistence.exists` prevents the CDS compiler from generating DDL (`CREATE TABLE` or `CREATE VIEW`) for `V_INTERACTION`, assuming the database artifact already exists in SAP HANA Cloud.
4. {31} `@cds.persistence.calcview` tells CAP that the underlying database object is a native SAP HANA calculation view so queries and projections target it accurately.
5. {32-39} Declare `V_INTERACTION` outside the `context` block with the exact uppercase column names and data types exposed by the calculation view.
:::

> [!IMPORTANT]
> Redefining column names and data types manually is error-prone. Always generate the proxy definition directly from your calculation view with `hana-cli inspectView -v V_INTERACTION -o cds` so every column name, length, and precision matches SAP HANA Cloud exactly. :ask[What happens if a column type or name in an @cds.persistence.exists proxy entity differs from the underlying HANA view?]

[OPTION BEGIN [SAP Business Application Studio] sync=env]

1. Return to SAP Business Application Studio and open `db/interactions.cds`.

    ![Edit interactions.cds](interactions_cds.png)

2. Comment out the `namespace app.interactions;` line and wrap all existing types and entities (everything below the `using` block) inside `context app.interactions { ... }` so that the proxy entity can be declared without a namespace prefix.

    ![Add Context](add_context.png)

3. Open a terminal, switch to the `db` directory, and run `hana-cli inspectView` to generate the CDS proxy definition (`-o cds`) directly from the deployed view:

   ```console
   $ cd db
   $ hana-cli inspectView -v V_INTERACTION -o cds
   ```

    ![inspectView](inspect_view.png)

4. Copy the generated `entity V_INTERACTION` block from the terminal and paste it at the end of `db/interactions.cds`, outside the `context app.interactions` block, then press :kbd[Mod+S] to save.

    ![Add Proxy entity](add_proxy_entity.png)

5. Confirm that both `@cds.persistence.exists` and `@cds.persistence.calcview` appear above `entity V_INTERACTION` so CAP leaves the native calculation view untouched during deployment and treats it as a calculation view at runtime.

6. Open `srv/interaction_srv.cds` and add the new calculation-view-based entity to `CatalogService` as `@readonly` (`entity V_Interaction as projection on V_INTERACTION;`), then save with :kbd[Mod+S].

    ![Add Entity to Service](entity_to_service.png)

7. Return to the project root in the terminal and build the CDS model for production:

   ```console
   $ cd ..
   $ cds build --production
   ```

    ![CDS build](cds_build.png)

8. Although you did not create a new native table, exposing `V_Interaction` in `CatalogService` generates a new service-layer view in SAP HANA Cloud. Click :ui[Deploy]{type=button} in the **SAP HANA Projects** view before testing.

    ![Deploy](deploy.png)

9. If `cds watch` is not already running in the project root terminal, start the CAP service layer in hybrid mode:

   ```console
   $ cds watch --profile hybrid
   ```

   > [!TIP]
   > If you completed :tutorial[hana-cloud-cap-add-authentication], remember to also run the Application Router to test your service with authentication enabled.

10. Open the running service URL and append `/odata/v4/catalog/V_Interaction` to test the calculation view via OData V4.

    ![Test](test_view.png)

> [!TROUBLESHOOT] `Entity V_INTERACTION not found` or missing columns during `cds build`
> Make sure `entity V_INTERACTION` is placed **outside** the `context app.interactions { ... }` block in `db/interactions.cds`, and verify that `srv/interaction_srv.cds` imports `V_INTERACTION` from `'../db/interactions'`.

[OPTION END]

[OPTION BEGIN [Browser Playground] sync=env]

Try both steps right in your browser: first generate the CDS proxy entity with `hana-cli inspectView`, then compile and query the exposed OData V4 endpoint.

1. In **Step 3a** below, click :ui[Run CLI (F9)]{type=button} (or press :kbd[F9]) to run `hana-cli inspectView -v V_INTERACTION -o cds` against `db/src/V_INTERACTION.hdbcalculationview` and inspect the generated `@cds.persistence.exists` / `@cds.persistence.calcview` proxy definition.

:::playground{runtime="platform" mode="terminal" title="Step 3a: Generate CDS Proxy Definition with hana-cli inspectView" command="hana-cli inspectView -v V_INTERACTION -o cds"}

```xml [db/src/V_INTERACTION.hdbcalculationview]
<?xml version="1.0" encoding="UTF-8"?>
<Calculation:scenario xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance" xmlns:Calculation="http://www.sap.com/ndb/BiModelCalculation.ecore" id="V_INTERACTION" dataCategory="DIMENSION" dimensionType="STANDARD" outputViewType="Projection">
  <dataSources>
    <DataSource id="APP_INTERACTIONS_HEADERS">
      <resourceUri>APP_INTERACTIONS_HEADERS</resourceUri>
    </DataSource>
    <DataSource id="APP_INTERACTIONS_ITEMS">
      <resourceUri>APP_INTERACTIONS_ITEMS</resourceUri>
    </DataSource>
  </dataSources>
  <calculationViews>
    <calculationView xsi:type="Calculation:JoinView" id="Join_1" joinType="inner" cardinality="C1_N">
      <viewAttributes>
        <viewAttribute id="PARTNER"/>
        <viewAttribute id="COUNTRY_CODE"/>
        <viewAttribute id="TEXT"/>
        <viewAttribute id="DATE"/>
        <viewAttribute id="PRICE"/>
        <viewAttribute id="CURRENCY_CODE"/>
      </viewAttributes>
      <input node="#APP_INTERACTIONS_HEADERS">
        <mapping xsi:type="Calculation:AttributeMapping" target="ID" source="ID"/>
        <mapping xsi:type="Calculation:AttributeMapping" target="PARTNER" source="PARTNER"/>
        <mapping xsi:type="Calculation:AttributeMapping" target="COUNTRY_CODE" source="COUNTRY_CODE"/>
      </input>
      <input node="#APP_INTERACTIONS_ITEMS">
        <mapping xsi:type="Calculation:AttributeMapping" target="ID" source="INTERACTION_ID"/>
        <mapping xsi:type="Calculation:AttributeMapping" target="TEXT" source="TEXT"/>
        <mapping xsi:type="Calculation:AttributeMapping" target="DATE" source="DATE"/>
        <mapping xsi:type="Calculation:AttributeMapping" target="PRICE" source="PRICE"/>
        <mapping xsi:type="Calculation:AttributeMapping" target="CURRENCY_CODE" source="CURRENCY_CODE"/>
      </input>
      <joinAttribute name="ID"/>
    </calculationView>
    <calculationView xsi:type="Calculation:ProjectionView" id="Projection_1">
      <viewAttributes>
        <viewAttribute id="PARTNER"/>
        <viewAttribute id="COUNTRY_CODE"/>
        <viewAttribute id="TEXT"/>
        <viewAttribute id="DATE"/>
        <viewAttribute id="PRICE"/>
        <viewAttribute id="CURRENCY_CODE"/>
      </viewAttributes>
      <input node="#Join_1">
        <mapping xsi:type="Calculation:AttributeMapping" target="PARTNER" source="PARTNER"/>
        <mapping xsi:type="Calculation:AttributeMapping" target="COUNTRY_CODE" source="COUNTRY_CODE"/>
        <mapping xsi:type="Calculation:AttributeMapping" target="TEXT" source="TEXT"/>
        <mapping xsi:type="Calculation:AttributeMapping" target="DATE" source="DATE"/>
        <mapping xsi:type="Calculation:AttributeMapping" target="PRICE" source="PRICE"/>
        <mapping xsi:type="Calculation:AttributeMapping" target="CURRENCY_CODE" source="CURRENCY_CODE"/>
      </input>
    </calculationView>
  </calculationViews>
  <logicalModel id="Projection_1">
    <attributes>
      <attribute id="PARTNER" keyMapping="PARTNER"/>
      <attribute id="COUNTRY_CODE" keyMapping="COUNTRY_CODE"/>
      <attribute id="TEXT" keyMapping="TEXT"/>
      <attribute id="DATE" keyMapping="DATE"/>
      <attribute id="PRICE" keyMapping="PRICE"/>
      <attribute id="CURRENCY_CODE" keyMapping="CURRENCY_CODE"/>
    </attributes>
  </logicalModel>
</Calculation:scenario>
```

:::

2. In **Step 3b** below, click :ui[Compile CDS (SQL/EDMX)]{type=button} and check the **SAP HANA Cloud DDL** tab to verify that CAP emits tables for `APP_INTERACTIONS_HEADERS` and `APP_INTERACTIONS_ITEMS` and a service view for `CatalogService.V_Interaction`, while **not** emitting `CREATE COLUMN TABLE V_INTERACTION` thanks to `@cds.persistence.exists`. Selecting the `db/src/V_INTERACTION.hdbcalculationview` tab opens the **Graphical Calculation View Editor** so you can inspect or refine the visual model right alongside your CDS files.
3. Click :ui[Run OData Request (F9)]{type=button} (or press :kbd[F9]) to execute `GET /odata/v4/catalog/V_Interaction?$orderby=PRICE desc` and inspect all 6 joined rows sorted from highest price (`500 EUR`, partner `0100000004`, `FR`) to lowest (`100 USD` / `100 EUR`).

:::playground{runtime="cap" title="Step 3b: Expose V_INTERACTION via CatalogService & Query OData V4" request="GET /odata/v4/catalog/V_Interaction?$orderby=PRICE desc"}

```cds [db/interactions.cds]
using {
    Country,
    Currency,
    cuid,
    managed
} from '@sap/cds/common';

context app.interactions {
    type BusinessKey : String(10);
    type Price       : Decimal(10, 2);
    type Text        : String(1024);

    entity Headers : cuid, managed {
        items   : Composition of many Items
                      on items.interaction = $self;
        partner : BusinessKey;
        country : Country;
    }

    entity Items : cuid {
        interaction : Association to Headers;
        text        : localized Text;
        date        : DateTime;
        @Semantics.amount.currencyCode: 'currency'
        price       : Price;
        currency    : Currency;
    }
}

@cds.persistence.exists
@cds.persistence.calcview
entity V_INTERACTION {
    key PARTNER       : String(10)     @title: 'PARTNER: PARTNER';
        COUNTRY_CODE  : String(3)      @title: 'COUNTRY_CODE: COUNTRY_CODE';
        TEXT          : String(1024)   @title: 'TEXT: TEXT';
        DATE          : DateTime       @title: 'DATE: DATE';
        PRICE         : Decimal(10, 2) @title: 'PRICE: PRICE';
        CURRENCY_CODE : String(3)      @title: 'CURRENCY_CODE: CURRENCY_CODE';
}
```

```cds [srv/interaction_srv.cds]
using { app.interactions, V_INTERACTION } from '../db/interactions';
using { sap } from '@sap/cds/common';

service CatalogService @(path: '/odata/v4/catalog') {
    @odata.draft.enabled: true
    entity Interactions_Header as projection on app.interactions.Headers;

    entity Interactions_Items  as projection on app.interactions.Items;

    @readonly
    entity Languages           as projection on sap.common.Languages;

    @readonly
    entity V_Interaction       as projection on V_INTERACTION;
}
```

```xml [db/src/V_INTERACTION.hdbcalculationview]
<?xml version="1.0" encoding="UTF-8"?>
<Calculation:scenario xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance" xmlns:Calculation="http://www.sap.com/ndb/BiModelCalculation.ecore" id="V_INTERACTION" dataCategory="DIMENSION" dimensionType="STANDARD" outputViewType="Projection">
  <dataSources>
    <DataSource id="APP_INTERACTIONS_HEADERS">
      <resourceUri>APP_INTERACTIONS_HEADERS</resourceUri>
    </DataSource>
    <DataSource id="APP_INTERACTIONS_ITEMS">
      <resourceUri>APP_INTERACTIONS_ITEMS</resourceUri>
    </DataSource>
  </dataSources>
  <calculationViews>
    <calculationView xsi:type="Calculation:JoinView" id="Join_1" joinType="inner" cardinality="C1_N">
      <viewAttributes>
        <viewAttribute id="PARTNER"/>
        <viewAttribute id="COUNTRY_CODE"/>
        <viewAttribute id="TEXT"/>
        <viewAttribute id="DATE"/>
        <viewAttribute id="PRICE"/>
        <viewAttribute id="CURRENCY_CODE"/>
      </viewAttributes>
      <input node="#APP_INTERACTIONS_HEADERS">
        <mapping xsi:type="Calculation:AttributeMapping" target="ID" source="ID"/>
        <mapping xsi:type="Calculation:AttributeMapping" target="PARTNER" source="PARTNER"/>
        <mapping xsi:type="Calculation:AttributeMapping" target="COUNTRY_CODE" source="COUNTRY_CODE"/>
      </input>
      <input node="#APP_INTERACTIONS_ITEMS">
        <mapping xsi:type="Calculation:AttributeMapping" target="ID" source="INTERACTION_ID"/>
        <mapping xsi:type="Calculation:AttributeMapping" target="TEXT" source="TEXT"/>
        <mapping xsi:type="Calculation:AttributeMapping" target="DATE" source="DATE"/>
        <mapping xsi:type="Calculation:AttributeMapping" target="PRICE" source="PRICE"/>
        <mapping xsi:type="Calculation:AttributeMapping" target="CURRENCY_CODE" source="CURRENCY_CODE"/>
      </input>
      <joinAttribute name="ID"/>
    </calculationView>
    <calculationView xsi:type="Calculation:ProjectionView" id="Projection_1">
      <viewAttributes>
        <viewAttribute id="PARTNER"/>
        <viewAttribute id="COUNTRY_CODE"/>
        <viewAttribute id="TEXT"/>
        <viewAttribute id="DATE"/>
        <viewAttribute id="PRICE"/>
        <viewAttribute id="CURRENCY_CODE"/>
      </viewAttributes>
      <input node="#Join_1">
        <mapping xsi:type="Calculation:AttributeMapping" target="PARTNER" source="PARTNER"/>
        <mapping xsi:type="Calculation:AttributeMapping" target="COUNTRY_CODE" source="COUNTRY_CODE"/>
        <mapping xsi:type="Calculation:AttributeMapping" target="TEXT" source="TEXT"/>
        <mapping xsi:type="Calculation:AttributeMapping" target="DATE" source="DATE"/>
        <mapping xsi:type="Calculation:AttributeMapping" target="PRICE" source="PRICE"/>
        <mapping xsi:type="Calculation:AttributeMapping" target="CURRENCY_CODE" source="CURRENCY_CODE"/>
      </input>
    </calculationView>
  </calculationViews>
  <logicalModel id="Projection_1">
    <attributes>
      <attribute id="PARTNER" keyMapping="PARTNER"/>
      <attribute id="COUNTRY_CODE" keyMapping="COUNTRY_CODE"/>
      <attribute id="TEXT" keyMapping="TEXT"/>
      <attribute id="DATE" keyMapping="DATE"/>
      <attribute id="PRICE" keyMapping="PRICE"/>
      <attribute id="CURRENCY_CODE" keyMapping="CURRENCY_CODE"/>
    </attributes>
  </logicalModel>
</Calculation:scenario>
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

:::

> [!RESULT]
> **Step 3a** prints the exact `@cds.persistence.exists` / `@cds.persistence.calcview` `entity V_INTERACTION` block. **Step 3b** compiles cleanly without emitting `CREATE COLUMN TABLE V_INTERACTION` and returns HTTP `200` with all 6 joined records ordered descending by `PRICE` (`500`, `310`, `250`, `110`, `100`, `100`).

> [!TIP]
> Alongside `hana-cli inspectView`, `hana-cli` ships its own built-in **Graphical Calculation View Editor** — launch the web UI with `hana-cli ui` or use the `hana-cli` VS Code extension to model `.hdbcalculationview` graphs visually during local development.

[OPTION END]

> [!DETAILS] Why `@readonly` on `V_Interaction`?
> Calculation views are optimized for analytical reads, joins, and aggregations rather than direct row-level writes. Marking `entity V_Interaction` with `@readonly` tells CAP and OData V4 clients to reject `POST`, `PATCH`, and `DELETE` requests on the calculation view projection while keeping `Interactions_Header` and `Interactions_Items` writable.

Congratulations! You have successfully combined SAP HANA Cloud native calculation views with the SAP Cloud Application Programming Model and exposed them via OData V4. Continue to :tutorial[hana-cloud-cap-stored-proc] to expose a native SQLScript stored procedure as a CAP service function.
