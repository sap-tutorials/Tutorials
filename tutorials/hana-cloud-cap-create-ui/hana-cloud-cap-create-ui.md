---
parser: v2
time: 20
author_name: Thomas Jung
author_profile: https://github.com/jung-thomas
primary_tag: technology-platform>sap-hana-cloud
tags:
  - tutorial>beginner
  - sap-cloud-application-programming-model
  - technology-platform>sap-business-application-studio
  - technology-platform>sap-hana
  - business-development>sap-business-ai-platform
  - odata
  - sap-fiori-elements
  - technology-platform>sap-fiori
  - node-js
video:
  url: https://www.youtube.com/watch?v=6WY70LyLS1c
  title: Create a User Interface with CAP (SAP HANA Cloud)
testedWith:
  "@sap/cds": "10.x"
  node: "22"
  "SAP Business AI Platform Playground": "WASM"
syncGroups:
  env:
    label: Execution Environment
    values: [SAP Business Application Studio, Browser Playground]
---

# Create a User Interface with CAP (SAP HANA Cloud)

<!-- description --> Expose OData V4 services with the SAP Cloud Application Programming Model (CAP) in Node.js, configure an Application Router, and build an annotated SAP Fiori elements user interface.

## You will learn

- How to run and query CAP OData V4 services backed by SAP HANA Cloud or the browser WebAssembly sandbox
- How to configure the Application Router (`xs-app.json`) to forward requests to your CAP service
- How to generate and enhance an SAP Fiori elements Worklist UI using CDS UI annotations

## Prerequisites

- This tutorial is designed for SAP HANA Cloud on SAP Business AI Platform (or the zero-setup **Browser Playground** tab). It is not designed for SAP HANA on premise or SAP HANA, express edition.
- ::requires[hana-cloud-cap-create-database-cds]

---

### Run the services {time=4m}

With your database entities and service projections defined, start the CAP service layer and verify that `CatalogService` serves live OData V4 JSON records.

[OPTION BEGIN [SAP Business Application Studio] sync=env]

1. From the previous tutorial you have a `.env` file in the `db` folder. This file contains the connection details to the SAP HANA Cloud instance and was created when you performed the **Bind** operation from the **SAP HANA Projects** view.

    ![.env file](env_file.png)

2. You can use this same configuration information from the Cloud Foundry environment on SAP platform to start the CAP service layer and connect it to SAP HANA Cloud as well. Run the following command to bind CAP to the same SAP HANA Cloud HDI service instance that you bound earlier in the **SAP HANA Projects** view:

    ```console
    $ cds bind -2 MyHANAApp-dev:SharedDevKey
    ```

    ![cds bind to db service](cds_bind.png)

3. Install the Node.js dependencies required by the SAP Cloud Application Programming Model:

    ```console
    $ npm install
    ```

    ![npm install](npm_install.png)

4. Your project is set up for production security with the OAuth 2.0 service on SAP platform (`xsuaa`), which you will configure in the next tutorial. For now, test without authentication by opening `package.json` in the root of your project and changing `cds.requires.auth` from `xsuaa` to `mocked`, then press :kbd[Mod+S] to save.

    ![Mocked Authentication](mocked_auth.png)

5. Start the CAP service locally in hybrid mode so it uses your binding configuration to connect to the remote SAP HANA Cloud instance:

    ```console
    $ cds watch --profile hybrid
    ```

    Once started, click :ui[Open in New Tab]{type=button} in the notification dialog to test the CAP service in a new browser tab.

    ![npm start](npm_start.png)

    > [!TIP]
    > If you accidentally close the notification dialog, select :menu[View > Command Palette], choose **Ports: Preview**, and pick the running service port from the list.

6. You should see the CAP welcome page listing the entities exposed by `CatalogService`.

    ![Welcome Page](welcome.png)

7. Click :ui[Interactions_Header]{type=link} (or any exposed entity) to inspect the JSON records served live from your SAP HANA Cloud database.

    ![Service Test](service_test_json.png)

[OPTION END]

[OPTION BEGIN [Browser Playground] sync=env]

In a local or SAP Business Application Studio hybrid workflow, you bind to your SAP HANA Cloud HDI container and launch the Node.js server with two commands:

```console
$ cds bind -2 MyHANAApp-dev:SharedDevKey
$ cds watch --profile hybrid
```

In the inline WebAssembly sandbox below, the CAP runtime compiles `db/interactions.cds` and `srv/interaction_srv.cds` and seeds all three CSV files (`Headers`, `Items`, and localized `Items.texts`) automatically.

1. Review the schema, service, and CSV tabs in the playground below.
2. Click :ui[Run OData Request (F9)]{type=button} (or press :kbd[F9]) to execute `GET /odata/v4/catalog/Interactions_Header` and inspect the JSON response.

:::playground{runtime="cap" title="Step 1: Run CatalogService OData V4 in WebAssembly" request="GET /odata/v4/catalog/Interactions_Header"}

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

service CatalogService {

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
> HTTP `200 OK` returns an OData V4 JSON payload with all four seeded `Interactions_Header` rows (`CA`, `US`, `DE`, and `FR`) along with their `managed` audit timestamps (`createdAt`, `createdBy`, `modifiedAt`, `modifiedBy`).

[OPTION END]

> [!TROUBLESHOOT] `cds bind` cannot find `MyHANAApp-dev`
> Verify that you are logged in to the same Cloud Foundry org and space where you deployed your HDI container in :tutorial[hana-cloud-cap-create-database-cds], and include any workshop suffix or initials you appended to `MyHANAApp-dev`.

---

### Test the services {time=3m}

Explore the OData V4 `$metadata` schema document and standard system query options such as `$search` and `$expand`.

[OPTION BEGIN [SAP Business Application Studio] sync=env]

1. Choose the :ui[$metadata]{type=link} option from the CAP welcome page to inspect the EDMX XML technical description of `CatalogService`.

    ![metadata document](metadata.png)

2. Return to the welcome page and click :ui[Interactions_Items]{type=link}. Depending on your CAP version, the preview URL may automatically append `?$top=11`. Inspect the end of the URL in your browser address bar:

    - If it already contains a query string (such as `?$top=11`), append:

      ```text
      &$search=DE
      ```

    - Otherwise, append:

      ```text
      ?$search=DE
      ```

    ![Play with the OData Service](serach.png)

3. You can explore additional OData V4 query capabilities in the [OData documentation](https://www.odata.org/documentation/) and the [SAPUI5 OData V4 model documentation](https://ui5.sap.com/#/topic/5de13cf4dd1f4a3480f7e2eaaee3f5b8).

[OPTION END]

[OPTION BEGIN [Browser Playground] sync=env]

1. Click :ui[Run OData Request (F9)]{type=button} to execute `GET /odata/v4/catalog/Interactions_Header?$search=DE&$expand=items` and fetch the German (`DE`) interaction header together with its nested `items` composition.
2. Change the request bar to `GET /odata/v4/catalog/$metadata` and press :kbd[F9] to inspect the generated OData V4 EDMX schema document.
3. Change the request bar to `GET /odata/v4/catalog/Interactions_Items?$search=happy` and press :kbd[F9] to search across item descriptions.

:::playground{runtime="cap" title="Step 2: Inspect $metadata & Query with $search and $expand" request="GET /odata/v4/catalog/Interactions_Header?$search=DE&$expand=items"}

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

service CatalogService {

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
> `GET /odata/v4/catalog/Interactions_Header?$search=DE&$expand=items` returns the single `DE` header (`partner: "0100000003"`) with its expanded `items` array containing the `110 USD` item. `GET /odata/v4/catalog/Interactions_Items?$search=happy` returns the two `EUR` items mentioning `"happy"`.

[OPTION END]

:ask[How does CAP push OData V4 $search and $expand queries down to SAP HANA Cloud?]

---

### Configure routing {time=4m}

You will use an [Application Router](https://www.npmjs.com/package/@sap/approuter) (`@sap/approuter`) module as the single entry point for your application. Every incoming request reaches the Application Router first, which routes static UI resources and forwards API calls to your CAP backend service (and will enforce authentication in the next tutorial).

[OPTION BEGIN [SAP Business Application Studio] sync=env]

1. Locate the `app/router` folder in the root of your project (generated by the initial project wizard).

    ![New folder for App Router](new_folder_app_router.png)

2. Open `app/router/package.json` to see how the `start` script launches `@sap/approuter` as the Node.js entry point for your web module.

    ![package.json for app router](app_router_package_json.png)

3. Install the Application Router dependencies from the `app/router` directory:

    ```console
    $ cd app/router
    $ npm install
    ```

    ![app router npm install](app_router_npm_install.png)

4. The Application Router reads `app/router/xs-app.json` to match incoming URL patterns to local files or backend destinations. The generated file enables full security checks by default; temporarily disable authentication while building the UI by replacing the contents of `app/router/xs-app.json` with the following configuration and pressing :kbd[Mod+S]:

    ```json
    {
      "authenticationMethod": "none",
      "routes": [
        {
          "source": "^/app/(.*)$",
          "target": "$1",
          "localDir": ".",
          "cacheControl": "no-cache, no-store, must-revalidate"
        },
        {
          "source": "^/appconfig/",
          "localDir": ".",
          "cacheControl": "no-cache, no-store, must-revalidate"
        },
        {
          "source": "^/(.*)$",
          "target": "$1",
          "destination": "srv-api",
          "csrfProtection": true
        }
      ]
    }
    ```

    ![xs-app.json](xsapp_json.png)

5. Notice that requests matching `^/(.*)$` are forwarded to the `srv-api` destination declared in `mta.yaml`, which points to the service layer of your CAP application.

[OPTION END]

[OPTION BEGIN [Browser Playground] sync=env]

Test the unauthenticated Application Router configuration end-to-end inside the Virtual Platform Mesh. The `xs-app.json` descriptor sets `"authenticationMethod": "none"` and forwards `^/(.*)$` to the `srv-api` CAP service destination.

1. Inspect `xs-app.json` in the playground below to see how routes are evaluated from top to bottom.
2. Click :ui[Run Mesh Request (F9)]{type=button} (or press :kbd[F9]) to send `GET /odata/v4/catalog/Interactions_Header` through the Application Router and watch the 2-hop **AppRouter -> CAP** trace execute live.

:::playground{runtime="mesh" title="Step 3: Test Application Router (xs-app.json) -> CAP Service" request="GET /odata/v4/catalog/Interactions_Header"}

```json [xs-app.json]
{
  "authenticationMethod": "none",
  "routes": [
    {
      "source": "^/app/(.*)$",
      "target": "$1",
      "localDir": ".",
      "cacheControl": "no-cache, no-store, must-revalidate"
    },
    {
      "source": "^/appconfig/",
      "localDir": ".",
      "cacheControl": "no-cache, no-store, must-revalidate"
    },
    {
      "source": "^/(.*)$",
      "target": "$1",
      "destination": "srv-api",
      "csrfProtection": true
    }
  ]
}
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

service CatalogService {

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
> The Mesh Hop Trace shows **2 hops**: **AppRouter (`xs-app.json`)** matches `^/(.*)$` with `authenticationMethod: "none"` and forwards to `srv-api`, and **CAP Node.js Runtime** returns HTTP `200 OK` with all four `Interactions_Header` rows.

[OPTION END]

---

### Create a Fiori web interface {time=4m}

Next, create an SAP Fiori elements Worklist UI on top of `CatalogService` so users can browse and drill into interaction headers and items.

[OPTION BEGIN [SAP Business Application Studio] sync=env]

1. From the top menu, select :menu[View > Command Palette], type `fiori`, and select **Fiori: Open Application Generator**.

    ![Fiori Application Generator](fiori_app_gen.png)

2. Select **Worklist Page** as the floorplan template and click :ui[Next]{type=button}.

    ![Fiori Application Type](application_type.png)

3. On the **Data Source and Service Selection** screen, choose **Use a Local CAP Project**, select your CAP project in :ui[Choose your CAP project]{type=field}, select `CatalogService (Node.js)` as the OData service, and click :ui[Next]{type=button}.

    ![Data Source and Service Selection](data_source.png)

4. Choose `Interactions_Header` as the main entity, `ITEMS` as the navigation entity, keep **Yes** selected for *Automatically add table columns to the list page and a section to the object page if none already exists?*, and click :ui[Next]{type=button}.

    ![Entity Selection](entity_selection.png)

5. On the **Project Attributes** screen, match the values shown in the screenshot below and click :ui[Finish]{type=button}.

    ![Project Attributes](project_attributes.png)

6. Verify that your updated project structure matches the generated `app/interactions` layout.

    ![New Project Structure](new_structure.png)

7. Ensure `cds watch --profile hybrid` is still running in your terminal (restart it if needed) and return to the browser tab with the CAP welcome page.

8. The CAP test page now displays a link to the newly generated SAP Fiori elements application.

    ![CAP Test Page Link](cap_test_ui.png)

9. Click the application link to launch your generated SAP Fiori elements Worklist UI.

    ![Test UI](test_ui.png)

10. Optionally, open a second terminal and start the Application Router on port `5000` so you can verify requests flowing through the router:

    ```console
    $ cd app/router
    $ npm start
    ```

    > [!NOTE]
    > Nothing looks visually different yet while `authenticationMethod` is set to `"none"`, but routing all traffic through the Application Router becomes essential in :tutorial[hana-cloud-cap-add-authentication] when you enable XSUAA login.

[OPTION END]

[OPTION BEGIN [Browser Playground] sync=env]

When the SAP Fiori Application Generator scaffolds a Worklist Page, it creates a starter `app/interactions/annotations.cds` file with a basic `UI.LineItem` showing `partner` and `country_code`.

1. Inspect the starter `app/interactions/annotations.cds` tab in the playground below.
2. Click :ui[Preview Fiori UI]{type=button} right inside the inline playground (or click :ui[Open in Full SAP Business AI Platform Playground ↗]{type=button} and open the :ui[Live UI5/Fiori]{type=tab} tab) to render the initial SAP Fiori elements Worklist table directly in your browser.
3. Click :ui[Run OData Request (F9)]{type=button} to see the underlying `GET /odata/v4/catalog/Interactions_Header?$expand=items` payload feeding the UI.

:::playground{runtime="cap" title="Step 4: Initial Fiori Elements Worklist UI Preview" request="GET /odata/v4/catalog/Interactions_Header?$expand=items"}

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

service CatalogService {

    @odata.draft.enabled: true
    entity Interactions_Header as projection on interactions.Headers;

    entity Interactions_Items  as projection on interactions.Items;

    @readonly
    entity Languages           as projection on sap.common.Languages;
}
```

```cds [app/interactions/annotations.cds]
using CatalogService as service from '../../srv/interaction_srv';

annotate service.Interactions_Header with @(
    UI.LineItem: [
        {
            $Type: 'UI.DataField',
            Label: 'Partner',
            Value: partner,
        },
        {
            $Type: 'UI.DataField',
            Label: 'Country',
            Value: country_code,
        },
    ]
);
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
> The live SAP Fiori elements Worklist preview displays a two-column table (**Partner** and **Country**) populated with all four seeded interaction headers.

[OPTION END]

---

### Enhance the Fiori UI via Annotations {time=5m}

With just a handful of declarative CDS annotations in `app/interactions/annotations.cds`, you can reshape the entire SAP Fiori elements application — adding Object Page headers, admin audit facets, child item tables, localized text maintenance, and language value help without writing custom JavaScript UI code.

Examine how the key annotation blocks work together:

:::walkthrough
```cds
annotate service.Interactions_Header with @(
    UI.HeaderInfo: {
        Title: { $Type: 'UI.DataField', Value: partner },
        TypeName: 'Incident',
        TypeNamePlural: 'Incidents',
        Description: { Value: country.descr }
    },
    UI.HeaderFacets: [
        { $Type: 'UI.ReferenceFacet', Target: '@UI.FieldGroup#Admin' }
    ],
    UI.FieldGroup #Admin: {
        Data: [
            { $Type: 'UI.DataField', Value: createdBy },
            { $Type: 'UI.DataField', Value: modifiedBy }
        ]
    },
    UI.Facets: [
        { $Type: 'UI.ReferenceFacet', Label: 'General Information', Target: '@UI.FieldGroup#GeneratedGroup' },
        { $Type: 'UI.ReferenceFacet', Label: 'Interaction Items',   Target: 'items/@UI.LineItem' }
    ],
    UI.LineItem: [
        { $Type: 'UI.DataField', Label: 'Partner', Value: partner },
        { $Type: 'UI.DataField', Label: 'Country', Value: country.name }
    ]
);

annotate service.Interactions_Items.texts {
    locale @(
        ValueList.entity: 'Languages',
        Common.ValueListWithFixedValues
    )
}
```
1. {2-7} `UI.HeaderInfo` sets the Object Page title (`partner`), singular/plural entity names (`Incident` / `Incidents`), and subtitle (`country.descr`).
2. {8-16} `UI.HeaderFacets` references `UI.FieldGroup #Admin` to surface `managed` audit fields (`createdBy`, `modifiedBy`, `createdAt`, `modifiedAt`) in the Object Page header strip.
3. {17-20} `UI.Facets` defines the Object Page sections — **General Information** plus an embedded **Interaction Items** table driven by the child entity's `items/@UI.LineItem`.
4. {21-24} `UI.LineItem` defines the columns displayed in the main Worklist table, navigating associations such as `country.name`.
5. {27-32} `ValueList.entity: 'Languages'` with `Common.ValueListWithFixedValues` attaches a fixed-value dropdown for locale codes backed by `CatalogService.Languages`.
:::

[OPTION BEGIN [SAP Business Application Studio] sync=env]

1. Open `app/interactions/annotations.cds` to inspect the basic annotations generated by the Fiori wizard (`partner` and `country_code`).

    ![annotations.cds](annotations_cds1.png)

2. Replace the entire contents of `app/interactions/annotations.cds` with the enhanced annotation definitions below and press :kbd[Mod+S] to save:

    ```cds
    using CatalogService as service from '../../srv/interaction_srv';

    annotate service.Interactions_Header with @(
    UI.HeaderInfo                : {
        Title         : {
            $Type: 'UI.DataField',
            Value: partner,
        },
        TypeName      : 'Incident',
        TypeNamePlural: 'Incidents',
        Description   : {Value: country.descr}
    },
    UI.HeaderFacets            : [{
            $Type             : 'UI.ReferenceFacet',
            Target            : '@UI.FieldGroup#Admin'
    }],
    UI.FieldGroup #GeneratedGroup: {
        $Type: 'UI.FieldGroupType',
        Data : [
            {
                $Type: 'UI.DataField',
                Label: 'Partner',
                Value: partner,
            },
            {
                $Type: 'UI.DataField',
                Label: 'Country',
                Value: country_code,
            },
            {
                $Type                  : 'UI.DataField',
                Label                  : 'Country',
                ![@Common.FieldControl]: #ReadOnly,
                Value                  : country.descr,
            },
        ]
    },
    UI.FieldGroup #Admin       : {Data : [
        {
            $Type : 'UI.DataField',
            Value : createdBy
        },
        {
            $Type : 'UI.DataField',
            Value : modifiedBy
        },
        {
            $Type : 'UI.DataField',
            Value : createdAt
        },
        {
            $Type : 'UI.DataField',
            Value : modifiedAt
        }
        ]
    },
    UI.Facets                    : [
        {
            $Type : 'UI.ReferenceFacet',
            ID    : 'GeneratedFacet1',
            Label : 'General Information',
            Target: '@UI.FieldGroup#GeneratedGroup',
        },
        {
            $Type : 'UI.ReferenceFacet',
            Label : 'Interaction Items',
            Target: 'items/@UI.LineItem'
        }
    ],
    UI.LineItem                  : [
        {
            $Type: 'UI.DataField',
            Label: 'Partner',
            Value: partner,
        },
        {
            $Type                  : 'UI.DataField',
            Label                  : 'Country',
            ![@Common.FieldControl]: #ReadOnly,
            Value                  : country.name,
        },
    ]
    );

    annotate service.Interactions_Items with @(
    UI.HeaderInfo                : {
        Title         : {
            $Type: 'UI.DataField',
            Value: text,
        },
        TypeName      : 'Interaction Item',
        TypeNamePlural: 'Interaction Items'
    },
    UI.FieldGroup #GeneratedGroup: {
        $Type: 'UI.FieldGroupType',
        Data : [
            {
                $Type: 'UI.DataField',
                Label: 'Text',
                Value: text,
            },
            {
                $Type: 'UI.DataField',
                Label: 'Date',
                Value: date,
            },
            {
                $Type: 'UI.DataField',
                Label: 'Price',
                Value: price,
            },
            {
                $Type: 'UI.DataField',
                Label: 'Currency',
                Value: currency_code,
            }
        ]
    },
    UI.Facets                    : [
        {
            $Type : 'UI.ReferenceFacet',
            ID    : 'GeneratedFacet1',
            Label : 'General Information',
            Target: '@UI.FieldGroup#GeneratedGroup',
        },
        {
            $Type : 'UI.ReferenceFacet',
            Label : 'Item Translations',
            Target: 'texts/@UI.LineItem'
        }
    ],
    UI.LineItem                  : [
        {
            $Type: 'UI.DataField',
            Label: 'Text',
            Value: text,
        },
        {
            $Type: 'UI.DataField',
            Label: 'Date',
            Value: date,
        },
        {
            $Type: 'UI.DataField',
            Label: 'Price',
            Value: price,
        },
        {
            $Type: 'UI.DataField',
            Label: 'Currency',
            Value: currency_code,
        }
    ]
    );

    annotate service.Interactions_Items.texts with @(UI: {
    Identification : [{Value: text}],
    SelectionFields: [
        locale,
        text
    ],
    LineItem       : [
        {
            Value: locale,
            Label: 'Locale'
        },
        {Value: text}
    ]
    });

    annotate service.Interactions_Items.texts with {
    ID @UI.Hidden;
    };

    // Add Value Help for Locales
    annotate service.Interactions_Items.texts {
    locale @(
        ValueList.entity: 'Languages',
        Common.ValueListWithFixedValues,
    )
    }
    ```

3. Refresh your running application to see the enhanced UI — including country and currency value helps, Object Page admin headers, nested **Interaction Items**, and translatable **Item Translations**.

    ![annotations example](annotations_example.png)

[OPTION END]

[OPTION BEGIN [Browser Playground] sync=env]

1. Click :ui[Preview Fiori UI]{type=button} in the playground below to render the upgraded SAP Fiori elements Worklist table.
2. Click any row in the Worklist table to open the **Object Page** and inspect the **Admin** header fields, **General Information** section, and nested **Interaction Items** table.
3. Open the `app/interactions/annotations.cds` tab, live-edit any `Label` (for example, change `'Partner'` to `'Business Partner'`), and click :ui[Preview Fiori UI]{type=button} again to see the change reflected immediately.

:::playground{runtime="cap" title="Step 5: Rich Fiori Elements Annotations & Live UI Preview" request="GET /odata/v4/catalog/Interactions_Header?$expand=items,country"}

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

service CatalogService {

    @odata.draft.enabled: true
    entity Interactions_Header as projection on interactions.Headers;

    entity Interactions_Items  as projection on interactions.Items;

    @readonly
    entity Languages           as projection on sap.common.Languages;
}
```

```cds [app/interactions/annotations.cds]
using CatalogService as service from '../../srv/interaction_srv';

annotate service.Interactions_Header with @(
UI.HeaderInfo                : {
    Title         : {
        $Type: 'UI.DataField',
        Value: partner,
    },
    TypeName      : 'Incident',
    TypeNamePlural: 'Incidents',
    Description   : {Value: country.descr}
},
UI.HeaderFacets            : [{
        $Type             : 'UI.ReferenceFacet',
        Target            : '@UI.FieldGroup#Admin'
}],
UI.FieldGroup #GeneratedGroup: {
    $Type: 'UI.FieldGroupType',
    Data : [
        {
            $Type: 'UI.DataField',
            Label: 'Partner',
            Value: partner,
        },
        {
            $Type: 'UI.DataField',
            Label: 'Country',
            Value: country_code,
        },
        {
            $Type                  : 'UI.DataField',
            Label                  : 'Country',
            ![@Common.FieldControl]: #ReadOnly,
            Value                  : country.descr,
        },
    ]
},
UI.FieldGroup #Admin       : {Data : [
    {
        $Type : 'UI.DataField',
        Value : createdBy
    },
    {
        $Type : 'UI.DataField',
        Value : modifiedBy
    },
    {
        $Type : 'UI.DataField',
        Value : createdAt
    },
    {
        $Type : 'UI.DataField',
        Value : modifiedAt
    }
    ]
},
UI.Facets                    : [
    {
        $Type : 'UI.ReferenceFacet',
        ID    : 'GeneratedFacet1',
        Label : 'General Information',
        Target: '@UI.FieldGroup#GeneratedGroup',
    },
    {
        $Type : 'UI.ReferenceFacet',
        Label : 'Interaction Items',
        Target: 'items/@UI.LineItem'
    }
],
UI.LineItem                  : [
    {
        $Type: 'UI.DataField',
        Label: 'Partner',
        Value: partner,
    },
    {
        $Type                  : 'UI.DataField',
        Label                  : 'Country',
        ![@Common.FieldControl]: #ReadOnly,
        Value                  : country.name,
    },
]
);

annotate service.Interactions_Items with @(
UI.HeaderInfo                : {
    Title         : {
        $Type: 'UI.DataField',
        Value: text,
    },
    TypeName      : 'Interaction Item',
    TypeNamePlural: 'Interaction Items'
},
UI.FieldGroup #GeneratedGroup: {
    $Type: 'UI.FieldGroupType',
    Data : [
        {
            $Type: 'UI.DataField',
            Label: 'Text',
            Value: text,
        },
        {
            $Type: 'UI.DataField',
            Label: 'Date',
            Value: date,
        },
        {
            $Type: 'UI.DataField',
            Label: 'Price',
            Value: price,
        },
        {
            $Type: 'UI.DataField',
            Label: 'Currency',
            Value: currency_code,
        }
    ]
},
UI.Facets                    : [
    {
        $Type : 'UI.ReferenceFacet',
        ID    : 'GeneratedFacet1',
        Label : 'General Information',
        Target: '@UI.FieldGroup#GeneratedGroup',
    },
    {
        $Type : 'UI.ReferenceFacet',
        Label : 'Item Translations',
        Target: 'texts/@UI.LineItem'
    }
],
UI.LineItem                  : [
    {
        $Type: 'UI.DataField',
        Label: 'Text',
        Value: text,
    },
    {
        $Type: 'UI.DataField',
        Label: 'Date',
        Value: date,
    },
    {
        $Type: 'UI.DataField',
        Label: 'Price',
        Value: price,
    },
    {
        $Type: 'UI.DataField',
        Label: 'Currency',
        Value: currency_code,
    }
]
);

annotate service.Interactions_Items.texts with @(UI: {
Identification : [{Value: text}],
SelectionFields: [
    locale,
    text
],
LineItem       : [
    {
        Value: locale,
        Label: 'Locale'
    },
    {Value: text}
]
});

annotate service.Interactions_Items.texts with {
ID @UI.Hidden;
};

// Add Value Help for Locales
annotate service.Interactions_Items.texts {
locale @(
    ValueList.entity: 'Languages',
    Common.ValueListWithFixedValues,
)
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
> The Worklist table shows your updated labels and country names, and drilling into a row opens the full Object Page with **Admin** header fields, **General Information**, and the **Interaction Items** table.

[OPTION END]

:ask[How do @UI.HeaderFacets and @UI.Facets work together on an SAP Fiori elements Object Page?]

> [!TIP]
> Congratulations! You have created your first full-stack CAP and SAP Fiori elements application. Commit your work to Git before proceeding to :tutorial[hana-cloud-cap-add-authentication] to add production authentication and authorization.
