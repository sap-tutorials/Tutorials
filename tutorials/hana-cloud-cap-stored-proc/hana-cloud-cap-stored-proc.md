---
parser: v2
primary_tag: technology-platform>sap-hana-cloud
tags:
  - tutorial>intermediate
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
  url: https://www.youtube.com/watch?v=ddDugMPtMDg
  title: Create HANA Stored Procedure and Expose as CAP Service Function (SAP HANA Cloud)
testedWith:
  "@sap/cds": "10.x"
  node: "22"
  "SAP Business AI Platform Playground": "WASM"
syncGroups:
  env:
    label: Execution Environment
    values: [SAP Business Application Studio, Browser Playground]
---

# Create HANA Stored Procedure and Expose as CAP Service Function (SAP HANA Cloud)

<!-- description -->Combine SAP HANA Cloud native SQLScript stored procedures with SAP Cloud Application Programming Model (CAP) and expose them as OData V4 service functions using custom Node.js exit handlers.

## You will learn

- How to create and deploy an SAP HANA Cloud SQLScript stored procedure under `db/src/`
- How to declare an unbound OData V4 service function in CAP Core Data Services (CDS)
- How to implement a custom CAP Node.js exit handler that invokes an SAP HANA stored procedure via `cds.run`

## Prerequisites

- This tutorial is designed for SAP HANA Cloud on SAP Business AI Platform (it is not designed for SAP HANA on premise or SAP HANA, express edition)
- ::requires[hana-cloud-cap-calc-view]{optional}
- Choose your execution environment in the picker above: **SAP Business Application Studio** (with an SAP HANA Cloud instance bound to your Cloud Foundry runtime on SAP platform) or **Browser Playground** (any modern browser with WebAssembly enabled — zero cloud setup required)

---

### Create stored procedure {time=8m}

SAP HANA Cloud lets you place native SQLScript stored procedures (`.hdbprocedure`) alongside your CAP-generated tables inside `db/src/`. In this step, you create a lightweight procedure named `"sleep"` that calls the built-in `SQLSCRIPT_SYNC` library to pause execution for 10 seconds — a handy utility for testing how applications, timeouts, and observability tools react to long-running database calls without putting unnecessary CPU load on SAP HANA Cloud.

Review the SQLScript source of `db/src/sleep.hdbprocedure` line by line:

:::walkthrough
```sql
PROCEDURE "sleep" ( )
   LANGUAGE SQLSCRIPT
   SQL SECURITY INVOKER
   READS SQL DATA AS
BEGIN USING SQLSCRIPT_SYNC as SyncLib;

call SyncLib:SLEEP_SECONDS(10);

END
```
1. {1} Declare the stored procedure `"sleep"` with an empty parameter list (the double quotes preserve the lowercase identifier in SAP HANA Cloud).
2. {2} Specify `LANGUAGE SQLSCRIPT` to run the procedure on SAP HANA's native SQLScript engine.
3. {3} Execute with `SQL SECURITY INVOKER` so the procedure inherits the calling database user's privileges.
4. {4} Declare `READS SQL DATA` to indicate the procedure performs no table writes, allowing read-only optimizations and broader callability.
5. {5} Import the built-in `SQLSCRIPT_SYNC` system library under the local alias `SyncLib`.
6. {7} Call `SyncLib:SLEEP_SECONDS(10)` to suspend execution for 10 seconds without consuming CPU cycles.
:::

> [!NOTE]
> Because `sleep` is enclosed in double quotes (`"sleep"`), its runtime identifier in SAP HANA Cloud is case-sensitive. Any caller — including SQLScript, the Database Explorer, or CAP's `cds.run` — must invoke it as `Call "sleep"( )`. :ask[What is the difference between SQL SECURITY INVOKER and SQL SECURITY DEFINER in SAP HANA Cloud stored procedures?]

[OPTION BEGIN [SAP Business Application Studio] sync=env]

1. In the `/db/src` folder, create a new SAP HANA database artifact named `sleep` of type `hdbprocedure` (via :menu[View > Command Palette] and **SAP HANA: Create SAP HANA Database Artifact**).

    ![Create Procedure](create_procedure.png)

2. Replace the contents of `db/src/sleep.hdbprocedure` with the SQLScript code below and press :kbd[Mod+S] to save:

   ```sql
   PROCEDURE "sleep" ( )
      LANGUAGE SQLSCRIPT
      SQL SECURITY INVOKER
      READS SQL DATA AS
   BEGIN USING SQLSCRIPT_SYNC as SyncLib;

   call SyncLib:SLEEP_SECONDS(10);

   END
   ```

    ![sleep](sleep.png)

3. Deploy to the database using the **SAP HANA Projects** view by clicking :ui[Deploy]{type=button}.

    ![Deploy](deploy.png)

4. Check the deployment log to confirm that `sleep.hdbprocedure` was created successfully in the HDI container.

    ![Check Log](check_log.png)

5. Open the HDI container in the **SAP HANA Database Explorer**.

    ![Open Database Explorer](open_db_explorer.png)

6. Expand **Procedures**, locate `"sleep"`, and run a test call directly from the Database Explorer.

    ![Test from Database Explorer](test_from_db_explorer.png)

7. Observe the execution result: although the procedure returns no result set, the 10-second pause confirms that `SQLSCRIPT_SYNC:SLEEP_SECONDS(10)` ran as expected.

    ![10 second wait](10_seconds.png)

[OPTION END]

[OPTION BEGIN [Browser Playground] sync=env]

You can author and test `db/src/sleep.hdbprocedure` directly in the interactive CAP REPL below without waiting for a live database deployment.

1. Review `db/src/sleep.hdbprocedure` and `db/interactions.cds` in the playground tabs.
2. In the interactive CAP REPL, execute the following call (and press :kbd[F9] or click :ui[Run REPL (F9)]{type=button}):

   ```js
   await cds.run('Call "sleep"( )', {})
   ```

:::playground{runtime="cap" mode="repl" title="Step 1: Author & Call sleep.hdbprocedure via SQLScript"}

```sql [db/src/sleep.hdbprocedure]
PROCEDURE "sleep" ( )
   LANGUAGE SQLSCRIPT
   SQL SECURITY INVOKER
   READS SQL DATA AS
BEGIN USING SQLSCRIPT_SYNC as SyncLib;

call SyncLib:SLEEP_SECONDS(10);

END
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
```

:::

> [!RESULT]
> The CAP REPL parses `db/src/sleep.hdbprocedure` and deterministically simulates the 10-second `SQLSCRIPT_SYNC:SLEEP_SECONDS(10)` wait without freezing your browser tab, returning the simulated SQLScript execution summary immediately.

[OPTION END]

---

### Add procedure to CAP service {time=12m}

Now expose `"sleep"` as an unbound OData V4 function in `srv/interaction_srv.cds`:

```cds
function sleep() returns Boolean;
```

Unlike entities and views — which CAP serves automatically using built-in generic handlers — custom functions and actions require a service exit handler. By placing a JavaScript file with the exact same basename (`srv/interaction_srv.js`) next to `srv/interaction_srv.cds`, CAP automatically loads your handler for `CatalogService`.

Review how `srv/interaction_srv.js` bridges the OData V4 function to SAP HANA Cloud:

:::walkthrough
```js
const cds = require('@sap/cds')
module.exports = cds.service.impl(function () {
    this.on('sleep', async () => {
        try {
            let dbQuery = 'Call "sleep"( )'
            let result = await cds.run(dbQuery, {})
            cds.log().info(result)
            return true
        } catch (error) {
            cds.log().error(error)
            return false
        }
    })
})
```
1. {1-2} Import `@sap/cds` and export a service implementation registered automatically for `srv/interaction_srv.cds`.
2. {3} Attach an `on` handler for the `sleep` function declared in `CatalogService`.
3. {5-6} Construct the native SQLScript call `'Call "sleep"( )'` and execute it via `await cds.run(dbQuery, {})` against the bound SAP HANA Cloud HDI container.
4. {7-8} Record the database response with CAP's logger (`cds.log().info(result)`) and return `true` as the `Edm.Boolean` OData V4 function result.
5. {9-12} Catch any database or connectivity errors, log them with `cds.log().error(error)`, and return `false`.
:::

> [!IMPORTANT]
> Use an OData **`function`** (invoked via `GET`) for read-only operations without side effects, and an OData **`action`** (invoked via `POST`) whenever a stored procedure inserts, updates, or deletes data. :ask[When should I expose an SAP HANA stored procedure as a CAP function versus a CAP action?]

[OPTION BEGIN [SAP Business Application Studio] sync=env]

1. Open `srv/interaction_srv.cds` and add `function sleep() returns Boolean;` inside `service CatalogService`, then press :kbd[Mod+S] to save.

    ![Add Function](add_function.png)

2. Create a new file named `interaction_srv.js` in the `/srv` folder. The basename must match `interaction_srv.cds` so CAP automatically wires it as the custom exit handler.

    ![Create JavaScript Exit Handler](create_exit.png)

3. Add the following implementation to `srv/interaction_srv.js` and save with :kbd[Mod+S]:

   ```js
   const cds = require('@sap/cds')
   module.exports = cds.service.impl(function () {
       this.on('sleep', async () => {
           try {
               let dbQuery = 'Call "sleep"( )'
               let result = await cds.run(dbQuery, {})
               cds.log().info(result)
               return true
           } catch (error) {
               cds.log().error(error)
               return false
           }
       })
   })
   ```

    ![Call Stored Procedure](call_stored_procedure.png)

4. In the project root terminal, ensure `cds watch` is running (or restart it in hybrid mode):

   ```console
   $ cds watch --profile hybrid
   ```

   > [!TIP]
   > If you completed :tutorial[hana-cloud-cap-add-authentication], remember to also run the Application Router to test your service with authentication enabled.

5. Because the CAP preview UI does not list unbound functions or actions, append `/odata/v4/catalog/sleep()` manually to the running service URL. After the 10-second pause, SAP HANA Cloud completes the call and the endpoint returns `true`.

    ![Test Service](sleep_true.png)

> [!TROUBLESHOOT] `404 Not Found` or `Function sleep has no handler`
> Verify that `srv/interaction_srv.js` sits directly beside `srv/interaction_srv.cds` with the exact same basename, and that the URL includes trailing parentheses: `/odata/v4/catalog/sleep()`.

[OPTION END]

[OPTION BEGIN [Browser Playground] sync=env]

Test the full end-to-end flow — OData V4 request → CAP JavaScript `this.on('sleep', ...)` exit handler → SQLScript `db/src/sleep.hdbprocedure` — directly in your browser.

1. Inspect all four tabs below (`db/src/sleep.hdbprocedure`, `db/interactions.cds`, `srv/interaction_srv.cds`, and `srv/interaction_srv.js`).
2. Click :ui[Run OData Request (F9)]{type=button} (or press :kbd[F9]) to invoke `GET /odata/v4/catalog/sleep()`.
3. **Try it:** Open `db/src/sleep.hdbprocedure`, change `SLEEP_SECONDS(10)` to `SLEEP_SECONDS(5)`, and press :kbd[F9] again to watch the console pane report the updated 5-second simulated sleep duration!

:::playground{runtime="cap" title="Step 2: Invoke Unbound OData V4 Function GET /odata/v4/catalog/sleep()" request="GET /odata/v4/catalog/sleep()"}

```sql [db/src/sleep.hdbprocedure]
PROCEDURE "sleep" ( )
   LANGUAGE SQLSCRIPT
   SQL SECURITY INVOKER
   READS SQL DATA AS
BEGIN USING SQLSCRIPT_SYNC as SyncLib;

call SyncLib:SLEEP_SECONDS(10);

END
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

    function sleep() returns Boolean;
}
```

```js [srv/interaction_srv.js]
const cds = require('@sap/cds')
module.exports = cds.service.impl(function () {
    this.on('sleep', async () => {
        try {
            let dbQuery = 'Call "sleep"( )'
            let result = await cds.run(dbQuery, {})
            cds.log().info(result)
            return true
        } catch (error) {
            cds.log().error(error)
            return false
        }
    })
})
```

:::

> [!RESULT]
> The CAP JavaScript handler executes `Call "sleep"( )`, logs the simulated 10-second `SQLSCRIPT_SYNC:SLEEP_SECONDS(10)` execution to the console pane, and returns **HTTP `200`** with `{"@odata.context": "$metadata#Edm.Boolean", "value": true}`. Changing the argument to `5` updates the simulated sleep duration in the log immediately while still returning `true`.

[OPTION END]

> [!DETAILS] Passing input and output parameters to stored procedures
> When your SQLScript procedure declares `IN` or `OUT` parameters, pass bind values as the second argument to `cds.run` (for example, `await cds.run('Call "my_proc"( P_COUNTRY => ? )', [req.data.country])`) rather than concatenating strings into SQL, preventing SQL injection and preserving SAP HANA plan caching.

Congratulations! You have added an OData V4 function to your CAP service layer and implemented it with an SAP HANA Cloud SQLScript stored procedure.
