---
parser: v2
primary_tag: technology-platform>sap-hana-cloud
tags:
  - tutorial>beginner
  - technology-platform>sap-hana-cloud
  - technology-platform>sap-business-application-studio
  - sap-cloud-application-programming-model
  - business-development>sap-business-ai-platform
  - technology-platform>sap-btp--cloud-foundry-runtime-and-environment
  - node-js
time: 15
author_name: Thomas Jung
author_profile: https://github.com/jung-thomas
video:
  url: https://www.youtube.com/watch?v=8obCwGEx1-Q
  title: Create an SAP Cloud Application Programming Model Project for SAP HANA Cloud
testedWith:
  "@sap/cds": "10.x"
  node: "22"
  "hana-cli": "2.x"
  "SAP Business AI Platform Playground": "WASM"
syncGroups:
  env:
    label: Execution Environment
    values: [SAP Business Application Studio, Browser Playground]
---

# Create an SAP Cloud Application Programming Model Project for SAP HANA Cloud

<!-- description -->Scaffold a full-stack SAP Cloud Application Programming Model (CAP) project configured for SAP HANA Cloud in SAP Business Application Studio or directly in the browser playground.

## You will learn

- How to prepare a development environment and target **Cloud Foundry environment on SAP platform**
- How to scaffold an [SAP Cloud Application Programming Model](https://cap.cloud.sap/docs/) Multi-Target Application configured for **SAP HANA Cloud**
- How to inspect `mta.yaml`, install project dependencies and `hana-cli`, and initialize a local Git repository

## Prerequisites

- **Browser Playground path:** Any modern WebAssembly-enabled web browser — zero cloud account, Dev Space, or local setup required
- **SAP Business Application Studio path:** Designed for [SAP HANA Cloud](https://community.sap.com/topics/hana) (not SAP HANA on-premise or SAP HANA, express edition)
- Completed :tutorial[hana-cloud-deploying] to provision an **SAP HANA Cloud** database instance
- Completed :tutorial[appstudio-onboarding] *(required only for the **SAP Business Application Studio** path)*

---

### Create a development environment {time=3m}

Choose your preferred execution environment below. Your selection stays synced across every step in this tutorial.

[OPTION BEGIN [SAP Business Application Studio] sync=env]

Dev Spaces are isolated virtual machines in the cloud that spin up quickly with tailored tools and pre-installed runtimes for a target scenario such as full-stack cloud, SAP Fiori, or mobile development.

In this step, you create a new Dev Space configured for **SAP Cloud Application Programming Model** (CAP) and **SAP HANA Cloud** development. If you already have a Dev Space configured with CAP and SAP HANA tools, you can reuse it because each Dev Space holds multiple projects.

1. Open your **SAP Business AI Platform** subaccount and navigate to :menu[Services > Instances and Subscriptions].

    ![Subscriptions](BTP_Subscriptions.png)

2. Locate **SAP Business Application Studio** and click :ui[Go to Application]{type=button}.

    ![Go To Application](go_to_application.png)

3. Click :ui[Create Dev Space]{type=button}.

    > [!NOTE]
    > In trial and free-tier accounts, you can create at most two Dev Spaces and run only one at a time. If you already have two Dev Spaces from earlier tutorials, delete one before creating a new one.

    ![Create Dev Space](AppStudio_Dev_Space_Manager.png)

4. Enter any name for your Dev Space and select :ui[Full Stack Cloud Application]{type=field} as the application type.

    ![Create Dev Space](create_cap_dev_space.png)

5. Under **Additional SAP Extensions**, select :ui[SAP HANA Calculation View Editor]{type=field} and :ui[SAP HANA Tools]{type=field} at a minimum so you can combine CAP and native SAP HANA artifacts in the same project.

    ![Configure Dev Space](configure_cap_dev_space.png)

6. Click :ui[Create Dev Space]{type=button} to provision the environment.

    ![Press Create Dev Space](create_dev_space.png)

7. Wait a minute while your cloud development environment starts.

    ![Staring Dev Space](dev_space_starting.png)

8. Once the status turns green (**RUNNING**), click the Dev Space name to open the IDE in your browser.

    ![Dev Space is Running](dev_space_running.png)

9. Bookmark the Dev Space URL so you can return to it easily in later tutorials.

    ![Business Application Studio is running](fully_running.png)

[OPTION END]

[OPTION BEGIN [Browser Playground] sync=env]

The browser-based WebAssembly playground comes pre-configured with the CAP CLI (`@sap/cds-dk`), `hana-cli`, `btp` CLI, and `cf` CLI — no cloud Dev Space provisioning required.

1. Click :ui[Run CLI (F9)]{type=button} (or press :kbd[F9]) to run `cds --version` and confirm the CAP toolchain is ready.
2. Open `commands.sh` and run `hana-cli version` and `btp list accounts/subaccount` to verify your database utility and pre-seeded `dev-sandbox` subaccount.

:::playground{runtime="platform" mode="terminal" title="Step 1: Verify Browser Playground Runtime & Tooling" command="cds --version"}

```sh [commands.sh]
# 1. Verify the CAP CLI (@sap/cds-dk) and runtime versions
cds --version

# 2. Verify hana-cli availability
hana-cli version

# 3. Inspect the pre-seeded SAP Business AI Platform subaccount
btp list accounts/subaccount
```

:::

> [!RESULT]
> `cds --version` reports the active CAP 10 runtime and compiler versions, `hana-cli version` confirms the database utility is installed, and `btp list accounts/subaccount` displays the pre-seeded `dev-sandbox` (`eu10`) subaccount.

[OPTION END]

### Configure Cloud Foundry target {time=2m}

Before scaffolding your project, confirm that your environment points to your organization and space in **Cloud Foundry environment on SAP platform**.

[OPTION BEGIN [SAP Business Application Studio] sync=env]

1. In the left activity bar of **SAP Business Application Studio**, click the :ui[Cloud Foundry Targets]{type=tab} icon (if your screen is narrow, look under the :ui[...]{type=button} overflow menu).

    ![CF Not Set](cf_not_set.png)

2. In the **Cloud Foundry Targets** view, expand either **Services** or **Applications** and click the login icon to sign in.

    ![Login Required](cf_login_required.png)

3. In the **Cloud Foundry Sign In and Targets** panel, verify the :ui[Cloud Foundry endpoint]{type=field}.

    ![API Endpoint](api_endpoint.png)

4. The default endpoint is not always correct for your region. Confirm the exact **API Endpoint** value on the **Subaccount Overview** page in the cockpit.

    ![Finding the API Endpoint](api_endpoint_from_subaccount.png)

5. Enter the email address and password for your **SAP Business AI Platform** account and click :ui[Sign In]{type=button}.

    ![Email](email.png)

6. Select your **Organization** (if you need to confirm the name, check the subaccount overview in the cockpit).

    ![Organization](organization.png)

7. Select your **Space** and click :ui[Apply]{type=button}.

    ![Space](space.png)

8. Confirm that the **Organization** and **Space** are now active and that services and applications from your target space appear in the tree (your tree may list fewer entries than the screenshot depending on prior work).

    ![Org and Space Set Correctly](org_space_set_correctly.png)

[OPTION END]

[OPTION BEGIN [Browser Playground] sync=env]

The Browser Playground is already signed in and targeted to Cloud Foundry organization `sap-dev-org` and space `dev` in region `eu10`.

1. Click :ui[Run CLI (F9)]{type=button} (or press :kbd[F9]) to inspect the active `cf target`.
2. Run `cf services` and `cf apps` from `commands.sh` to see the pre-seeded platform services and apps in your `dev` space.

:::playground{runtime="platform" mode="terminal" title="Step 2: Inspect Pre-Configured Cloud Foundry Target" command="cf target"}

```sh [commands.sh]
# 1. Inspect the active Cloud Foundry API endpoint, organization, and space
cf target

# 2. List service instances available in the dev space
cf services

# 3. List deployed applications in the dev space
cf apps
```

:::

> [!RESULT]
> `cf target` displays API endpoint `https://api.cf.eu10.hana.ondemand.com`, organization `sap-dev-org`, and space `dev`. `cf services` lists the pre-seeded **SAP HANA Cloud**, **OAuth 2.0 service on SAP platform**, and **Destination service on SAP platform** instances.

[OPTION END]

### Create a new CAP project {time=3m}

Now scaffold the `MyHANAApp` CAP project configured for **SAP HANA Cloud**, Multi-Target Application (MTA) deployment, **OAuth 2.0 service on SAP platform** (XSUAA), and Application Router.

[OPTION BEGIN [SAP Business Application Studio] sync=env]

1. Return to the :ui[Explorer]{type=tab} view. On the **Welcome** tab, click :ui[New Project from Template]{type=button}.

    ![New project from template](start_from_template.png)

2. Select :ui[CAP Project]{type=field} and click :ui[Start]{type=button}.

    ![Choose CAP Project](cap_project.png)

3. Enter the following project name and click :ui[Next]{type=button}:

    ```text
    MyHANAApp
    ```

    > [!IMPORTANT]
    > Keep the exact project name `MyHANAApp`. Later tutorials in this mission reference `MyHANAApp` in configuration files, routes, and CLI commands.

    ![New CAP Project Name](cap_project_name.png)

4. Configure the project options as follows and click :ui[Finish]{type=button}:
   - **Runtime:** :ui[Node.js]{type=field}
   - **Database:** :ui[SAP HANA Cloud]{type=field}
   - **Deployment:** :ui[Cloud Foundry: MTA Deployment]{type=field} and :ui[CI/CD Pipeline Integration]{type=field}
   - **Productive runtime capabilities:** :ui[SAP BTP Authorization and Trust Management Service (XSUAA)]{type=field} *(**OAuth 2.0 service on SAP platform**)* and :ui[SAP Application Router]{type=field}

    ![New CAP Project Details](cap_project_details.png)

5. Confirm that `MyHANAApp` is added to your workspace automatically.

[OPTION END]

[OPTION BEGIN [Browser Playground] sync=env]

You can generate the exact same Multi-Target Application scaffold from the command line using `cds init` with `--add hana,mta,xsuaa,approuter`.

1. Click :ui[Run CLI (F9)]{type=button} (or press :kbd[F9]) to scaffold `MyHANAApp` with **SAP HANA Cloud**, MTA deployment descriptor, **OAuth 2.0 service on SAP platform** (`xsuaa`), and Application Router configuration.

:::playground{runtime="platform" mode="terminal" title="Step 3: Scaffold MyHANAApp with cds init" command="cds init MyHANAApp --add hana,mta,xsuaa,approuter"}

```sh [commands.sh]
# Scaffold MyHANAApp with SAP HANA Cloud, MTA, OAuth 2.0 (XSUAA), and Application Router support
cds init MyHANAApp --add hana,mta,xsuaa,approuter
```

:::

> [!RESULT]
> `cds init` creates the `MyHANAApp` project directory containing `db/`, `srv/`, `app/`, `mta.yaml`, `package.json`, and `xs-security.json`.

[OPTION END]

### Explore the generated artifacts {time=3m}

Scaffolding `MyHANAApp` creates a Multi-Target Application structure separating your database model, CAP service, UI/router layer, and deployment descriptors:

```tree
MyHANAApp/
  + app/                  # Application Router & SAP Fiori UI resources
  + db/                   # CDS domain model & native SAP HANA HDI artifacts
  + srv/                  # CAP OData V4 service definitions & Node.js handlers
  + mta.yaml              # Multi-Target Application deployment descriptor
  + package.json          # Node.js dependencies & CAP build/HANA configuration
  + xs-security.json      # OAuth 2.0 (XSUAA) scopes & role templates
```

The `mta.yaml` file is the deployment descriptor that glues all microservices and backing services together across your application's lifecycle and wires service credentials into `VCAP_SERVICES`. Explore its core sections below:

:::walkthrough
```yaml
_schema-version: "3.3.0"
ID: MyHANAApp
version: 1.0.0
modules:
  - name: MyHANAApp-srv
    type: nodejs
    path: gen/srv
    provides:
      - name: srv-api
    requires:
      - name: MyHANAApp-db
      - name: MyHANAApp-auth
  - name: MyHANAApp-db-deployer
    type: hdb
    path: gen/db
    requires:
      - name: MyHANAApp-db
  - name: MyHANAApp-app-router
    type: approuter.nodejs
    path: app/router
    requires:
      - name: MyHANAApp-auth
      - name: srv-api
resources:
  - name: MyHANAApp-db
    type: com.sap.xs.hdi-container
  - name: MyHANAApp-auth
    type: org.cloudfoundry.managed-service
```
1. {1-3} Declare the MTA schema version, unique application `ID` (`MyHANAApp`), and semantic `version`.
2. {5-12} Define `MyHANAApp-srv`, the CAP Node.js OData V4 backend exposing `srv-api` and binding to the HDI container and OAuth 2.0 service.
3. {13-17} Define `MyHANAApp-db-deployer`, the HDI deployer task that deploys compiled CDS and native SAP HANA artifacts into `MyHANAApp-db`.
4. {18-23} Define `MyHANAApp-app-router`, the single entry point that enforces OAuth 2.0 authentication and forwards API requests to `srv-api`.
5. {24-28} Declare the managed platform resources provisioned automatically during deployment: the **SAP HANA Cloud** HDI container (`MyHANAApp-db`) and **OAuth 2.0 service on SAP platform** (`MyHANAApp-auth`).
:::

> [!WARNING]
> YAML is strictly sensitive to indentation and **does not allow tab characters**. Always use spaces when editing `mta.yaml`.

:ask[How does mta.yaml inject SAP HANA Cloud HDI container credentials into VCAP_SERVICES?]

[OPTION BEGIN [SAP Business Application Studio] sync=env]

1. In the **Explorer** pane, expand the generated `db/` and `srv/` modules to familiarize yourself with the folder layout.

    ![New CAP model project structure](new_project_structure.png)

2. Right-click `mta.yaml` and choose :menu[Open With] to open it in the code editor and inspect the generated modules, dependencies, and parameters.

    ![New CAP model project mta.yaml explained](mta_explained.png)

[OPTION END]

[OPTION BEGIN [Browser Playground] sync=env]

1. Review `mta.yaml`, `package.json`, and `xs-security.json` in the editor tabs below.
2. Click :ui[Lint mta.yaml]{type=button} to validate module `requires:` references, build parameters, and topological deployment order.
3. Click :ui[Run CLI (F9)]{type=button} (or press :kbd[F9]) to execute `mbt build` and inspect the generated `.mtar` archive and deployment graph.

:::playground{runtime="platform" title="Step 4: Explore & Lint MyHANAApp mta.yaml" command="mbt build"}

```yaml [mta.yaml]
_schema-version: "3.3.0"
ID: MyHANAApp
version: 1.0.0
description: Full-stack CAP application for SAP HANA Cloud
modules:
  - name: MyHANAApp-srv
    type: nodejs
    path: gen/srv
    build-parameters:
      builder: npm-ci
    parameters:
      memory: 512M
    provides:
      - name: srv-api
        properties:
          srv-url: ${default-url}
    requires:
      - name: MyHANAApp-db
      - name: MyHANAApp-auth
  - name: MyHANAApp-db-deployer
    type: hdb
    path: gen/db
    build-parameters:
      builder: custom
      commands:
        - npm run build
    requires:
      - name: MyHANAApp-db
  - name: MyHANAApp-app-router
    type: approuter.nodejs
    path: app/router
    build-parameters:
      builder: npm
    requires:
      - name: MyHANAApp-auth
      - name: srv-api
        group: destinations
        properties:
          name: srv-api
          url: ~{srv-url}
          forwardAuthToken: true
resources:
  - name: MyHANAApp-db
    type: com.sap.xs.hdi-container
    parameters:
      service: hana
      service-plan: hdi-shared
  - name: MyHANAApp-auth
    type: org.cloudfoundry.managed-service
    parameters:
      service: xsuaa
      service-plan: application
      path: ./xs-security.json
```

```json [package.json]
{
  "name": "MyHANAApp",
  "version": "1.0.0",
  "description": "Full-stack CAP application for SAP HANA Cloud",
  "engines": {
    "node": ">=22"
  },
  "dependencies": {
    "@cap-js/hana": "^2",
    "@sap/cds": "^10",
    "express": "^4"
  },
  "devDependencies": {
    "@sap/cds-dk": "^9"
  },
  "scripts": {
    "start": "cds-serve"
  },
  "cds": {
    "requires": {
      "db": {
        "kind": "hana-cloud"
      },
      "auth": {
        "kind": "xsuaa"
      }
    }
  }
}
```

```json [xs-security.json]
{
  "xsappname": "MyHANAApp",
  "tenant-mode": "dedicated",
  "description": "Security descriptor for MyHANAApp",
  "scopes": [
    {
      "name": "$XSAPPNAME.Viewer",
      "description": "Read MyHANAApp data"
    },
    {
      "name": "$XSAPPNAME.Admin",
      "description": "Manage MyHANAApp data"
    }
  ],
  "role-templates": [
    {
      "name": "Viewer",
      "description": "Read-only access",
      "scope-references": ["$XSAPPNAME.Viewer"]
    },
    {
      "name": "Admin",
      "description": "Administrator access",
      "scope-references": ["$XSAPPNAME.Viewer", "$XSAPPNAME.Admin"]
    }
  ],
  "oauth2-configuration": {
    "redirect-uris": ["https://*.cfapps.eu10.hana.ondemand.com/**"]
  }
}
```

:::

> [!RESULT]
> :ui[Lint mta.yaml]{type=button} reports zero diagnostics (`ok: true`), and `mbt build` produces `mta_archives/MyHANAApp_1.0.0.mtar` with a valid acyclic deployment graph: resources (`MyHANAApp-db`, `MyHANAApp-auth`) provision first, followed by `MyHANAApp-db-deployer` and `MyHANAApp-srv`, and finally `MyHANAApp-app-router`.

[OPTION END]

### Install dependencies {time=2m}

Your project references several Node.js packages in the `dependencies` section of `package.json`. Install those dependencies now along with the open-source `hana-cli` utility used in later tutorials for **SAP HANA Cloud** inspection and deployment tasks.

[OPTION BEGIN [SAP Business Application Studio] sync=env]

1. Open a new terminal via :menu[Terminal > New Terminal].

    ![New Terminal](new_terminal.png)

2. Wait for the terminal pane to open at the bottom of **SAP Business Application Studio**.

    ![Terminal in BAS](terminal_in_BAS.png)

3. Install the Node.js dependencies declared in `package.json`:

    ```console
    $ npm install
    ```

    ![npm install](npm_install.png)

4. In the same terminal, install the `hana-cli` developer utility globally for upcoming database tasks:

    ```console
    $ npm install -g hana-cli
    ```

[OPTION END]

[OPTION BEGIN [Browser Playground] sync=env]

1. Click :ui[Run CLI (F9)]{type=button} (or press :kbd[F9]) to run `npm install`.
2. Execute `npm install -g hana-cli` and `hana-cli version` from `commands.sh` to install and verify the global database utility.

:::playground{runtime="platform" mode="terminal" title="Step 5: Install Project Dependencies & hana-cli" command="npm install"}

```sh [commands.sh]
# 1. Install CAP and SAP HANA Cloud dependencies declared in package.json
npm install

# 2. Install the open-source hana-cli utility globally
npm install -g hana-cli

# 3. Verify the installed hana-cli version
hana-cli version
```

:::

> [!RESULT]
> `npm install` resolves the CAP and SAP HANA packages from `package.json`, and `hana-cli version` confirms the utility is ready for subsequent tutorials.

[OPTION END]

### Initialize local Git repository {time=1m}

Initialize a local Git repository so you can track changes cleanly as you build out the database, service, and UI layers.

[OPTION BEGIN [SAP Business Application Studio] sync=env]

1. Click the :ui[Source Control]{type=tab} icon in the left activity bar.

    ![Source Control](source_control.png)

2. Click :ui[Initialize Repository]{type=button}.

    ![Initialize Repository](initialize_repository.png)

3. Confirm that the **Source Control** view now tracks your `MyHANAApp` files with Git.

    ![Source Control: GIT](source_control_git.png)

[OPTION END]

[OPTION BEGIN [Browser Playground] sync=env]

1. Click :ui[Run CLI (F9)]{type=button} (or press :kbd[F9]) to initialize the repository with `git init`.
2. Run `git status` from `commands.sh` to list the untracked files in your scaffolded workspace.

:::playground{runtime="platform" mode="terminal" title="Step 6: Initialize Local Git Repository" command="git init"}

```sh [commands.sh]
# 1. Initialize a new local Git repository
git init

# 2. Inspect untracked project files
git status
```

:::

> [!RESULT]
> `git init` creates a fresh `.git` repository, and `git status` lists the generated `MyHANAApp` files ready to be staged.

[OPTION END]

### Perform your first commit {time=1m}

Each commit records a clean checkpoint you can compare against or revert to later. Make it a habit to commit your progress at the end of every tutorial in this mission.

[OPTION BEGIN [SAP Business Application Studio] sync=env]

1. Select :menu[Changes > Stage All Changes] to stage all newly generated project files.

    ![Stage All](stage_all.png)

2. Enter a descriptive commit message (for example, `Initial MyHANAApp CAP scaffold`) and click :ui[Commit All (Signed Off)]{type=button}.

    ![Commit](commit.png)

> [!TIP]
> For real projects, connect a remote Git repository such as GitHub so your source code is safely backed up outside your **SAP Business Application Studio** Dev Space.

[OPTION END]

[OPTION BEGIN [Browser Playground] sync=env]

1. Click :ui[Run CLI (F9)]{type=button} (or press :kbd[F9]) to initialize the sandbox repository, stage all files, and record your initial commit.
2. Run `git log` from `commands.sh` to verify your commit history.

:::playground{runtime="platform" mode="terminal" title="Step 7: Stage & Commit Initial MyHANAApp Scaffold" command="git init && git add . && git commit -m 'Initial MyHANAApp CAP scaffold' && git log"}

```sh [commands.sh]
# 1. Initialize the isolated sandbox repository and stage all files
git init
git add .

# 2. Create your initial commit
git commit -m "Initial MyHANAApp CAP scaffold"

# 3. Verify the commit history
git log
```

:::

> [!RESULT]
> `git commit` records the initial snapshot of `MyHANAApp`, and `git log` displays your `Initial MyHANAApp CAP scaffold` commit.

> [!TIP]
> For real projects, configure a remote Git repository such as GitHub so your source code is backed up and shareable across your team.

[OPTION END]

Confirm your workspace is ready for the next tutorial:

- [ ] Development environment ready and targeted to **Cloud Foundry environment on SAP platform**
- [ ] `MyHANAApp` CAP project scaffolded with **SAP HANA Cloud**, MTA, **OAuth 2.0 service on SAP platform**, and Application Router
- [ ] Inspected `mta.yaml` modules and managed resources (`MyHANAApp-db`, `MyHANAApp-auth`)
- [ ] Installed `package.json` dependencies and `hana-cli`
- [ ] Initialized Git and recorded your first commit

---
