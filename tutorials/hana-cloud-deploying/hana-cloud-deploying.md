---
parser: v2
primary_tag: technology-platform>sap-hana-cloud
tags:
  - tutorial>beginner
  - technology-platform>sap-hana-cloud
  - technology-platform>sap-hana
  - business-development>sap-business-ai-platform
  - technology-platform>sap-btp--cloud-foundry-runtime-and-environment
time: 15
author_name: Thomas Jung
author_profile: https://github.com/jung-thomas
testedWith:
  "SAP HANA Cloud": "2026"
  "btp CLI": "2.x"
  "cf CLI": "8.x"
  "SAP Business AI Platform Playground": "WASM"
syncGroups:
  env:
    label: Execution Environment
    values: [SAP Business Application Studio, Browser Playground]
---

# Deploy SAP HANA Cloud

<!-- description -->Create and configure an SAP HANA Cloud database instance in an SAP Business AI Platform trial or free-tier account, or simulate the full provisioning workflow right in your browser.

## You will learn

- How to assign **SAP HANA Cloud** entitlements, subscriptions, and roles to a subaccount on **SAP Business AI Platform**
- How to provision an **SAP HANA Cloud** database instance with external IP access and map it to **Cloud Foundry runtime on SAP platform**
- How to manage daily trial auto-stop behavior and verify database connectivity

## Prerequisites

- **Browser Playground path:** Any modern WebAssembly-enabled web browser — zero cloud account, trial setup, or local CLI installation required
- **SAP Business Application Studio path:** An **SAP Business AI Platform** trial or free-tier account with access to the cockpit

---

### Add SAP HANA Cloud to your account {time=5m}

> [!NOTE]
> [SAP HANA Cloud](https://developers.sap.com/topics/hana.html) is a complete database and application development platform with built-in advanced data processing capabilities — text, spatial, predictive, and more — to extract insights from all types of data. By combining in-memory storage with a columnar store, data operations run significantly faster than in traditional disk-based databases. SAP HANA is also `translytical`, enabling developers to run both transactional and analytical workloads on the same data structure in real time without creating materialized copies.

:ask[What makes SAP HANA Cloud translytical compared to traditional relational databases?]

Choose your preferred execution environment below. Your selection stays synced across all steps in this tutorial.

[OPTION BEGIN [SAP Business Application Studio] sync=env]

1. Complete the steps in :tutorial[hana-cloud-mission-trial-2]. Upon completing that tutorial, you will have set up your **SAP Business AI Platform** account (trial or free tier) and assigned the entitlements, subscriptions, and roles needed to run **SAP HANA Cloud**.

> [!TIP]
> Verify in the cockpit under :menu[Entitlements > Entity Assignments] that your subaccount has both the **SAP HANA Cloud** (`hana` plan) entitlement and the **SAP HANA Schemas & HDI Containers** (`hdi-shared` plan) entitlement assigned before moving on.

[OPTION END]

[OPTION BEGIN [Browser Playground] sync=env]

The browser-based WebAssembly simulator starts with a pre-seeded developer global account (`sap-dev-global`) and a `dev-sandbox` subaccount in region `eu10` (with **Cloud Foundry environment on SAP platform** org `sap-dev-org` and space `dev`).

1. Click :ui[Run CLI (F9)]{type=button} (or press :kbd[F9]) to run `btp list accounts/subaccount` and verify your `dev-sandbox` subaccount.
2. Open the `commands.sh` tab and execute the remaining `btp` CLI commands in the `CLI:` bar (one by one or chained with `&&`) to assign **SAP HANA Cloud** (`hana`) and HDI container (`hdi-shared`) entitlements to `dev-sandbox` and inspect the updated quota.

:::playground{runtime="platform" mode="terminal" title="Step 1: Verify Subaccount & Assign SAP HANA Cloud Entitlements" command="btp list accounts/subaccount"}

```sh [commands.sh]
# 1. Inspect available subaccounts in the developer global account
btp list accounts/subaccount

# 2. Assign SAP HANA Cloud database & HDI container entitlements to dev-sandbox
btp assign accounts/entitlement --to-subaccount dev-sandbox --for-service hana-cloud --plan hana --amount 1
btp assign accounts/entitlement --to-subaccount dev-sandbox --for-service hana --plan hdi-shared --amount 5

# 3. Verify the updated entitlements on dev-sandbox
btp list accounts/entitlement --for-subaccount dev-sandbox
```

:::

> [!RESULT]
> Running `btp list accounts/subaccount` lists `dev-sandbox` (`eu10`). After running the entitlement assignments, `btp list accounts/entitlement --for-subaccount dev-sandbox` confirms quota `1` for `hana-cloud` (plan `hana`) and quota `5` for `hana` (plan `hdi-shared`).

[OPTION END]

### Create and configure the SAP HANA Cloud database {time=10m}

Once entitlements are assigned, provision your **SAP HANA Cloud** database instance, allow external development tools to connect, and map the instance to **Cloud Foundry runtime on SAP platform** so HDI (HANA Deployment Infrastructure) and **SAP Cloud Application Programming Model** (CAP) projects can deploy database artifacts to it.

[OPTION BEGIN [SAP Business Application Studio] sync=env]

1. Complete the guided setup in :tutorial[hana-cloud-mission-trial-3]. During the **Advanced Settings** step of the wizard, select :ui[Allow all IP addresses]{type=field} under **Connections** so you can develop against your **SAP HANA Cloud** instance from external tools, including **SAP Business Application Studio**.

    ![Allow All IP addresses](trial4.png)

2. Once your system is running, update its configuration before using it for development. Click the :ui[...]{type=button} (three dots) menu next to your instance and choose :ui[Manage Configuration]{type=button}.

    ![Manage Configuration](ManageConfiguration.png)

3. Open the :ui[Instance Mapping]{type=tab} section of the configuration. The **SAP HANA Cloud** instance lives at the subaccount level and is not automatically available in **Cloud Foundry runtime on SAP platform** or **Kyma runtime on SAP platform**. To use SAP HANA for HDI or CAP development, map the instance to the default **Cloud Foundry runtime on SAP platform** of your account.

    ![Add Mapping](addMapping.png)

4. In the :ui[Environment Instance ID]{type=field} field, enter the **Org ID** from your **Cloud Foundry environment on SAP platform** (displayed on the **Subaccount Overview** page in the cockpit).

    ![Add Mapping Instance](addMappingInstance.png)

5. Leave the optional :ui[Environment Group]{type=field} (Cloud Foundry space) field empty so that all spaces within the organization are mapped automatically.

6. Click :ui[Review and Save]{type=button} to save your instance mapping.

7. Confirm that your **SAP HANA Cloud** instance shows a running status in your trial or free-tier account and is ready for development.

    ![HANA Cloud Instance](trial5.png)

> [!WARNING]
> **Daily Auto-Stop in Trial and Free Tier:** To save resources from unused systems, **SAP HANA Cloud** instances in both trial and free-tier accounts shut down automatically at the end of each day. Return to the **SAP HANA Cloud** administration screen each day before developing and start the instance from the :ui[Action]{type=button} menu. Forgetting to restart the instance causes SAP HANA connection errors in subsequent tutorials.

![HANA Cloud stopped](trial6.png)

> [!IMPORTANT]
> Record the database administrator user (`DBADMIN`) and password you provided during instance creation. You will need these credentials in subsequent tutorials.

> [!TROUBLESHOOT] Connection refused or SAP HANA Cloud instance unreachable
> 1. Confirm the instance status is **Running** in SAP HANA Cloud Central — trial and free-tier instances stop automatically every night and must be restarted from the :ui[Action]{type=button} menu.
> 2. Open :ui[Manage Configuration]{type=button} and verify that :ui[Allow all IP addresses]{type=field} is selected under **Connections** and that your Cloud Foundry **Org ID** is saved under :ui[Instance Mapping]{type=tab}.

[OPTION END]

[OPTION BEGIN [Browser Playground] sync=env]

In the browser simulator, you can provision `my-hana-cloud` with an open IP allowlist (`0.0.0.0/0`), map it to the `sap-dev-org` organization on **Cloud Foundry runtime on SAP platform**, verify database health with `hana-cli status`, and simulate the daily trial auto-stop and restart cycle.

1. Click :ui[Run CLI (F9)]{type=button} (or press :kbd[F9]) to provision `my-hana-cloud`.
2. Execute the remaining commands from `commands.sh` to configure IP allowlisting and organization mapping, check database status with `hana-cli status`, and toggle `serviceStopped` (`true` then `false`) to practice recovering from the daily auto-stop.

:::playground{runtime="platform" mode="terminal" title="Step 2: Provision, Map & Manage SAP HANA Cloud Instance" command="cf create-service hana-cloud hana my-hana-cloud"}

```sh [commands.sh]
# 1. Provision an SAP HANA Cloud instance allowing external IP connections
cf create-service hana-cloud hana my-hana-cloud -c '{"data":{"memory":32,"vcpu":2,"whitelistIPs":["0.0.0.0/0"]}}'

# 2. Map the instance to the Cloud Foundry organization (leaving space empty maps all spaces)
cf update-service my-hana-cloud -c '{"data":{"whitelistIPs":["0.0.0.0/0"],"instanceMapping":{"org":"sap-dev-org"}}}'

# 3. Inspect the service instance and verify connectivity with hana-cli
cf service my-hana-cloud
hana-cli status

# 4. Simulate the daily trial auto-stop and restart lifecycle
cf update-service my-hana-cloud -c '{"data":{"serviceStopped":true}}'
cf update-service my-hana-cloud -c '{"data":{"serviceStopped":false}}'
cf service my-hana-cloud
```

:::

> [!RESULT]
> `my-hana-cloud` is provisioned (`32 GB` memory, `2 vCPU`, `0.0.0.0/0` allowlist) and mapped to organization `sap-dev-org`. Running `hana-cli status` confirms active database connectivity, and toggling `serviceStopped` demonstrates stopping and restarting the instance cleanly.

> [!TIP]
> On a real **SAP Business AI Platform** trial or free-tier account, remember to record the `DBADMIN` user password during provisioning and restart the instance each day after the overnight auto-stop before running CAP or HDI deployments.

[OPTION END]

Verify your progress before continuing to the next tutorial:

- [ ] Assigned **SAP HANA Cloud** (`hana-cloud` / `hana`) and HDI container (`hana` / `hdi-shared`) entitlements to your subaccount
- [ ] Provisioned your **SAP HANA Cloud** database instance with external IP connections allowed (`0.0.0.0/0`)
- [ ] Mapped the **SAP HANA Cloud** instance to your **Cloud Foundry environment on SAP platform** organization
- [ ] Verified how to restart the instance after daily trial auto-stop

---
