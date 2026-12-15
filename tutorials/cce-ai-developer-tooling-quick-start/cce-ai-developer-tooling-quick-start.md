---
parser: v2
time: 30
tags: [ tutorial>beginner, topic>artificial-intelligence ]
primary_tag: topic>artificial-intelligence
author_name: Jozsef Gyori
author_profile: https://github.com/JozsefGyori
testedWith:
  "Claude Code": "2.1.345"
  model: "claude-opus-4-8"
  cce-platform: "1.0.0"
  node: "22"
variables:
  - name: productId
    label: Product ID to restrict
    type: string
    value: "BK-135"
    placeholder: BK-135
  - name: maxQuantity
    label: Maximum quantity per cart
    type: number
    value: "5"
    placeholder: "5"
---

# Get Started with AI Developer Tooling for SAP Commerce Cloud, cloud ERP edition
<!-- description -->Install the cce-platform plugin for your AI coding agent, use it to learn about extensibility and explore cart extension points, and let it build a Commerce Serverless Function that limits product quantities in the cart.

## You will learn
- What AI Developer Tooling for SAP Commerce Cloud, cloud ERP edition is
- How to install the `cce-platform` plugin from the SAP Commerce AI plugins marketplace in Claude Code
- How to use your AI coding agent to learn about synchronous extensibility and explore Core extension points
- How to let your AI coding agent implement, test, and package a Commerce Serverless Function that restricts product quantities in a cart

## Prerequisites
- [Claude Code](https://code.claude.com/docs/en/overview) installed and signed in, or another AI coding agent that supports [Agent Skills](https://agentskills.io/clients)
- Git installed (Claude Code uses it to add plugin marketplaces from GitHub)
- Node.js 22 or later installed (used locally to test and package the function)
- A terminal and an empty working directory
- Optional, for the follow-up steps only: access to extensibility features in an SAP Commerce Cloud, cloud ERP edition tenant (see [Accessing Extensibility Features](https://help.sap.com/docs/CC_CEE/ad2d84908ea94e9a83c3a8e7c3e41646/4eacc7c8e96c40bdb32b2aa246f1b459.html))

---

### Understand AI Developer Tooling for SAP Commerce Cloud, cloud ERP edition {time=2m}

AI coding agents are good at writing code, but they don't know the extension points, contracts, and conventions of SAP Commerce Cloud, cloud ERP edition. **AI Developer Tooling** closes that gap with **plugins** that you add to your agent.

| Term | Meaning |
|---|---|
| **Skill** | Instructions and reference material that teach an AI agent a specific, repeatable task. Skills follow the open [Agent Skills](https://agentskills.io) standard. |
| **Plugin** | A bundle of one or more skills that you install in one step. |
| **Marketplace** | A catalog of plugins. The SAP Commerce AI plugins marketplace is the GitHub repository [SAP/commerce-ai-plugins](https://github.com/SAP/commerce-ai-plugins). |

This tutorial uses the `cce-platform` plugin. Its `cce-extensibility` skill:

- Explains synchronous extensibility and the bundled Core extension points, including their OpenAPI request and response contracts
- Recommends an approach: a **Commerce Serverless Function** (CSF) for self-contained logic, or a **side-by-side extension** when the logic needs external data or state
- Implements a new CSF from a dependency-free scaffold, writes and runs tests, and packages the upload ZIP

The extension point contracts ship with the plugin, so you don't need tenant credentials for anything in this tutorial.

Throughout the tutorial you work on one use case, the same one as the [Creating your First Extension](https://github.com/SAP-samples/commerce-cloud-erp-extensibility-samples/blob/main/extensibility-quick-start/docs/README.md) quick start: **restricting the quantity of certain products in a shopping cart**, for example for limited editions or products in high demand.

> [!TIP]
> Enter the product ID and the maximum quantity you want to use in the fields at the top of this page. The tutorial fills them into the examples and the tenant configuration. If you don't have a tenant yet, keep the defaults.

> [!NOTE]
> Answers from AI coding agents vary between runs and models. The example replies in this tutorial are abridged. Your agent may phrase things differently, but it should reach the same conclusions.

### Install the cce-platform plugin {time=5m}

[OPTION BEGIN [Claude Code]]

1. In your terminal, add the SAP Commerce AI plugins marketplace:

    ```bash
    claude plugin marketplace add SAP/commerce-ai-plugins
    ```

2. Install the `cce-platform` plugin from that marketplace:

    ```bash
    claude plugin install cce-platform@sap-commerce-ai-plugins
    ```

    > [!TIP]
    > You can also run both commands inside a Claude Code session as `/plugin marketplace add SAP/commerce-ai-plugins` and `/plugin install cce-platform@sap-commerce-ai-plugins`, or browse the marketplace interactively with `/plugin`.

3. Create a working directory for this tutorial and start Claude Code in it:

    ```bash
    mkdir cce-ai-quick-start && cd cce-ai-quick-start
    claude
    ```

    If Claude Code was already running when you installed the plugin, restart it so that the plugin is loaded.

4. Check the installation:

    - [ ] Typing `/cce` in the prompt offers `/cce-platform:cce-extensibility` in autocomplete
    - [ ] `/plugin` lists `cce-platform` as installed

    You don't have to invoke the skill explicitly. Claude Code loads it automatically when your prompt is about extensibility in SAP Commerce Cloud, cloud ERP edition.

[OPTION END]

[OPTION BEGIN [Other AI agents]]

The `cce-extensibility` skill follows the [Agent Skills](https://agentskills.io) standard, so agents other than Claude Code can load it too.

1. Install the skill from the marketplace repository with the [`skills`](https://github.com/vercel-labs/skills) CLI:

    ```bash
    npx skills add SAP/commerce-ai-plugins --skill cce-extensibility
    ```

2. Follow the prompts to choose your agent. Alternatively, see your agent's documentation for loading skills: [Cursor](https://cursor.com/docs/context/skills), [GitHub Copilot / VS Code](https://code.visualstudio.com/docs/copilot/customization/agent-skills), [OpenAI Codex](https://developers.openai.com/codex/skills/), [Gemini CLI](https://geminicli.com/docs/cli/skills/).

3. Create a working directory named `cce-ai-quick-start` and open your agent in it.

The remaining steps show Claude Code, but the prompts work the same way in other agents.

[OPTION END]

### Learn how synchronous extensibility works {time=5m}

Start by asking your agent to explain the concept you're going to use.

1. Enter the following prompt:

    ```text
    Explain how synchronous extensibility works in SAP Commerce Cloud, cloud ERP edition. What happens between a shopper adding a product to the cart and my extension running?
    ```

    > [!DETAILS]+ Example reply (abridged)
    > When the shopper adds a product, the storefront calls the Backend-for-Frontend server, which calls the **Storefront Cart API**. The Cart API reaches a **synchronous extension point** and invokes the **synchronous extension** configured for it, which calls a **Commerce Serverless Function** or a **side-by-side** HTTPS service. The result either allows the operation or rejects it with a business validation error.
    >
    > Extension points come in two kinds: **enrichment** hooks that run before or after the main logic (only a before-hook can block an operation), and **provider-style** extension points, where your extension supplies an implementation such as tax calculation.

    The flow for this tutorial's use case looks like this:

    {{< mermaid >}}
    flowchart TB
        subgraph Caller[Request path]
            direction LR
            Shopper([Shopper]) --> SF[Storefront] --> BFF[Backend-for-Frontend]
        end
        subgraph API[Storefront Cart API]
            direction LR
            EP[Cart extension point] --> SyncExt[Synchronous extension] --> CSF[Commerce Serverless Function]
        end
        BFF --> EP
    {{< /mermaid >}}

    The function's result travels back the same way: the Cart API either performs the operation or returns the validation error to the storefront.

2. Ask a follow-up question to learn when to choose which implementation approach:

    ```text
    When should I use a Commerce Serverless Function and when a side-by-side extension?
    ```

    Check that the answer covers these points:

    - [ ] A CSF fits self-contained logic that doesn't call external APIs
    - [ ] A side-by-side service fits rules that need external data, state, or orchestration

> [!TIP]
> Ask anything that is unclear, for example *"What is the difference between enrichment and provider-style extension points?"*. If a topic is outside the plugin's scope, such as SAP Customer Data Cloud extensibility or asynchronous extensions, the agent says so and links the official documentation.

### Explore the cart extension points {time=5m}

Now find the extension points for the quantity restriction, without knowing their names in advance.

1. Ask for an overview:

    ```text
    What can I extend in SAP Commerce Cloud, cloud ERP edition?
    ```

    The agent reads the bundled extension point index and groups the Core synchronous extension points by area, such as cart creation, cart operations, tax calculation, and address validation.

2. Describe your business goal and let the agent pick the extension points:

    ```text
    I want to restrict the maximum quantity of certain products that a shopper can have in the cart. Which extension points should I use, and why?
    ```

    Check that the answer covers these points:

    - [ ] **Before Cart Creation** (`sap.ccm.cart.cartCreation.beforeCartCreation`), because products can already be added while the cart is created
    - [ ] **Before Cart Operations** (`sap.ccm.cart.cartOperations.beforePerformCartOperations`), for every later add, update, or delete
    - [ ] Before-hooks are needed because the rule must **block** an operation, and an after-hook runs too late to do that
    - [ ] A Commerce Serverless Function fits, and one function can serve both extension points

    > [!DETAILS] Example reply (abridged)
    > Use both **before** hooks. **Before Cart Creation** receives the pending `apiContext.operations`, such as `addToCart`, and no existing `data.cart`. **Before Cart Operations** receives the current `data.cart` plus the pending `addToCart`, `updateCartEntry`, and `deleteCartEntry` operations. Since the rule is self-contained, a Commerce Serverless Function fits, and one function can serve both extension points.

3. Look at the contract of one of the extension points:

    ```text
    Show me the request and response contract for Before Cart Operations, with an example of each.
    ```

    The agent reads the bundled OpenAPI specification and shows an example request like this. The shopper wants to change an existing entry of product {{var:productId}} from quantity 2 to 8:

    ```json
    {
      "commerceContext": { "storeId": "sample-b2b-store" },
      "apiContext": {
        "operations": [
          { "operationId": "updateCartEntry", "data": { "entryId": "c5427f46-d3b5-4292-abd0-97ae39458a45", "quantity": 8 } }
        ]
      },
      "data": {
        "cart": {
          "entries": [
            { "id": "c5427f46-d3b5-4292-abd0-97ae39458a45", "productId": "{{var:productId}}", "quantity": 2 }
          ]
        }
      }
    }
    ```

    To allow the operations, the function returns an empty object `{}`. If 8 exceeds the limit of {{var:maxQuantity}}, it rejects them with a business validation error:

    ```json
    {
      "error": {
        "code": "quantity_limit_exceeded",
        "message": "The product with ID {{var:productId}} has a quantity restriction in the cart set to {{var:maxQuantity}}.",
        "details": [
          { "code": "product_quantity_limit", "message": "{{var:productId}}", "target": "productId" },
          { "code": "max_quantity_allowed", "message": "{{var:maxQuantity}}", "target": "quantity" }
        ]
      }
    }
    ```

For a Commerce Serverless Function, the contract maps to code like this:

| Contract part | In a Commerce Serverless Function |
|---|---|
| Request payload | First argument of `handler(extensionPointRequest, functionConfiguration)` |
| Response payload | Return value of the handler, with no HTTP wrapper |
| Function configuration | Second argument: key-value pairs (strings) that you maintain in the tenant, so you can change limits without uploading the function again |

> [!TIP]
> In your tenant, you find the same specifications under :menu[Extensibility > Extension Points], on the extension point card under :ui[View Metadata]{type=button}.

### Let the agent implement the function {time=6m}

Let the agent build the function. A precise prompt saves follow-up questions: it names the rule, where the limits come from, and where to create the project.

1. Enter the following prompt:

    ```text
    Help me restrict product quantities using a Commerce Serverless Function.
    Create a new project named product-quantity-restriction in ./product-quantity-restriction.
    The function configuration holds the restricted products: the key is the product ID and the value is the maximum quantity per cart.
    Enforce the limit when the cart is created and on every later cart operation.
    ```

2. The agent posts a progress checklist before it changes anything, then updates it as it works:

    ```text
    Progress: CSF for product quantity restriction
    1. [ ] Understand the goal and project context
    2. [ ] Select extension points and approach (CSF)
    3. [ ] Read the contracts (beforeCartCreation, beforePerformCartOperations)
    4. [ ] Create the project (scaffold)
    5. [ ] Implement the handler
    6. [ ] Write business-logic tests (beforeCartCreation, beforePerformCartOperations)
    7. [ ] Syntax check (node --check)
    8. [ ] Run the tests
    9. [ ] Package the ZIP and verify its contents
    10. [ ] Hand over results and tenant next steps
    11. [ ] Tenant (pending, handover only): Upload the function and set its configuration
    ```

    > [!IMPORTANT]
    > Claude Code asks for your permission before it creates files or runs a command. Read each request before you approve it. For this tutorial, expect the agent to write files inside `./product-quantity-restriction` and to run only `node` commands, such as the bundled scaffold, `node --check`, `node --test`, and `node scripts/package-csf.mjs`. Decline anything else, such as `npm install` or network access, and ask the agent why it needs it.

3. While the agent works, watch what it does at each step:

    - **Scaffold:** It creates the project with the plugin's bundled scaffold. The project has no `package.json` and no npm dependencies, only Node.js built-ins:

        ```tree
        product-quantity-restriction/
          cce-csf.json             # function name and entry module
          README.md
          scripts/
            package-csf.mjs        # dependency-free packager
          src/
            index.mjs              # the handler that runs in the tenant
          test/
            index.test.mjs         # tests based on the contract examples
        ```

    - **Handler:** It implements `handler(extensionPointRequest, functionConfiguration)` in `src/index.mjs`. The function works out each product's resulting quantity after the pending operations: an add increases it, an update replaces that entry's quantity, and a delete removes that entry. It then compares the totals with the configured limits.
    - **Tests:** It writes tests for both extension points, covering allowed and rejected operations.
    - **Package:** It checks the syntax, runs the tests, packages the function, and verifies the ZIP contents.

    > [!RESULT]
    > At the end, the agent posts the full checklist again with evidence for each completed step, for example the test summary and the path to `dist/product-quantity-restriction.zip`. Step 11 stays pending: uploading and configuring the function happens in your tenant.

> [!TROUBLESHOOT] The agent asks which extension points or limits to use
> The skill only asks about information that changes the implementation. If your prompt doesn't say where the limits come from, or whether cart creation is covered, the agent asks. Answer the question, or rerun the prompt from step 1 of this section, which contains these details.

> [!TROUBLESHOOT] The agent doesn't use the cce-platform plugin
> Check that `/cce-platform:cce-extensibility` appears in autocomplete. If it doesn't, restart Claude Code. You can also invoke the skill explicitly by starting your prompt with `/cce-platform:cce-extensibility`.

### Verify and package the function {time=4m}

Don't rely on the agent's report alone. Run the checks yourself.

1. Exit Claude Code or open a second terminal, and go to the project directory:

    ```bash
    cd product-quantity-restriction
    ```

2. Check the syntax and run the tests:

    ```console
    $ node --check src/index.mjs
    $ node --test
    ...
    ℹ tests 8
    ℹ pass 8
    ℹ fail 0
    ```

    The number of tests depends on what the agent wrote. `fail 0` is what counts.

3. Package the function:

    ```console
    $ node scripts/package-csf.mjs
    ...
    Verified CSF ZIP: /path/to/product-quantity-restriction/dist/product-quantity-restriction.zip
    Local tests passed for source and extracted handler. Review sandbox restrictions and test tenant wiring before activation.
    ```

    The packager runs the tests again against the packaged handler before it writes the ZIP.

    > [!RESULT]
    > `dist/product-quantity-restriction.zip` exists and contains a single `index.mjs` at its root, which is the layout the tenant expects for upload.

> [!DETAILS] Compare with the reference implementation
> The [product-quantity-restriction-function](https://github.com/SAP-samples/commerce-cloud-erp-extensibility-samples/tree/main/extensibility-quick-start/product-quantity-restriction-function) sample in the extensibility quick start implements the same rule by hand. Your generated function should behave the same way: return `{}` when every product stays within its limit, and return a `quantity_limit_exceeded` business validation error otherwise.

### Continue in your tenant {time=2m}

You now have a tested, packaged function. The remaining steps take place in your SAP Commerce Cloud, cloud ERP edition tenant and are the same as in the extensibility quick start. Use your ZIP file and the function name `product-quantity-restriction`:

1. [Upload and configure the Commerce Serverless Function](https://github.com/SAP-samples/commerce-cloud-erp-extensibility-samples/blob/main/extensibility-quick-start/docs/step-4-upload-and-configure-serverless-function.md). Add one key-value pair per restricted product, for example `{{var:productId}}` = `{{var:maxQuantity}}`.
2. [Configure and test the synchronous extensions](https://github.com/SAP-samples/commerce-cloud-erp-extensibility-samples/blob/main/extensibility-quick-start/docs/step-5-configure-and-test-synchronous-extensions.md) for **Before Cart Creation** and **Before Cart Operations**.
3. [Test with the Storefront Cart API](https://github.com/SAP-samples/commerce-cloud-erp-extensibility-samples/blob/main/extensibility-quick-start/docs/step-6-test-with-storefront-cart-api.md).

You can keep using your agent along the way, for example: *"Explain how to wire my function to the Before Cart Creation extension point in the tenant."*

To change the rule later, for example to exempt certain customers, describe the change to your agent in the `product-quantity-restriction` directory. The skill enhances the existing project instead of creating a new one.

### Summary {time=1m}

You used an AI coding agent with the `cce-platform` plugin to go from a business requirement to a tested, deployable extension. In doing so, you have:

- Installed the `cce-platform` plugin from the SAP Commerce AI plugins marketplace
- Learned how synchronous extensibility works and when to use a Commerce Serverless Function or a side-by-side extension
- Found the right cart extension points from a business goal, without knowing their names in advance
- Let the agent scaffold, implement, test, and package a quantity restriction function, and verified the result yourself

## What's Next?

- **Finish the extension** — Continue with [steps 4 to 11 of the extensibility quick start](https://github.com/SAP-samples/commerce-cloud-erp-extensibility-samples/blob/main/extensibility-quick-start/docs/README.md) to upload the function, customize the storefront, and package everything as a plugin.
- **Explore other extension points** — Ask your agent about tax calculation, address validation, or other Core extension points, or let it build a side-by-side extension in the stack of your choice.
- **Look inside the plugin** — The [cce-platform plugin](https://github.com/SAP/commerce-ai-plugins/tree/main/plugins/cce-platform) shows the skill, its references, and the bundled extension point contracts.
- **Read the documentation** — See [Extensibility in SAP Commerce Cloud, cloud ERP edition](https://help.sap.com/docs/CC_CEE/ad2d84908ea94e9a83c3a8e7c3e41646/4eacc7c8e96c40bdb32b2aa246f1b459.html) on SAP Help Portal.
- **Join the conversation** — Ask questions and share feedback on [SAP Community](https://community.sap.com/).
