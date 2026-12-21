---
parser: v2
author_name: Shadida Mahmood
author_profile: https://github.com/shadida-mahmood-sap
auto_validation: true
time: 60
tags: [tutorial>advanced, software-product>sap-hana-cloud, software-product-function>sap-hana-cloud--sap-hana-database, topic>security]
primary_tag: software-product>sap-hana-cloud
---

# Use SAP HANA Clients with Microsoft Power BI and SAP HANA Cloud

<!-- description --> Connect Microsoft Power BI Desktop to SAP HANA Cloud using username/password and Microsoft Entra JWT authentication via the SAP HANA ODBC driver.

## Prerequisites

- An SAP HANA Cloud QRC 1 2026 (or newer) instance with administrative access
- SAP HANA Client 2.28 (QRC 1 2026) or newer installed
- Microsoft Power BI Desktop (November 2026 release or newer)
- Microsoft Entra Tenant

## You will learn

- How to connect Microsoft Power BI Desktop to SAP HANA Cloud using username/password authentication
- How to set up SAP HANA Cloud for Microsoft Entra authentication using JWT
- How to configure your corporate Entra tenant to allow authentications to SAP HANA Cloud

## Intro

Microsoft Power BI Desktop and Microsoft Power BI Service are popular data analytics and modelling tools that allow users to combine multiple data sources into published and consumable reports. While these tools have been able to utilize SAP HANA Platform as a data source for many years, Microsoft has recently enabled additional connectivity options for SAP HANA Cloud to provide Single Sign-On (SSO) authentication using Microsoft Entra and JWT.

---

### Install Power BI Desktop and connect to SAP HANA Cloud

[Microsoft Power BI Desktop](https://powerbi.microsoft.com/desktop/) is a local desktop tool which includes a built-in SAP HANA data connector provided by Microsoft. Older versions of Microsoft Power BI Desktop only support username/password authentication to SAP HANA Cloud.

1. Install the SAP HANA Client.

    > [!NOTE]
    > See the tutorial [Install the SAP HANA Client](hana-clients-install) for details on how to download and install the SAP HANA Client.

2. Install Microsoft Power BI Desktop. In a new report, click on "Get data", type "HANA" in the filter, and select the built-in "SAP HANA database" connector.

    ![Power BI Desktop Get Data dialog with SAP HANA database selected](step1-get-data.png)

3. Enter the SAP HANA Cloud server hostname, port 443, and query mode (Import vs. DirectQuery). Optionally, specify a SQL query to execute.

    ![SAP HANA database connection dialog showing server, port, and connectivity mode](step1-connection-dialog.png)

    > [!NOTE]
    > The SQL endpoint (hostname and port) for your SAP HANA Cloud instance can be found in SAP HANA Cloud Central under the "Actions" menu for your instance. For further information on using DirectQuery with SAP HANA, see [Use DirectQuery for SAP HANA in Power BI](https://learn.microsoft.com/en-us/power-bi/connect-data/desktop-directquery-sap-hana).

4. Select "Database" authentication. Use a standard SAP HANA database username and password to test an initial connection. Do not check "Validate server certificate" — the SAP HANA ODBC driver always enables TLS and validates the server certificate against SAP HANA Cloud automatically. By default, the certificate is provided via the Microsoft Windows Certificate Manager and the Microsoft Cryptography API layer is used to make the secure connection.

    ![SAP HANA database authentication dialog showing Database credentials](step1-auth-dialog.png)

    > [!NOTE]
    > If the username and password prompt does not appear, cached credentials may be preventing it. To clear them, go to "File", "Options and Settings", "Data source settings", find the SAP HANA Cloud entry, and click "Clear Permissions".

5. If there is an error message stating that encrypted connections are not supported, click on "File", "Options and Settings", "Data source settings".

    ![Power BI Desktop Options and settings menu](step1-options-settings.png)

    Find the recently added SAP HANA Cloud server entry, and click on "Edit Permissions…"

    ![Data source settings dialog showing the HANA Cloud entry](step1-data-source-settings.png)

    Uncheck "Encrypt connections". Click "OK" and try the SAP HANA Cloud connection again. The SAP HANA Cloud connection is still TLS encrypted by the SAP HANA Client.

    ![Edit Permissions dialog with Encrypt connections unchecked](step1-edit-permissions.png)

6. Once connected to SAP HANA Cloud, either the data preview of the SQL query or a list of cubes available from the SAP HANA Deployment Infrastructure (HDI) container is displayed.

    ![SQL query data preview showing SESSION_USER and CURRENT_USER results](step1-sql-preview.png)

    ![Power BI Navigator showing HDI container cubes](step1-navigator.png)

### Set up SAP HANA Cloud for Microsoft Entra authentication using JWT

With the September 2026 Power BI Desktop release, connections to SAP HANA Cloud can use JSON Web Token (JWT) via Microsoft Entra to authenticate. JWTs are acquired as part of regular Entra authentication via the Microsoft Power BI HANA connector. The Entra applications collectively form a trust network; the SAP Shared Entra Resource Application may need to be explicitly approved by your enterprise Entra administrator.

The diagram below shows how the trust network is established:

![Entra JWT trust flow diagram showing Customer Entra, Microsoft Entra Connector Client Application, and SAP Shared Entra Resource Application](step2-jwt-flow.png)

The flow works as follows:

1. The Microsoft Power BI HANA Connector requests Entra authentication from the customer Entra instance. MFA is supported.
2. The authentication is forwarded to the first-party Microsoft Entra application for Power BI authentications.
3. The Microsoft Entra application requests the SAP Shared Entra resource application `svc-btp-hanacloud-power-bi-connector`. The application ID is `aecde24e-e594-47fb-ab31-3a1fb87b5118`. The resource application has an application URI of `https://sapsharedtenant.onmicrosoft.com/hanacloud-power-bi-connector`, is verified by SAP SE, and is distributed by the Microsoft Partner Network.
4. The resource application requires `user_impersonation` (delegated, user-consented) and `User.Read` privileges in Microsoft Graph from the customer Entra tenant. It also has an optional claim `unique_name`. The audience of the JWT is the application URI `https://sapsharedtenant.onmicrosoft.com/hanacloud-power-bi-connector`.
5. The JWT is provided to the SAP HANA ODBC driver, then sent to SAP HANA Cloud for authentication as an SAP HANA database user.

To configure SAP HANA Cloud to accept JWT tokens from Entra, complete the following steps.

1. Discover your corporate Entra Tenant ID, as this is required for future steps. For instructions, see [How to find your Microsoft Entra tenant ID](https://learn.microsoft.com/en-us/entra/fundamentals/how-to-find-tenant).

2. From SAP HANA Cloud Central, open the SQL Console for your instance.

3. Create a new SAP HANA user, JWT provider, and PSE. Replace `<TENANT-ID>` with your Entra tenant ID and `<UPN>` with your corporate Entra login (typically your email address).

    ```SQL
    DROP USER CUSTOMER_PBI_TESTER CASCADE;
    DROP JWT PROVIDER ENTRA_PROVIDER CASCADE;
    DROP PSE JWTPSE_ENTRA CASCADE;

    CREATE PSE JWTPSE_ENTRA MANAGED BY JWKS URL
        'https://login.microsoftonline.com/<TENANT-ID>/discovery/keys';

    CREATE JWT PROVIDER ENTRA_PROVIDER
        WITH ISSUER 'https://sts.windows.net/<TENANT-ID>/'
        CLAIM 'aud' HAS MEMBER 'https://sapsharedtenant.onmicrosoft.com/hanacloud-power-bi-connector'
        CLAIM 'unique_name' AS EXTERNAL IDENTITY;

    SET PSE JWTPSE_ENTRA PURPOSE JWT FOR PROVIDER ENTRA_PROVIDER;
    REFRESH PSE JWTPSE_ENTRA;

    CREATE USER CUSTOMER_PBI_TESTER
        WITH IDENTITY '<UPN>'
        FOR JWT PROVIDER ENTRA_PROVIDER;
    ```

4. Verify the JWT provider entries were created correctly by running the following queries:

    ```SQL
    SELECT JWT_PROVIDER_NAME, ISSUER_NAME, EXTERNAL_IDENTITY_CLAIM
        FROM SYS.JWT_PROVIDERS WHERE JWT_PROVIDER_NAME = 'ENTRA_PROVIDER';

    SELECT COUNT(*) AS CERT_COUNT
        FROM SYS.PSE_CERTIFICATES WHERE PSE_NAME = 'JWTPSE_ENTRA';

    SELECT USER_NAME, JWT_PROVIDER_NAME, EXTERNAL_IDENTITY
        FROM SYS.JWT_USER_MAPPINGS WHERE USER_NAME = 'CUSTOMER_PBI_TESTER';
    ```

    > [!NOTE]
    > The `CERT_COUNT` result should be greater than zero, confirming that the JWKS endpoint returned valid certificates. If the count is zero, check that the `<TENANT-ID>` placeholder was replaced correctly.

### Configure the Microsoft Entra tenant to allow authentications to SAP HANA Cloud

After configuring JWT on the SAP HANA Cloud side, attempting to connect from Power BI can often be blocked by your Entra administrator. If this is the case, a "Need admin approval" screen is shown when trying to log in.

![Microsoft Entra Need admin approval screen for svc-btp-hanacloud-power-bi-connector](step3-need-admin-approval.png)

You will need to request an exemption from your Entra administrator. Provide them with the following information:

> There is an SAP multi-tenant Entra app registered in the SAP Shared Tenant that Power BI users in our corporate Entra tenant will need to access. This access allows SSO JWT flows from Entra to SAP HANA Cloud in the context of Power BI. We require tenant-wide admin consent granted in our Entra tenant for this app.
>
> The application (Client) ID is: `aecde24e-e594-47fb-ab31-3a1fb87b5118`
>
> Permission requested: `user_impersonation` (delegated, user-consented) and `User.Read` in the context of Microsoft Graph
>
> An Entra admin can visit this URL while signed in to the corporate tenant to grant the permission:
> `https://login.microsoftonline.com/<TENANT-ID>/adminconsent?client_id=aecde24e-e594-47fb-ab31-3a1fb87b5118`

After your Entra administrator has granted this access, Entra / JWT authentications can be used from Power BI Desktop. When prompted for authentication information, select "Microsoft account" and click on "Sign in".

![SAP HANA database authentication dialog with Microsoft account option selected](step3-microsoft-account.png)

Authenticate to your corporate Entra via your regular Entra authentication information.

During the first attempt of the Power BI HANA Connector JWT authentication to SAP HANA Cloud, an additional consent screen is shown. Click "Accept" if you agree to these conditions.

![Microsoft Permissions requested consent screen for svc-btp-hanacloud-power-bi-connector](step3-permissions-requested.png)

### Knowledge check

Congratulations! You have successfully connected Microsoft Power BI Desktop to SAP HANA Cloud using username/password and Microsoft Entra JWT authentication.

---
