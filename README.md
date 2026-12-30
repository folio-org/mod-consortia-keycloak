# mod-consortia-keycloak

Copyright (C) 2023-2024 The Open Library Foundation

This software is distributed under the terms of the Apache License,
Version 2.0. See the file "[LICENSE](LICENSE)" for more information.

### Description

`mod-consortia-keycloak` an alternative implementation of `mod-consortia` intended to be used in conjunction with other
keycloak modules (e.g. `mod-users-keycloak`, etc.).

## Table of Contents

- [Introduction](#introduction)
- [API information](#api-information)
- [Permissions](#permissions)
- [Installing and deployment](#installing-and-deployment)
  - [Compiling](#compiling)
  - [Running it](#running-it)
  - [Docker](#docker)
  - [Module descriptor](#module-descriptor)
  - [Environment variables](#environment-variables)

## Introduction

APIs for Consortia module.

## API information

Consortia API provides the following URLs:

| Method | URL                                                    | Permissions                           | Description                                                     |
|--------|--------------------------------------------------------|---------------------------------------|-----------------------------------------------------------------|
| GET    | /consortia/{consortiumId}/tenants                      | consortia.tenants.collection.get      | Gets list of tenants based on consortiumId                      |
| GET    | /consortia/{consortiumId}/user-tenants                 | consortia.user-tenants.collection.get | Gets list of user-tenants based on consortiumId                 |
| GET    | /consortia/{consortiumId}/user-tenants/{associationId} | consortia.user-tenants.item.get       | Gets single user-tenant based on consortiumId and associationId |
| GET    | /consortia/{consortiumId}                              | consortia.consortium.item.get         | Gets single tenant based on consortiumId                        |
| GET    | /consortia                                             | consortia.consortium.collection.get   | Gets list of consortia                                          |
| POST   | /consortia                                             | consortia.consortium.item.post        | Inserts single consortium                                       |
| POST   | /consortia/{consortiumId}/tenants                      | consortia.tenants.item.post           | Inserts a single tenant based on consortiumId                   |
| PUT    | /consortia/{consortiumId}/tenants/{tenantId}           | consortia.tenants.item.put            | Update a single tenant name based on consortiumId and tenantId  |
| PUT    | /consortia/{consortiumId}                              | consortia.consortium.item.put         | Update consortium name based on consortiumId                    |

More detail about mod-consortia

- API can be found on api-guide.md: [API Docs](/docs/api-guide.md).
- Schema architecture can be found on Consortia
  wiki-page: [mod-consortia schema and ER diagram](https://wiki.folio.org/display/DD/Defining+Tenant+Schema+For+Consortia).

## Permissions

Institutional users should be granted the following permissions in order to use this Consortia API:

```shell
consortia.all
```

## Installing and deployment

### Compiling

Compile with

```shell
mvn clean install
```

### Running it

Run locally on listening port 8081 (default listening port):

Using Docker to run the local stand-alone instance:

```shell
DB_HOST=localhost DB_PORT=5432 DB_DATABASE=okapi_modules DB_USERNAME=folio_admin DB_PASSWORD=folio_admin \
   java -Dserver.port=8081 -jar target/mod-consortia-keycloak*.jar
```

### Docker

Build the docker container with:

```shell
docker build -t mod-consortia-keycloak .
```

### Module Descriptor

See the built `target/ModuleDescriptor.json` for the interfaces that this module
requires and provides, the permissions, and the additional module metadata.

### Environment variables

| Name                                | Default value       | Description                                                                                                                                                |
|:------------------------------------|:--------------------|:-----------------------------------------------------------------------------------------------------------------------------------------------------------|
| DB_HOST                             | postgres            | Postgres hostname                                                                                                                                          |
| DB_PORT                             | 5432                | Postgres port                                                                                                                                              |
| DB_USERNAME                         | folio_admin         | Postgres username                                                                                                                                          |
| DB_PASSWORD                         | -                   | Postgres username password                                                                                                                                 |
| DB_DATABASE                         | okapi_modules       | Postgres database name                                                                                                                                     |
| KAFKA_HOST                          | kafka               | Kafka broker hostname                                                                                                                                      |
| KAFKA_PORT                          | 9092                | Kafka broker port                                                                                                                                          |
| KAFKA_SECURITY_PROTOCOL             | PLAINTEXT           | Kafka security protocol used to communicate with brokers (SSL or PLAINTEXT)                                                                                |
| KAFKA_SSL_KEYSTORE_LOCATION         | -                   | The location of the Kafka key store file. This is optional for client and can be used for two-way authentication for client.                               |
| KAFKA_SSL_KEYSTORE_PASSWORD         | -                   | The store password for the Kafka key store file. This is optional for client and only needed if 'ssl.keystore.location' is configured.                     |
| KAFKA_SSL_TRUSTSTORE_LOCATION       | -                   | The location of the Kafka trust store file.                                                                                                                |
| KAFKA_SSL_TRUSTSTORE_PASSWORD       | -                   | The password for the Kafka trust store file. If a password is not set, trust store file configured will still be used, but integrity checking is disabled. |
| KAFKA_TENANT_FILTER_ENABLED         | false               | Enables tenant-aware Kafka message filtering for mixed-version deployments: only events of tenants entitled to this module version are processed           |
| KAFKA_TENANT_FILTER_TENANT_DISABLED_STRATEGY | skip                | Strategy applied when the tenant of an event is not entitled to this module version. Supported values are `ACCEPT`, `SKIP`, and `FAIL`                     |
| KAFKA_TENANT_FILTER_ALL_TENANTS_DISABLED_STRATEGY | fail                | Strategy applied when no tenants are entitled to this module version. Supported values are `ACCEPT`, `SKIP`, and `FAIL`                                    |
| KAFKA_TENANT_FILTER_ENTITLEMENT_REFRESH_INTERVAL_SECONDS | 900                 | Interval in seconds for refreshing the tenant entitlement cache                                                                                            |
| MODULE_VERSION                      | Version from pom.xml | **Required.** Exact module version including the CI build number, part of the Kafka consumer group id. Must be exactly the same as the `MODULE_VERSION` supplied to the associated sidecar container. The default has no build number, so with `KAFKA_TENANT_FILTER_ENABLED=true` the module does not start without this variable |
| ENV                                 | folio               | Logical name of the deployment, must be set if Kafka/Elasticsearch are shared for environments, `a-z (any case)`, `0-9`, `-`, `_` symbols only allowed     |
| OKAPI_URL                           | http://sidecar:8081 | Okapi url                                                                                                                                                  |
| SECRET_STORE_TYPE                   | EPHEMERAL           | Defines the type of secret store to use.                                                                                                                   |
| ASYNC_EXECUTOR_CORE_POOL_SIZE       | 5                   | Core threads kept alive in the general async executor. Used by `@Async` methods such as Kafka `USER_CREATED/UPDATED/DELETED` listeners and `executeAsyncSystemUserScoped`. |
| ASYNC_EXECUTOR_MAX_POOL_SIZE        | 10                  | Maximum threads the general async executor may spawn once the queue is full.                                                                               |
| ASYNC_EXECUTOR_QUEUE_CAPACITY       | 500                 | Bounded queue depth for the general async executor before additional threads are created up to `ASYNC_EXECUTOR_MAX_POOL_SIZE`.                             |
| PUBLICATION_EXECUTOR_CORE_POOL_SIZE | 5                   | Core threads kept alive in the publication executor that processes per-tenant write share/publication fan-out (POST/PUT/DELETE). Isolated from the async pool so long-running HTTP fan-out cannot starve `@Async` handlers. |
| PUBLICATION_EXECUTOR_MAX_POOL_SIZE  | 10                  | Maximum threads the publication executor may spawn. Aligned with the HikariCP default pool size (10) so threads do not stall waiting on DB connections.    |
| PUBLICATION_EXECUTOR_QUEUE_CAPACITY | 500                 | Bounded queue depth for the publication executor before additional threads are created up to `PUBLICATION_EXECUTOR_MAX_POOL_SIZE`.                         |
| GET_PUBLICATION_EXECUTOR_CORE_POOL_SIZE | 5               | Core threads kept alive in the GET publication executor (read fan-out across member tenants, e.g. listing settings). Isolated from the write publication pool so UI reads are not queued behind long-running write shares. |
| GET_PUBLICATION_EXECUTOR_MAX_POOL_SIZE  | 10              | Maximum threads the GET publication executor may spawn.                                                                                                    |
| GET_PUBLICATION_EXECUTOR_QUEUE_CAPACITY | 500             | Bounded queue depth for the GET publication executor before additional threads are created up to `GET_PUBLICATION_EXECUTOR_MAX_POOL_SIZE`.                 |

### Keycloak environment variables

| Name                                | Default value              | Description                                                       |
|:------------------------------------|:---------------------------|:------------------------------------------------------------------|
| KC_URL                              |                            | Keycloak URL used to perform HTTP requests by `KeycloakClient`.   |
| KC_ADMIN_CLIENT_ID                  | folio-backend-admin-client | Keycloak client id                                                |
| KC_ADMIN_GRANT_TYPE                 | client_credentials         | Defines grant type for issuing Keycloak token                     |
| KC_CLIENT_TLS_ENABLED               | false                      | Enables TLS for keycloak clients.                                 |
| KC_CLIENT_TLS_TRUSTSTORE_PATH       | -                          | Truststore file path for keycloak clients.                        |
| KC_CLIENT_TLS_TRUSTSTORE_PASSWORD   | -                          | Truststore password for keycloak clients.                         |
| KC_CLIENT_TLS_TRUSTSTORE_TYPE       | -                          | Truststore file type for keycloak clients.                        |
| KC_LOGIN_CLIENT_SUFFIX              | -login-application         | Suffix of a Keycloak client who owns the authorization resources. |
| SINGLE_TENANT_UX                    | false                      | Flag to enable single login UX with identity providers.           |
| KC_IDENTITY_PROVIDER_BASE_URL       | -                          | Base URL to set up identity provider URLs with.                   |
| KC_IDENTITY_PROVIDER_SUFFIX         | -keycloak-oidc             | Identity provider alias suffix.                                   |
| KC_IDENTITY_PROVIDER_DISPLAY_SUFFIX | Keycloak OIDC              | Identity provider display name suffix.                            |

### Secure storage environment variables

| Name                | Default value | Description                                                                                                                                                    |
|:--------------------|:--------------|:---------------------------------------------------------------------------------------------------------------------------------------------------------------|
| SECURE_STORE_ENV    | folio         | First segment of the secure store key, for example `prod` or `test`. Defaults to `folio`. In Ramsons and Sunflower defaults to ENV with fall-back `folio`.     |

#### AWS-SSM

Required when `SECRET_STORE_TYPE=AWS_SSM`

| Name                                          | Default value | Description                                                                                                                                                    |
|:----------------------------------------------|:--------------|:---------------------------------------------------------------------------------------------------------------------------------------------------------------|
| SECRET_STORE_AWS_SSM_REGION                   | -             | The AWS region to pass to the AWS SSM Client Builder. If not set, the AWS Default Region Provider Chain is used to determine which region to use.              |
| SECRET_STORE_AWS_SSM_USE_IAM                  | true          | If true, will rely on the current IAM role for authorization instead of explicitly providing AWS credentials (access_key/secret_key)                           |
| SECRET_STORE_AWS_SSM_ECS_CREDENTIALS_ENDPOINT | -             | The HTTP endpoint to use for retrieving AWS credentials. This is ignored if useIAM is true                                                                     |
| SECRET_STORE_AWS_SSM_ECS_CREDENTIALS_PATH     | -             | The path component of the credentials endpoint URI. This value is appended to the credentials endpoint to form the URI from which credentials can be obtained. |

#### Vault

Required when `SECRET_STORE_STORE_TYPE=VAULT`

| Name                                    | Default value | Description                                                                         |
|:----------------------------------------|:--------------|:------------------------------------------------------------------------------------|
| SECRET_STORE_VAULT_TOKEN                | -             | token for accessing vault, may be a root token                                      |
| SECRET_STORE_VAULT_ADDRESS              | -             | the address of your vault                                                           |
| SECRET_STORE_VAULT_ENABLE_SSL           | false         | whether or not to use SSL                                                           |
| SECRET_STORE_VAULT_PEM_FILE_PATH        | -             | the path to an X.509 certificate in unencrypted PEM format, using UTF-8 encoding    |
| SECRET_STORE_VAULT_KEYSTORE_PASSWORD    | -             | the password used to access the JKS keystore (optional)                             |
| SECRET_STORE_VAULT_KEYSTORE_FILE_PATH   | -             | the path to a JKS keystore file containing a client cert and private key            |
| SECRET_STORE_VAULT_TRUSTSTORE_FILE_PATH | -             | the path to a JKS truststore file containing Vault server certs that can be trusted |
