# just-http

[![CI + Docker Services](https://github.com/kevin-lee/just-http/actions/workflows/ci-with-docker.yml/badge.svg)](https://github.com/kevin-lee/just-http/actions/workflows/ci-with-docker.yml)
[![Docker Image CI](https://github.com/kevin-lee/just-http/actions/workflows/docker-ci.yml/badge.svg)](https://github.com/kevin-lee/just-http/actions/workflows/docker-ci.yml)
[![Release](https://github.com/kevin-lee/just-http/actions/workflows/release.yml/badge.svg)](https://github.com/kevin-lee/just-http/actions/workflows/release.yml)

Just HTTP Client for Scala

## Build and Test

### Requirements

- Java Development Kit (JDK) 11 or later
- [sbt](https://www.scala-sbt.org)
- Docker with Docker Compose, to run the `jdk` module tests

### Build

Compile the code and create the JAR files with the default Scala version (2.13):

```shell
sbt compile package
```

### Test

The `core` module tests do not need Docker:

```shell
sbt core/test
```

The `jdk` module tests send requests to [httpbin](https://github.com/postmanlabs/httpbin) on port `8000`.

1. Start httpbin with Podman:
   NOTE: Use `docker` and `docker-compose` if you use Docker.
   ```shell
   # Only if the podman hasn't started yet.
   podman machine start
   ```
   ```shell
   podman compose -f .docker/docker-compose.yml up -d web
   ```

2. Run all the tests:

   ```shell
   sbt test
   ```

3. Stop httpbin:

   ```shell
   podman compose -f .docker/docker-compose.yml down
   ```

The tests connect to `localhost` by default. If httpbin runs on a different host, set `TEST_HOSTNAME`:

```shell
TEST_HOSTNAME=my-host sbt test
```

### Use a Different Scala Version

Put `!` after the version to use it in all modules. For example, to test with Scala 2.12:

```shell
sbt ++2.12.20! test
```

Without `!`, sbt does not change the Scala version of the `core` and `jdk` modules. `sbt +test` has the same problem.

The code does not compile with Scala 3 yet.
