# `persistent-postgresql`

[![Build Status](https://travis-ci.org/yesodweb/persistent-postgresql.svg?branch=master)](https://travis-ci.org/yesodweb/persistent-postgresql) [![Hackage](https://img.shields.io/hackage/v/persistent-postgresql.svg)] ![Hackage-Deps](https://img.shields.io/hackage-deps/v/persistent-postgresql.svg)

A backend for the `persistent` database library for the PostgreSQL database server.

## Development

The local tests connect to the database `test` on `localhost:5432` as `postgres`.
They use both the default schema and a second schema called `foo`.
Run these commands against a local PostgreSQL instance reserved for tests.

```sh
createdb -h localhost -U postgres test
psql -h localhost -U postgres -d test -c 'CREATE SCHEMA foo'
```

The tests use libpq's default authentication settings. If the server requires
a password, configure it in `~/.pgpass`.
