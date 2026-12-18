# `persistent-mysql`

[![Build Status](https://travis-ci.org/yesodweb/persistent-mysql.svg?branch=master)](https://travis-ci.org/yesodweb/persistent-mysql) [![Hackage](https://img.shields.io/hackage/v/persistent-mysql.svg)] ![Hackage-Deps](https://img.shields.io/hackage-deps/v/persistent-mysql.svg)

A backend for the `persistent` database library for the MySQL database server.

## Development

The local tests connect to MySQL on `127.0.0.1:3306` as `test` with password `test`.
Run the following SQL as an administrator on a local instance reserved for tests.
The tests use both the default database `test` and a second database called `foo`.

```sql
CREATE DATABASE test;
CREATE DATABASE foo;
CREATE USER 'test'@'127.0.0.1' IDENTIFIED BY 'test';
GRANT ALL ON test.* TO 'test'@'127.0.0.1';
GRANT ALL ON foo.* TO 'test'@'127.0.0.1';
```
