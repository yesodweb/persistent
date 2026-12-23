# Changelog for persistent-qq

## 2.12.0.8 (unreleased)
* [#1656](https://github.com/yesodweb/persistent/pull/1656)
  * Handwritten question marks no longer consume values bound by `#{...}`,
    `%{...}` or `*{...}`. Use PostgreSQL operators such as `doc ? #{key}`,
    `?|` and `?&` directly. On SQLite and MySQL a standalone `?` gives the
    literal string `'?'`. On SQLite, `?1` also gives the literal string
    `'?1'`. Repeat a splice to bind its value twice. In `sqlQQ`, `??` still
    selects entity columns.
  * Render `queryResQQ` each time the result is acquired so changes to
    the connection's quoting rules take effect before binding parameters.
  * Derive the placeholders and parameter order from the same splices.
    A value splice inside quoted SQL or an ordinary comment, or a batch
    with inconsistent row widths, now raises `PersistInvalidField` before
    preparing the statement. Explicit `Unescaped` and legacy `DbSpecific`
    literals retain their backend-specific behavior and require trusted SQL.

## 2.12.0.7
* [#1601](https://github.com/yesodweb/persistent/pull/1601)
  * Adjust a test to avoid deprecated entity definition syntax

## 2.12.0.6

* Fix test compilation by importing `Control.Monad` explicitly [#1487](https://github.com/yesodweb/persistent/pull/1487)

## 2.12.0.5

* Fix a bug where comments would break the quasiquoter. [#1436](https://github.com/yesodweb/persistent/pull/1436)

## 2.12.0.4

* Improve compile-time performance of generated code, especially when building with -O2.
  Previously, the test suite took 1:16 to build with -O2, and after this patch,
  it only takes 5s. [#1434](https://github.com/yesodweb/persistent/pull/1434)

## 2.12.0.3

* Require `persistent-2.14` in tests

## 2.12.0.2

* Support aeson-2 in the test suite [#1351](https://github.com/yesodweb/persistent/pull/1351/)

## 2.12.0.1

* Support GHC 9. [#1265](https://github.com/yesodweb/persistent/pull/1265)
* Clarify lower bounds on `persistent` for the test suite. [#1274](https://github.com/yesodweb/persistent/pull/1274)

## 2.12.0.0

* Decomposed `HaskellName` into `ConstraintNameHS`, `EntityNameHS`, `FieldNameHS`. Decomposed `DBName` into `ConstraintNameDB`, `EntityNameDB`, `FieldNameDB` respectively. [#1174](https://github.com/yesodweb/persistent/pull/1174)

## 2.9.2.1

* Support `persistent-2.11` in the test suite [#1170](https://github.com/yesodweb/persistent/pull/1170)

## 2.9.2

* Add interpolation support for multirow VALUES syntax (`*{rows}`) [#1111](https://github.com/yesodweb/persistent/pull/1111)

## 2.9.1.1

* Compatibility with latest persistent-template for test suite [#1002](https://github.com/yesodweb/persistent/pull/1002/files)

## 2.9.1

* Added support for list of values in `sqlQQ`. [#819](https://github.com/yesodweb/persistent/pull/819)

## 2.9.0

* Initial release, code separated from `persistent`
