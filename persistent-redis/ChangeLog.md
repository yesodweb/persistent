## 2.13.0.3

* [#1621](https://github.com/yesodweb/persistent/pull/1621)
    * Correct the spelling of the internal Redis value parser.
* Bound `hedis` to versions before 0.16, which changed the connection API.

### 2.13.0.2

* [#1536](https://github.com/yesodweb/persistent/pull/1536)
    * Support GHC 9.10

## 2.13.0.1

* [#1367](https://github.com/yesodweb/persistent/pull/1367),
  [#1366](https://github.com/yesodweb/persistent/pull/1367),
  [#1338](https://github.com/yesodweb/persistent/pull/1338),
  [#1335](https://github.com/yesodweb/persistent/pull/1335)
    * Support GHC 9.2

## 2.13.0.0

* [#1123](https://github.com/yesodweb/persistent/pull/1223):
    * Changed the error message from trying to serialize a `PersistDbSpecific` value into `PersistLiteral_`.

## 2.12.0.0

* Decomposed `HaskellName` into `ConstraintNameHS`, `EntityNameHS`, `FieldNameHS`. Decomposed `DBName` into `ConstraintNameDB`, `EntityNameDB`, `FieldNameDB` respectively. [#1174](https://github.com/yesodweb/persistent/pull/1174)

# 2.5.2.5

* Remove unnecessary deriving of Typeable [#1114](https://github.com/yesodweb/persistent/pull/1114)

# 2.5.2.4

* Compatibility with latest persistent-template for test suite [#1002](https://github.com/yesodweb/persistent/pull/1002/files)

# 2.5.2.3

* Added support for GHC 8.8 [#977](https://github.com/yesodweb/persistent/pull/977)

# 2.5.2.2

* Remove upper bounds in time

# 2.5.2.1

* Relax time constraint

# 0.3.3

* support http-api-data for url serialization
