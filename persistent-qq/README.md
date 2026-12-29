# persistent-qq

Use `sqlQQ`, `queryQQ`, `queryResQQ`, `executeQQ` and `executeCountQQ` to
write SQL with Haskell splices.

## Binding values

```haskell
let name = "O'Neil?" :: Text
rows <- [sqlQQ| SELECT id FROM person WHERE name = #{name} |]
```

Leave the quotes off `#{name}`. The backend receives the full name as one
value, including the apostrophe and question mark. Use `%{names}` for a
nonempty list and `*{rows}` for a nonempty batch of equal-width rows.
Only the number of values and the row widths determine the placeholders.

Handwritten `?` never consumes a value splice. PostgreSQL operators such as
`?`, `?|` and `?&` work directly. On MySQL and SQLite, a standalone `?`
returns the text `?`. In `sqlQQ`, `??` still selects entity columns.

Value splices inside quoted SQL or ordinary comments raise
`PersistInvalidField`. To write the characters `#{name}` in a string, use
`[sqlQQ| SELECT '\#{name}' |]`.

## Trusted SQL literals

Use ordinary types such as `Text` for user input. A custom `PersistField`
or `ToRow` instance can return a `PersistLiteral_` that asks the backend to
interpret its bytes as SQL. Reserve `Unescaped` and the legacy `DbSpecific`
tags for trusted, application-controlled SQL.

| Literal tag | SQLite | PostgreSQL | MySQL |
| --- | --- | --- | --- |
| `Unescaped` | Text | SQL | SQL |
| `DbSpecific` | Text | Escaped value | SQL |
