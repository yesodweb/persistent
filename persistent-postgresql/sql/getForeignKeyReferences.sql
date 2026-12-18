-- Match the two parameter arrays of schema names and table names by
-- position. A NULL schema uses current_schema() for the lookup and remains
-- NULL in the result so the caller can match the original entity definition.
SELECT
    fk.conname::text AS fkey_name,
    requested.input_schema AS source_schema,
    requested.input_table AS source_table,
    foreign_namespace.nspname::text AS referenced_schema,
    foreign_table.relname::text AS referenced_table,
    src_column.attname::text AS source_column,
    foreign_column.attname::text AS referenced_column,
    fk.confupdtype,
    fk.confdeltype
FROM
    unnest(?::text[], ?::text[]) AS requested(input_schema, input_table)
    INNER JOIN pg_namespace src_namespace
        ON src_namespace.nspname = coalesce(requested.input_schema, current_schema()::text)
    INNER JOIN pg_class src_table
        ON src_table.relnamespace = src_namespace.oid
        AND src_table.relname = requested.input_table
    INNER JOIN pg_constraint fk
        ON fk.conrelid = src_table.oid
    INNER JOIN pg_class foreign_table
        ON foreign_table.oid = fk.confrelid
    INNER JOIN pg_namespace foreign_namespace
        ON foreign_namespace.oid = foreign_table.relnamespace
    INNER JOIN pg_attribute src_column
        ON src_column.attrelid = fk.conrelid
        AND src_column.attnum = fk.conkey[1]
    INNER JOIN pg_attribute foreign_column
        ON foreign_column.attrelid = fk.confrelid
        AND foreign_column.attnum = fk.confkey[1]
WHERE
    fk.contype = 'f'
    -- Check the constraint itself, since a table can be requested both
    -- with and without its schema. Only single-column keys are supported.
    AND array_length(fk.conkey, 1) = 1
    AND array_length(fk.confkey, 1) = 1;
