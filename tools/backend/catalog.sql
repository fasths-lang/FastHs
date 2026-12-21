-- psql -XqAt -v schema=public -v table=sample -f tools/backend/catalog.sql
BEGIN READ ONLY;
SELECT json_build_object('version', 1, 'schema', ns.nspname, 'table', r.relname,
       'columns', json_agg(json_build_object(
         'name', a.attname, 'type', format_type(a.atttypid, a.atttypmod),
         'nullable', NOT a.attnotnull,
         'enum', (SELECT json_agg(e.enumlabel ORDER BY e.enumsortorder)
                  FROM pg_enum e WHERE e.enumtypid = a.atttypid)
       ) ORDER BY a.attnum))
FROM pg_class r
JOIN pg_namespace ns ON ns.oid = r.relnamespace
JOIN pg_attribute a ON a.attrelid = r.oid AND a.attnum > 0 AND NOT a.attisdropped
WHERE ns.nspname = :'schema' AND r.relname = :'table' AND r.relkind IN ('r','p')
GROUP BY ns.nspname, r.relname;
COMMIT;
