ATTACH "foo" AS test;
attach database ':memory:' aS "archive copy";
ATTACH ':memory:' AS [temporary_schema];
SELECT attach AS not_a_schema FROM unrelated_table;
ATTACH 'missing-alias.sqlite';
ATTACH ':memory:' AS upper('computed');
ATTACH 'one.db' AS first_db
GO
ATTACH DATABASE 'two.db' AS second_db
/
ATTACH 'three.db' AS third_db;
CREATE SCHEMA following_schema;
ATTACH 'last.sqlite' AS last_schema
