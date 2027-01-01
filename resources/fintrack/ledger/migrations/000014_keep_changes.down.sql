DROP TRIGGER keep_created ON transactions;
DROP TRIGGER keep_changed ON transactions;
DROP TRIGGER keep_removed ON transactions;
DROP FUNCTION keep_entry_changes();
DROP TABLE entry_changes;
DROP TABLE entry_journals;
