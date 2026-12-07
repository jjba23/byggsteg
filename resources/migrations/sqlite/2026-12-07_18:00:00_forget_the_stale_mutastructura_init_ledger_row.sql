-- The ledger entry that names a file nothing ships any more.
--
-- mutastructura 0.8 recorded its own init script -- `mutastructura-init.sql' --
-- in the ledger of every database it made.  0.9 applies that schema itself and
-- ships no such file, so the row is a migration whose file has gone: `maak
-- migrate' applied, and `maak migrate-check' -- mutastructura's `validate' --
-- reports it as needing attention, which is a check that can never pass on a
-- deployment that was made by an older release.
--
-- What the row records is a file, not a state: the ledger table it made is
-- there, and the migrations beside it are the ones the source in front of the
-- database names.  Forgetting the row is what leaves the ledger agreeing with
-- the files, and it is done here, once, inside the transaction every migration
-- runs in -- rather than by an operator with a sqlite3 shell, who would have to
-- know which row to remove and remember the checksum it was written with.
--
-- A database made by `maak init-db' after this file was added never had the row,
-- so the statement does nothing there.

DELETE FROM "migrations_history" WHERE "name" = 'mutastructura-init.sql';
