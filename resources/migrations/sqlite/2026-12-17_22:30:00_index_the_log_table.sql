-- byggsteg - the CI/CD orchestrator written in Guile Scheme

-- SPDX-License-Identifier: MIT
-- Copyright © Josep Bigorra known as "jjba23" <jjbigorra@gmail.com>
-- Copyright © Mu Lei known as "NalaGinrut" <NalaGinrut@gmail.com>

-- The log table is read by the moment its row was written and by the run it
-- belongs to, and neither was indexed.
--
-- A page of runs is the newest logs -- `ORDER BY created_at DESC LIMIT 24' --
-- so without an index on `created_at' SQLite read every row of the table and
-- sorted it in a temporary B-tree to hand back twenty-four.  Every row carries
-- the output of its run, so that scan is the whole of a deployment's logs: on a
-- table of 3374 rows and 540 MB the request was 11.6 to 13.4 seconds, and the
-- page's own poll, which asks for the same page again every twelve seconds,
-- paid it again.  With this index the same query is 17 ms.
--
-- The logs of the runs a page names are read with `WHERE job_id IN (...)', and
-- the removal of a run looks its logs up the same way: unindexed, each of those
-- was a second walk of the table.
--
-- Nothing is written into the columns, so the indexes are made over the rows
-- that are there and a database that has them is unaffected by running this
-- again: `IF NOT EXISTS' is what a deployment with the index already made
-- applies as a no-op.

CREATE INDEX IF NOT EXISTS "log_created_at_index" ON "log" ("created_at");
CREATE INDEX IF NOT EXISTS "log_job_id_index" ON "log" ("job_id");
