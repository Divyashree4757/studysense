# =====================================================================
# scripts/seed_database.R
# Deletes the local SQLite database and creates a fresh one with the
# demo accounts and synthetic sample data. Use this to reset the demo.
#   source("scripts/seed_database.R")
# (The app also does this automatically the first time it starts.)
# =====================================================================

source("config/app_config.R")
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f)

db_file <- APP_CONFIG$sqlite_path
unlink(paste0(db_file, c("", "-wal", "-shm")))
con <- db_connect()
bootstrap_database(con)
print(get_table_counts(con))
DBI::dbDisconnect(con)
message("Fresh database created at ", db_file)
