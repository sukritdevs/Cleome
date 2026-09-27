
# Every table the app can export, in one registry.
#
# Each spec has: label, group, description, needs (shown when the table is not
# available yet), available(rv) and build(rv) -> data.frame or NULL. The Report
# page, the "download everything" ZIP and the replication bundle all read this
# list, so a table added here appears everywhere. Formats: CSV, Excel, LaTeX.

.et_num <- function(df, digits = 4) round_numeric_cols(df, digits)
