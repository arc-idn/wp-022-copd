# NCD-I-02: copy the raw hospital (FKRTL) diagnosis fields of the COPD patients, for the comorbidity tables.
# Run only to refresh or to create data/comorbid_fkrtl_claims.rds. SELECT only, one read-only snapshot.
# No cleaning, flags, counts or aggregation in SQL: the comorbidity logic is in R/02_comorbid.R.
# Credentials: libpq reads PGPASSWORD or ~/.pgpass; nothing is stored here. Optional: BPJS_DB_HOST, BPJS_DB_PORT,
# BPJS_DB_NAME, BPJS_DB_USER. Run from the project folder: Rscript analysis/R/00_extract_comorbid.R
required <- c("DBI", "RPostgres")
missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Install first: install.packages(c(", paste(dQuote(missing, FALSE), collapse = ", "), "))")
DATA <- if (dir.exists("analysis")) "analysis/data" else "data"
dir.create(DATA, recursive = TRUE, showWarnings = FALSE)
con <- DBI::dbConnect(RPostgres::Postgres(),
  dbname = Sys.getenv("BPJS_DB_NAME"),
  host = Sys.getenv("BPJS_DB_HOST", Sys.getenv("BPJS_DB_HOST")),
  port = as.integer(Sys.getenv("BPJS_DB_PORT")),
  user = Sys.getenv("BPJS_DB_USER", Sys.getenv("PGUSER", Sys.info()[["user"]]))
)
DBI::dbExecute(con, "BEGIN TRANSACTION ISOLATION LEVEL REPEATABLE READ READ ONLY")
q <- function(sql) DBI::dbGetQuery(con, sql)
# The COPD case definition of the published engine (engine_copd.R, COPD_DX_BOOL): J40-J44 in FKL15A, FKL16, FKL17A,
# FKL18 or SDX of any FKRTL claim 2015-2024 (SDX: not preceded by a letter). It selects the PEOPLE; all their FKRTL claims are kept.
case_def <- "(upper(\"FKL15A\") ~ '^J4[0-4]' OR upper(\"FKL16\") ~ '^J4[0-4]' OR upper(\"FKL17A\") ~ '^J4[0-4]' OR upper(\"FKL18\") ~ '^J4[0-4]' OR upper(\"SDX\") ~ '(^|[^A-Z])J4[0-4]')"
cohort <- paste0(
  "(\"PSTV01\"::bigint)::text IN (SELECT (\"PSTV01\"::bigint)::text FROM reguler.fkrtl WHERE year BETWEEN 2015 AND 2024 AND ",
  case_def, ")"
)
where <- paste0("year BETWEEN 2015 AND 2024 AND ", cohort)
x <- q(paste0(
  "SELECT (\"PSTV01\"::bigint)::text AS \"PSTV01\", year, \"FKL15A\", \"FKL16\", \"FKL17A\", \"FKL18\", \"SDX\" FROM reguler.fkrtl WHERE ",
  where
))
n_sql <- q(paste0("SELECT count(*)::int AS n FROM reguler.fkrtl WHERE ", where))$n
if (nrow(x) != n_sql) stop("Row count mismatch: ", nrow(x), " read, ", n_sql, " in the source.")
saveRDS(x, file.path(DATA, "comorbid_fkrtl_claims.rds"))
DBI::dbExecute(con, "COMMIT")
DBI::dbDisconnect(con)
message("comorbid_fkrtl_claims.rds: ", nrow(x), " claim rows, ", length(unique(x$PSTV01)), " patients (expected 55,472 patients)")
f <- file.path(DATA, "comorbid_fkrtl_claims.rds")
write.csv(data.frame(
  file = "comorbid_fkrtl_claims.rds", rows = nrow(x), source_rows = n_sql, patients = length(unique(x$PSTV01)),
  md5 = unname(tools::md5sum(f)), bytes = file.size(f), extracted = format(Sys.time())
), file.path(DATA, "comorbid_extract_manifest.csv"), row.names = FALSE)
