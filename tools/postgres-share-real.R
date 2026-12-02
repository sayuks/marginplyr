#!/usr/bin/env Rscript

# Public acceptance for #1887 against the server selected by PG environment
# variables. Install the working tree first, then run from its root.
library(marginplyr)
source("tests/testthat/helper-share-float4.R")
con <- DBI::dbConnect(RPostgres::Postgres())
tryCatch(
  expect_float4_share_exact(con, "real"),
  finally = DBI::dbDisconnect(con)
)
cat("PostgreSQL shares over a real summary divide at one precision: passed\n")
