## All type of illegal drugs
## -------------------------

vars01 <- c("cannabis", "cocaine", "mdma", "amphetamines", "heroin", "ghb", "lsd", "other")

vars_no <- c(
  "Cannabis",
  "Kokain",
  "Ecstasy/MDMA",
  "Amfetaminer",
  "Heroin",
  "GHB",
  "LSD",
  "Annet"
)


outcome_var <- paste0("ltp_", vars01)

out <- vector("list", length(outcome_var))

for (i in seq_along(outcome_var)){
  out[[i]] <- 
    calc_prevalence(data = DTT[year == 2026],
                    denominator = "ltpPop_any",
                    year_var = "year",
                    outcome_var = outcome_var[i],
                    weight_var = "nyvekt2",
                    trend = FALSE)$estimates

  out[[i]][, substance := vars_no[i]]
}

anyDT <- rbindlist(out, use.names = TRUE, fill = TRUE)


## fig
## ---

spec <- hd_spec(anyDT, x = "substance", y = "prevalence")
opts <- hd_opts("Figur 1: Bruk av illegale rusmidler, 2026")
hd_make(spec, type = "column", opts, mode = "static")
