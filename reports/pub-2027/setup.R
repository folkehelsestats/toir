## Path to data and standard setup
## --------------------------------------------------
defaultOpt <- options()
options(scipen = 999) # disable scientific notation
source("https://raw.githubusercontent.com/folkehelsestats/rusus/refs/heads/main/folder-path.R")
# source("https://raw.githubusercontent.com/folkehelsestats/rusus/refs/heads/main/setup.R") #packages

## Packages
## -----------------------------------------------------------------------------
## pak::pkg_install("folkehelsestats/torr")

if (!requireNamespace("torr", quietly = T)) install.packages("torr")

# tcltk - to display the CRAN windows when not active. Relevant for Emacs
# DescTools - for Winsorize function
pkgs <- c("tcltk","ggplot2", "here", "haven",
          "rlang", "stringr", "highcharter",
          "data.table", "cuci", "torr", "highdir")

invisible(lapply(pkgs, function(pkg) {
    if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
    library(pkg, character.only = TRUE)
}))

## Functions
## --------------------------------------------------
## Use torr package for the updated functions
source("https://raw.githubusercontent.com/fyrtaarn/fyr/91dbf471b6454e08bdd783d0c04329b2a562e053/R/utils.R") #is_encode() and is_delete_index()

## --------------------------------------------------
ddt <- readRDS(file.path(Rususdata, "Rusus_samlet", "rusus_2012_2025.rds"))

## Remove 2012 data for drug use questions due to error in filter from SSB
## See email from Elin https://github.com/folkehelsestats/toa/blob/main/misc/missing-etc.org
## ------------------------------
ddt <- ddt[year != 2012]

## Data 2026
## --------------------------------------------------
DT26all <- fread(file = file.path(Rususdata, "Rusus_2026", "rtu20261209.csv"))
setDT(DT26all)

## ==================================
## Data preparation
## ----------------------------------
# clean labelled attributes coz it makes troubles
DT26all[, (names(DT26all)) := lapply(.SD, \(x) { attributes(x) <- NULL; x })]

## =================================
## OBS!! Etter møte med FHI 19.jan 2026 så er det avklart at de som svarte bruk
## av Relevin skal IKKE ekskluderes likevel
## ==================================
## Relevin exclusion
## ------------------
## OBS! Relevin ie. Ans2_d == 1 is not an illegal drug, but a fake drug
## Remove ONLY those who answered yes to all drugs including Relevin
## Relevin is a non-existing drug, used to identify non-serious respondents
## -- exclude_relevin() function is only for reference now, see note above --

exclude_relevin <- function(dt) {
  data <- data.table::copy(dt)
  ans2_var <- grep("ans2_", names(data), ignore.case = TRUE, value = TRUE)
  ans2_tmp <- paste0(ans2_var, "_tmp")

  data[, (ans2_tmp) := lapply(.SD, function(x) {
    fcase(
      x == 1, 1,
      x %in% c(2, 8, 9), NA,
      default = NA
    )
  }), .SDcols = ans2_var]

  data[, ansSum := rowSums(.SD, na.rm = TRUE), .SDcols = ans2_tmp]

  data <- data[ansSum != 8]

  data[, (ans2_tmp) := NULL]
  data[, ansSum := NULL]

  return(data)
}

## ## Rusus 2012-2024 includes a fake drug "Relevin" to identify non-serious respondents.
## ddt <- exclude_relevin(ddt)

## ## Rusus 2025 includes a fake drug "Relevin" to identify non-serious respondents.
## DT26all <- exclude_relevin(DT26all)


## Create standardized weight variable like previous years
## ----------------------------------
DT26all[, nyvekt2 := vekt / mean(vekt, na.rm = TRUE)]


# ## Free text - Other types
# ## OBS!! Bør sjekke tekst fra Ans2sps
# DT26all[, ans2sps := is_encode(ans2sps)]
# DT26all[, .N, keyby = ans2sps][!grep("9999", ans2sps)]

# DT26all[grep("ketamin", ans2sps, ignore.case = TRUE), "AndreKetamin" := 1]

## Age groups
## -------------
## In 2025 the questions about drug use were asked to all ages 16-79.
## To be comparable with previous years, we only include ages 16-64.
DT26all <- torr::group_age_standard(DT26all,
                                    var = "alder",
                                    type = "rusund",
                                    new_var = "agecat")

DT26 <- DT26all[alder <= 64]

## ==================================
## Merge data 2012-2025 and 2026
## ----------------------------------
DT26[, year := 2026]
ddt[, vekt := vekt2]

commonCols <- intersect(names(ddt), names(DT26))

# clean labelled attributes coz it makes troubles
dtx <- ddt[, lapply(.SD, \(col) {
  attributes(col) <- NULL
  col
})]

## Age groups
## -------------
## only those 16-64 years old being asked about drug use 2012-2024
dtx <- dtx[alder <= 64] #Only 16-64 years old included
DD <- rbindlist(list(dtx[, ..commonCols], DT26[, ..commonCols]), use.names = TRUE) #, fill = TRUE

DD <- torr::group_age_standard(DD,
                               var = "alder",
                               type = "rusund",
                               new_var = "agecat")

## Kjonn variable
## -------------
DD[, kjonnSTR := factor(kjonn, levels = c(1, 2), labels = c("Menn", "Kvinner"))]

## ==================================
## Exclude all missing and not answered Can1 or Ans1 used to create
## denominator for Illegal rusmidler for general calculation
## ----------------------------------
DTT <- copy(DD)

## -----------------------------------------------------------------------------
## Denominator
## -----------------------------------------------------------------------------

CanVars = c("can1", "can6", "can10")
#Dette lager ltpPop_cannabis, lypPop_cannabis, lmpPop_cannabis
DTT <- torr::create_cann_pop(DTT, vars = CanVars) 

# Create LTP and LYP colums for respective stoff
DTT <- torr::create_narko_pop(DTT, types = "ltp", vars = "ans1", val = "narko") #ltpPop_narko
DTT <- torr::create_narko_pop(DTT, vars = c("ans2_a", "ans3_1"), val = "kokain") #ltpPop_kokain og lypPop_kokain
DTT <- torr::create_narko_pop(DTT, vars = c("ans2_b", "ans3_2"), val = "mdma") #ltpPop_mdma og lypPop_mdma
DTT <- torr::create_narko_pop(DTT, vars = c("ans2_c", "ans3_3"), val = "amfetaminer")
DTT <- torr::create_narko_pop(DTT, vars = c("ans2_e", "ans3_5"), val = "heroin")
DTT <- torr::create_narko_pop(DTT, vars = c("ans2_f", "ans3_6"), val = "ghb")
DTT <- torr::create_narko_pop(DTT, vars = c("ans2_g", "ans3_7"), val = "lsd")
# DTT <- torr::create_narko_pop(DTT, vars = c("ans2_x", "ans3_x"), val = "nps")
# DTT <- torr::create_narko_pop(DTT, vars = c("ans2_y", "ans3_y"), val = "sopp")
DTT <- torr::create_narko_pop(DTT, vars = c("ans2_h", "ans3_8"), val = "annet")

# ltpPop_any
# OBS!! Dette gjelder også som nevnen til lyp_any siden de som svarte lyp spørsmålene
# er basert på om det har svart ans1
DTT[ltpPop_cannabis == 1 | ltpPop_narko == 1, popltp_any := 1]
DTT <- torr::create_narko_pop(DTT, types = "ltp", vars =  "popltp_any", val = "any") #ltpPop_any


## ## Alternative---
## vars_list <- list(
##   c("ans2_a", "ans3_1"),
##   c("ans2_b", "ans3_2"),
##   c("ans2_c", "ans3_3"),
##   c("ans2_e", "ans3_5"),
##   c("ans2_f", "ans3_6"),
##   c("ans2_g", "ans3_7"),
##   c("ans2_h", "ans3_8")
## )
## vals <- c("kokain", "mdma", "amfetaminer", "heroin", "ghb", "lsd", "annet")

## for (i in seq_along(vals)) {
##   DD <- torr::create_narko_pop(DD, vars = vars_list[[i]], val = vals[i])
## }

## -----------------------------------------------------------------------------
## Nominator
## -----------------------------------------------------------------------------

## Cannabis
## -----------------------------------------------------------------------------
DTT <- is_case(DTT, "can1", "ltp_cannabis")
DTT <- is_case(DTT, "can6", "lyp_cannabis")
DTT <- is_case(DTT, "can10", "lmp_cannabis")

## Illegal drugs variables
## ----------------------------------
## LTP
## -----------------------------------------------------------------------------
DTT <- is_case(DTT, "ans1", "ltp_narko") #Norkotiske stoffer
DTT <- is_case(DTT, "ans2_a", "ltp_cocaine") #Cocaine-type drugs
DTT <- is_case(DTT, "ans2_b", "ltp_mdma") #Ecstasy
DTT <- is_case(DTT, "ans2_c", "ltp_amphetamines") #Amphetamine-type stimulants
DTT <- is_case(DTT, "ans2_e", "ltp_heroin") #Heroin
DTT <- is_case(DTT, "ans2_f", "ltp_ghb") #Other sedatives and tranquillizers
# DTT <- is_case(DTT, "ans2_x", "ltp_nps") #Any new psychoactive substances (NPS)
DTT <- is_case(DTT, "ans2_g", "ltp_lsd") #LSD
DTT <- is_case(DTT, "ans2_h", "ltp_other") #Andre rusmidler noen gang

## LYP
## -----------------------------------------------------------------------------
DTT <- is_case(DTT, "ans3_1", "lyp_cocaine")
DTT <- is_case(DTT, "ans3_2", "lyp_mdma")
DTT <- is_case(DTT, "ans3_3", "lyp_amphetamines")
DTT <- is_case(DTT, "ans3_5", "lyp_heroin")
DTT <- is_case(DTT, "ans3_6", "lyp_ghb")
DTT <- is_case(DTT, "ans3_7", "lyp_lsd")
DTT <- is_case(DTT, "ans3_8", "lyp_other")
# DTT <- is_case(DTT, "ans3_x", "lyp_nps")
# DTT <- is_case(DTT, "ans3_y", "lyp_sopp")
# DTT <- is_case(DTT, "dop3_1", "lyp_steroid")
# DTT <- is_case(DTT, "drukket1", "lyp_alcohol")

## Any drugs last year exclude sopp
anylypIR <-
c("lyp_cannabis", "lyp_cocaine", "lyp_mdma", "lyp_amphetamines",
"lyp_heroin", "lyp_ghb", "lyp_lsd", "lyp_other")

DTT[, lyp_any := as.numeric(rowSums(.SD == 1, na.rm = TRUE) > 0), .SDcols = anylypIR]

# dim(DTT)
# DTT[, .N, keyby = year]



## ## List of population
## ## -----------------------
## stiVar <- c("ltpPop_cannabis", "lypPop_cannabis","lmpPop_cannabis")

## stiVar <- c("ltpPop_kokain", "lypPop_kokain", "ltpPop_annet", "lypPop_annet",
##             "ltpPop_mdma", "lypPop_mdma", "ltpPop_amfetaminer", "lypPop_amfetaminer")
## # Assuming DTT is a data.table

## res_tidy <- DTT[,
##   melt(.SD, measure.vars = stiVar,
##        variable.name = "variable", value.name = "value")
## ][, .N, keyby = .(year, variable, value)]

## stiDT <- res_tidy[value == 1]
## stiWide <- dcast(stiDT, year ~ variable, value.var = "N")

## fwrite(stiDT, "cannabis-long.csv")
## fwrite(stiWide, "cannabis-wide.csv")

## rio::export(stiWide, "narko.xlsx")
