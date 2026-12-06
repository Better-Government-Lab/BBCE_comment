# usda_common.R with two more vehicle rules, Texas and Nebraska as in Table VIII.8 of the model's working paper. Used with
# inputs/state_vehicle_rules_viii8.csv for the state-level check in the comment's Limitations (correlation 0.81); see
# state_estimates_check.R. Not run on its own.
# State names by two-digit FIPS code
fips <- c("01"="Alabama","02"="Alaska","04"="Arizona","05"="Arkansas","06"="California","08"="Colorado","09"="Connecticut","10"="Delaware","11"="District of Columbia","12"="Florida","13"="Georgia","15"="Hawaii","16"="Idaho","17"="Illinois","18"="Indiana","19"="Iowa","20"="Kansas","21"="Kentucky","22"="Louisiana","23"="Maine","24"="Maryland","25"="Massachusetts","26"="Michigan","27"="Minnesota","28"="Mississippi","29"="Missouri","30"="Montana","31"="Nebraska","32"="Nevada","33"="New Hampshire","34"="New Jersey","35"="New Mexico","36"="New York","37"="North Carolina","38"="North Dakota","39"="Ohio","40"="Oklahoma","41"="Oregon","42"="Pennsylvania","44"="Rhode Island","45"="South Carolina","46"="South Dakota","47"="Tennessee","48"="Texas","49"="Utah","50"="Vermont","51"="Virginia","53"="Washington","54"="West Virginia","55"="Wisconsin","56"="Wyoming")
NONBBCE <- c(2, 5, 20, 28, 29, 46, 47, 49, 56); STTEST <- c(48, 16, 18, 31)     # FY2024 BBCE status: no BBCE; BBCE with its own asset limit
# Federal resource limits by fiscal year: base, and with an elderly or disabled member
LIM <- list("2023" = c(2750, 4250), "2024" = c(2750, 4250), "2025" = c(3000, 4500))
# Poverty guidelines by year: 48 states (base, per added person), Alaska, Hawaii
FPL <- list("2023" = c(13590, 4720, 16990, 5900, 15630, 5430), "2024" = c(14580, 5140, 18210, 6430, 16770, 5910), "2025" = c(15060, 5380, 18810, 6730, 17310, 6190))
# SIPP asset variables: bank accounts, stocks and funds, bonds, other investments, annuities, real estate equity
A <- c("TVAL_BANK", "TVAL_STMF", "TVAL_BOND", "TOINVVAL", "TANNVAL", "TEQ_RE")
# Federal vehicle rule: fair market value above this amount counts as a resource
VEH_FMV_EXCL <- 4650
# Countable vehicle value under a state rule (val: market values; rank: vehicles by value; n_excl: vehicles excluded)
state_veh <- function(rule, val, debt, rank, n_excl, n_emp) {
  switch(rule,
    all_excluded = 0,
    excess_each  = sum(pmax(0, val - VEH_FMV_EXCL)),
    one_hh = , per_adult = , per_driver = ,
    per_parent   = sum(pmax(0, val - VEH_FMV_EXCL)[rank > n_excl]),
    ar_emp       = max(0, sum(val[rank > n_excl]) - VEH_FMV_EXCL * n_emp),
    or_equity    = max(0, sum(pmax(0, val - debt)) - 10000),
    tx           = sum(pmax(0, val - fifelse(rank == 1, 22500, 8700))),
    tx19         = sum(pmax(0, val - fifelse(rank == 1, 15000, VEH_FMV_EXCL))),     # working paper Table VIII.8: exempt $15,000 FMV from one vehicle
    ne19         = sum(pmax(0, val - fifelse(rank == 1, 12000, VEH_FMV_EXCL))),     # exempt $12,000 FMV from one vehicle
    stop("Unknown vehicle rule: ", rule))
}
# Countable vehicle value for each unit: vehicles owned by unit members and not used to produce income, under the state rule
count_veh <- function(g, memb) {
  v <- rbindlist(lapply(1:3, function(i) g[, .(id, i = i, val = as.numeric(get(sprintf("TVEH%dVAL", i))), debt = as.numeric(get(sprintf("TVEH%dDEBTVAL", i))),
                                               inc = get(sprintf("EVEH%dUSE", i)) %in% 1,
                                               o1 = as.integer(get(sprintf("EVEH%dOWNER1", i))), o2 = as.integer(get(sprintf("EVEH%dOWNER2", i))), o3 = as.integer(get(sprintf("EVEH%dOWNER3", i))))]))
  if (is.null(memb)) v[, owned := TRUE] else {
    ow <- melt(v[, .(id, i, o1, o2, o3)], id.vars = c("id", "i"), value.name = "pnum")[!is.na(pnum)]
    ow <- unique(merge(ow, memb, by = c("id", "pnum"))[, .(id, i)])[, owned := TRUE]
    v <- merge(v, ow, by = c("id", "i"), all.x = TRUE); v[is.na(owned), owned := FALSE]
  }
  owns_any <- v[owned == TRUE & !is.na(val) & val > 0, unique(id)]
  rest <- g[fcoalesce(as.numeric(TVEH_NUM), 0) > 3 & id %chin% owns_any, .(id, i = 4L,
            val = pmax(0, as.numeric(THVAL_VEH) - rowSums(cbind(as.numeric(TVEH1VAL), as.numeric(TVEH2VAL), as.numeric(TVEH3VAL)), na.rm = TRUE)), debt = 0, inc = FALSE, owned = TRUE)]
  v <- rbind(v[, .(id, i, val, debt, inc, owned)], rest)[owned == TRUE & inc == FALSE & !is.na(val) & val > 0]
  v[, debt := fcoalesce(debt, 0)]; setorder(v, id, -val); v[, rank := seq_len(.N), by = id]
  v <- merge(v, g[, .(id, veh_rule, adult_cap, n_adult, n_16plus, has_child, n_emp_stu)], by = "id")
  v[, n_excl := fcase(veh_rule %in% c("one_hh", "ar_emp"), 1, veh_rule == "per_adult", pmin(n_adult, adult_cap), veh_rule == "per_driver", as.numeric(n_16plus),
                      veh_rule == "per_parent", fifelse(has_child, pmin(n_adult, 2), 0), default = 0)]
  v[, .(veh_c = state_veh(veh_rule[1], val, debt, rank, n_excl[1], n_emp_stu[1])), by = id]
}
# The SIPP vehicle variables count_veh reads
VV <- c("THVAL_VEH", "TVEH_NUM", sprintf("TVEH%dVAL", 1:3), sprintf("TVEH%dDEBTVAL", 1:3), sprintf("EVEH%dUSE", 1:3), sprintf("EVEH%dOWNER%d", rep(1:3, each = 3), rep(1:3, 3)))
