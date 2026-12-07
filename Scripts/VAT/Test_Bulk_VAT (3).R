# Standalone synthetic regression test. No application startup or model files are changed.
# Run: Sys.setenv(VAT_TEST_MODULE = file.choose(), VAT_TEST_ENGINE = file.choose())
# Then source(file.choose()) and select this file.
(function() {
  if (!requireNamespace("dplyr", quietly = TRUE)) stop("Install dplyr first.")
  module <- Sys.getenv("VAT_TEST_MODULE")
  engine <- Sys.getenv("VAT_TEST_ENGINE")
  if (!nzchar(module)) module <- file.choose()
  if (!nzchar(engine)) engine <- file.choose()
  env <- new.env(parent = globalenv())
  sys.source(engine, envir = env)
  functions <- c("ch", "same_val", "vat_override_index", "vat_schedule_target", "vat_schedule_key",
    "vat_validate_schedule", "apply_vat_overrides", "resolve_changes", "vat_scenario_apply_schedule",
    "vat_effective_scenario_tabs", "empty_changes", "vat_bulk_rules", "vat_bulk_item_keys", "vat_bulk_plan",
    "vat_editor_reference")
  for (expr in parse(module)) {
    if (is.call(expr) && identical(expr[[1]], as.name("<-")) && is.symbol(expr[[2]]) &&
        as.character(expr[[2]]) %in% functions) eval(expr, env)
  }
  stopifnot(all(vapply(functions, exists, logical(1), envir = env, inherits = FALSE)))
  evalq({
    min_year <- 2025L; max_year <- 2029L; years <- min_year:max_year
    vat_schedule_fields <- c("vat_rate_reform", "reform_threshold", "vat_rate_reform_above_threshold")
    vat_expected_timing <- function(start, year) {
      sy <- as.integer(format(start, "%Y")); sm <- as.integer(format(start, "%m"))
      ifelse(sy > year, 0, ifelse(sy < year, 1, (12 - sm) / 12))
    }
    # Include repeated codes with different types, non-editor rows, aliases,
    # an unsupported utility, a threshold band and a flat utility pair.
    base <- data.frame(classification = "COICOP",
      coicop = c("11131", "11132", "11132", "11222", "181999", "45101", "1", "7", "8", "11134"),
      type = c("food_diary", "food_diary", "non_food_diary", "food_diary", "non_food_diary",
               "non_food_diary", "utilities", "utilities", "utilities", "food_diary"),
      label = paste("Item", 1:10), vat_rate = c(.08,.2,.08,.1,.2,.08,.08,.2,.2,0),
      vat_rate_reform = c(.08,.2,.08,.1,.2,.08,.08,.2,.2,0),
      reform_threshold = c(rep(NA_real_,6),100,NA,NA,NA),
      vat_rate_reform_above_threshold = c(rep(NA_real_,6),.2,.2,NA,NA),
      reform_in_scope = "No", reform_group = NA_character_, reform_start_date = as.Date(NA_character_),
      reform_effective_year = NA_integer_, timing_factor = 0, reform_scope_change = "UNCHANGED",
      stringsAsFactors = FALSE)
    baseline_tabs <- setNames(lapply(years, function(y) base), as.character(years))
    vat_ref <- data.frame(type = base$type[-5], code_chr = base$coicop[-5],
      row_key = c("11131", "food_diary::11132", "non_food_diary::11132", "11222", "45101", "1", "7", "8", "11134"))
    tabs <- baseline_tabs
    empty <- empty_changes()
    rules <- vat_bulk_rules(TRUE,8,20,TRUE,20,22)
    plan <- vat_bulk_plan(tabs, baseline_tabs, empty, 2027L, rules)
    out <- vat_effective_scenario_tabs(tabs, baseline_tabs, plan$candidate, years)
    equal <- function(x,y) stopifnot(isTRUE(all.equal(x,y, check.attributes = FALSE)))
    stopifnot(plan$rows == 4L, nrow(plan$new) == 4L, any(startsWith(plan$new$Item,"@policy:")))
    equal(out[["2027"]]$vat_rate_reform,c(.2,.22,.2,.1,.22,.08,.08,.2,.2,0))
    equal(out[["2029"]]$vat_rate_reform,out[["2027"]]$vat_rate_reform)
    stopifnot(identical(out[["2025"]],base), identical(out[["2026"]],base), identical(tabs,baseline_tabs))
    equal(out[["2027"]]$timing_factor[c(1,2,3,5)],rep(11/12,4))
    equal(out[["2028"]]$timing_factor[c(1,2,3,5)],rep(1,4))
    message("PASS: simultaneous matching, distinct types, raw fallback, timing and baseline protection")
    special <- vat_bulk_plan(tabs, baseline_tabs, empty, 2027L, rules, TRUE)
    ext <- vat_effective_scenario_tabs(tabs, baseline_tabs, special$candidate, years)[["2027"]]
    equal(ext$vat_rate_reform,c(.2,.22,.2,.1,.22,.2,.2,.22,.2,0))
    equal(ext$vat_rate_reform_above_threshold[c(7,8)],c(.22,.22))
    equal(ext$reform_threshold,base$reform_threshold)
    stopifnot(special$rows == 7L, nrow(special$new) == 9L)
    message("PASS: utility opt-in, paired flat rates, threshold preservation and unsupported utility exclusion")
    row <- function(y,item,from,to) data.frame(Effective_From=y,Item=item,Field="vat_rate_reform",
      Baseline_Value=as.character(from),Reform_Value=as.character(to),Description="Manual",stringsAsFactors=FALSE)
    old <- rbind(row(2027L,"11222",.1,.08),row(2028L,"11131",.08,.15))
    mixed <- vat_bulk_plan(tabs,baseline_tabs,old,2027L,rules)
    stopifnot(mixed$replaced == 1L, nrow(mixed$future)==1L, !anyDuplicated(vat_schedule_key(mixed$candidate)))
    m <- vat_effective_scenario_tabs(tabs,baseline_tabs,mixed$candidate,years)
    equal(m[["2027"]]$vat_rate_reform[c(1,4)],c(.2,.2))
    equal(m[["2028"]]$vat_rate_reform[c(1,4)],c(.15,.2))
    message("PASS: existing manual rate matching, replacement, future override retention")
    # Compatible imported reform in the start year: current 8% instead of baseline 10%.
    imported <- vat_effective_scenario_tabs(tabs,baseline_tabs,row(2027L,"11222",.1,.08),years)
    ip <- vat_bulk_plan(imported,baseline_tabs,empty,2027L,rules)
    stopifnot(ip$imported == 1L, ip$rows==5L)
    equal(vat_effective_scenario_tabs(imported,baseline_tabs,ip$candidate,years)[["2027"]]$vat_rate_reform[4],.2)
    # Future imported reform on a matching item: existing timing guard rejects
    # incompatible same-row dates instead of partially applying a bulk change.
    later <- vat_effective_scenario_tabs(tabs,baseline_tabs,row(2028L,"11131",.08,.15),years)
    stopifnot(inherits(try(vat_bulk_plan(later,baseline_tabs,empty,2027L,rules),silent=TRUE),"try-error"))
    stopifnot(inherits(try(vat_bulk_rules(TRUE,8,20,TRUE,8,22),silent=TRUE),"try-error"),
      inherits(try(vat_bulk_rules(TRUE,8,101,FALSE,20,22),silent=TRUE),"try-error"),
      inherits(try(vat_bulk_rules(FALSE,8,20,FALSE,20,22),silent=TRUE),"try-error"))
    none <- vat_bulk_plan(tabs,baseline_tabs,empty,2027L,vat_bulk_rules(TRUE,99,98,FALSE,20,22))
    stopifnot(nrow(none$new)==0L)
    message("PASS: imported matching, timing rejection, invalid rules and no-match case")
    # Midyear imported physical electricity measure, with a rounded timing
    # factor. Editing only the upper rate must retain its exact date and factor.
    mid <- tabs
    for (yy in 2027:2029) {
      k <- as.character(yy); d <- mid[[k]]
      d$vat_rate_reform[7] <- .05
      d$reform_threshold[7] <- 150
      d$reform_in_scope[7] <- "Yes"
      d$reform_group[7] <- "Electricity (threshold)"
      d$reform_start_date[7] <- as.Date("2027-07-01")
      d$reform_effective_year[7] <- 2027L
      d$timing_factor[7] <- if (yy == 2027L) .4167 else 1
      d$reform_scope_change[7] <- "CHANGED"
      vat_scenario_validate_year(d, baseline_tabs[[k]], yy)
      mid[[k]] <- d
    }
    original_mid <- mid
    upper <- row(2027L,"45101",.2,.15)
    upper$Field <- "vat_rate_reform_above_threshold"
    changed <- vat_effective_scenario_tabs(mid,baseline_tabs,upper,years)
    for (yy in 2027:2029) {
      k <- as.character(yy); expected <- mid[[k]]
      expected$vat_rate_reform_above_threshold[7] <- .15
      equal(changed[[k]], expected)
      stopifnot(identical(changed[[k]]$timing_factor[7], mid[[k]]$timing_factor[7]),
                identical(changed[[k]]$reform_start_date[7], mid[[k]]$reform_start_date[7]))
      equal(read_utility_rule_tab(changed[[k]], "1", allow_flat = TRUE)$rate_above,.15)
    }
    stopifnot(identical(mid,original_mid),identical(changed[["2025"]],mid[["2025"]]),
              identical(changed[["2026"]],mid[["2026"]]))
    # Same-year replacement and subsequent-year edit retain the imported timing.
    replaced_upper <- upper; replaced_upper$Reform_Value <- "0.12"
    edited <- vat_effective_scenario_tabs(mid,baseline_tabs,replaced_upper,years)
    equal(edited[["2027"]]$vat_rate_reform_above_threshold[7],.12)
    equal(edited[["2027"]]$timing_factor[7],.4167)
    later_upper <- upper; later_upper$Effective_From <- 2028L; later_upper$Reform_Value <- "0.1"
    edited_later <- vat_effective_scenario_tabs(mid,baseline_tabs,rbind(upper,later_upper),years)
    equal(edited_later[["2027"]]$vat_rate_reform_above_threshold[7],.15)
    equal(edited_later[["2028"]]$vat_rate_reform_above_threshold[7],.1)
    equal(edited_later[["2028"]]$timing_factor[7],1)
    # General rate changes preserve the same midyear imported timing.
    gp <- vat_bulk_plan(mid,baseline_tabs,empty,2027L,vat_bulk_rules(FALSE,8,10,TRUE,20,15),TRUE)
    ge <- vat_effective_scenario_tabs(mid,baseline_tabs,gp$candidate,years)
    equal(ge[["2027"]]$vat_rate_reform_above_threshold[7],.15)
    stopifnot(identical(ge[["2027"]]$timing_factor[7],mid[["2027"]]$timing_factor[7]))
    equal(ge[["2027"]]$reform_threshold[7],150)
    message("PASS: imported electricity timing preserved for individual and general changes")

    # Extend the fixture with the separate piped-gas diary record. Preserve
    # actual type/code keys while exposing only one physical utility selector.
    gas_diary <- base[6,,drop=FALSE]
    gas_diary$coicop <- "45211"; gas_diary$label <- "Piped gas diary"
    extra_base <- rbind(base,gas_diary)
    baseline_tabs <- setNames(lapply(years,function(y) extra_base),as.character(years))
    vat_ref <- rbind(vat_ref,data.frame(type="non_food_diary",code_chr="45211",row_key="45211"))
    vat_ref$coicop_code <- vat_ref$code_chr
    vat_ref$code_pad <- ifelse(nchar(vat_ref$code_chr)<5,vat_ref$code_chr,paste0("0",vat_ref$code_chr))
    vat_ref$div2 <- ifelse(vat_ref$type=="utilities","U1",substr(vat_ref$code_pad,1,2))
    vat_ref$cls4 <- ifelse(vat_ref$type=="utilities","OTH_U1",substr(vat_ref$code_pad,1,4))
    vat_ref$label <- paste("Item",seq_len(nrow(vat_ref)))
    ref_before <- vat_ref
    editor <- vat_editor_reference(vat_ref)
    energy <- editor[editor$code_chr %in% c("45101","45211"),,drop=FALSE]
    stopifnot(nrow(energy)==2L,all(energy$div2=="04"),all(energy$type=="utilities"),
              !any(editor$type=="utilities" & editor$code_chr %in% c("1","7")),
              any(editor$type=="utilities" & editor$code_chr=="8"),identical(vat_ref,ref_before))
    equal(vapply(energy$row_key,vat_schedule_target,character(1),USE.NAMES=FALSE),
          paste0("utilities|",energy$coicop_code))
    stopifnot(vat_schedule_target("45101")=="utilities|1",vat_schedule_target("45211")=="utilities|7",
              vat_schedule_target("@policy:non_food_diary|45211")=="non_food_diary|45211",
              vat_schedule_target("@policy:non_food_diary|45101")=="non_food_diary|45101")
    keys <- vat_bulk_item_keys(extra_base)
    equal(vapply(keys,vat_schedule_target,character(1),USE.NAMES=FALSE),vat_scenario_key(extra_base))
    # Gas has an explicit paired flat rate. Update both physical fields and
    # verify that the separate diary row and permanent baseline are untouched.
    gas <- row(2027L,"45211",.2,.15)
    gas_above <- gas; gas_above$Field <- "vat_rate_reform_above_threshold"
    gas_out <- vat_effective_scenario_tabs(baseline_tabs,baseline_tabs,rbind(gas,gas_above),years)
    rule <- read_utility_rule_tab(gas_out[["2027"]],"7",allow_flat=TRUE)
    equal(rule$rate_below,.15); equal(rule$rate_above,.15)
    stopifnot(is.infinite(rule$threshold),identical(gas_out[["2027"]][11,],extra_base[11,]))
    equal(gas_out[["2027"]]$timing_factor[8],11/12)
    # Alias and original physical key must be rejected as duplicate changes.
    dup <- gas; dup$Item <- "7"
    stopifnot(inherits(try(vat_validate_schedule(rbind(gas,dup)),silent=TRUE),"try-error"))
    # The same controls remain available even without a diary counterpart.
    missing_diary <- vat_ref[vat_ref$code_chr!="45211",,drop=FALSE]
    fallback <- vat_editor_reference(missing_diary)
    stopifnot(sum(fallback$code_chr=="45211")==1L,
              vat_schedule_target(fallback$row_key[fallback$code_chr=="45211"])=="utilities|7")
    message("PASS: unique Division 04 controls, physical utility mapping and preserved raw diary rows")
    message("VAT timing and utility controls regression test PASSED")

    message("Bulk VAT regression test PASSED")
  }, env)
})()
