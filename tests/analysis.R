library(rstatmcp)
package_ns <- asNamespace("rstatmcp")
text <- package_ns$install_text()

fixture <- datasets::ToothGrowth
code_name <- paste0(intToUtf8(96L), 'system("x")', intToUtf8(96L))
data <- list(len = fixture$len, supp = as.character(fixture$supp),
             dose_group = as.character(fixture$dose))
data[[code_name]] <- fixture$dose
columns <- list(
  len = list(type = "number"),
  supp = list(type = "category", categories = as.list(levels(fixture$supp))),
  dose_group = list(type = "category", categories = list("0.5", "1", "2"))
)
columns[[code_name]] <- list(type = "number")

run <- function(type, ...) {
  package_ns$run_analysis(data, list(analysis = list(type = type, ...)), columns, text)
}
equal <- function(actual, expected) stopifnot(isTRUE(all.equal(actual, expected, check.attributes = FALSE)))

counts <- with(fixture, table(supp, dose))
frequency <- run("frequency", columns = list("supp", "dose_group"))
equal(frequency$result$table$count, as.integer(counts))
equal(frequency$result$table$row_percent, as.numeric(prop.table(counts, 1L)) * 100)
equal(frequency$metrics$cell_counts, counts)
one_way <- run("frequency", columns = list("supp"))
equal(one_way$result$table$count, as.integer(table(fixture$supp)))
equal(one_way$result$table$row_percent, as.numeric(prop.table(table(fixture$supp))) * 100)

means <- run("mean_sd", column = "len")
equal(means$result$mean, mean(fixture$len))
equal(means$result$sd, stats::sd(fixture$len))
grouped <- run("mean_sd", column = "len", group = "supp")
split_len <- split(fixture$len, fixture$supp)
equal(grouped$result$table$mean, vapply(split_len, mean, numeric(1L)))
equal(grouped$result$table$sd, vapply(split_len, stats::sd, numeric(1L)))

chisq <- run("chisq", row = "supp", column = "dose_group")
direct <- stats::chisq.test(counts, correct = FALSE)
equal(chisq$result$statistic, direct$statistic)
equal(chisq$result$df, direct$parameter)
equal(chisq$result$p_value, direct$p.value)
equal(chisq$metrics$cell_counts, counts)

welch <- run("t_test", column = "len", group = "supp")
direct <- stats::t.test(split_len[[1L]], split_len[[2L]], var.equal = FALSE)
equal(welch$result$statistic, direct$statistic)
equal(welch$result$df, direct$parameter)
equal(welch$result$p_value, direct$p.value)
equal(unlist(welch$result$interval), direct$conf.int)
equal(welch$result$table$n, lengths(split_len))
equal(welch$result$table$mean, vapply(split_len, mean, numeric(1L)))
equal(welch$result$table$sd, vapply(split_len, stats::sd, numeric(1L)))

linear <- run("linear", outcome = "len", predictors = list(code_name, "supp"))
linear_model <- stats::lm(len ~ dose + supp, data = fixture)
direct <- summary(linear_model)$coefficients
intervals <- stats::confint(linear_model)
coef <- linear$result$coefficients
equal(coef$estimate, direct[, 1L])
equal(coef$std_error, direct[, 2L])
equal(coef$p_value, direct[, 4L])
equal(coef$lower_95, intervals[, 1L])
equal(coef$upper_95, intervals[, 2L])
equal(linear$result$r_squared, summary(linear_model)$r.squared)
stopifnot(identical(coef$term, c("(Intercept)", code_name, "supp = VC")),
          identical(linear$result$reference_categories, list(supp = "OJ")),
          length(linear$result$unestimated_terms) == 0L,
          linear$metrics$n_coefficients == nrow(direct))
numeric_linear <- run("linear", outcome = "len", predictors = list(code_name))
equal(numeric_linear$result$coefficients$estimate, stats::coef(stats::lm(len ~ dose, data = fixture)))

data$duplicate_dose <- fixture$dose
columns$duplicate_dose <- list(type = "number")
aliased <- run("linear", outcome = "len", predictors = list(code_name, "duplicate_dose"))
stopifnot(identical(aliased$result$unestimated_terms, list("duplicate_dose")))
absent_level <- package_ns$run_analysis(data, list(
  filter = list(list(column = "dose_group", op = "!=", value = "1")),
  analysis = list(type = "linear", outcome = "len", predictors = list("dose_group"))
), columns, text)
stopifnot(identical(absent_level$result$unestimated_terms, list("dose_group = 1")),
          identical(absent_level$result$reference_categories, list(dose_group = "0.5")))

logistic <- run("logistic", outcome = "supp", event = "OJ", predictors = list("len", "dose_group"))
event <- fixture$supp == "OJ"
direct <- summary(stats::glm(event ~ len + factor(dose), data = fixture,
                             family = stats::binomial()))$coefficients
equal(logistic$result$coefficients$estimate, direct[, 1L])
equal(logistic$result$coefficients$upper_95, direct[, 1L] + stats::qnorm(0.975) * direct[, 2L])
equal(logistic$result$coefficients$odds_ratio, exp(direct[, 1L]))
equal(logistic$result$coefficients$odds_ratio_lower_95,
      exp(direct[, 1L] - stats::qnorm(0.975) * direct[, 2L]))
equal(logistic$result$coefficients$odds_ratio_upper_95,
      exp(direct[, 1L] + stats::qnorm(0.975) * direct[, 2L]))
stopifnot(logistic$metrics$events == sum(event), logistic$metrics$non_events == sum(!event),
          logistic$metrics$n_coefficients == nrow(direct),
          identical(logistic$result$reference_categories, list(dose_group = "0.5")))
equal(logistic$metrics$n_per_category$supp, table(fixture$supp))
for (analysis in list(frequency, one_way, means, grouped, chisq, welch, linear, logistic)) {
  stopifnot(analysis$result$n == nrow(fixture))
}

ordered_recode <- list(
  derive = list(list(name = "chosen", type = "recode", column = "supp",
                     groups = list(z_first = list("VC"), a_second = list("OJ")))),
  analysis = list(type = "linear", outcome = "len", predictors = list("chosen"))
)
ordered_result <- package_ns$run_analysis(data, ordered_recode, columns, text)$result
stopifnot(identical(ordered_result$reference_categories, list(chosen = "z_first")),
          identical(ordered_result$coefficients$term, c("(Intercept)", "chosen = a_second")))

derived_spec <- list(
  derive = list(
    list(name = "dose_bin", type = "cut", column = code_name, breaks = list(1L, 2L),
         labels = list("low", "middle", "high")),
    list(name = "relabel", type = "recode", column = "supp",
         groups = list(citrus = list("OJ"), tablet = list("VC"))),
    list(name = "difference", type = "arithmetic", op = "-", left = "len", right = code_name),
    list(name = "log_difference", type = "log", column = "difference")
  ),
  filter = list(list(column = "dose_bin", op = "in", value = list("middle", "high")),
                list(column = "relabel", op = "==", value = "tablet")),
  analysis = list(type = "mean_sd", column = "log_difference")
)
missing_data <- data
selected <- fixture$dose >= 1 & fixture$supp == "VC"
missing_data$len[which(selected)[[1L]]] <- NA_real_
derived <- package_ns$run_analysis(missing_data, derived_spec, columns, text)
actual <- log(missing_data$len - fixture$dose)[selected]
equal(derived$result$mean, mean(actual, na.rm = TRUE))
stopifnot(derived$metrics$n_kept == sum(selected), derived$metrics$n_removed == sum(!selected),
          derived$metrics$n_missing == 1L, derived$result$n == sum(selected) - 1L)
nonfinite <- package_ns$apply_derivations(data, list(
  list(name = "divide", type = "arithmetic", op = "/", left = "len", right = 0L),
  list(name = "logged", type = "log", column = "divide")
), nrow(fixture))
stopifnot(all(is.na(nonfinite$divide)), all(is.na(nonfinite$logged)))

base_spec <- list(analysis = list(type = "mean_sd", column = "len"))
cut <- derived_spec$derive[[1L]]
bad_specs <- list(
  NULL, list(), list(analysis = "mean_sd"), list(analysis = list(type = "unknown")),
  c(base_spec, list(extra = TRUE)), c(base_spec, base_spec),
  list(analysis = list(type = "mean_sd", column = "len", column = code_name)),
  list(analysis = list(type = "mean_sd", column = "Len")),
  list(analysis = list(type = "mean_sd", column = "supp")),
  list(analysis = list(type = "linear", outcome = "len", predictors = list())),
  list(analysis = list(type = "linear", outcome = "len", predictors = rep(list("supp"), 11L))),
  list(analysis = list(type = "linear", outcome = "len", predictors = list("len"))),
  list(analysis = list(type = "logistic", outcome = "dose_group", event = "1", predictors = list("len"))),
  list(analysis = list(type = "logistic", outcome = "supp", event = "other", predictors = list("len"))),
  list(analysis = list(type = "frequency", columns = list("supp", "supp"))),
  list(analysis = list(type = "chisq", row = "supp", column = "supp")),
  c(base_spec, list(derive = NULL)),
  c(base_spec, list(derive = rep(list(cut), 21L))),
  c(base_spec, list(derive = list(cut, cut))),
  c(base_spec, list(filter = rep(derived_spec$filter[1L], 11L)))
)
for (patch in list(list(breaks = as.list(1:11)), list(breaks = list(2L, 1L)),
                   list(breaks = list(1L, 1L)), list(breaks = list(1L, Inf)),
                   list(breaks = list("1", "2")), list(labels = list("one", "two")),
                   list(labels = list("same", "same", "last")), list(name = strrep("a", 61L)),
                   list(column = "supp"), list(extra = TRUE))) {
  bad_cut <- cut
  bad_cut[names(patch)] <- patch
  bad_specs <- c(bad_specs, list(c(base_spec, list(derive = list(bad_cut)))))
}
for (filter in list(list(column = "supp", op = "<", value = "OJ"),
                    list(column = "supp", op = "in", value = "OJ"),
                    list(column = "supp", op = "in", value = list("unknown")),
                    list(column = "len", op = "==", value = "1"),
                    list(column = "len", op = ">=", value = Inf),
                    list(column = "len", op = "unknown", value = 1L))) {
  bad_specs <- c(bad_specs, list(c(base_spec, list(filter = list(filter)))))
}
for (item in list(list(name = "x", type = "recode", column = "supp",
                      groups = list(a = list("OJ"), b = list("OJ"))),
                 list(name = "x", type = "arithmetic", op = "^", left = "len", right = 2L),
                 list(name = "x", type = "arithmetic", op = "+", left = "supp", right = 2L),
                 list(name = "x", type = "log", column = "supp"))) {
  bad_specs <- c(bad_specs, list(c(base_spec, list(derive = list(item)))))
}
for (spec in bad_specs) {
  problem <- tryCatch(package_ns$validate_spec(spec, columns, text), error = identity)
  stopifnot(inherits(problem, "error"))
}
