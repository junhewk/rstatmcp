library(rstatmcp)
ns <- asNamespace("rstatmcp")
text <- ns$user_text("en")
ai <- ns$ai_text()

# Many rows from two outliers still count as only two people.
values <- c(rep(-2, 40L), 1:20 + .021, rep(80000, 40L))
people <- rep(1:22, c(40L, rep(1L, 20L), 40L))
knots <- ns$number_knots(values, people)
stopifnot(length(knots) == 9L, all(diff(knots) >= 0),
          isTRUE(all.equal(range(knots), c(9.04, 12.02))))

check_order <- function() {
  labels <- rep(c("A", "B", "C", "small", "tiny"), c(40L, 40L, 40L, 5L, 5L))
  profiles <- ns$inspect_data(list(grade = labels, keep = labels), text)
  replies <- c("1", "2.0 1 3", "2 1 3", "2", "")
  prompts <- character()
  read <- function(prompt) {
    prompts <<- c(prompts, prompt)
    reply <- replies[[1L]]
    replies <<- replies[-1L]
    reply
  }
  menu <- function(choices, title) {
    if (missing(title)) return(1L)
    stopifnot(identical(choices, c("numeric", "ordinal", "nominal", "date", "text", "person number", "Hide column")))
    switch(title, grade = 2L, visit_group = 6L, 7L)
  }
  console <- utils::capture.output(dataset <- ns$choose_columns(profiles, "order-test", text, menu, read))
  stopifnot(identical(names(dataset$columns), "grade"),
            identical(dataset$columns$grade$type, "ordered"),
            identical(unlist(dataset$columns$grade$categories), c("B", "A", "C", text$other_category)),
            sum(prompts == text$order_categories) == 2L,
            text$invalid_order %in% console, text$practice_small %in% console)
  invisible(utils::capture.output(order <- ns$category_order(as.list(c("A", "B", "C")), text, function(prompt) "")))
  stopifnot(identical(order, c("A", "B", "C")))

  groups <- rep(sprintf("group-%02d", 1:40), each = 3L)
  profiles <- ns$inspect_data(list(person_id = groups, visit_group = groups), text)
  replies <- c("2", "")
  invisible(utils::capture.output(dataset <- ns$choose_columns(profiles, "person-test", text, menu, read)))
  stopifnot(identical(names(dataset$columns), "visit_group"),
            identical(dataset$person_key, "visit_group"),
            identical(dataset$columns$visit_group$type, "person"))
}
check_order()

check_two_categories <- function() {
  profiles <- ns$inspect_data(list(sex = rep(c("F", "M"), 60L)), text)
  automatic <- ns$prepare_dataset(profiles, "two-test", text)
  replies <- c("1", "1", "")
  read <- function(prompt) {
    reply <- replies[[1L]]
    replies <<- replies[-1L]
    reply
  }
  picks <- c(6L, 2L)
  menu <- function(choices, title) {
    if (missing(title)) return(1L)
    stopifnot(identical(choices, c("numeric", "binary", "date", "text", "person number", "Hide column")))
    pick <- picks[[1L]]
    picks <<- picks[-1L]
    pick
  }
  console <- utils::capture.output(chosen <- ns$choose_columns(profiles, "two-test", text, menu, read))
  stopifnot(sum(console == " 1  [Shown]  sex  binary") == 2L,
            any(grepl("^ 1  \\[Hidden\\]  sex +\\(", console)), identical(chosen, automatic),
            identical(ns$describe_snapshot(chosen, ai), 'sex: binary "F", "M"'))
}
check_two_categories()

check_dental <- function() {
  tooth <- "\uce58\uc544\ubc88\ud638"
  patient <- "\ud658\uc790\ubc88\ud638"
  people <- rep(seq_len(12L), each = 3L)
  raw <- setNames(list(rep(c("11", "21", "31"), 12L), as.character(people)), c(tooth, patient))
  profiles <- ns$inspect_data(raw, text)
  stopifnot(identical(ns$split_column(profiles), patient),
            identical(profiles[[patient]]$choice$metadata$type, "person"),
            identical(profiles[[tooth]]$choice$reason, text$hidden_name))

  for (name in c(tooth, "\ubcd1\uc6d0\ubc88\ud638", "\uc6b0\ud3b8\ubc88\ud638")) {
    single <- ns$inspect_data(setNames(list(raw[[tooth]]), name), text)
    stopifnot(!length(ns$split_column(single)),
              identical(single[[name]]$choice$reason, text$hidden_name))
  }

  select <- function(index, type) {
    answers <- c(as.character(index), "")
    read <- function(prompt) {
      answer <- answers[[1L]]
      answers <<- answers[-1L]
      answer
    }
    menu <- function(choices, title) if (missing(title)) 1L else type
    invisible(utils::capture.output(dataset <- ns$choose_columns(profiles, "dental-test", text, menu, read)))
    dataset
  }
  dataset <- select(1L, 3L)
  real <- ns$restore_dataset(raw, dataset$columns, text)
  stopifnot(identical(dataset$person_key, patient),
            identical(dataset$columns[[tooth]]$type, "unordered"),
            is.factor(real[[tooth]]), !is.ordered(real[[tooth]]),
            identical(as.character(real[[tooth]]), raw[[tooth]]),
            identical(real[[patient]], people))

  hidden <- select(2L, 7L)
  changed <- select(2L, 5L)
  stopifnot(is.null(hidden$columns[[patient]]), identical(hidden$person_key, patient),
            is.null(changed$person_key), identical(changed$columns[[patient]]$type, "text"))
}
check_dental()

check_unchanged_draw <- function() {
  # A 0.5.0 draw with correlated numbers and a three-level category.
  number <- list(type = "number", knots = as.list(0:8), digits = 0L, missing = .125)
  arm <- list(type = "unordered", categories = as.list(LETTERS[1:3]), cum = list(.25, .75, 1), missing = .125)
  dataset <- list(rows = 8L, columns = list(age = number, outcome = number, arm = arm),
                  model = list(correlations = as.list(c(1, .5, .5, 1)), shifts = list(as.list(rep(0, 6)))))
  expected <- data.frame(age = c(0, 4, 6, 3, 4, 4, 3, NA),
                         outcome = c(1, 5, 8, NA, 4, 2, 3, 2),
                         arm = factor(c("B", "B", NA, "B", "C", "B", "B", "A"), levels = LETTERS[1:3]),
                         row.names = seq_len(8L))
  stopifnot(identical(ns$make_practice_data(dataset), expected))
  with_similarity <- dataset
  with_similarity$model$similarity <- list(.5, 0)
  stopifnot(identical(ns$make_practice_data(with_similarity), expected))
  dataset$columns$person_id <- list(type = "person", row_counts = list(2L), row_shares = list(1))
  expected$person_id <- rep(1:4, each = 2L)
  stopifnot(identical(ns$make_practice_data(dataset), expected))
}
check_unchanged_draw()

check_row_counts <- function() {
  people <- rep(seq_len(98L), rep(c(1L, 2L, 3L, 4L, 9L), c(30L, 40L, 20L, 5L, 3L)))
  shares <- ns$row_count_shares(people)
  stopifnot(identical(shares, list(list(1L, 2L, 3L), list(.31, .41, .29))))
  column <- list(type = "person", row_counts = shares[[1L]], row_shares = shares[[2L]])
  drawn <- ns$practice_people(column, 1000L, function(size) stats::runif(size))
  sizes <- tabulate(drawn)
  stopifnot(length(drawn) == 1000L, identical(unique(drawn), seq_len(max(drawn))),
            all(sizes[-length(sizes)] %in% 1:3),
            max(abs(tabulate(sizes[-length(sizes)], 3L) / (length(sizes) - 1L) - c(.31, .41, .29))) < .08)
  single <- ns$practice_people(list(row_counts = list(5L)), 12L, function(size) stop("no draw needed"))
  stopifnot(identical(single, rep(1:3, c(5L, 5L, 2L))))
}
check_row_counts()

check_fixed_draw <- function() {
  set.seed(639L)
  people <- rep(seq_len(300L), rep(1:4, 75L))
  size <- length(people)
  age <- rnorm(300L, 55, 9)[people]
  treatment <- sample(rep(1:3, 100L))
  hospital <- ifelse(runif(300L) < .55, treatment, sample.int(3L, 300L, replace = TRUE))
  outcome <- .07 * (age - 55) + .9 * treatment[people] + .6 * hospital[people] + rnorm(size)
  sex <- rep(sample(rep(c("F", "M"), 150L)), rep(1:4, 75L))
  error <- which(duplicated(people))[[1L]]
  sex[[error]] <- if (sex[[error]] == "F") "M" else "F"
  surgery <- (as.Date("2010-01-01") + sample.int(3000L, 300L, replace = TRUE))[people]
  visit <- surgery + sample(7:28, size, replace = TRUE)
  surgery[people %% 5L == 0L] <- NA
  visit[seq(4L, size, by = 17L)] <- NA
  rare <- rep("off", size)
  rare[seq(1L, size, by = 33L)] <- "on"
  raw <- list(person_id = sprintf("person-%d", people), visit = format(visit), surgery = format(surgery),
              age = sprintf("%.2f", age), sex = sex, pain = sample(c("low", "moderate", "high"), size, replace = TRUE),
              hospital = paste0("H", hospital[people]), treatment = paste0("T", treatment[people]),
              outcome = sprintf("%.4f", outcome), event = rare)
  dataset <- ns$prepare_dataset(ns$inspect_data(raw, text), "fixed-test", text)
  fixed <- c("surgery", "age", "sex", "hospital", "treatment")
  stopifnot(!is.null(dataset$model), identical(dataset$date_anchor, "surgery"),
            identical(names(which(ns$fixed_margins(dataset$columns))), fixed),
            dataset$columns$visit$missing == round(mean(is.na(visit)), 2L))
  seed <- .Random.seed
  practice <- ns$make_practice_data(dataset)
  stopifnot(identical(seed, .Random.seed), identical(names(practice), names(raw)))

  constant <- function(values, person) all(lengths(lapply(split(values, person), unique)) == 1L)
  for (name in fixed) stopifnot(constant(practice[[name]], practice$person_id))
  stopifnot(!constant(practice$outcome, practice$person_id), !constant(practice$pain, practice$person_id))
  first <- !duplicated(practice$person_id)
  stopifnot(sum(is.na(practice$surgery[first])) == round(sum(first) * dataset$columns$surgery$missing))
  interval <- as.numeric(practice$visit - practice$surgery)
  stopifnot(any(!is.na(interval)), all(interval >= 7 & interval <= 28, na.rm = TRUE),
            all(is.na(practice$visit[is.na(practice$surgery)])),
            any(is.na(practice$visit[!is.na(practice$surgery)])))
  association <- function(left, right) cor(left, right, method = "spearman", use = "complete.obs")
  real <- ns$restore_dataset(raw, dataset$columns, text)
  stopifnot(abs(association(practice$age, practice$outcome) - association(real$age, real$outcome)) < .20)
  contrast <- function(outcome, group) diff(range(tapply(outcome, group, mean, na.rm = TRUE)))
  for (name in c("hospital", "treatment")) {
    difference <- contrast(practice$outcome, practice[[name]])
    stopifnot(difference > .75, abs(difference - contrast(real$outcome, real[[name]])) < 1)
  }
  agreement <- function(data) mean(as.integer(data$hospital) == as.integer(data$treatment), na.rm = TRUE)
  stopifnot(agreement(practice) > .50, abs(agreement(practice) - agreement(real)) < .17)
  for (labels in list(text, ns$user_text("ko"), ai)) {
    description <- ns$describe_snapshot(dataset, labels)
    lines <- strsplit(description, "\n", fixed = TRUE)[[1L]]
    stopifnot(identical(names(raw)[endsWith(lines, labels$fixed_description)], fixed))
  }

  small <- lapply(raw, "[", people <= 60L)
  fallback <- ns$prepare_dataset(ns$inspect_data(small, text), "fixed-independent-test", text)
  practice <- ns$make_practice_data(fallback)
  stopifnot(is.null(fallback$model), nrow(practice) == 200L)
  for (name in fixed) {
    stopifnot(isTRUE(fallback$columns[[name]]$fixed), constant(practice[[name]], practice$person_id))
  }
}
check_fixed_draw()

check_person_similarity <- function() {
  set.seed(141L)
  people <- rep(seq_len(300L), rep(1:4, 75L))
  size <- length(people)
  age <- rnorm(300L)[people]
  treatment <- sample(rep(1:3, 100L))[people]
  person_effect <- rnorm(300L)[people]
  row_number <- rnorm(size)
  outcome <- .2 * age + .6 * (treatment - 2) + sqrt(.5) * person_effect +
    .45 * row_number + sqrt(.5 - .45^2) * rnorm(size)
  raw <- list(person_id = sprintf("person-%d", people), age = sprintf("%.4f", age),
              treatment = LETTERS[treatment], outcome = sprintf("%.4f", outcome),
              row_number = sprintf("%.4f", row_number))
  dataset <- ns$prepare_dataset(ns$inspect_data(raw, text), "similarity-test", text)
  similarity <- unlist(dataset$model$similarity)
  stopifnot(length(similarity) == 3L, similarity[[1L]] == 0, similarity[[2L]] > 0)
  real <- ns$restore_dataset(raw, dataset$columns, text)
  seed <- .Random.seed
  practice <- ns$make_practice_data(dataset)
  stopifnot(identical(seed, .Random.seed))

  icc <- function(data, name) {
    adjusted <- residuals(lm(reformulate(c("age", "treatment"), name), data, na.action = na.exclude))
    groups <- lapply(split(adjusted, data$person_id), na.omit)
    groups <- groups[lengths(groups) >= 2L]
    sizes <- lengths(groups)
    values <- unlist(groups, use.names = FALSE)
    person <- factor(rep(seq_along(groups), sizes))
    means <- anova(lm(values ~ person))[["Mean Sq"]]
    total <- sum(sizes)
    k0 <- (total - sum(sizes^2) / total) / (length(sizes) - 1L)
    (means[[1L]] - means[[2L]]) / (means[[1L]] + (k0 - 1) * means[[2L]])
  }
  association <- function(data) cor(data$outcome, data$row_number, use = "complete.obs")
  contrast <- function(data) diff(range(tapply(data$outcome, data$treatment, mean, na.rm = TRUE)))
  stopifnot(abs(icc(real, "outcome") - .5) < .12, abs(association(real) - .4) < .10,
            abs(icc(practice, "outcome") - icc(real, "outcome")) < .15,
            abs(icc(practice, "row_number")) < .15,
            abs(association(practice) - association(real)) < .15,
            abs(contrast(practice) - contrast(real)) < .65)

  raw$outcome <- NULL
  independent <- ns$prepare_dataset(ns$inspect_data(raw, text), "no-similarity-test", text)
  stopifnot(!is.null(independent$model), is.null(independent$model$similarity),
            icc(ns$make_practice_data(independent), "row_number") < .12)
}
check_person_similarity()

set.seed(528L)
candidates <- sprintf("PRIVATE_ID_%04d", 1:1200)
hashed <- ns$exploration_rows(candidates)
ids <- c(head(candidates[hashed], 233L), head(candidates[!hashed], 237L))
person <- rep(seq_along(ids), each = 3L)
size <- length(person)
explore <- person <= 233L
observed <- rnorm(length(ids))[person] + rnorm(size, sd = .1)
# Only the exploration half has the positive relationship.
paired <- ifelse(explore, observed, -observed) + rnorm(size, sd = .15)
baseline <- as.Date("2010-01-01") + sample.int(2500L, size, replace = TRUE)
visit <- format(baseline, "%Y-%m-%d")
slash <- seq(2L, size, by = 4L)
compact <- seq(3L, size, by = 4L)
timestamp <- seq(4L, size, by = 4L)
visit[slash] <- format(baseline[slash], "%Y/%m/%d")
visit[compact] <- format(baseline[compact], "%Y%m%d")
visit[timestamp] <- paste0(visit[timestamp], "T14:35:00")
followup <- format(baseline + sample(7:20, size, replace = TRUE), "%Y.%m.%d")
visit[seq(1L, size, by = 11L)] <- NA_character_

group <- sample(rep(1:3, length.out = length(ids)))
noisy_group <- function() {
  ifelse(runif(length(ids)) < .12, sample.int(3L, length(ids), replace = TRUE), group)
}
raw <- list(person_id = ids[person], alternate_id = sprintf("PRIVATE_ALT_%04d", person),
            score = sprintf("%.4f", observed), paired = sprintf("%.4f", paired),
            independent = sprintf("%.4f", rnorm(size)),
            grade = as.character(rep(1:5, length.out = size)),
            answer = rep(c("Yes", "No"), length.out = size),
            arm = c("A", "B", "C")[group[person]],
            site = c("first", "second", "third")[noisy_group()[person]],
            device = c("red", "green", "blue")[noisy_group()[person]],
            visit = visit, followup = followup,
            sentence = paste("PRIVATE_TEXT_", seq_len(size), strrep("private", 9L)))
raw$score[seq(1L, size, by = 8L)] <- NA_character_
raw$arm[person <= 4L] <- "PRIVATE_RARE"
raw$independent[[1L]] <- "9876543212345"

keys <- ns$person_keys(raw, "person_id")
stopifnot(identical(ns$exploration_rows(keys), explore),
          !length(intersect(keys[explore], keys[!explore])))
extra <- lapply(raw, "[", 2:5)
extra$person_id[3:4] <- c("new person", "another person")
extra$grade[3:4] <- c("extra 1", "extra 2")
extended <- Map(c, raw, extra)
for (id in list("person_id", character())) {
  before <- ns$person_keys(raw, id)
  after <- ns$person_keys(extended, id)
  stopifnot(identical(before, head(after, size)),
            identical(ns$exploration_rows(before), head(ns$exploration_rows(after), size)))
}
missing_id <- raw
missing_id$person_id[[1L]] <- NA_character_
stopifnot(identical(ns$person_keys(missing_id, "person_id")[[1L]], ns$person_keys(missing_id, character())[[1L]]))

profiles <- ns$inspect_data(raw, text)
stopifnot(identical(profiles$person_id$choice$metadata$type, "person"),
          !is.null(profiles$alternate_id$choice$reason),
          identical(profiles$sentence$choice$reason, text$hidden_long_text))
profiles$sentence$type <- "text"
profiles$sentence$hidden <- NULL
profiles <- ns$refresh_choices(profiles, text)
unique_rows <- !duplicated(raw$person_id)
unique_profiles <- ns$inspect_data(lapply(raw, "[", unique_rows), text)
stopifnot(identical(ns$split_column(unique_profiles), "person_id"),
          !is.null(unique_profiles$person_id$choice$reason))
seed <- .Random.seed
dataset <- ns$prepare_dataset(profiles, "practice-model-test", text)
dataset$labels <- text[c("column_prefix", "other_category")]
stopifnot(dataset$confirmation_people == 237L, dataset$rows == 700L,
          identical(dataset$columns$person_id$row_counts, list(3L)),
          identical(dataset$columns$person_id$row_shares, list(1)),
          all(vapply(dataset$columns[c("arm", "site", "device")], "[[", character(1L), "type") == "unordered"),
          length(dataset$model$ties) == 3L,
          identical(dataset$columns$grade$type, "ordered"),
          identical(dataset$columns$score$type, "number"),
          identical(dataset$columns$sentence$type, "text"))

root <- tempfile("practice-model-")
queue <- file.path(root, "queue")
stopifnot(dir.create(root))
path <- file.path(root, "source.csv")
write.csv(as.data.frame(raw), path, row.names = FALSE, na = "")
password <- "practice-model test password"
vault <- ns$encrypt_vault(ns$read_file_bytes(path), basename(path), dataset$id, password, text)
ns$save_vault(queue, vault, dataset, text)
saved <- ns$read_dataset(queue, text)
practice <- ns$make_practice_data(saved)
stopifnot(identical(seed, .Random.seed), identical(practice, ns$make_practice_data(saved)),
          nrow(practice) == 700L, is.numeric(practice$score), inherits(practice$visit, "Date"),
          is.factor(practice$grade), !is.ordered(practice$grade), identical(levels(practice$grade), as.character(1:5)),
          identical(practice$person_id, rep(seq_len(234L), each = 3L, length.out = 700L)),
          identical(levels(practice$answer), c("No", "Yes")), is.character(practice$sentence),
          all(na.omit(practice$sentence) %in% unlist(text$practice_examples)),
          any(grepl("[0-9]", practice$sentence)),
          sum(is.na(practice$score)) == round(700L * max(.02, round(mean(is.na(raw$score)), 2L))),
          sum(is.na(practice$independent)) == 14L)
interval <- as.numeric(practice$followup - practice$visit)
stopifnot(any(!is.na(interval)), all(is.na(practice$followup[is.na(practice$visit)])),
          all(interval >= 7 & interval <= 20, na.rm = TRUE))
korean <- saved
korean$language <- "ko"
stopifnot(all(na.omit(ns$make_practice_data(korean)$sentence) %in% unlist(ns$user_text("ko")$practice_examples)))
spearman <- function(left, right) cor(left, right, method = "spearman", use = "complete.obs")
stopifnot(spearman(practice$score, practice$paired) > .75,
          abs(spearman(practice$score, practice$independent)) < .20,
          mean(as.integer(practice$arm) == as.integer(practice$site), na.rm = TRUE) > .6)

only_groups <- ns$prepare_dataset(profiles[c("person_id", "arm", "site", "device")], "ties-only", text)
stopifnot(nrow(ns$make_practice_data(only_groups)) == 700L)
small <- lapply(raw, function(column) column[person < 100L | person > 233L])
fallback <- ns$prepare_dataset(ns$inspect_data(small, text), "independent-test", text)
stopifnot(is.null(fallback$model), is.null(fallback$confirmation_people),
          grepl(ai$person_description, ns$describe_snapshot(fallback, ai), fixed = TRUE),
          nrow(ns$make_practice_data(fallback)) == 200L)

description <- ns$call_session_tool("describe_data", NULL, queue, root, ai, user = text)
description <- description$content[[1L]]$text
stopifnot(grepl(ai$practice_relationships, description, fixed = TRUE),
          grepl(ai$person_description_related, description, fixed = TRUE),
          grepl(ai$text_description, description, fixed = TRUE),
          grepl('"1" < "2" < "3" < "4" < "5"', description, fixed = TRUE))
shared <- c(ns$read_json_text(file.path(queue, "dataset.json")), description, ns$encode_json(practice))
for (secret in c("PRIVATE_ID_", "PRIVATE_ALT_", "PRIVATE_RARE", "PRIVATE_TEXT_", "9876543212345")) {
  stopifnot(!any(grepl(secret, shared, fixed = TRUE)))
}

session <- new.env(parent = emptyenv())
real <- ns$review_vault_data(queue, saved, session, text, function(prompt) password)
stopifnot(identical(real$person_id, person), identical(real$sentence, raw$sentence),
          isTRUE(all.equal(real$visit, replace(baseline, is.na(visit), NA))),
          identical(session$confirmation, !explore))
expected <- ns$select_confirmation(real, !explore, "person_id")
stopifnot(identical(expected$person_id, rep(seq_len(237L), each = 3L)))

item <- list(id = 1L, type = "run", dataset_id = saved$id, summary = "Confirm a finding",
             code = 'cat(sprintf("%.4f\\n", sum(seq_len(nrow(data)) * data$score, na.rm = TRUE)))',
             packages = list())
console <- utils::capture.output(decision <- ns$review_decision(item, saved, text, function(choices) {
  stopifnot(identical(head(choices, 2L), c(sprintf(text$run_confirmation, 237L), text$run_all)))
  1L
}))
stopifnot(identical(decision, "confirmation"), identical(console, text$review_halves))
script <- ns$analysis_script(item$code, saved$columns, text, confirmation = TRUE)
output <- sprintf("%.4f", sum(seq_len(nrow(expected)) * expected$score, na.rm = TRUE))
if (identical(Sys.info()[["sysname"]], "Linux")) {
  ns$ensure_directory(ns$request_directory(queue, item$id), text)
  result <- ns$review_item(item, decision, queue, root, "linux", text, session = session)
  stopifnot(identical(result$state, "done"))
  lines <- readLines(file.path(result$output, "output.txt"))
  audit <- read.csv(file.path(root, "rstatmcp-results", "log.csv"), fileEncoding = "UTF-8-BOM")
  stopifnot(identical(lines, c(sprintf(text$real_run_header, "711", "12", text$confirmation_rows), output)),
            identical(audit[[4L]], text$run_confirmation_log))
  script <- ns$read_json_text(file.path(result$output, "analysis.R"))
}
reloaded <- list2env(list(file.choose = function() path))
stopifnot(identical(utils::capture.output(eval(parse(text = script), reloaded)), output),
          identical(reloaded$data, expected))
hidden_profiles <- profiles
hidden_profiles$person_id$hidden <- text$hidden_user
hidden <- ns$prepare_dataset(ns$refresh_choices(hidden_profiles, text), "hidden-id-test", text)
stopifnot(is.null(hidden$columns$person_id), hidden$confirmation_people == 237L,
          !any(ns$fixed_margins(hidden$columns)),
          identical(ns$reload_data(path, hidden$columns, text, TRUE, hidden$person_key),
                    expected[names(hidden$columns)]))
ns$clear_review_session(session)
