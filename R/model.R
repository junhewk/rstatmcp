knot_probabilities <- c(0, .05, .10, .25, .50, .75, .90, .95, 1)

model_margins <- function(columns) {
  Filter(function(column) length(column$knots) > 0L || length(column$cum) > 0L, columns)
}

number_knots <- function(values, people, minimum_step = 0) {
  sorted_rows <- order(values, na.last = NA)
  individuals <- people[sorted_rows]
  if (length(unique(individuals)) < 20L) return(NULL)
  sorted <- values[sorted_rows]
  # Each person counts once from either end.
  lower <- sorted[!duplicated(individuals)][[10L]]
  upper <- rev(sorted)[!duplicated(rev(individuals))][[10L]]
  width <- upper - lower
  if (!is.finite(width) || width < 0) return(NULL)
  if (width == 0) return(rep(lower, length(knot_probabilities)))

  magnitude <- 10^floor(log10(width))
  step <- max(minimum_step, magnitude / 100 * c(1, 2, 5)[[1L + findInterval(width / magnitude, c(2, 5))]])
  if (step == 0) return(NULL)
  ends <- c(ceiling(lower / step), floor(upper / step)) * step
  if (ends[[1L]] < lower) ends[[1L]] <- ends[[1L]] + step
  if (ends[[2L]] > upper) ends[[2L]] <- ends[[2L]] - step
  if (!all(is.finite(ends)) || ends[[1L]] < lower || ends[[2L]] > upper || ends[[1L]] > ends[[2L]]) {
    return(NULL)
  }
  knots <- stats::quantile(sorted, knot_probabilities, names = FALSE)
  pmin(ends[[2L]], pmax(ends[[1L]], round(knots / step) * step))
}

count_people <- function(codes, people, bins) {
  pairs <- unique(data.frame(code = codes, person = people))
  tabulate(pairs$code, nbins = bins)
}

fixed_per_person <- function(values, people) {
  present <- !is.na(values)
  values <- values[present]
  people <- people[present]
  counts <- tabulate(people)
  repeats <- table(counts[counts >= 2L])
  shares <- tabulate(match(values, unique(values))) / length(values)
  expected <- sum(repeats * vapply(as.integer(names(repeats)), function(size) {
    1 - sum(shares^size)
  }, numeric(1L)))
  observed <- length(unique(people[values != values[match(people, people)]]))
  expected >= 10 && observed <= .05 * expected
}

fixed_margins <- function(margins) {
  vapply(margins, function(margin) isTRUE(margin$fixed), logical(1L))
}

draw_margin <- function(margin, normal) {
  probability <- stats::pnorm(normal)
  if (is.null(margin$knots)) {
    shares <- unlist(margin$cum, use.names = FALSE)
    return(pmin(findInterval(probability, shares, left.open = TRUE) + 1L, length(shares)))
  }
  knots <- unlist(margin$knots, use.names = FALSE)
  values <- round(stats::approx(knot_probabilities, knots, probability)$y, margin$digits)
  pmin(knots[[length(knots)]], pmax(knots[[1L]], values))
}

hermite <- function(normal, degree = 20L) {
  basis <- matrix(1, length(normal), degree + 1L)
  basis[, 2L] <- normal
  for (index in 2:degree) {
    basis[, index + 1L] <- (normal * basis[, index] -
      sqrt(index - 1L) * basis[, index - 1L]) / sqrt(index)
  }
  basis[, -1L, drop = FALSE]
}

unit_ranks <- function(values) {
  ranks <- rank(values, na.last = "keep")
  deviation <- stats::sd(ranks, na.rm = TRUE)
  if (is.na(deviation) || deviation == 0) ranks * 0 else
    (ranks - mean(ranks, na.rm = TRUE)) / deviation
}

latent_correlation <- function(observed, count, coefficients, grid, powers) {
  if (is.na(observed) || observed == 0) return(0)
  shrunk <- observed * max(0, 1 - 1 / (count * observed^2))
  if (shrunk == 0) return(0)
  grid[[which.min(abs(powers %*% coefficients - shrunk))]]
}

fit_correlations <- function(ranks, coefficients, people) {
  correlations <- diag(ncol(ranks))
  grid <- seq(-95, 95) / 100
  powers <- outer(grid, seq_len(nrow(coefficients)), `^`)
  for (right in seq_len(ncol(ranks))[-1L]) {
    for (left in seq_len(right - 1L)) {
      complete <- !is.na(ranks[, left]) & !is.na(ranks[, right])
      count <- length(unique(people[complete]))
      if (count < 30L) next
      observed <- suppressWarnings(stats::cor(rank(ranks[complete, left]), rank(ranks[complete, right])))
      correlation <- latent_correlation(observed, count, coefficients[, left] * coefficients[, right], grid, powers)
      correlations[left, right] <- correlations[right, left] <- correlation
    }
  }
  correlations
}

fit_similarity <- function(values, people, coefficients, grid, powers) {
  present <- !is.na(values)
  groups <- split(values[present], people[present])
  groups <- groups[lengths(groups) >= 2L]
  count <- length(groups)
  if (count < 30L) return(0)

  sizes <- lengths(groups)
  total <- sum(sizes)
  means <- vapply(groups, mean, numeric(1L))
  center <- sum(sizes * means) / total
  between <- sum(sizes * (means - center)^2) / (count - 1L)
  within <- sum(vapply(groups, function(group) sum((group - mean(group))^2), numeric(1L))) / (total - count)
  k0 <- (total - sum(sizes^2) / total) / (count - 1L)
  observed <- (between - within) / (between + (k0 - 1) * within)
  if (!is.finite(observed) || observed <= 0) return(0)
  latent_correlation(observed, count, coefficients^2, grid, powers)
}

fit_shift <- function(ranks, categories, levels, people, grid, expected) {
  complete <- !is.na(ranks) & !is.na(categories)
  categories <- categories[complete]
  ranks <- ranks[complete]
  people <- people[complete]
  rows <- tabulate(categories, nbins = levels)
  groups <- sum(rows > 0)
  persons <- length(unique(people))
  if (groups < 2L || persons < 30L) return(numeric(levels))

  means <- vapply(seq_len(levels), function(level) {
    if (rows[[level]]) mean(ranks[categories == level]) else 0
  }, numeric(1L))
  centered <- means - mean(ranks)
  between <- sum(rows * centered^2)
  within <- sum((ranks - means[categories])^2)
  f <- (between / (groups - 1L)) / (within / (length(ranks) - groups)) * persons / length(ranks)
  if (is.na(f) || f <= 1) return(numeric(levels))

  counts <- count_people(categories, people, levels)
  shifts <- centered * counts / (counts + 5) * (1 - 1 / f)
  shifts[counts < 10L] <- 0
  vapply(shifts, function(shift) {
    if (shift == 0) 0 else grid[[which.min(abs(expected - shift))]]
  }, numeric(1L))
}

fit_tie <- function(left, right, left_levels, right_levels, people) {
  complete <- !is.na(left) & !is.na(right)
  left <- left[complete]
  right <- right[complete]
  people <- people[complete]
  if (!length(left)) return(matrix(0, left_levels, right_levels))

  cells <- left + left_levels * (right - 1L)
  observed <- matrix(tabulate(cells, left_levels * right_levels), left_levels)
  left_counts <- rowSums(observed)
  right_counts <- colSums(observed)
  expected <- outer(left_counts, right_counts) / length(left)
  nonzero <- expected > 0
  people_per_row <- length(unique(people)) / length(left)
  statistic <- sum((observed[nonzero] - expected[nonzero])^2 / expected[nonzero]) * people_per_row
  degrees <- (sum(left_counts > 0) - 1L) * (sum(right_counts > 0) - 1L)
  shrink <- if (statistic > 0) max(0, 1 - degrees / statistic) else 0
  ties <- log((observed + 5) / (expected + 5)) * shrink
  counts <- count_people(cells, people, left_levels * right_levels)
  ties[counts < 10L & expected * people_per_row < 10] <- 0
  round(ties, 1L)
}

fit_model <- function(values, margins, people, has_person = FALSE) {
  unordered <- which(vapply(margins, function(margin) margin$type == "unordered", logical(1L)))
  other <- setdiff(seq_along(margins), unordered)
  levels <- lengths(lapply(margins, "[[", "categories"))

  correlations <- shifts <- list()
  similarity <- numeric()
  if (length(other)) {
    normal <- stats::qnorm(stats::ppoints(1999L))
    basis <- hermite(normal)
    coefficients <- vapply(other, function(index) {
      colMeans(unit_ranks(draw_margin(margins[[index]], normal)) * basis)
    }, numeric(ncol(basis)))
    ranks <- vapply(other, function(index) unit_ranks(values[[index]]), numeric(length(people)))
    correlations <- as.list(fit_correlations(ranks, coefficients, people))

    if (has_person) {
      similarity <- numeric(length(other))
      grid <- seq(0, 95) / 100
      powers <- outer(grid, seq_len(nrow(coefficients)), `^`)
      for (index in which(!fixed_margins(margins[other]))) {
        similarity[[index]] <- fit_similarity(ranks[, index], people, coefficients[, index], grid, powers)
      }
    }

    grid <- seq(-40, 40) / 20
    degree <- seq_len(ncol(basis))
    moments <- sweep(outer(grid, degree, `^`), 2L, sqrt(factorial(degree)), "/") %*% coefficients
    shifts <- lapply(unordered, function(group) {
      as.list(vapply(seq_along(other), function(index) {
        fit_shift(ranks[, index], values[[group]], levels[[group]], people, grid, moments[, index])
      }, numeric(levels[[group]])))
    })
  }

  ties <- list()
  for (right in seq_along(unordered)[-1L]) {
    for (left in seq_len(right - 1L)) {
      i <- unordered[[left]]
      j <- unordered[[right]]
      ties[[paste(left, right)]] <- as.list(fit_tie(values[[i]], values[[j]], levels[[i]], levels[[j]], people))
    }
  }
  model <- list(correlations = correlations, shifts = shifts, ties = ties)
  if (any(similarity > 0)) model$similarity <- as.list(similarity)
  model
}

positive_covariance <- function(covariance, minimum) {
  parts <- eigen(covariance, symmetric = TRUE)
  parts$vectors %*% (pmax(parts$values, minimum) * t(parts$vectors))
}

category_shares <- function(margin) diff(c(0, unlist(margin$cum)))

centered_shifts <- function(shifts, shares, dimension) {
  available <- shares > 0
  means <- matrix(unlist(shifts), length(shares), dimension)[available, , drop = FALSE]
  sweep(means, 2L, colSums(shares[available] * means))
}

draw_group <- function(index, margins, model, drawn, rows, uniform, latent = NULL, correlation = NULL) {
  size <- length(rows)
  shares <- category_shares(margins[[index]])
  available <- which(shares > 0)
  if (length(available) == 1L) return(rep.int(available, size))

  probability <- shares[available]
  logits <- matrix(log(probability), size, length(available), byrow = TRUE)
  if (!is.null(latent)) {
    means <- centered_shifts(model$shifts[[index]], shares, ncol(latent))
    covariance <- positive_covariance(correlation - crossprod(sqrt(probability) * means), .05)
    coefficients <- means %*% solve(covariance)
    logits <- logits + latent %*% t(coefficients) -
      matrix(rowSums(coefficients * means) / 2, size, length(available), byrow = TRUE)
  }
  for (earlier in which(!vapply(drawn, is.null, logical(1L)))) {
    left <- min(earlier, index)
    right <- max(earlier, index)
    tie <- matrix(unlist(model$ties[[paste(left, right)]]), nrow = length(margins[[left]]$cum))
    if (earlier > index) tie <- t(tie)
    logits <- logits + tie[drawn[[earlier]][rows], available, drop = FALSE]
  }

  weights <- exp(logits - apply(logits, 1L, max))
  weights <- weights / rowSums(weights)
  # Balance the fitted probabilities against the saved category shares.
  for (iteration in seq_len(5L)) {
    weights <- sweep(weights, 2L, probability / colMeans(weights), "*")
    weights <- weights / rowSums(weights)
  }
  cumulative <- t(apply(weights, 1L, cumsum))[, -ncol(weights), drop = FALSE]
  available[1L + rowSums(uniform(size) > cumulative)]
}

fixed_group_effects <- function(model, margins, drawn, groups, correlation) {
  design <- moments <- vector("list", length(groups))
  for (position in seq_along(groups)) {
    index <- groups[[position]]
    shares <- category_shares(margins[[index]])
    available <- which(shares > 0)
    probability <- shares[available]
    design[[position]] <- sweep(outer(drawn[[index]], available, `==`), 2L, probability, "-")
    moments[[position]] <- probability * centered_shifts(model$shifts[[index]], shares, ncol(correlation))
  }
  design <- do.call(cbind, design)
  covariance <- crossprod(design) / nrow(design)
  parts <- eigen(covariance, symmetric = TRUE)
  keep <- parts$values >= 1e-8
  inverse <- numeric(length(keep))
  inverse[keep] <- 1 / parts$values[keep]
  coefficients <- parts$vectors %*% (inverse * crossprod(parts$vectors, do.call(rbind, moments)))
  list(mean = design %*% coefficients,
       covariance = correlation - crossprod(coefficients, covariance %*% coefficients))
}

draw_person_latent <- function(noise, upper, fixed, similarity, normal, first) {
  varying <- length(fixed) + seq_along(similarity)
  block <- upper[varying, varying, drop = FALSE]
  residual <- crossprod(block)
  variance <- diag(residual)
  shared <- pmin(.95, pmax(0, similarity - (1 - variance)) / variance)
  scale <- sqrt(shared)
  row_covariance <- positive_covariance(residual - outer(scale, scale) * residual, .02)
  person_noise <- matrix(normal(nrow(noise) * length(varying)), nrow(noise), length(varying))
  person <- sweep(person_noise[first, , drop = FALSE] %*% block, 2L, scale, "*")

  latent <- noise[, fixed, drop = FALSE] %*% upper[fixed, , drop = FALSE]
  latent[, varying] <- latent[, varying, drop = FALSE] +
    noise[, varying, drop = FALSE] %*% chol(row_covariance) + person
  latent
}

draw_model <- function(model, margins, size, uniform, people = NULL) {
  normal <- function(count) stats::qnorm(uniform(count))
  fixed <- fixed_margins(margins)
  first <- match(people, people)
  if (is.null(model)) {
    drawn <- lapply(margins, function(margin) draw_margin(margin, normal(size)))
    drawn[fixed] <- lapply(drawn[fixed], function(values) values[first])
    return(drawn)
  }

  unordered <- which(vapply(margins, function(margin) margin$type == "unordered", logical(1L)))
  other <- setdiff(seq_along(margins), unordered)
  groups <- margins[unordered]
  group_draws <- vector("list", length(groups))
  fixed_groups <- which(fixed[unordered])
  if (length(fixed_groups)) {
    rows <- which(!duplicated(people))
    person_index <- match(people, people[rows])
    for (index in fixed_groups) {
      group_draws[[index]] <- draw_group(index, groups, model, group_draws, rows, uniform)[person_index]
    }
  }

  dimension <- length(other)
  correlation <- latent <- NULL
  drawn <- vector("list", length(margins))
  if (dimension) {
    correlation <- matrix(unlist(model$correlations), dimension, dimension)
    correlation <- stats::cov2cor(positive_covariance(correlation, .02))
    noise <- matrix(normal(size * dimension), size, dimension)
    effects <- if (length(fixed_groups)) fixed_group_effects(model, groups, group_draws, fixed_groups, correlation)
    covariance <- if (is.null(effects)) correlation else effects$covariance
    if (any(fixed)) covariance <- positive_covariance(covariance, .05)
    constant <- which(fixed[other])
    varying <- which(!fixed[other])
    priority <- c(constant, varying)
    leading <- seq_along(constant)
    noise[, leading] <- noise[first, leading, drop = FALSE]
    upper <- chol(covariance[priority, priority, drop = FALSE])
    if (length(people) && !is.null(model$similarity)) {
      latent <- draw_person_latent(noise, upper, leading, unlist(model$similarity)[varying], normal, first)
    } else {
      latent <- noise %*% upper
    }
    latent <- latent[, order(priority), drop = FALSE]
    if (!is.null(effects)) latent <- effects$mean + latent
    # Preserve exact ties for ranking after matrix multiplication.
    latent[, constant] <- latent[first, constant, drop = FALSE]
    if (!is.null(effects)) {
      for (index in seq_len(dimension)) {
        latent[, index] <- stats::qnorm((rank(latent[, index]) - .5) / size)
      }
    }
    for (index in seq_along(other)) {
      drawn[[other[[index]]]] <- draw_margin(margins[[other[[index]]]], latent[, index])
    }
  }
  rows <- seq_len(size)
  for (index in which(!fixed[unordered])) {
    group_draws[[index]] <- draw_group(index, groups, model, group_draws, rows, uniform, latent, correlation)
  }
  drawn[unordered] <- group_draws
  drawn
}
