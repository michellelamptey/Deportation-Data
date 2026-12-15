# Multi-column checks (A + B -> C & exact linear combinations)
# helper functions used inside find_redundant()

# Build one id per (A, B) combo, then check that each id has only one value of C.
pair_determines <- function(df, a, b, targets, min_avg_group) {
  ab_ok <- !is.na(df[[a]]) & !is.na(df[[b]])
  key   <- vctrs::vec_group_id(df[c(a, b)])
  map_lgl(targets, \(target) {
    ok     <- ab_ok & !is.na(df[[target]])
    if (!any(ok)) return(NA)
    groups <- key[ok]
    response <- df[[target]][ok]
    # Most candidates fail early. A prefix can disprove the dependency, never prove it.
    portion <- seq_len(min(1000L, length(groups)))
    if (any(response[portion] != response[match(groups[portion],groups[portion])])) return(FALSE)
    first <- match(groups,groups)
    if (length(groups)/sum(first==seq_along(groups)) < min_avg_group) return(NA)
    all(response==response[first])



  })
}

find_combo_dependencies <- function(df, low_card, constant_cols, fd_all,
                                    min_avg_group, sample_n) {
  fd_df  <- if (nrow(df) > sample_n) slice_sample(df, n = sample_n) else df
  cand   <- setdiff(low_card, constant_cols)
  single <- paste(fd_all$a, fd_all$b)

  # skip pairs where one column already determines the other (A + B is then just A)
  pairs <- combn(cand, 2, simplify = FALSE) |>
    discard(\(p) paste(p[1], p[2]) %in% single || paste(p[2], p[1]) %in% single)

  hits <- map(pairs, \(p) {
    # skip targets that A or B already determines on its own
    targets <- setdiff(cand, p)
    targets <- targets[!paste(p[1], targets) %in% single &
                         !paste(p[2], targets) %in% single]
    if (length(targets) == 0) return(NULL)
    tibble(a = p[1], b = p[2], c = targets,
           holds = pair_determines(fd_df, p[1], p[2], targets, min_avg_group))
  }) |>
    list_rbind()
  if (nrow(hits) == 0) return(tibble(a = character(), b = character(), c = character()))
  hits <- hits |>
    filter(holds %in% TRUE) |>
    select(a, b, c)

  # re-check hits on the full data
  if (nrow(hits) > 0 && nrow(fd_df) < nrow(df)) {
    hits <- hits |>
      filter(pmap_lgl(list(a, b, c), \(a, b, c)
                      isTRUE(pair_determines(df, a, b, c, min_avg_group))))
  }
  hits
}

# Exact linear dependencies (date & logical converted to numeric) --> they make lm/glm functions return NA coefficients
find_linear_dependencies <- function(df, max_na, sample_n) {
  X <- df |>
    (\(d) if (nrow(d) > sample_n) slice_sample(d, n = sample_n) else d)() |>
    mutate(across(where(\(x) inherits(x, c("POSIXct", "Date", "difftime"))), as.numeric),
           across(where(is.logical), as.numeric)) |>
    select(where(is.numeric)) |>
    select(where(\(x) mean(is.na(x)) <= max_na)) |>
    drop_na()
  X <- X[, map_lgl(X, \(x) sd(x) > 0), drop = FALSE]

  empty <- tibble(dependent = character(), depends_on = character())
  if (ncol(X) < 2 || nrow(X) <= ncol(X)) return(empty)

  X <- scale(as.matrix(X))
  q <- qr(X, tol = 1e-7)
  if (q$rank == ncol(X)) return(empty)

  indep <- colnames(X)[q$pivot[seq_len(q$rank)]]
  dep   <- colnames(X)[q$pivot[(q$rank + 1):ncol(X)]]
  map(dep, \(d) {
    b <- lm.fit(X[, indep, drop = FALSE], X[, d])$coefficients
    tibble(dependent = d, depends_on = paste(names(b)[abs(b) > 1e-6], collapse = " + "))
  }) |>
    list_rbind()
}
