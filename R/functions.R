# Helper functions used in other scripts

cv <- function(x, na.rm = FALSE) {
  m <- mean(x, na.rm = na.rm)
  s <- sd(x, na.rm = na.rm)
  s / m
}

cp_trends <- function(x, cp) {
  n <- cp@cpts

  intslopes <- lapply(seq_along(n), \(iii) {
    test <- iii == 1
    if (test) {
      #if its the first part
      start <- 1
      end <- n[iii]
    } else {
      start <- n[iii - 1] + 1
      end <- n[iii]
    }
    ind <- start:end

    cpslp <- trend::sens.slope(x[ind])[1:3]

    tbl <- cpslp |>
      as_tibble() |>
      mutate(
        start = start,
        end = end,
        mean = cp@param.est$mean[iii],
        var = cp@param.est$variance[iii],
        .before = 1
      )
    return(tbl)
  }) %>%
    do.call(rbind, .)

  names(intslopes) <- c(
    "start",
    "end",
    "mean",
    "variance",
    "slope",
    "statistic",
    "slope_pval"
  )

  return(intslopes)
}

# created with Github Copilot
classify_trend_pair_str <- function(v1, v2, zero_tol = 0, rel_equal = 0.05) {
  near0 <- function(x) abs(x) <= zero_tol
  sgn <- function(x) ifelse(near0(x), 0L, sign(x))

  s1 <- sgn(v1)
  s2 <- sgn(v2)

  # Both essentially zero
  if (s1 == 0L && s2 == 0L) {
    return("Constant 0")
  }

  # New classes: move from nonzero to near-zero
  if (s1 < 0L && s2 == 0L) {
    return("Improving stopped")
  }
  if (s1 > 0L && s2 == 0L) {
    return("Worsening stopped")
  }

  # True sign changes
  if (s1 > 0L && s2 < 0L) {
    return("Sign change: + to -")
  }
  if (s1 < 0L && s2 > 0L) {
    return("Sign change: - to +")
  }

  # Borrow sign if one is near-zero (for accel/decel block logic)
  s1_eff <- if (s1 == 0L) s2 else s1
  s2_eff <- if (s2 == 0L) s1 else s2

  # Threshold for "approximately the same"
  same_thr <- max(zero_tol, rel_equal * max(abs(v1), abs(v2)))
  equalish <- abs(v2 - v1) <= same_thr

  # Both positive
  if (s1_eff > 0L && s2_eff > 0L) {
    if (equalish) {
      return("Constant +")
    }
    if (v2 > v1) {
      return("Accelerating +")
    }
    return("Decelerating +")
  }

  # Both negative
  if (s1_eff < 0L && s2_eff < 0L) {
    if (equalish) {
      return("Constant -")
    }
    if (v2 < v1) {
      return("Accelerating -")
    } # more negative
    return("Decelerating -") # less negative (closer to zero)
  }

  # Fallback when one is near-zero but not a true sign change
  if (s2_eff > 0L) {
    if (equalish) {
      return("Constant +")
    }
    if (v2 > v1) return("Accelerating +") else return("Decelerating +")
  } else if (s2_eff < 0L) {
    if (equalish) {
      return("Constant -")
    }
    if (v2 < v1) return("Accelerating -") else return("Decelerating -")
  }

  "Constant 0"
}


slope_change <- function(
  slp,
  compare = "last",
  zero_tol = 0,
  rel_equal = 0.05
) {
  test <- length(slp) == 1
  if (test) {
    if (slp > zero_tol) {
      return("Constant +")
    } else if (slp <= zero_tol && slp >= -zero_tol) {
      return("Constant 0")
    } else if (slp < -zero_tol) {
      return("Constant -")
    }
  }

  out <- rep(NA, length(slp))

  if (compare == "last") {
    for (i in 2:length(slp)) {
      out[i] <- classify_trend_pair_str(
        slp[i - 1],
        slp[i],
        zero_tol = zero_tol,
        rel_equal = rel_equal
      )
    }
  } else if (compare == "start") {
    for (i in 2:length(slp)) {
      out[i] <- classify_trend_pair_str(
        slp[1],
        slp[i],
        zero_tol = zero_tol,
        rel_equal = rel_equal
      )
    }
  } else {
    stop("compare must be either 'start' or 'last'")
  }

  return(out)
}


slope_change <- compiler::cmpfun(slope_change)

# CLASSIFY WQ
r_continuous_class <- function(x, what, na.rm = TRUE) {
  if (what == "organic") {
    lim = c(0, 2, 4, 8, 15)
    class = 1:5
  } else if (what == "pathogen") {
    lim = c(0, 1, 10, 100, 1000)
    class = 1:5
  } else if (what == "salinity") {
    lim = c(0, 300, 600, 900, 1200)
    class = 1:5
  }

  out <- round(approx(lim, class, x, yright = 5, n = 100, rule = 1:2)$y, 2)
  # out[is.na(out)] <- 5
  return(out)
}

# https://stackoverflow.com/questions/2602583/geometric-mean-is-there-a-built-in
gm_mean = function(x, na.rm = TRUE, zero.propagate = FALSE) {
  if (all(is.na(x))) {
    return(NA)
  }
  if (any(x < 0, na.rm = TRUE)) {
    return(NaN)
  }
  if (zero.propagate) {
    if (any(x == 0, na.rm = TRUE)) {
      return(0)
    }
    exp(mean(log(x), na.rm = na.rm))
  } else {
    exp(sum(log(x[x > 0]), na.rm = na.rm) / length(x))
  }
}


gm_mean_elem <- function(..., na.rm = TRUE, zero.propagate = FALSE) {
  # Collect inputs: can pass multiple vectors, or a single list/matrix/data.frame
  args <- list(...)
  if (length(args) == 1L) {
    a <- args[[1]]
    if (is.matrix(a)) {
      M <- a
    } else if (is.data.frame(a)) {
      M <- as.matrix(a)
    } else if (is.list(a)) {
      lens <- lengths(a)
      if (length(unique(lens)) != 1L) {
        stop("All inputs must have the same length.")
      }
      M <- do.call(cbind, a)
    } else {
      stop("Provide multiple vectors, or a list/matrix/data.frame of vectors.")
    }
  } else {
    lens <- lengths(args)
    if (length(unique(lens)) != 1L) {
      stop("All inputs must have the same length.")
    }
    M <- do.call(cbind, args)
  }

  # Rows = positions, Cols = input vectors
  n <- ncol(M)
  res <- rep(NA_real_, nrow(M))

  # 1) Negative values -> NaN (per position) if any negative present
  neg_any <- apply(M, 1, function(v) any(v < 0, na.rm = TRUE))
  res[neg_any] <- NaN

  # 2) Handle the rest
  idx <- !neg_any
  if (any(idx)) {
    V <- M[idx, , drop = FALSE]

    if (zero.propagate) {
      # If any zero present (ignoring NAs), return 0 for that position
      zero_any <- apply(V, 1, function(v) any(v == 0, na.rm = TRUE))
      all_na <- apply(V, 1, function(v) all(is.na(v)))

      rr <- rep(NA_real_, nrow(V))
      # Positions with zeros and not all NA -> 0
      rr[zero_any & !all_na] <- 0

      # Positions without zeros and not all NA -> exp(mean(log(v)))
      to_compute <- !zero_any & !all_na
      if (any(to_compute)) {
        vv <- V[to_compute, , drop = FALSE]
        rr[to_compute] <- apply(vv, 1, function(v) {
          exp(mean(log(v), na.rm = na.rm))
        })
      }

      res[idx] <- rr
    } else {
      # Exclude zeros from the log, divide by total number of vectors (to mimic original)
      res[idx] <- apply(V, 1, function(v) {
        exp(sum(log(v[v > 0]), na.rm = na.rm) / n)
      })
    }
  }

  res
}


#created with Github Copilot
impute_by_month_mean <- function(x, start_month = 1, warn_all_na = TRUE) {
  if (!is.numeric(x)) {
    stop("'x' must be numeric.")
  }
  if (!is.numeric(start_month) || start_month < 1 || start_month > 12) {
    stop("'start_month' must be an integer 1..12 (1 = Jan).")
  }

  # Assign each element to a month 1..12 based on position and starting month
  grp <- ((seq_along(x) - 1 + (start_month - 1)) %% 12) + 1

  # Compute per-month means, ignoring NAs (months with all NA -> NA)
  means <- tapply(x, grp, function(v) {
    if (all(is.na(v))) NA_real_ else mean(v, na.rm = TRUE)
  })

  # Optional warning if some months have no observed values
  if (warn_all_na && any(is.na(means))) {
    missing_months <- which(is.na(means))
    warning(sprintf(
      "No non-NA values for month(s): %s. Corresponding NAs remain NA.",
      paste(month.abb[missing_months], collapse = ", ")
    ))
  }

  # Map each position to its month mean and replace NAs
  x_filled <- x
  nas <- is.na(x_filled)
  if (any(nas)) {
    replacement <- means[as.character(grp)] # tapply names are the month numbers
    x_filled[nas] <- replacement[nas]
  }
  x_filled
}


cor_complete <- function(x, y = NULL, method = "pearson", ...) {
  out <- tryCatch(
    cor(x, y, use = "complete.obs", method = method, ...),
    error = function(e) {
      if (grepl("no complete element pairs|no complete cases", e$message)) {
        return(NA_real_)
      } else {
        stop(e)
      }
    }
  )

  out
}


safe_xicor <- function(x, y, ...) {
  tryCatch(XICOR::xicor(x, y, ...), error = function(e) NA_real_)
}
