library(terra)
library(dplyr)
library(lubridate)
library(tictoc)
library(sf)
library(exactextractr)
library(readr)

r_continuous_class <- function(x, what, na.rm = TRUE) {
  if (what == "organic") {
    lim <- c(0, 2, 4, 8, 15)
    class <- 1:5
  } else if (what == "pathogen") {
    lim <- c(0, 1, 10, 100, 1000)
    class <- 1:5
  } else if (what == "salinity") {
    lim <- c(0, 300, 600, 900, 1200)
    class <- 1:5
  }

  out <- round(approx(lim, class, x, yright = 5, n = 100, rule = 1:2)$y, 2)
  # out[is.na(out)] <- 5
  return(out)
}

# https://stackoverflow.com/questions/2602583/geometric-mean-is-there-a-built-in
gm_mean <- function(x, na.rm = TRUE, zero.propagate = FALSE) {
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

# element-wise geometric mean (github copilot)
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

# ------------------------------------------------------------------------------------
# read data

# read admin areas
admin <- read_sf("Data/polyg_wash_adm1_1990_2023_geomonly_simpl.gpkg")

# extract population
pop_rast <- rast("Data/r_pop_GHS_1985_2025_5arcmin.tif")
pop_extract <- exact_extract(
  pop_rast,
  admin,
  coverage_area = FALSE,
  include_cell = TRUE,
  include_xy = TRUE
)
pop_dates <- names(pop_rast) |> stringr::str_remove("pop") |> as.numeric()
pop_extract <- lapply(seq_along(pop_extract), \(i) {
  p <- pop_extract[[i]]

  for (ii in 1:41) {
    x <- p[[ii]]
    x <- x * p$coverage_fraction
    p[, ii] <- x
  }
  return(p)
})


# process WQ rasters
path_to_dynqual <- "data/monthly_dynqual"
files <- list.files(path_to_dynqual, full.names = TRUE, pattern = ".nc")
files <- files[!grepl("aux", files)]


# change what to either "organic", "pathogen" or "salinity" to process specific wq parameter
what <- "organic"
r <- rast(files[grepl(what, files)])
r_dates <- time(r)

tic()
r_extract <- exact_extract(
  r,
  admin,
  coverage_area = TRUE,
  include_cell = TRUE,
  include_xy = TRUE
)
toc()

tic()
r_admin <- lapply(seq_along(r_extract), \(i) {
  tbl <- as_tibble(r_extract[[i]])
  pop <- pop_extract[[i]]

  tbl <- tbl[tbl$cell %in% pop$cell, ]
  pop <- pop[pop$cell %in% tbl$cell, ]

  inds <- which(year(r_dates) %in% pop_dates)
  ts <- sapply(inds, \(ii) {
    y <- year(r_dates[ii])
    p <- pop[, which(pop_dates == y)]

    x <- pull(tbl, ii)
    naind <- is.na(x) | is.na(p)
    w <- p[!naind]
    x <- x[!naind]
    x <- r_continuous_class(x, "organic")

    m <- weighted.mean(x, w = w)
    m <- round(m, 2)
    return(m)
  })
  out <- tibble(date = r_dates[inds], !!paste0("adm_", i) := ts)
  return(out)
})
r_admin <- purrr::reduce(r_admin, left_join, by = "date")
toc() # 6-7min

names(r_admin) <- c("date", admin$adm_id)
write.csv(r_admin, "out/admin_BOD_monthly.csv")
# write.csv(r_admin, "out/admin_FC_monthly.csv")
# write.csv(r_admin, "out/admin_TDS_monthly.csv")
