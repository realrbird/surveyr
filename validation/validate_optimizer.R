# Compare svy_rake_optimize() in the legacy (0.0.0.9000) and new versions of
# surveyr on the same prepared data, targets and base weights.
#
# Run this on Posit Workbench in a fresh R session. It runs each version in its
# own background R process (via callr), so both can be compared without
# restarting. Nothing is installed into your normal library.
#
# One-time setup (each version in its own folder):
#   dir.create("~/lib-surveyr-old", showWarnings = FALSE)
#   dir.create("~/lib-surveyr-new", showWarnings = FALSE)
#   pak::pkg_install(c("pewresearch/pewmethods", "realrbird/surveyr@legacy"),
#                    lib = "~/lib-surveyr-old")
#   pak::pkg_install("realrbird/surveyr@optimize-fit", lib = "~/lib-surveyr-new")
#
# Inputs: save the prepared data frame and the target list with saveRDS()
# from your October and November weighting scripts, at the point where they
# are passed to svy_rake_optimize(). The targets must be in the legacy form
# (a named list of tibbles: a factor column named for the variable, plus
# Freq summing to 100), which both versions accept.

# ---- settings: edit these --------------------------------------------------

runs <- list(
  october = list(
    data    = "october_prepared.rds",
    targets = "october_targets.rds",
    base_weight = "initial_weight",
    limits  = list(max_deff = 2)
  ),
  november = list(
    data    = "november_prepared.rds",
    targets = "november_targets.rds",
    base_weight = "initial_weight",
    limits  = list(max_deff = 2)
  )
)
old_lib <- path.expand("~/lib-surveyr-old")
new_lib <- path.expand("~/lib-surveyr-new")
out_dir <- "optimizer_validation"

# ---- run ---------------------------------------------------------------------

stopifnot(requireNamespace("callr", quietly = TRUE))
dir.create(out_dir, showWarnings = FALSE)

run_version <- function(lib, legacy, data_path, targets_path, base_weight, limits) {
  callr::r(
    function(legacy, data_path, targets_path, base_weight, limits) {
      suppressMessages(library(surveyr))
      df <- readRDS(data_path)
      tg <- readRDS(targets_path)
      args <- c(list(df, tg, base_weight = base_weight), limits)
      secs <- system.time(
        if (legacy) {
          invisible(utils::capture.output(
            w <- suppressMessages(suppressWarnings(do.call(svy_rake_optimize, args)))
          ))
        } else {
          w <- do.call(svy_rake_optimize, args)
        }
      )[["elapsed"]]
      list(weights = as.numeric(w), secs = secs,
           version = as.character(utils::packageVersion("surveyr")))
    },
    args = list(legacy, data_path, targets_path, base_weight, limits),
    libpath = c(lib, .libPaths())
  )
}

# Statistics and target gaps are computed with the new version for both
# weight vectors, so they use the same definitions.
summarise_weights <- function(w, df, tg, label, secs, version) {
  callr::r(
    function(w, df, tg, label, secs, version) {
      suppressMessages(library(surveyr))
      w <- w * length(w) / sum(w)
      s <- svy_stats(w, conf_level = 0.95, p = 0.5)
      cp <- svy_comps(df, tg, weights = w)
      list(
        summary = data.frame(
          weights = label, version = version, n = s$n, deff = s$deff, ess = s$ess,
          moe_pp = s$moe, wt_ratio = s$wt_ratio, min = s$min, max = s$max,
          max_abs_gap_pp = max(abs(cp$target_wt_diff)),
          mean_abs_gap_pp = mean(abs(cp$target_wt_diff)), seconds = secs
        ),
        comps = cbind(weights = label, as.data.frame(cp))
      )
    },
    args = list(w, df, tg, label, secs, version),
    libpath = c(new_lib, .libPaths())
  )
}

all_summary <- list()
for (nm in names(runs)) {
  r <- runs[[nm]]
  message("Running ", nm, " ...")
  df <- readRDS(r$data)
  tg <- readRDS(r$targets)

  old <- run_version(old_lib, TRUE,  r$data, r$targets, r$base_weight, r$limits)
  new <- run_version(new_lib, FALSE, r$data, r$targets, r$base_weight, r$limits)

  so <- summarise_weights(old$weights, df, tg, "legacy", old$secs, old$version)
  sn <- summarise_weights(new$weights, df, tg, "new",    new$secs, new$version)

  w_old <- old$weights * length(old$weights) / sum(old$weights)
  summ <- rbind(so$summary, sn$summary)
  summ$run <- nm
  summ$max_abs_weight_diff <- max(abs(w_old - new$weights))
  all_summary[[nm]] <- summ

  utils::write.csv(rbind(so$comps, sn$comps),
                   file.path(out_dir, paste0(nm, "_target_differences.csv")), row.names = FALSE)
  saveRDS(list(legacy = w_old, new = new$weights),
          file.path(out_dir, paste0(nm, "_weights.rds")))
}

summary_tbl <- do.call(rbind, all_summary)
summary_tbl <- summary_tbl[c("run", setdiff(names(summary_tbl), "run"))]
utils::write.csv(summary_tbl, file.path(out_dir, "summary.csv"), row.names = FALSE)
print(summary_tbl, digits = 4, row.names = FALSE)
message("Results written to ", normalizePath(out_dir))
