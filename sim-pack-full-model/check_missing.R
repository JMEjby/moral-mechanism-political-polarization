# check_missing.R -------------------------------------------------------------
# Rebuilds the run queue (gen_sim_params.csv) with ONLY the sims that are
# missing entirely or short on ticks, using the full parameter record in
# gen_sim_params_fixed.csv. The runner calls this between simulation passes so
# it can re-run just the gaps until every sim is complete.
#
# A sim is "complete" when tick files 0..n_ticks all exist in outputs/raw_txt/.
# Run from the sim-pack folder (the runner sets the working directory).

options(scipen = 999)   # keep the queue free of scientific notation

fixed_file <- "gen_sim_params_fixed.csv"
queue_file <- "gen_sim_params.csv"
txt_dir    <- "outputs/raw_txt"
csv_dir    <- "outputs/raw_csv"

fixed   <- read.table(fixed_file, sep = ",", header = TRUE)
sim_ids <- fixed$sim         # column 1: sim id
n_ticks <- fixed$n_ticks     # column named n_ticks: ticks run for that sim

# which (sim, tick) tick-files currently exist
files <- list.files(txt_dir, pattern = "^Sample[0-9]+_tick[0-9]+\\.txt$")
m         <- regmatches(files, regexec("^Sample([0-9]+)_tick([0-9]+)\\.txt$", files))
have_sim  <- as.integer(vapply(m, function(x) x[2], character(1)))
have_tick <- as.integer(vapply(m, function(x) x[3], character(1)))

# a sim is incomplete if any of ticks 0..n_ticks is missing
incomplete <- vapply(seq_along(sim_ids), function(i) {
  !all(0:n_ticks[i] %in% have_tick[have_sim == sim_ids[i]])
}, logical(1))

missing <- fixed[incomplete, , drop = FALSE]

if (nrow(missing) == 0) {
  if (file.exists(queue_file)) file.remove(queue_file)
  cat(sprintf("check_missing: all %d sims complete (ticks 0-n_ticks present).\n",
              length(sim_ids)))
} else {
  cat(sprintf("check_missing: %d of %d sims missing/incomplete: %s\n",
              nrow(missing), length(sim_ids), paste(missing$sim, collapse = ", ")))

  # clear any partial output for those sims so the re-run starts clean
  for (s in missing$sim) {
    old <- c(list.files(txt_dir,
                        pattern = sprintf("^Sample%d_tick[0-9]+\\.txt$", s),
                        full.names = TRUE),
             file.path(csv_dir, sprintf("Sample%d.csv", s)))
    file.remove(old[file.exists(old)])
  }

  # rebuild the queue, headerless, in the format sim_track.R expects
  write.table(missing, queue_file, sep = ",", row.names = FALSE, col.names = FALSE)
}
