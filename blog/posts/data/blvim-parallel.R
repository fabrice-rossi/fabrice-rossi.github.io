## Timings of the post blvim-parallel.qmd: the grid of 900 models of the
## eurodist cities, computed by the two searches of grid_blvim() with 1 to 12
## workers. Their results depend on the load of the machine: they are computed
## once by this script, on an idle machine, and saved for the post, which only
## loads them. The post shows the code of the chunks "grid-setup" and
## "grid-timings" below (knitr::read_chunk()), so that it is the code that
## produced its numbers.
##
## Run from blog/posts/, with the version of blvim described by the post:
##   cd blog/posts && R_LIBS=<library with blvim> Rscript data/blvim-parallel.R
## It writes data/blvim-parallel-timings.csv (elapsed times),
## data/blvim-parallel-potentials.rds (potentials of the models, per number of
## workers) and data/blvim-parallel-session.txt (date, machine, sessionInfo()).
## Then delete _freeze/blog/posts/blvim-parallel/ and render the post: freeze
## does not see a change of these files.

stopifnot(file.exists("blvim-parallel.qmd"))
load_before <- readLines("/proc/loadavg") ## the machine must be idle
library(blvim)

## ---- grid-setup ----
eurodist_matrix <- as.matrix(eurodist) ## in km
production <- rep(1, 21)
alphas <- seq(1.05, 1.75, length.out = 30)
betas <- 1 / seq(50, 750, length.out = 30)

## ---- grid-timings ----
workers <- c(1, 2, 4, 8, 12)
timings <- NULL
potentials <- list()
for (w in workers) {
  if (w == 1) {
    future::plan(future::sequential)
  } else {
    future::plan(future::multisession, workers = w)
  }
  set.seed(0)
  random_time <- system.time(
    random_models <- grid_blvim(eurodist_matrix, production, alphas, betas,
      blvim_initialise(n = 100),
      bipartite = FALSE, iter_max = 4000, shared_start = TRUE
    )
  )
  set.seed(0)
  greedy_time <- system.time(
    greedy_models <- grid_blvim(eurodist_matrix, production, alphas, betas,
      bipartite = FALSE, iter_max = 4000, search = "greedy"
    )
  )
  timings <- rbind(timings, data.frame(
    workers = w,
    search = c("100 random starts", "greedy search"),
    time = c(random_time[["elapsed"]], greedy_time[["elapsed"]])
  ))
  potentials[[as.character(w)]] <- list(
    random = sapply(random_models, sim_potential),
    greedy = sapply(greedy_models, sim_potential)
  )
}
future::plan(future::sequential)

## ---- save ----
write.csv(timings, "data/blvim-parallel-timings.csv", row.names = FALSE)
saveRDS(potentials, "data/blvim-parallel-potentials.rds")
writeLines(
  c(
    paste("Date:", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")),
    grep("^(Model name|Thread|Core|Socket)",
      system2("lscpu", stdout = TRUE, env = "LC_ALL=C"),
      value = TRUE
    ),
    paste("Power profile:", tryCatch(
      system2("powerprofilesctl", "get", stdout = TRUE),
      error = function(e) "unknown"
    )),
    paste("Load average before the run:", load_before),
    "",
    capture.output(sessionInfo())
  ),
  "data/blvim-parallel-session.txt"
)
