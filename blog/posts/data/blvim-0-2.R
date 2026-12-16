## Timings of the post blvim-0-2.qmd: the 50 models of the 121 French cities
## for alpha = 1 and ranges of interaction from 20 to 1000 km, computed by the
## sequential quadratic programming (default algorithm) and by the projected
## gradient ascent ("gradient_z"). Their timings depend on the load of the
## machine: they are computed once by this script, on an idle machine, and
## saved for the post, which only loads them. The post shows the code of the
## chunk "alpha-one-ranges" below (knitr::read_chunk()), so that it is the code
## that produced its numbers.
##
## Run from blog/posts/, with the version of blvim described by the post:
##   cd blog/posts && R_LIBS=<library with blvim> Rscript data/blvim-0-2.R
## It writes data/blvim-0-2-timings.csv (elapsed times),
## data/blvim-0-2-iterations.csv (iterations, status and number of active
## cities of each model) and data/blvim-0-2-session.txt (date, machine,
## sessionInfo()). Then delete _freeze/blog/posts/blvim-0-2/ and render the
## post: freeze does not see a change of these files.

stopifnot(file.exists("blvim-0-2.qmd"))
load_before <- readLines("/proc/loadavg") ## the machine must be idle
library(blvim)

## as in the post
all_distances <- french_cities_distances / 1000 ## convert to km
all_production <- rep(1, 121)
start <- rep(1, 121)

## ---- alpha-one-ranges ----
ranges <- seq(20, 1000, by = 20)
sqp_time <- system.time(
  sqp_models <- grid_blvim(all_distances, all_production, 1, 1 / ranges,
    start,
    bipartite = FALSE
  )
)
gradient_time <- system.time(
  gradient_models <- grid_blvim(all_distances, all_production, 1, 1 / ranges,
    start,
    bipartite = FALSE, algorithm = "gradient_z"
  )
)
timings <- rbind(sqp = sqp_time, gradient = gradient_time)[, "elapsed"]
iterations <- data.frame(
  range = ranges,
  algorithm = rep(
    c("sequential quadratic programming", "gradient ascent"),
    each = length(ranges)
  ),
  iterations = c(
    sapply(sqp_models, sim_iterations), sapply(gradient_models, sim_iterations)
  )
)

## ---- save ----
write.csv(
  data.frame(algorithm = names(timings), time = unname(timings)),
  "data/blvim-0-2-timings.csv",
  row.names = FALSE
)
## the status and the active cities of each model, quoted in the text
models <- c(sqp_models, gradient_models)
iterations$status <- sapply(models, \(model) unclass(sim_diagnostic(model))$cd$status)
iterations$active <- sapply(models, \(model) sum(sim_active(model)))
write.csv(iterations, "data/blvim-0-2-iterations.csv", row.names = FALSE)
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
  "data/blvim-0-2-session.txt"
)
