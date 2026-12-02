#' Run one diagnostic on the executor
#'
#' @param action `"info"` (environment), `"echo"` (size of the input received),
#'   `"sleep"` (wait `seconds`), `"inla"` (install and run INLA in a temporary
#'   library), `"inla_legacy"` (install INLA 23.04.24, which needs no GDAL,
#'   GEOS or PROJ, into a library kept under /tmp, then run voi's INLA EVPPI;
#'   call asynchronously), `"inla_bin"` (permissions of the build-installed
#'   INLA programs, and a run from a copy in /tmp), `"jags"` (look for the JAGS library) or `"dynamo"` (run the
#'   hiaR DYNAMO-HIA tutorial; call asynchronously) or `"impactncd"` (resources
#'   that IMPACTncd_Engl would need; call asynchronously) or `"openmalaria"`
#'   (run the OpenMalaria release binary and some of its reference tests;
#'   call asynchronously).
#' @param seconds Seconds to wait for `action = "sleep"`.
#' @param x Any data, for `action = "echo"`.
#' @param ... Ignored.
#' @return A list of results.
#' @export
model_run <- function(action = "info", seconds = 1, x = NULL, ...) {
  switch(action,
         info = probe_info(),
         echo = probe_echo(x),
         sleep = probe_sleep(seconds),
         inla = probe_inla(),
         inla_legacy = probe_inla_legacy(),
         inla_bin = probe_inla_bin(),
         jags = probe_jags(),
         dynamo = probe_dynamo(),
         dynamo_shim = probe_dynamo(case_shim = TRUE),
         impactncd = probe_impactncd(),
         openmalaria = probe_openmalaria(),
         stop("Unknown action: ", action, call. = FALSE))
}

read_lines <- function(path) {
  if (file.exists(path)) paste(readLines(path, warn = FALSE), collapse = "\n") else NA
}

reachable <- function(url) {
  t0 <- Sys.time()
  ok <- tryCatch({
    h <- curlGetHeaders(url, timeout = 10)
    as.character(attr(h, "status"))
  }, error = function(e) paste("error:", conditionMessage(e)))
  list(url = url, status = ok, seconds = as.numeric(Sys.time() - t0, units = "secs"))
}

sh <- function(cmd) {
  tryCatch(paste(system(cmd, intern = TRUE, ignore.stderr = TRUE), collapse = "\n"),
           error = function(e) NA, warning = function(w) NA)
}

probe_info <- function() {
  ip <- utils::installed.packages()
  libs <- .libPaths()
  env <- Sys.getenv(c("R_LIBS", "R_LIBS_USER", "R_LIBS_SITE", "OMP_NUM_THREADS",
                      "HOME", "TZ", "LANG"))
  list(
    r_version = R.version.string,
    platform = R.version$platform,
    os = sh("grep '^PRETTY_NAME' /etc/os-release"),
    glibc = sh("ldd --version | head -1"),
    cores = parallel::detectCores(),
    meminfo = sh("grep -E 'MemTotal|MemAvailable' /proc/meminfo"),
    cgroup_memory_max = read_lines("/sys/fs/cgroup/memory.max"),
    cgroup_memory_v1 = read_lines("/sys/fs/cgroup/memory/memory.limit_in_bytes"),
    cgroup_cpu_max = read_lines("/sys/fs/cgroup/cpu.max"),
    disk_tmp = sh("df -h /tmp | tail -1"),
    lib_paths = libs,
    lib_writable = vapply(libs, function(p) file.access(p, 2) == 0, logical(1)),
    env = as.list(env),
    repos = as.list(getOption("repos")),
    n_packages = nrow(ip),
    has = as.list(vapply(c("remotes", "pak", "devtools", "INLA", "fmesher", "splancs", "sf",
                   "rjags", "voi", "mgcv", "earth", "dbarts", "mvtnorm", "posterior",
                   "ggplot2", "Matrix", "BCEA", "heemod"),
                 function(p) p %in% rownames(ip), logical(1))),
    inla_version = if ("INLA" %in% rownames(ip)) ip["INLA", "Version"] else NA,
    inla_lib = if ("INLA" %in% rownames(ip)) ip["INLA", "LibPath"] else NA,
    packages = paste(ip[, "Package"], ip[, "Version"], collapse = ", "),
    jags_binary = unname(Sys.which("jags")),
    network = list(reachable("https://cloud.r-project.org/src/contrib/PACKAGES"),
                   reachable("https://inla.r-inla-download.org/R/stable/src/contrib/PACKAGES"),
                   reachable("https://github.com")))
}

probe_echo <- function(x) {
  list(received_values = length(unlist(x)),
       object_bytes = as.numeric(utils::object.size(x)),
       class = class(x))
}

probe_sleep <- function(seconds) {
  t0 <- Sys.time()
  Sys.sleep(as.numeric(seconds))
  list(slept = as.numeric(Sys.time() - t0, units = "secs"))
}

# Installs INLA into a temporary library for this one container, then fits a
# tiny model, timing each step. Nothing is kept after the job ends.
probe_inla <- function() {
  lib <- file.path(tempdir(), "lib")
  dir.create(lib)
  .libPaths(c(lib, .libPaths()))
  repos <- c(INLA = "https://inla.r-inla-download.org/R/stable",
             CRAN = "https://cloud.r-project.org")
  timed <- function(expr) {
    t0 <- Sys.time()
    warns <- character(0)
    msg <- tryCatch(withCallingHandlers({ force(expr); "ok" }, warning = function(w) {
      warns <<- c(warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    }), error = function(e) conditionMessage(e))
    list(result = msg, warnings = warns,
         seconds = as.numeric(Sys.time() - t0, units = "secs"))
  }
  out <- list()
  out$install <- timed(utils::install.packages(c("INLA", "splancs"), lib = lib,
                                               repos = repos, quiet = TRUE,
                                               dependencies = c("Depends", "Imports", "LinkingTo")))
  pk <- c("INLA", "fmesher", "splancs", "sf", "units", "s2", "wk", "classInt", "sp")
  out$installed <- as.list(vapply(pk, function(p) dir.exists(file.path(lib, p)) ||
                                    p %in% rownames(utils::installed.packages()), logical(1)))
  out$system_libraries <- sh(paste("dpkg -l 2>/dev/null | awk '{print $2, $3}' |",
                                   "grep -Ei 'gdal|geos|proj|udunits|abseil|cmake|sqlite3|jags|gfortran'"))
  out$load <- timed(loadNamespace("INLA", lib.loc = c(lib, .libPaths())))
  out$fit <- timed({
    d <- data.frame(y = stats::rnorm(50), x = stats::rnorm(50))
    fit <- INLA::inla(y ~ x, data = d)
    out$fixed <- fit$summary.fixed[, "mean"]
  })
  out$inla_version <- tryCatch(as.character(utils::packageVersion("INLA", lib.loc = lib)),
                               error = function(e) NA)
  out
}

# INLA 23.04.24 is the last release before INLA imported fmesher, which
# imports sf and so needs GDAL, GEOS and PROJ, which the executor lacks. Its own
# dependencies (sp, foreach, Matrix) build without system libraries. This
# installs it into a fixed library under /tmp, which is kept so that a second
# call shows whether /tmp survives between calls, then fits a small model,
# builds an SPDE mesh, and runs voi's INLA EVPPI on voi's chemotherapy example
# next to the default GAM method.
probe_inla_legacy <- function(version = "23.04.24") {
  lib <- "/tmp/mcprobe_inla_legacy_lib"
  marker <- file.path(lib, "last_call.txt")
  previous <- list(inla_already_installed = dir.exists(file.path(lib, "INLA")),
                   voi_already_installed = dir.exists(file.path(lib, "voi")),
                   previous_call = read_lines(marker))
  dir.create(lib, showWarnings = FALSE)
  writeLines(paste(format(Sys.time(), tz = "UTC"), sh("hostname")), marker)
  .libPaths(c(lib, .libPaths()))
  cran <- "https://cloud.r-project.org"
  steps <- list()
  step <- function(name, expr) {
    t0 <- Sys.time()
    warns <- character(0)
    res <- tryCatch(withCallingHandlers(list(ok = TRUE, value = force(expr)),
                                        warning = function(w) {
                                          warns <<- c(warns, conditionMessage(w))
                                          invokeRestart("muffleWarning")
                                        }),
                    error = function(e) list(ok = FALSE, error = conditionMessage(e)))
    res$warnings <- warns
    res$seconds <- as.numeric(Sys.time() - t0, units = "secs")
    steps[[name]] <<- res[setdiff(names(res), "value")]
    res
  }
  have <- function(p) nzchar(system.file(package = p, lib.loc = .libPaths()))
  deps <- c("sp", "foreach", "splancs")
  step("install_deps", {
    miss <- deps[!vapply(deps, have, logical(1))]
    if (length(miss)) utils::install.packages(miss, lib = lib, repos = cran, quiet = TRUE)
    miss
  })
  if (!have("INLA")) {
    tarball <- file.path(tempdir(), sprintf("INLA_%s.tar.gz", version))
    old <- options(timeout = 1800)
    step("download_inla", {
      utils::download.file(sprintf("https://inla.r-inla-download.org/R/stable/src/contrib/INLA_%s.tar.gz",
                                   version), tarball, mode = "wb", quiet = TRUE)
      file.size(tarball)
    })
    options(old)
    step("install_inla", utils::install.packages(tarball, lib = lib, repos = NULL,
                                                 type = "source", quiet = TRUE))
    unlink(tarball)
  }
  step("load_inla", loadNamespace("INLA"))
  inla_info <- list(
    version = tryCatch(as.character(utils::packageVersion("INLA")), error = function(e) NA),
    binary = tryCatch(INLA::inla.getOption("inla.call"), error = function(e) conditionMessage(e)))
  fit <- step("fit", {
    set.seed(1)
    d <- data.frame(x = stats::rnorm(100))
    d$y <- 1 + 2 * d$x + stats::rnorm(100)
    INLA::inla(y ~ x, data = d)$summary.fixed[, c("mean", "sd")]
  })
  mesh <- step("mesh", {
    set.seed(2)
    loc <- cbind(stats::runif(200), stats::runif(200))
    m <- INLA::inla.mesh.2d(loc = loc, max.edge = c(0.1, 0.3), cutoff = 0.02)
    spde <- INLA::inla.spde2.matern(m, alpha = 2)
    A <- INLA::inla.spde.make.A(m, loc = loc)
    c(vertices = m$n, spde_n = spde$n.spde, A_rows = nrow(A), A_cols = ncol(A))
  })
  step("install_voi", {
    if (!have("voi")) utils::install.packages("voi", lib = lib, repos = cran, quiet = TRUE,
                                              dependencies = c("Depends", "Imports", "LinkingTo"))
    as.character(utils::packageVersion("voi"))
  })
  pars <- c("p_side_effects_t1", "p_side_effects_t2")
  evppi_inla <- step("evppi_inla", voi::evppi(voi::chemo_nb, voi::chemo_pars, pars = pars,
                                              method = "inla"))
  evppi_gam <- step("evppi_gam", voi::evppi(voi::chemo_nb, voi::chemo_pars, pars = pars,
                                            method = "gam"))
  list(previous = previous, steps = steps, inla = inla_info,
       fixed_effects = if (fit$ok) fit$value else NULL,
       mesh = if (mesh$ok) as.list(mesh$value) else NULL,
       evppi_inla = if (evppi_inla$ok) evppi_inla$value$evppi else NULL,
       evppi_gam = if (evppi_gam$ok) evppi_gam$value$evppi else NULL,
       lib_mb = as.numeric(sh(paste("du -sm", lib, "| cut -f1"))),
       disk_tmp = sh("df -h /tmp | tail -1"))
}

# INLA installed at build time (as root, in the site library) loads but its
# programs fail when jobs run as www-data. This reports the permissions of
# its program folder and what the programs print, then copies the folder to
# /tmp, makes it executable, points INLA at the copy and tries again.
probe_inla_bin <- function() {
  pkg <- system.file(package = "INLA")
  bin <- file.path(pkg, "bin", "linux", "64bit")
  run <- function(cmd) paste(suppressWarnings(system(paste(cmd, "2>&1"), intern = TRUE)),
                             collapse = "\n")
  try_inla <- function() {
    fit <- tryCatch({
      set.seed(1)
      d <- data.frame(x = stats::rnorm(100))
      d$y <- 1 + 2 * d$x + stats::rnorm(100)
      INLA::inla(y ~ x, data = d)$summary.fixed[, "mean"]
    }, error = function(e) conditionMessage(e))
    mesh <- tryCatch({
      set.seed(2)
      INLA::inla.mesh.2d(loc = cbind(stats::runif(200), stats::runif(200)),
                         max.edge = c(0.1, 0.3), cutoff = 0.02)$n
    }, error = function(e) conditionMessage(e))
    list(fit = fit, mesh = mesh)
  }
  before <- list(
    id = sh("id"),
    ls_bin = run(paste("ls -la", shQuote(bin), "| head -20")),
    ls_first = run(paste("ls -la", shQuote(file.path(bin, "first")), "| head -8")),
    inla_call = INLA::inla.getOption("inla.call"),
    fmesher_call = INLA::inla.getOption("fmesher.call"),
    inla_call_x = file.access(INLA::inla.getOption("inla.call"), 1) == 0,
    fmesher_call_x = file.access(INLA::inla.getOption("fmesher.call"), 1) == 0,
    inla_version_out = substr(run(paste(shQuote(INLA::inla.getOption("inla.call")), "-V")), 1, 800),
    fmesher_out = substr(run(paste(shQuote(INLA::inla.getOption("fmesher.call")), "--help")), 1, 800))
  before$result <- try_inla()
  copy <- file.path(tempdir(), "inla_bin")
  dir.create(copy)
  ok <- file.copy(bin, copy, recursive = TRUE)
  sh(paste("chmod -R u+rwx", shQuote(copy)))
  new_bin <- file.path(copy, "64bit")
  INLA::inla.setOption(inla.call = file.path(new_bin, basename(INLA::inla.getOption("inla.call"))),
                       fmesher.call = file.path(new_bin, basename(INLA::inla.getOption("fmesher.call"))))
  after <- list(copied = ok, mb = as.numeric(sh(paste("du -sm", shQuote(copy), "| cut -f1"))),
                inla_call = INLA::inla.getOption("inla.call"),
                result = try_inla())
  list(before = before, after = after)
}

probe_jags <- function() {
  list(jags_binary = unname(Sys.which("jags")),
       libjags = sh("ldconfig -p | grep -i jags"),
       pkg_config = sh("pkg-config --modversion jags"))
}

# Runs the hiaR tutorial ("Introduction to hiaR", hiaR commit 6ba62ff) on the
# executor: installs hiaR into a temporary library, downloads RIVM's Linux
# build of the DYNAMO-HIA engine with hiaR's own download function, runs the
# Dutch smoking / lung cancer example and returns the first rows of the
# results with each step's timing and error. Nothing is kept after the job.
probe_dynamo <- function(release_tag = "v3.0.0-beta.1",
                         hiar_ref = "6ba62ff56308486c457ed53019cfd2c280e087be",
                         case_shim = FALSE) {
  lib <- file.path(tempdir(), "dynamo_lib")
  dir.create(lib, showWarnings = FALSE)
  .libPaths(c(lib, .libPaths()))
  steps <- list()
  step <- function(name, expr) {
    t0 <- Sys.time()
    res <- tryCatch(list(ok = TRUE, value = force(expr)),
                    error = function(e) list(ok = FALSE, error = conditionMessage(e)))
    res$seconds <- as.numeric(Sys.time() - t0, units = "secs")
    steps[[name]] <<- res[setdiff(names(res), "value")]
    res
  }
  step("install_hiaR", remotes::install_github("Dynamo-HIA/hiaR", ref = hiar_ref, lib = lib,
                                               upgrade = "never", build_vignettes = FALSE,
                                               quiet = TRUE, repos = "https://cloud.r-project.org"))
  if (!steps$install_hiaR$ok) return(list(steps = steps))
  hia <- asNamespace("hiaR")
  temp_dir <- tempfile("dynamo")
  dir.create(temp_dir)
  sim <- "Netherlands_Smoking_Intervention"
  step("configure", {
    fs::dir_copy(system.file("extdata", "example-nl", package = "hiaR", lib.loc = lib),
                 temp_dir, overwrite = TRUE)
    smoking <- hia$configure_risk_factor(name = "Smoking_cat3",
      transition_filename = "NL_RF_smoking_Transitions_Netto",
      prevalence_filename = "NL_RF_smoking_cat3_Prev_V1")
    lung <- hia$configure_disease(name = "Lung_Cancer",
      prevalence_filename = "NL_disease_LungCa_Prev_V2",
      incidence_filename = "NL_disease_LungCa_Inc_V2",
      excess_mortality_filename = "NL_disease_LungCa_ExecMor_V2",
      disability_weights_filename = "NL_disease_LungCa_DALY_V1")
    rr <- hia$configure_relative_risk(index = 0, from = "Smoking_cat3", to = "Lung_Cancer",
      relative_risk_filename = "RR_to_LungCa-Smoking_cat3")
    scen <- hia$configure_scenario(name = "All_Never_Smokers",
      transition_filename = "NL_RF_smoking_Transitions_Netto",
      prevalence_filename = "RF_smoking_cat_All_Never_Smokers_Prev")
    hia$create_simulation_dir(simulation_name = fs::path(temp_dir, "Simulations", sim),
      population_name = "Netherlands", has_newborns = TRUE, starting_year = 2010,
      number_of_years = 10, population_size = 10, min_age = 0, max_age = 95, time_step = 1,
      ref_scenario_name = "Netherlands_Reference_Scenario", random_seed = 42,
      scenarios = list(scen), diseases = list(lung), risk_factors = smoking,
      relative_risks = list(rr))
    write(sim, fs::path(temp_dir, "simulation_names.txt"))
  })
  step("download_engine", hia$download_github_release(
    repo_url = "https://github.com/Dynamo-HIA/dynamo-hia", release_tag = release_tag,
    dest_dir = temp_dir))
  exe <- file.path(temp_dir, Sys.getenv("DYNAMO_HIA_PATH"))
  engine <- list(path = Sys.getenv("DYNAMO_HIA_PATH"), exists = file.exists(exe),
                 executable = file.access(exe, 1) == 0,
                 runtime_release = read_lines(file.path(dirname(dirname(exe)), "lib", "runtime", "release")))
  # Optional: the engine opens some folders in lower case (e.g. "prevalences")
  # while the data use capitals ("Prevalences"); Windows and macOS ignore
  # case, Linux does not. Add a lower-case symbolic link next to every folder
  # and file with capitals in its name (data and simulation folders only).
  shims <- 0L
  if (case_shim) step("case_shim", {
    for (d in c("Reference_Data", "Simulations")) {
      paths <- c(file.path(temp_dir, d), list.files(file.path(temp_dir, d), recursive = TRUE,
                                                    full.names = TRUE, include.dirs = TRUE))
      for (p in rev(paths)) {
        b <- basename(p); lb <- tolower(b); target <- file.path(dirname(p), lb)
        if (b != lb && !file.exists(target)) { file.symlink(b, target); shims <- shims + 1L }
      }
    }
    shims
  })
  step("run_engine", withr::with_dir(temp_dir, hia$run_dynamo_hia("simulation_names.txt", exe)))
  sim_dir <- file.path(temp_dir, "Simulations", sim)
  files <- list.files(temp_dir, recursive = TRUE, include.dirs = FALSE)
  files <- files[!grepl("^DYNAMO-HIA/|Reference_Data/", files)]
  pop <- step("load_batchoutput", hia$load_simulation_results(temp_dir, sim, type = "batchoutput"))
  le <- step("load_cohortLE", hia$load_simulation_results(temp_dir, sim, type = "cohortLE"))
  log_file <- file.path(temp_dir, "run_dynamo_hia.log")
  list(steps = steps, engine = engine, case_links = shims, result_files = utils::head(files, 60),
       batchoutput_head = if (pop$ok) utils::head(pop$value, 6) else NULL,
       batchoutput_rows = if (pop$ok) nrow(pop$value) else NULL,
       cohortLE_head = if (le$ok) utils::head(le$value, 6) else NULL,
       log_tail = if (file.exists(log_file)) utils::tail(readLines(log_file, warn = FALSE), 30) else NULL,
       hiaR_version = tryCatch(as.character(utils::packageVersion("hiaR", lib.loc = lib)),
                               error = function(e) NA))
}

# Checks what IMPACTncd_Engl (github.com/ChristK/IMPACTncd_Engl, data on
# Zenodo record 24362170) would need from the executor: disk space and write
# access, including the /outputs and /synthpop paths the model forces inside
# Docker; whether files survive between calls; the toolchain; which of its
# R dependencies are installed or available; and the download speed from
# Zenodo, timed on one data file that is deleted afterwards.
probe_impactncd <- function(record = "24362170", max_test_mb = 400) {
  marker <- "/tmp/mcprobe_impactncd_marker.txt"
  previous_call <- read_lines(marker)
  host <- sh("hostname")
  writeLines(paste(format(Sys.time(), tz = "UTC"), host), marker)
  dirs <- unique(c("/", "/tmp", Sys.getenv("HOME"), getwd(), tempdir(), "/outputs", "/synthpop"))
  disk <- lapply(dirs, function(d) list(
    path = d, exists = dir.exists(d),
    writable = dir.exists(d) && file.access(d, 2) == 0,
    df = if (dir.exists(d)) sh(paste("df -h", shQuote(d), "| tail -1")) else NA))
  pkgs <- c("CKutils", "arrow", "duckdb", "DBI", "igraph", "fst", "qs2", "gamlss", "dqrng",
            "wrswoR", "mc2d", "data.table", "Rcpp", "BH", "sitmo", "R6", "doParallel", "foreach",
            "parallelly", "yaml", "zip", "cowplot", "digest", "gh")
  ip <- utils::installed.packages()
  av <- tryCatch(utils::available.packages(), error = function(e) NULL)
  pk <- lapply(pkgs, function(p) list(
    package = p,
    installed = if (p %in% rownames(ip)) ip[p, "Version"] else NA,
    available = if (!is.null(av) && p %in% rownames(av)) av[p, "Version"] else NA))
  zen <- tryCatch(jsonlite::fromJSON(paste0("https://zenodo.org/api/records/", record)),
                  error = function(e) list(error = conditionMessage(e)))
  files <- if (is.data.frame(zen$files)) zen$files else NULL
  test <- NULL
  if (!is.null(files)) {
    sizes <- files$size
    ok <- which(sizes <= max_test_mb * 1e6)
    pick <- ok[which.max(sizes[ok])]
    url <- files$links$self[pick]
    dest <- tempfile(fileext = ".zip")
    old <- options(timeout = 1800)
    t0 <- Sys.time()
    status <- tryCatch(utils::download.file(url, dest, mode = "wb", quiet = TRUE, method = "libcurl"),
                       error = function(e) conditionMessage(e))
    secs <- as.numeric(Sys.time() - t0, units = "secs")
    options(old)
    got <- if (file.exists(dest)) file.size(dest) else NA
    unlink(dest)
    test <- list(file = files$key[pick], bytes_expected = sizes[pick], bytes_downloaded = got,
                 status = status, seconds = secs, mb_per_s = got / 1e6 / secs)
  }
  list(host = host, previous_call_marker = previous_call, dockerenv = file.exists("/.dockerenv"),
       github_actions = Sys.getenv("GITHUB_ACTIONS"), user = sh("id"), disk = disk,
       cores = parallel::detectCores(), meminfo = sh("grep -E 'MemTotal|MemAvailable' /proc/meminfo"),
       cmake = sh("cmake --version | head -1"), gxx = sh("g++ --version | head -1"),
       repos = as.list(getOption("repos")), packages = pk,
       zenodo = list(title = zen$metadata$title, version = zen$metadata$version,
                     n_files = if (is.null(files)) NA else nrow(files),
                     total_gb = if (is.null(files)) NA else sum(files$size) / 1e9,
                     largest_gb = if (is.null(files)) NA else max(files$size) / 1e9,
                     error = zen$error),
       download_test = test)
}
# OpenMalaria (github.com/OpenMalaria-Org/openmalaria, GPL-2.0-or-later):
# downloads the schema-49.0 Ubuntu 24.04 release binary into /tmp, supplies
# GSL and Xerces-C from the Ubuntu 24.04 packages, runs the bundled example
# scenario, then runs repository test scenarios at the same tag and compares
# them with the expected outputs (relative and absolute tolerance 1e-6, as
# util/compareOutput.py). The executor refuses a second level of child
# processes (fork: EAGAIN), so the packages are unpacked in R (ar archive,
# zstd tarball) instead of with dpkg-deb, and every command runs as a single
# process with R's own timeout. Every stage is caught, so a failure is
# reported with the stages before it.
probe_openmalaria <- function(tag = "schema-49.0",
                              tests = c("scenarioNoInterv.xml", "scenarioIRS30.xml", "scenario2ITNs.xml",
                                        "scenarioVecTest.xml", "scenarioSubPopRemoval.xml")) {
  om <- "/tmp/om49"
  dir.create(om, showWarnings = FALSE)
  res <- list()
  stage <- function(name, expr) {
    t0 <- Sys.time()
    v <- tryCatch(force(expr), error = function(e) list(error = conditionMessage(e)))
    res[[name]] <<- list(value = v, seconds = as.numeric(Sys.time() - t0, units = "secs"))
    v
  }
  # One child process: sh execs the command, output goes to a log file.
  run <- function(cmd, args = character(0), env = character(0), wd = om, timeout = 600) {
    sc <- tempfile(fileext = ".sh", tmpdir = "/tmp")
    log <- tempfile(fileext = ".log", tmpdir = "/tmp")
    writeLines(c(paste0("cd ", shQuote(wd)),
                 if (length(env)) paste("export", env),
                 paste("exec", shQuote(cmd), paste(shQuote(args), collapse = " "), ">", shQuote(log), "2>&1")), sc)
    t0 <- Sys.time()
    st <- tryCatch(withCallingHandlers(system(paste("sh", shQuote(sc)), timeout = timeout),
                                       warning = function(w) invokeRestart("muffleWarning")),
                   error = function(e) paste("error:", conditionMessage(e)))
    out <- if (file.exists(log)) readLines(log, warn = FALSE) else character(0)
    unlink(c(sc, log))
    list(status = st, seconds = as.numeric(Sys.time() - t0, units = "secs"),
         lines = length(out), tail = utils::tail(out, 12))
  }
  stage("limits", {
    pids <- list.files("/proc", pattern = "^[0-9]+$")
    uid_of <- function(p) tryCatch(sub("^Uid:\\s+(\\d+).*", "\\1",
                                       grep("^Uid:", readLines(file.path("/proc", p, "status"), warn = FALSE), value = TRUE)),
                                   error = function(e) NA)
    st <- readLines("/proc/self/status", warn = FALSE)
    list(limits = grep("processes|address space|open files", readLines("/proc/self/limits", warn = FALSE), value = TRUE),
         pids_max = read_lines("/sys/fs/cgroup/pids.max"), pids_current = read_lines("/sys/fs/cgroup/pids.current"),
         n_processes = length(pids), uids = as.list(table(vapply(pids, uid_of, character(1)))),
         self = grep("^(Uid|Threads|VmRSS|VmPeak)", st, value = TRUE),
         zstd = unname(extSoftVersion()["zstd"]),
         memory_max = read_lines("/sys/fs/cgroup/memory.max"))
  })
  base <- paste0("https://github.com/OpenMalaria-Org/openmalaria/releases/download/", tag)
  stage("download_release", {
    f <- file.path(om, "om.tar.gz")
    if (!file.exists(f)) utils::download.file(paste0(base, "/openMalaria-ubuntu-24.04.tar.gz"), f,
                                              mode = "wb", quiet = TRUE)
    utils::untar(f, exdir = om, tar = "internal")
    list(bytes = file.size(f), sha256 = unname(tools::sha256sum(f)))
  })
  files <- list.files(om, recursive = TRUE)
  hit <- files[basename(files) == "openMalaria"]
  if (!length(hit)) return(c(res, list(stop = "binary not found")))
  bin <- file.path(om, hit[1]); bindir <- dirname(bin)
  Sys.chmod(bin, "755")
  libroot <- file.path(om, "libroot")
  debs <- c("universe/g/gsl/libgsl27_2.7.1+dfsg-6ubuntu2_amd64.deb",
            "universe/g/gsl/libgslcblas0_2.7.1+dfsg-6ubuntu2_amd64.deb",
            "universe/x/xerces-c/libxerces-c3.2t64_3.2.4+debian-1.2ubuntu2_amd64.deb")
  # A .deb is an ar archive holding debian-binary, control.tar.* and data.tar.*.
  deb_data <- function(deb) {
    con <- file(deb, "rb"); on.exit(close(con))
    if (!identical(readChar(con, 8, useBytes = TRUE), "!<arch>\n")) stop("not an ar archive")
    repeat {
      h <- readBin(con, "raw", 60)
      if (length(h) < 60) stop("no data.tar member")
      name <- sub("/$", "", trimws(rawToChar(h[1:16])))
      size <- as.numeric(trimws(rawToChar(h[49:58])))
      body <- readBin(con, "raw", size)
      if (size %% 2 == 1) readBin(con, "raw", 1)
      if (startsWith(name, "data.tar")) return(list(name = name, body = body))
    }
  }
  stage("fetch_libs", {
    dir.create(libroot, showWarnings = FALSE)
    lapply(debs, function(d) tryCatch({
      f <- file.path(om, basename(d))
      if (!file.exists(f)) utils::download.file(paste0("http://archive.ubuntu.com/ubuntu/pool/", d), f,
                                                mode = "wb", quiet = TRUE)
      m <- deb_data(f)
      tarf <- file.path(om, paste0(basename(d), ".tar"))
      how <- if (grepl("\\.zst$", m$name)) {
        tryCatch({ writeBin(memDecompress(m$body, "zstd"), tarf); "memDecompress zstd" },
                 error = function(e) {
                   # Frames without a stored content size: stream through a zstdfile connection.
                   zf <- file.path(om, paste0(basename(d), ".tar.zst")); writeBin(m$body, zf)
                   con <- zstdfile(zf, "rb"); on.exit(close(con))
                   out <- file(tarf, "wb")
                   repeat { b <- readBin(con, "raw", 1e6); if (!length(b)) break; writeBin(b, out) }
                   close(out)
                   paste("zstdfile (memDecompress:", conditionMessage(e), ")")
                 })
      } else { writeBin(m$body, tarf); "as is" }
      utils::untar(tarf, exdir = libroot, tar = "internal")
      list(deb = basename(d), bytes = file.size(f), sha256 = unname(tools::sha256sum(f)), member = m$name, how = how)
    }, error = function(e) list(deb = basename(d), error = conditionMessage(e))))
  })
  libs <- list.files(libroot, pattern = "\\.so", recursive = TRUE, full.names = TRUE)
  res$libs <- sub(paste0(libroot, "/"), "", libs, fixed = TRUE)
  ldenv <- paste0("LD_LIBRARY_PATH=", paste(unique(dirname(libs)), collapse = ":"))
  stage("loader_trace", run(bin, env = c(ldenv, "LD_TRACE_LOADED_OBJECTS=1"), wd = bindir, timeout = 20))
  stage("version", run(bin, "--version", ldenv, bindir, 60))
  stage("example", {
    r <- run(bin, c("--scenario", "example_scenario.xml", "--resource-path", ".", "--output",
                    "example_output.txt"), ldenv, bindir, 900)
    out <- file.path(bindir, "example_output.txt")
    c(r, list(output_lines = if (file.exists(out)) length(readLines(out)) else NA))
  })
  stage("tests", {
    raw <- paste0("https://raw.githubusercontent.com/OpenMalaria-Org/openmalaria/", tag, "/test/")
    td <- file.path(om, "test"); dir.create(td, showWarnings = FALSE)
    for (f in c("densities.csv", "autoRegressionParameters.csv"))
      if (file.exists(file.path(bindir, f))) file.copy(file.path(bindir, f), td, overwrite = TRUE)
    xsd <- list.files(bindir, pattern = "^scenario_.*\\.xsd$", full.names = TRUE)
    if (length(xsd)) {
      file.copy(xsd[1], file.path(td, "scenario_current.xsd"), overwrite = TRUE)
      file.copy(xsd[1], td, overwrite = TRUE)
    }
    lapply(tests, function(nm) tryCatch({
      id <- sub("^scenario(.*)\\.xml$", "\\1", nm)
      utils::download.file(paste0(raw, nm), file.path(td, nm), quiet = TRUE)
      exp_ok <- tryCatch({ utils::download.file(paste0(raw, "expected/output", id, ".txt"),
                                                file.path(td, paste0("expected_", id, ".txt")), quiet = TRUE); TRUE },
                         error = function(e) FALSE)
      outf <- paste0("out_", id, ".txt")
      unlink(file.path(td, outf))
      r <- run(bin, c("--scenario", nm, "--resource-path", ".", "--output", outf), ldenv, td, 900)
      cmp <- NULL
      if (exp_ok && file.exists(file.path(td, outf))) {
        a <- utils::read.table(file.path(td, outf), sep = "\t")
        b <- utils::read.table(file.path(td, paste0("expected_", id, ".txt")), sep = "\t")
        key <- function(d) paste(d[[1]], d[[2]], d[[3]])
        m <- match(key(b), key(a))
        va <- a[[4]][m]; vb <- b[[4]]
        bad <- is.na(m) | !(abs(va - vb) <= 1e-6 * pmax(abs(va), abs(vb)) | abs(va - vb) <= 1e-6)
        cmp <- list(expected_rows = nrow(b), output_rows = nrow(a), mismatches = sum(bad),
                    max_abs_diff = suppressWarnings(max(abs(va - vb), na.rm = TRUE)))
      }
      list(scenario = nm, status = r$status, seconds = r$seconds, expected_found = exp_ok,
           comparison = cmp, tail = if (!identical(r$status, 0L)) r$tail else NULL)
    }, error = function(e) list(scenario = nm, error = conditionMessage(e))))
  })
  res$disk <- sh("df -h /tmp | tail -1")
  res
}
