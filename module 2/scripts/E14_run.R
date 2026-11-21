# Exercise 14 a) and c) - Runs the course scripts reducload_cost.R (reduced load
# approximation) and prodbound.R (product bound), unchanged, for each step of the
# trial-and-error search. Only their input lines (LinkCapacities, Flows) are
# replaced in memory.
# Usage : Rscript E14_run.R

HELPER_DIR <- "../scripts_helper/circnets"   # folder with reducload_cost.R, prodbound.R, erlB.R

# ---- Locate this script's folder and the course scripts --------------------
file_arg    <- grep("^--file=", commandArgs(FALSE), value = TRUE)
script_path <- gsub("~+~", " ", sub("^--file=", "", file_arg), fixed = TRUE)  # Rscript encodes spaces as ~+~
script_dir  <- if (length(file_arg)) dirname(normalizePath(script_path)) else getwd()
helper_dir  <- normalizePath(file.path(script_dir, HELPER_DIR), mustWork = TRUE)

# Links: 1: 1-2, 2: 2-3, 3: 1-4, 4: 2-4, 5: 4-3   (costs set in reducload_cost.R)
# ---- Run a course script with other capacities and routes ------------------
run_course <- function(script, caps, routes) {
  code  <- readLines(file.path(helper_dir, script), warn = FALSE)
  i_cap <- grep("^LinkCapacities=", code)
  i_flw <- grep("^Flows=", code)
  i_end <- grep("^#Do not write", code) - 1
  flows <- sprintf("Flows=list(%s)", paste(sprintf("list(load=0.5,route=c(%s))",
                   sapply(routes, paste, collapse = ",")), collapse = ","))
  code[i_cap] <- sprintf("LinkCapacities=c(%s)", paste(caps, collapse = ","))
  code <- c(code[1:(i_flw - 1)], flows, code[(i_end + 1):length(code)])
  env <- new.env()
  old <- setwd(helper_dir); on.exit(setwd(old))          # scripts source("erlB.R")
  invisible(capture.output(eval(parse(text = code), envir = env)))
  list(link = env$LinkBlocking, flow = env$FlowBlocking)
}
costs <- c(500, 500, 100, 1000, 100)

# ---- Trial-and-error steps (routes as link numbers) -------------------------
steps <- list(
  list(name = "1. Script default",              caps = c(2,2,0,0,0), routes = list(1, 2, c(1,2))),
  list(name = "2. Default routes, 1% target",   caps = c(5,5,0,0,0), routes = list(1, 2, c(1,2))),
  list(name = "3. Flow 3 on 1-4-3",             caps = c(4,4,4,0,4), routes = list(1, 2, c(3,5))),
  list(name = "4. Flow 2 on 2-1-4-3",           caps = c(5,0,5,0,5), routes = list(1, c(1,3,5), c(3,5))),
  list(name = "5. Step 4 with link 1-4 = 4",    caps = c(5,0,4,0,5), routes = list(1, c(1,3,5), c(3,5))),
  list(name = "6. Step 4 with link 1-2 = 4",    caps = c(4,0,5,0,5), routes = list(1, c(1,3,5), c(3,5))))

cat("Reduced load approximation (reducload_cost.R)\n")
for (s in steps) {
  r <- run_course("reducload_cost.R", s$caps, s$routes)
  cat(sprintf("%-32s caps %-10s cost %5d | link B: %s | flow B: %s | %s\n", s$name,
              paste(s$caps, collapse = ""), sum(s$caps * costs),
              paste(sprintf("%.4f", r$link), collapse = " "),
              paste(sprintf("%.4f", r$flow), collapse = " "),
              ifelse(all(r$flow < 0.01), "OK", "fails")))
}

# ---- c) Product bound vs reduced load ---------------------------------------
cat("\nProduct bound (prodbound.R) vs reduced load\n")
for (k in c(4, 1)) {
  s  <- steps[[k]]
  rl <- run_course("reducload_cost.R", s$caps, s$routes)$flow
  pb <- run_course("prodbound.R",      s$caps, s$routes)$flow
  cat(sprintf("%-32s RL: %s | PB: %s | PB-RL rel: %s\n", s$name,
              paste(sprintf("%.5f", rl), collapse = " "), paste(sprintf("%.5f", pb), collapse = " "),
              paste(sprintf("%+.1f%%", 100 * (pb - rl) / rl), collapse = " ")))
}