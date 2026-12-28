# Load test fixtures so all test files can call make_*() directly
source(system.file("examples", "data.R", package = "reach.viz"))

# A device that writes nowhere, closed when the test ends.
quiet_device <- function(env = parent.frame()) {
  grDevices::pdf(NULL)
  device <- grDevices::dev.cur()
  do.call(on.exit, list(bquote(grDevices::dev.off(.(device))), add = TRUE), envir = env)
}
