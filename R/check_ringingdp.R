# Check that an object is a Ringing Data Package object, not that its data are valid
check_ringingdp <- function(x, call = caller_env()) {
  if (!inherits(x, "ringingdp")) {
    cli::cli_abort(
      c(
        "{.arg x} must be a Ringing Data Package object.",
        "i" = "Create one with {.fun read_ringingdp} or {.fun create_ringingdp}."
      ),
      class = "ringingdp_error_object_invalid",
      call = call
    )
  }
  frictionless::check_package(x)
  invisible(x)
}
