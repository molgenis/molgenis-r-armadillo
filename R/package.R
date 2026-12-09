#' Install package
#'
#' Installs a user defined package into the provided profile. The package
#' is automatically whitelisted after installation. Only available during
#' development.
#'
#' @param paths the path(s) to the package(s), can be a vector or a string
#' @param profile the selected profile
#' @importFrom httr POST add_headers
#'
#' @export
armadillo.install_packages <- function(paths, profile = "default") { # nolint
  msg <- paste0(
    "You need to specify the full path(s) of the package(s);",
    "e.g. 'C:/User/test.tar.gz'"
  )
  .is_empty(msg, paths)

  response <- POST(
    url = .get_url(),
    path = "/select-profile",
    body = profile,
    config = add_headers(.get_auth_header())
  )

  if (response$status_code == 404 && profile != "default") {
    cli_abort("Profile {.val {profile}} not found.", call = NULL)
  }

  .handle_request_error(response)

  invisible(lapply(paths, .install_package))
}

#' Install an R-package
#'
#' @param path a path to one R-package
#' @importFrom httr upload_file content_type add_headers POST
#' @noRd
.install_package <- function(path) {
  file <- upload_file(path)

  cli_inform("Attempting to install package {.file {path}}.")
  response <- POST(
    url = .get_url(),
    path = "/install-package",
    body = list(file = file),
    config = c(
      content_type("multipart/form-data"),
      add_headers(.get_auth_header())
    )
  )

  if (response$status_code == 404) {
    cli_abort(
      c(
        "Endpoint doesn't exist.",
        "i" = "Is Armadillo running in development mode?"
      ),
      call = NULL
    )
  }
  .handle_request_error(response)

  cli_inform("Package {.file {path}} installed.")
}

#' Checks for empty list or character
#'
#' Stops with the supplied error message
#' when the check fails
#'
#' @noRd
.is_empty <- function(msg, value) {
  if (length(nchar(value)) > 1) {
    invisible(lapply(value, .is_empty, msg = msg))
  } else if (is.character(value)) {
    if (nchar(value) == 0) {
      cli_abort("{msg}", call = NULL)
    }
  } else {
    cli_abort(
      c(
        "Package path must be a character vector.",
        "x" = "Datatype of package should be character: [{value}] is type of [{typeof(value)}]."
      ),
      call = NULL
    )
  }
}
