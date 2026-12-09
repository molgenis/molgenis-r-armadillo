#' Login
#'
#' Interactively obtains an access token and uses it to create a session token
#' for an Armadillo Service
#'
#' @param armadillo URL of the Armadillo server,
#'
#' @return the access token
#'
#' @examples
#' \dontrun{
#' armadillo.login(
#'   "https://armadillo.dev.molgenis.org"
#' )
#' armadillo.login("http://localhost:8080")
#' }
#'
#' @export
armadillo.login <- function(armadillo) { # nolint
  token <- .get_token(armadillo)

  assign("armadillo_url", armadillo, envir = .pkgglobalenv)
  assign("auth_token", token, envir = .pkgglobalenv)

  .check_admin(armadillo)

  invisible(token)
}

#' Login with username / password (meant for dev and test environments)
#'
#' @param armadillo URL of the Armadillo server
#' @param username the username
#' @param password the password
#'
#' @examples
#' \dontrun{
#' armadillo.login(
#'   "https://armadillo.dev.molgenis.org", "admin", "admin"
#' )
#' armadillo.login("http://localhost:8080", "admin", "admin")
#' }
#'
#' @export
armadillo.login_basic <- function(armadillo, username, password) { # nolint
  assign("armadillo_url", armadillo, envir = .pkgglobalenv)
  assign("auth_username", username, envir = .pkgglobalenv)
  assign("auth_password", password, envir = .pkgglobalenv)

  .check_admin(armadillo)
}

#' @rdname MolgenisArmadillo-defunct
#' @section `armadillo.get_token`:
#' `r lifecycle::badge("defunct")`
#'
#' For `armadillo.get_token`, use
#' \code{DSMolgenisArmadillo::armadillo.get_credentials()} instead.
#'
#' @export
armadillo.get_token <- function(server) { # nolint
  .Defunct(
    new = "armadillo.get_credentials",
    msg = paste(
      "'armadillo.get_token()' is defunct. Use 'armadillo.get_credentials()' instead.",
      "\n\nExample usage:",
      "\n  credentials <- armadillo.get_credentials(server)",
      "\n  builder$append(token = credentials@access_token, ...)"
    )
  )
}

#' Get access token for an Armadillo server
#'
#' @param server the URL of the Armadillo server
#'
#' @return The access token string
#'
#' @importFrom MolgenisAuth discover device_flow_auth
#'
#' @noRd
.get_token <- function(server) {
  auth_info <- .get_info(server)$auth
  endpoint <- MolgenisAuth::discover(auth_info$issuerUri)
  credentials <- MolgenisAuth::device_flow_auth(
    endpoint,
    auth_info$clientId
  )
  return(credentials$access_token)
}

#' Fetch server info
#'
#' Retrieves server info from Armadillo server's info endpoint
#'
#' @return structured list with info items
#'
#' @noRd
.get_info <- function(armadillo_server) {
  info_url <- armadillo_server
  urltools::path(info_url) <- "actuator/info"
  response <- httr::GET(info_url)
  httr::stop_for_status(response, task = "fetch server info")
  return(httr::content(response))
}

#' Check if the logged-in user has admin privileges
#'
#' Calls the admin-only /access/projects endpoint. If the server returns 403,
#' the user is not an admin and an error is raised.
#'
#' @param armadillo URL of the Armadillo server
#'
#' @noRd
.check_admin <- function(armadillo) {
  response <- httr::GET(
    url = armadillo,
    path = "/access/projects",
    config = httr::add_headers(.get_auth_header())
  )
  if (response$status_code == 401 || response$status_code == 403) {
    cli_abort(
      c(
        "User doesn't have admin permissions on this server.",
        "x" = "{.url {armadillo}} returned status {response$status_code}."
      ),
      call = NULL
    )
  }
}
