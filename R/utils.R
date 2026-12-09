#' Handle generic request errors
#'
#' @param response HTTR response
#'
#' @importFrom httr content
#' @importFrom cli cli_abort
#'
#' @noRd
.handle_request_error <- function(response) {
  status <- response$status_code
  if (status == 401) {
    cli_abort(
      c(
        "Unauthorized.",
        "x" = "Server returned status {status}.",
        "i" = "Log in again with {.fn armadillo.login}."
      ),
      call = NULL
    )
  } else if (status == 403) {
    cli_abort(
      c("Forbidden.", "x" = "Server returned status {status}."),
      call = NULL
    )
  } else if (status >= 300) {
    message <- content(response, as = "parsed", encoding = "UTF-8")$message
    headline <- if (status == 500) {
      "Internal server error."
    } else if (status == 404 || status == 409) {
      "Request failed (status {status})."
    } else {
      "Something went wrong (status {status})."
    }
    cli_abort(c(headline, .describe_server_message(message)), call = NULL)
  }
}

#' Describe the text returned by the server as an error bullet
#'
#' @param message the message returned by the server
#' @return a cli bullet, or NULL when the server returned no text
#'
#' @noRd
.describe_server_message <- function(message) {
  if (length(message) == 0 || !nzchar(message[1])) {
    return(NULL)
  }
  c("x" = "Server returned: {message}")
}

#' Describe a supplied value for use in an error message
#'
#' @param x the value the user supplied
#' @return a formatted string: the value if it is atomic, otherwise its type
#'
#' @importFrom cli format_inline
#' @noRd
.describe_supplied <- function(x) {
  if (is.null(x)) {
    return(format_inline("{.code NULL}"))
  }
  if (is.atomic(x) && length(x) > 0) {
    return(format_inline("{.val {x}}"))
  }
  format_inline("{.obj_type_friendly {x}}")
}

#' Gets the Armadillo URL from the package's environment. If there is no URL,
#' the user is not logged in and an error is shown.
#'
#' @return the URL
#'
#' @noRd
.get_url <- function() {
  if (!exists("armadillo_url", envir = .pkgglobalenv)) {
    cli_abort(
      c(
        "You are not logged in.",
        "i" = "Log in with {.code armadillo.login('<YOUR_SERVER>')}."
      ),
      call = NULL
    )
  }
  .pkgglobalenv$armadillo_url
}

#' Gets the httr authentication header from the package's environment. If there
#' is no auth header, the user is not logged in and an error is shown.
#'
#' @return the httr authentication header
#'
#' @importFrom base64enc base64encode
#' @noRd
.get_auth_header <- function() {
  if (exists("auth_token", envir = .pkgglobalenv)) {
    c("Authorization" = paste0("Bearer ", .pkgglobalenv$auth_token))
  } else if (exists("auth_username", envir = .pkgglobalenv)) {
    encoded <- base64enc::base64encode(
      charToRaw(
        paste0(
          .pkgglobalenv$auth_username, ":",
          .pkgglobalenv$auth_password
        )
      )
    )
    c("Authorization" = paste0("Basic ", encoded))
  } else {
    cli_abort(
      c(
        "You are not logged in.",
        "i" = "Log in with {.code armadillo.login('<YOUR_SERVER>')}."
      ),
      call = NULL
    )
  }
}

#' split_and_unlist splits the provided string based on the provided separator and returns the unlisted item
#'
#' @param item_to_split string to split
#' @param separator character to split on
#' 
#' @return splitted unlisted item
#'
#' @noRd
.split_and_unlist <- function(item_to_split, separator){
  return(unlist(strsplit(item_to_split, split=separator, fixed = TRUE)))
}

## Needed to make tests work
tempfile <- NULL

