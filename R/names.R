#' Change bucketname to readable bucket name
#'
#' @param bucket_name folder name
#' @return readable name for the folder
#'
#' @noRd
.to_readable_name <- function(bucket_name) {
  name_parts <- .split_and_unlist(bucket_name, "-")
  paste0(name_parts[2:length(name_parts)], collapse = "-")
}

#' Add 'shared-' prefix
#'
#' @param folder_name shared foldername
#' @return shared bucket name for the folder
#'
#' @noRd
.to_shared_bucket_name <- function(folder_name) {
  paste0("shared-", tolower(folder_name))
}

#' Check project name
#'
#' It should match the regex \code{"^[a-z0-9-]{0,55}[a-z0-9]$"}.
#' But we give human readable messages
#'
#' @param name project name
#' @return No return value, throws if name is invalid
#'
#' @importFrom cli cli_abort
#' @noRd
.check_project_name <- function(name) {
  stopifnot(is.character(name), length(name) == 1)
  if (nchar(name) == 0) {
    cli_abort("Project name can't be empty.", call = NULL)
  }
  if (nchar(name) > 56) {
    cli_abort(
      c(
        "Project name must have at most 56 characters.",
        "x" = "Name has {nchar(name)} characters."
      ),
      call = NULL
    )
  }
  if (grepl("-$", name, perl = TRUE)) {
    cli_abort(
      c(
        "Project name can't end with {.val -}.",
        "x" = "Name is {.val {name}}."
      ),
      call = NULL
    )
  }
  if (!grepl("^[a-z0-9-]{0,55}[a-z0-9]$", name, perl = TRUE)) {
    cli_abort(
      c(
        "Project name must consist of lowercase letters and numbers.",
        "x" = "Name is {.val {name}}.",
        "i" = "Dashes are allowed inside the name."
      ),
      call = NULL
    )
  }
}

#' Check a folder, table or resource name
#'
#' Name can not be empty and may not contain a slash
#'
#' @param name folder, table or resource name
#' @return No return value, throws if name is invalid
#'
#' @noRd
.check_name <- function(name) {
  stopifnot(is.character(name), length(name) == 1)
  if (nchar(name) == 0) {
    cli_abort("Folder, table or resource name can't be empty.", call = NULL)
  }

  if (!grepl("^[a-zA-Z0-9_:-]+$", name, perl = TRUE)) {
    cli_abort(
      c(
        "Name {.val {name}} has invalid characters.",
        "i" = "Only ASCII letters, digits, {.val _}, {.val -} and {.val :} are permitted."
      ),
      call = NULL
    )
  }
}


#' Check the object name of a table or resource
#'
#' @param folder folder name
#' @param name table or resource name
#' @return No return value, throws if name is invalid
#'
#' @noRd
.check_full_name <- function(folder, name) {
  stopifnot(
    is.character(name),
    length(name) == 1,
    is.character(folder),
    length(folder) == 1
  )
  .check_name(folder)
  .check_name(name)

  full_name <- paste0(folder, "/", name)

  if (nchar(full_name) > 1024) {
    cli_abort(
      c(
        "Folder + table/resource name must have at most 1024 characters.",
        "x" = "Full name has {nchar(full_name)} characters."
      ),
      call = NULL
    )
  }
}
