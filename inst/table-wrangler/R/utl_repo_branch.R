# Show which git branch each monitoring dataset repository is checked out on,
# so users know which version of the data they are about to load. Paths in
# data_sources.json (location_path) and the data_index registry (directory)
# are relative to repository_filepath and start with the repository name.

# How often (ms) the branch display re-reads git, so a branch switched in a
# terminal while the app is open shows up without reselecting.
repo_branch_refresh_ms <- 10000

# "marinegeo-seagrass-monitoring/L1-data/..." -> "marinegeo-seagrass-monitoring"
repo_name_from_path <- function(rel_path) {
  unique(sub("^/*([^/]+).*$", "\\1", rel_path))
}

# The checked-out branch of one repository under repository_filepath.
# Returns "detached at <sha>" for a detached HEAD and NA when the directory
# is not a git repository or git is unavailable.
repo_current_branch <- function(repo) {
  repo_dir <- path.expand(file.path(Sys.getenv("repository_filepath"), repo))

  run_git <- function(args) {
    out <- tryCatch(
      suppressWarnings(system2(
        "git",
        c("-C", shQuote(repo_dir), args),
        stdout = TRUE,
        stderr = FALSE
      )),
      error = function(e) character(0)
    )
    status <- attr(out, "status")
    if (!is.null(status) && status != 0) character(0) else out
  }

  branch <- run_git(c("branch", "--show-current"))
  if (length(branch) == 1L && nzchar(branch)) {
    return(branch)
  }

  sha <- run_git(c("rev-parse", "--short", "HEAD"))
  if (length(sha) == 1L && nzchar(sha)) {
    return(paste("detached at", sha))
  }

  NA_character_
}

# One line per repository: repository name and its branch as a badge.
repo_branch_ui <- function(repos) {
  if (length(repos) == 0) {
    return(NULL)
  }
  lines <- lapply(repos, function(repo) {
    branch <- repo_current_branch(repo)
    badge <- if (is.na(branch)) {
      tags$span(class = "badge bg-secondary", "branch unknown")
    } else {
      tags$span(class = "badge bg-primary", branch)
    }
    tags$div(
      class = "small mb-1",
      icon("code-branch"),
      tags$span(class = "text-muted", repo),
      badge
    )
  })
  tags$div(class = "mb-2", lines)
}
