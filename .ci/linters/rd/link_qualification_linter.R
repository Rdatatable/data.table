# Require package qualifiers for links to R's base packages.
link_qualification_linter = local({
  metadata = NULL
  initialize = function() {
    # Use the runner's documentation root so filtered runs see all local aliases.
    files = list.files(args[[2L]], pattern = "[.]Rd$", full.names = TRUE, recursive = TRUE)
    pages = lapply(setNames(files, files), function(file) {
      # parse_Rd can return a partial tree after a syntax warning.
      tryCatch(tools::parse_Rd(file),
        error = function(e) stop(file, ": ", conditionMessage(e), call. = FALSE),
        warning = function(w) stop(conditionMessage(w), call. = FALSE)
      )
    })
    aliases = unique(unlist(lapply(pages, function(page) {
      lapply(page, function(node) {
        if (identical(attr(node, "Rd_tag"), "\\alias")) paste0(unlist(node), collapse = "")
      })
    }), use.names = FALSE))

    packages = lapply(tools::base_aliases_db(), function(db) unique(unlist(db, use.names = FALSE)))
    owners = split(rep(names(packages), lengths(packages)), unlist(packages, use.names = FALSE))
    list(pages = pages, aliases = aliases, owners = owners)
  }

  check_links = function(node) {
    if (!is.list(node)) return(NULL)
    problem = NULL
    if (identical(attr(node, "Rd_tag"), "\\link")) {
      option = attr(node, "Rd_option")
      # [=topic] changes the destination, whereas [pkg] and [pkg:topic] qualify it.
      target = if (is.null(option)) {
        paste0(unlist(node), collapse = "")
      } else if (startsWith(option, "=")) {
        substring(option, 2L)
      }
      if (length(target) && !target %in% metadata$aliases && length(metadata$owners[[target]])) {
        ref = attr(node, "srcref")
        problem = sprintf("%d:%d: unqualified link to '%s' (possible packages: %s)",
                          ref[1L], ref[5L], target, toString(metadata$owners[[target]]))
      }
    }
    c(problem, unlist(lapply(node, check_links), use.names = FALSE))
  }

  function(rd_file) {
    # Cache failures too. An incomplete alias index cannot safely classify links.
    if (is.null(metadata)) metadata <<- tryCatch(initialize(), error = identity)
    if (inherits(metadata, "error")) stop("Cannot check links: ", conditionMessage(metadata), call. = FALSE)
    page = metadata$pages[[rd_file]]
    if (is.null(page)) stop("Missing Rd page in documentation index", call. = FALSE)
    problems = check_links(page)
    if (length(problems)) stop(paste(problems, collapse = "\n"), call. = FALSE)
    invisible()
  }
})
