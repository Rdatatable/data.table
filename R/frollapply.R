all_atomic = function(x) all(vapply_1b(x, is.atomic, use.names=FALSE))
all_data.frame = function(x) all(vapply_1b(x, is.data.frame, use.names=FALSE))
all_list = function(x) all(vapply_1b(x, is.list, use.names=FALSE))
all_types = function(x) vapply_1c(x, typeof, use.names=FALSE)
all_names = function(x) lapply(x, names)
len_unq = function(x) length(unique(x))
any_NA_neg = function(x) anyNA(x) || any(x < 0L)
any_NA_names = function(x) anyNA(names(x))
all_NULL_names = function(x) all(vapply_1b(x, function(y) is.null(names(y)), use.names=FALSE))
equal.lengths = function(x) len_unq(lengths(x)) <= 1L
equal.nrows = function(x) len_unq(lapply(x, nrow)) <= 1L
equal.dims = function(x) len_unq(lapply(x, dim)) <= 1L
equal.types = function(x) len_unq(all_types(x)) <= 1L
equal.names = function(x) len_unq(all_names(x)) <= 1L

## ansmask is to handle leading values from fill to match type of the ans
simplifylist = function(x, fill, ansmask) {
  all.t = all_types(x)
  all.ut = unique(all.t)
  if (length(all.ut) > 1L) {
    ans.ut = unique(all_types(x[ansmask]))
    ## coerce int to double when varies within answer results: median #7313
    if (
      length(ans.ut) == 2L &&                   ## simplifylist(list(NA, 1, 1L, TRUE), NA, ansmask=c(F,T,T,T))
      all(c("double","integer") %in% ans.ut) && ## simplifylist(list(NA, 1, TRUE), NA, ansmask=c(F,T,T))
      equal.lengths(x[ansmask])                 ## simplifylist(list(NA, 1, 1:2), NA, ansmask=c(F,T,T))
    ) {
      x[ansmask & all.t=="integer"] = lapply(x[ansmask & all.t=="integer"], as.numeric) ## coerce integer to double
      ans.ut = "double"
    }
    ## coerce fill to answers type and length
    if (
      length(ans.ut) == 1L &&      ## simplifylist(list(NA, 1, TRUE), NA, ansmask=c(F,T,T))
      equal.lengths(x[ansmask]) && ## simplifylist(list(NA, 1L, 1:2), NA, ansmask=c(F,T,T))
      is.atomic(fill)              ## simplifylist(list(list(NA), list(1), list(2)), list(NA), ansmask=c(F,T,T))
    ) {
      fill.t = typeof(fill)
      ans1 = x[[which.first(ansmask)]] ## first ans from full window, all ans same type by now
      ## coerce fill to type
      if (identical(fill, NA)) {
        if (ans.ut == "list") {
          fill = lapply(ans1, `[`, NA) ## we want list(NA) rather than list(NULL), this also propagates names
        } else {
          fill = setNames(ans1[NA], names(ans1))
        }
        fill.t = ans.ut
      } else if (
        fill.t != ans.ut &&                  ## simplifylist(list(-1, 1, 2), -1, ansmask=c(F,T,T))
        fill.t %in% c("double","integer") && ## simplifylist(list(NULL, 1, 2), NULL, ansmask=c(F,T,T))
        ans.ut %in% c("double","integer")    ## simplifylist(list(1, "a", "b"), 1, ansmask=c(F,T,T))
      ) { ## fill=-2, ans=1L
        if (fill.t == "integer" && ans.ut == "double") {
          fill = as.double(fill)
        } else if (fill.t == "double" && ans.ut == "integer") {
          fill = as.integer(fill)
        } else {
          internal_error("coerce fill type reached a branch of unexpected fill type and answer type") # nocov
        }
        fill.t = ans.ut
      }
      ## name fill if all ans have same names
      if (
        ans.ut != "list" &&
        length(fill) == length(ans1) &&
        is.null(names(fill)) &&
        !is.null(names(ans1)) &&                                             ## simplifylist(list(NA, c(1,2), c(1,2)), NA, ansmask=c(F,T,T))
        len_unq(vapply_1b(x[ansmask], any_NA_names, use.names=FALSE)) <= 1L && ## simplifylist(list(NA, c(a=1,b=2), setNames(c(1, 2), c(NA,"b"))), NA, ansmask=c(F,T,T))
        equal.names(x[ansmask])                                              ## simplifylist(list(NA, c(a=1,b=2), c(x=1,y=2)), NA, ansmask=c(F,T,T))
      ) {
        fill = setNames(fill, names(ans1))
      }
      ## recycle fill
      filli = which(!ansmask)
      x[filli] = rep_len(list(fill), length(filli))
    }
    all.ut = unique(all_types(x))
  }
  if (
    !is.null(names(fill)) &&
    all_NULL_names(x[ansmask]) &&
    equal.lengths(x)
  ) {
    nm = names(fill)
    x[ansmask] = lapply(x[ansmask], `names<-`, nm)
  }
  if (length(all.ut) == 1L) {
    if (all.ut %in% c("integer","logical","double","complex","character","raw")) {
      if (identical(unique(lengths(x)), 1L)) { ## all length 1
        return(unlist(x, recursive=FALSE, use.names=FALSE))
      } else if (
        equal.lengths(x) &&
        equal.names(x)
      ) { ## length 2+ and equal
        return(rbindlist(lapply(x, as.list)))
      }
    } else if (identical(all.ut,"list")) {
      if (
        all_data.frame(x) && ## simplifylist(list(NA, list(a=1L, b=2L), data.table(a=1L, b=2L)), NA, ansmask=c(F,T,T))
        equal.dims(x) &&     ## simplifylist(list(NA, data.table(a=1L, b=2L), data.table(a=1L)), NA, ansmask=c(F,T,T))
        equal.types(x) &&    ## simplifylist(list(NA, data.table(a=1L, b=2L), data.table(a=1L, b="b")), NA, ansmask=c(F,T,T))
        equal.names(x)       ## simplifylist(list(NA, data.table(a=1L, b=2L), data.table(x=1L, y=2L)), NA, ansmask=c(F,T,T))
      ) {
        return(rbindlist(x))
      } else if (
        equal.lengths(x) &&
        len_unq(lapply(x, lengths, use.names=FALSE)) <= 1L && ## nested lengths
        len_unq(lapply(lapply(x, unlist, recursive=FALSE, use.names=FALSE), typeof)) <= 1L &&
        equal.names(x)
      ) { ## same length lists: list(list(1:2, 1:2), list(2:3, 2:3))
        return(rbindlist(x))  ## simplifylist(list(NA, list(1:2, 1:2), list(2:3, 2:3)), NA, ansmask=c(F,T,T))
      }
    }
  }
  ## not simplified, return as is, see #7317
  # NULL, closure, special, builtin, environment, S4, ...
  x
}

## parallel's fork serializes results so we need setalloccol
fixselfref = function(x) {
  if (length(x) && is.data.table(x[[1L]])) { ## calling is.data.table many times always may be too much, so first we check only first element
    dtmask = vapply_1b(x, is.data.table, use.names=FALSE) ## most likely all, but we cannot be sure that function is type stable
    x[dtmask] = lapply(x[dtmask], setalloccol)
  }
  x
}

## for users wanting to re-use mirai workers: daemons(4, .compute = data.table:::.frollapply_compute())
.frollapply_compute = function() paste0("datatable.frollapply.compute.", Sys.getpid()) # nocov # nocov because mirai tests are disabled on nanonext <= 1.10.4 nanonext#367, remove nocov when nanonext update is on CRAN
.positron = function() { ## switch from fork to mirai if run in positron
  identical(Sys.getenv("POSITRON"), "1")
}

## helper to wrap evaluation and saving to memory in single function. We don't just use `[<-` because that causes extra copy on R side.
.eval_into_shmvec = function(thisans, ii_th, tightFUN, FUN.VALUE, dest, thisx, thisn, sgn=1L, off=0L) {
  ## ii_th is memory index and wont be validate for NA or in-range, for performance reasons, caller of .eval_into_shmvec must be aware of that
  ## TODO: we could cut one extra copy if we re-implement vapply to allocated shmvec instead. New argument OUT can carry typeof so FUN.VALUE is not needed in this vapply modification. Moreover, this unlocks generic low overhead fork/mirai wrapper over R functions, that could possibly be used in multiple places.
  shm_set(thisans,
    off + sgn*ii_th, ## 'ii_th' + support of align => 'off + sgn*ii_th'
    vapply(ii_th, FUN = tightFUN, FUN.VALUE = FUN.VALUE, dest = dest, src = thisx, n = thisn))
  invisible(0L) # success return code
}

.frollapply_tight = function(FUN, ..., adaptive, by.column, n0=FALSE) {
  force(FUN); list(...) ## force promises, an unforced promise would serialize together with the frame it was created in
  if (n0) function(i, dest, src, n) FUN(dest, ...)
  else if (!adaptive && by.column) function(i, dest, src, n) FUN(.Call(CmemcpyVector, dest, src, i, n), ...)
  else if (!adaptive) function(i, dest, src, n) FUN(.Call(CmemcpyDT, dest, src, i, n), ...)
  else if (by.column) function(i, dest, src, n) FUN(.Call(CmemcpyVectoradaptive, dest, src, i, n), ...)
  else function(i, dest, src, n) FUN(.Call(CmemcpyDTadaptive, dest, src, i, n), ...)
}
.frollapply_cpy_growable = function(x) .Call(CcopyAsGrowable, x)

frollapply = function(X, N, FUN, ..., FUN.VALUE=NULL, by.column=TRUE, fill=NA, align=c("right","left","center"), adaptive=FALSE, partial=FALSE, give.names=FALSE, simplify=TRUE, x, n) {
  if (!missing(x)) {
    stopf("'x' is deprecated in frollapply, use 'X' instead")
  }
  if (!missing(n)) {
    stopf("'n' is deprecated in frollapply, use 'N' instead")
  }
  if (!isTRUEorFALSE(by.column))
    stopf("'%s' must be TRUE or FALSE", "by.column")
  if (!isTRUEorFALSE(adaptive))
    stopf("'%s' must be TRUE or FALSE", "adaptive")
  if (!isTRUEorFALSE(partial))
    stopf("'%s' must be TRUE or FALSE", "partial")
  if (!isTRUEorFALSE(give.names) && !is.character(give.names))
    stopf("'%s' must be TRUE or FALSE, or a character vector", "give.names")
  if (!isTRUEorFALSE(simplify) && !is.function(simplify))
    stopf("'%s' must be TRUE or FALSE or a function", "simplify")
  verbose = getOption("datatable.verbose")
  stopifnot(!is.null(verbose))

  align = match.arg(align)
  fun_arg = substitute(FUN)
  if (is.character(FUN) && length(FUN)==1L) fun_arg = as.name(FUN) ## remap early for better detection of give.names=T
  FUN = match.fun(FUN)
  if (is.null(FUN.VALUE)) {
    out_type = NULL # to be taken from typeof(x)
  } else {
    ## only plain double(1) for now: is.object rejects Date, POSIXct, difftime, integer64 which are double underneath but would lose their class
    if (!is.double(FUN.VALUE) || length(FUN.VALUE) != 1L || is.object(FUN.VALUE))
      stopf("'FUN.VALUE' must be NULL or a length 1 double without a class, for example double(1)")
    out_type = "double"
    ## answer is a double vector so fill has to be a single number, default NA is logical
    if (length(fill) != 1L || is.object(fill) || !(is.numeric(fill) || (is.logical(fill) && is.na(fill))))
      stopf("'fill' must be a length 1 numeric or NA when 'FUN.VALUE' is used")
    fill = as.double(fill)
  }
  if (!length(X)) ## early return also respects FUN.VALUE
    return(
      vector(
        mode=if (is.null(out_type) || is.list(X)) typeof(X) else out_type,
        length=0L
      )
    )
  ## ignore shmvec optimization on windows
  use.shm = !is.null(out_type) && .Platform$OS.type != "windows" && !isFALSE(getOption("datatable.frollapply.shmvec"))
  if (verbose && !is.null(out_type) && !use.shm)
    catf("frollapply FUN.VALUE shared vector is not available on windows or was disabled, regular vector will be used.\n")
  if (isTRUE(give.names))
    orig = list(N=N, adaptive=adaptive)

  ## by.column, x validation, x preprocess
  if (by.column) {
    if (is.atomic(X)) {
      xvec = FALSE ## marker about form of input, used to unpack answer to vector
      len = length(X) ## count of observations for deepest loop
      nx = 1L ## non vectorized has one
      X = list(X)
      xnam = character() ## used for give.names
    } else if (is.list(X) && all_atomic(X)) {
      xvec = TRUE
      nx = length(X)
      len = lengths(X)
      xnam = names(X)
    } else
      stopf("frollapply by.column=TRUE requires 'X' argument to be atomic or a list of those")
  } else {
    list.df = FALSE
    if (is.data.frame(X)) {
      xvec = FALSE
      len = nrow(X)
      nx = 1L
      X = list(X)
      xnam = character()
    } else if (is.list(X)) {
      if (all_atomic(X)) { ## handles frollapply(.(col1, col2), ...)
        if (!equal.lengths(X))
          stopf("frollapply by.column=FALSE, when provided a list in 'X' then all vectors must have equal lengths, like data.frame")
        list.df = TRUE
        xvec = FALSE
        len = if (length(X)) length(X[[1L]]) else 0L
        nx = 1L
        X = list(X)
        xnam = character()
      } else if (all_data.frame(X)) {
        if (!all(vapply_1b(X, all_atomic, use.names=FALSE)))
          stopf("frollapply by.column=FALSE got vectorized input in 'X', list of data.frames/data.tables, but not all columns of data.frames/data.tables are atomic")
        xvec = TRUE
        len = vapply_1i(X, nrow, use.names=FALSE)
        nx = length(X)
        xnam = names(X)
      } else if (all_list(X)) { ## vectorized input does not support lists as that would be ambiguous
        stopf("frollapply by.column=FALSE supports vectorized input in 'X' as a list of data.frames/data.tables, not a list of lists. Turn nested lists into data.frames/data.table and retry.")
      } else { ## mixed types
        stopf("frollapply by.column=FALSE got list in 'X' but it is not valid one. If intent is to pass a list as non-vectorized input, but a single object to apply function to, then the list must have all its vectors atomic. For a vectorized input, passing multiple objects to apply function to, it must be a list of data.frames/data.tables.")
      }
    } else
      stopf("frollapply by.column=FALSE requires 'X' argument to be a data.table/data.frame or a list of equal length vectors. For vectorized input can be a list of data.frames/data.tables, but not a list of lists. All columns/vectors must be atomic.")
  }
  ## adaptive, n validation, n preprocess
  if (!length(N))
    stopf("'N' must be non 0 length")
  if (!adaptive) {
    if (is.list(N))
      stopf("'N' must be an integer, list is accepted for adaptive TRUE")
    else if (!is.numeric(N))
      stopf("'N' must be an integer")
    nnam = names(N) ## used for give.names
    if (!is.integer(N))
      N = as.integer(N)
    if (any_NA_neg(N))
      stopf("'N' must be non-negative integer values (>= 0)")
    nn = length(N) ## top level loop for vectorized n
  } else {
    if (length(unique(len)) > 1L) ## vectorized x requires same nrow for adaptive
      stopf("adaptive rolling function can only process 'X' having equal length of elements; If you want to call rolling function on list having variable length of elements call it for each field separately")
    if (is.numeric(N)) {
      if (length(N) != len[1L])
        stopf("length of integer vector(s) provided as list to 'N' argument must be equal to number of observations provided in 'X'")
      if (!is.integer(N))
        N = as.integer(N)
      if (any_NA_neg(N))
        stopf("'N' must be non-negative integer values (>= 0)")
      nn = 1L
      N = list(N)
      nnam = character()
    } else if (is.list(N)) {
      if (length(N[[1L]])!=len[1L])
        stopf("length of integer vector(s) provided as list to 'N' argument must be equal to number of observations provided in 'X'")
      if (!equal.lengths(N))
        stopf("adaptive windows provided in 'N' must not to have different lengths")
      if (!all(vapply_1b(N, is.numeric, use.names=FALSE)))
        stopf("'N' must be an integer vector or list of integer vectors")
      if (!all(vapply_1b(N, is.integer, use.names=FALSE)))
        N = lapply(N, as.integer)
      if (any(vapply_1b(N, any_NA_neg, use.names=FALSE)))
        stopf("'N' must be non-negative integer values (>= 0)")
      nn = length(N)
      nnam = names(N)
    } else
      stopf("'N' must be an integer vector or list of integer vectors")
  }
  ## partial
  if (partial) {
    N = partial2adaptive(X, N, align, adaptive)
    if (!is.list(N))
      N = list(N)
    adaptive = TRUE
  }
  ## left adaptive preprocess x and n
  if (adaptive) {
    if (align=="center")
      stopf("using adaptive TRUE and align 'center' is not implemented")
    leftadaptive = align=="left"
  } else leftadaptive = FALSE
  if (leftadaptive) {
    if (verbose)
      catf("frollapply: adaptive=TRUE && align='left' pre-processing for align='right'\n")
    if (by.column) {
      X = lapply(X, rev)
    } else {
      rev.d = function(d) {
        l = lapply(d, rev)
        if (is.data.table(d)) setDT(l) else if (is.data.frame(d)) setDF(l) else l
      }
      X = lapply(X, rev.d)
    }
    stopifnot(is.list(N)) ## internal
    N = lapply(N, rev)
    align = "right"
  }

  ## prepare functions so we don't need to branch inside the loops, makes code in loops cleaner as well
  ## only tight has to be optimized
  if (!adaptive) {
    cpy = copy
    ansMask = function(len, n) {
      mask = rep(TRUE, len)
      if (n) { ## handle n==0
        n = min(n, len + 1L) # cap at len (bugfix #7646)
        mask[seq_len(n-1L)] = FALSE
      }
      mask
    }
    tight0 = .frollapply_tight(FUN, ..., adaptive=FALSE, by.column=by.column, n0=TRUE) ## skip memcpy when n==0
    if (by.column) {
      allocWindow = function(x, n) x[seq_len(n)]
      ## four variants of `tight = function(...)` lines
      tight = .frollapply_tight(FUN, ..., adaptive=adaptive, by.column=by.column)
    } else {
      if (!list.df) {
        allocWindow = function(x, n) x[seq_len(n), , drop=FALSE]
      } else {
        allocWindow = function(x, n) lapply(x, `[`, seq_len(n))
      }
      tight = .frollapply_tight(FUN, ..., adaptive=adaptive, by.column=by.column)
    }
  } else {
    cpy = .frollapply_cpy_growable
    ansMask = function(len, n) {
      mask = seq_len(len) >= n
      mask[is.na(mask)] = FALSE ## test 6010.206
      mask
    }
    if (by.column) {
      allocWindow = function(x, n) cpy(x[seq_len(max(n, na.rm=TRUE))])
      tight  = .frollapply_tight(FUN, ..., adaptive=adaptive, by.column=by.column) # CmemcpyVectoradaptive handles k[i]==0
    } else {
      if (!list.df) {
        allocWindow = function(x, n) cpy(x[seq_len(max(n, na.rm=TRUE)), , drop=FALSE])
      } else {
        allocWindow = function(x, n) cpy(lapply(x, `[`, seq_len(max(n))))
      }
      tight  = .frollapply_tight(FUN, ..., adaptive=adaptive, by.column=by.column) ## CmemcpyDTadaptive handles k[i]==0
    }
  }

  DTths0 = getDTthreads(FALSE)
  use.parallel = DTths0 > 1L
  backend = getOption("datatable.frollapply.backend") # fork will be default, after we ensure that explicitly set 'fork' is not nullified on positron.
  if (is.null(backend)) {
    ## fork is not available on windows and not used on positron
    ## mirai is opt-in only: it evaluates FUN in a separate R session, so FUN that worked single threaded could fail there
    if (.Platform$OS.type=="windows" || .positron()) {
      backend = "none"
      if (verbose)
        catf("frollapply parallel backend not available on windows or positron, run single threaded. Use options(datatable.frollapply.backend='mirai') to opt-in to mirai.\n")
    } else {
      backend = "fork" # default
    }
  }
  if (!is.character(backend) || length(backend)!=1L || is.na(backend)) stopf("Option datatable.frollapply.backend must be one of 'fork', 'mirai', 'none'")
  switch(backend,
    mirai = {
      has.mirai = requireNamespace("mirai", quietly = TRUE) && requireNamespace("mori", quietly = TRUE)
      if (!has.mirai)
        stopf("using 'datatable.frollapply.backend' set to 'mirai' requires mirai and mori packages to be installed") # nocov # by default those are installed so this branch is not reached
      use.fork = FALSE
      use.mirai = use.parallel
      err.collect = gettext("frollapply calling mirai::collect_mirai to collect results from sub processes raised an error.\n%s")
      err.lost = gettext("frollapply internal call to mirai::collect_mirai raised a warning, results could be incomplete.\n%s")
    },
    none = {
      use.fork = use.mirai = use.parallel = FALSE
    },
    fork = {
      if (.Platform$OS.type=="windows")
        stopf("Option datatable.frollapply.backend set to fork explicitly. Fork is not available on windows.") # nocov
      use.fork = use.parallel
      use.mirai = FALSE
      err.collect = gettext("frollapply calling parallel::mccollect to collect results from forked processes raised an error.\n%s")
      err.lost = gettext("frollapply did not receive results from all forked processes, a process could have crashed or been killed.\n%s\nNote that nanonext 1.10.4 and older crashes forked processes once mirai or nanonext has been used in the same R session.")
    },
    stopf("frollapply backend not supported")
  )
  if (verbose && !use.parallel)
    catf("frollapply running on single CPU thread\n")

  ## prepare templates for errors and warnings
  if (is.function(simplify)) {
    err.simplify = gettext("frollapply completed successfully but raised an error when attempting to simplify results using user specified function in 'simplify' argument. Be sure to provide 'fill' argument matching the type and shape of results returned by the your function. Use simplify=FALSE to obtain a list instead.\n%s")
    warn.simplify = gettext("frollapply completed successfully but raised a warning when attempting to simplify results using user specified function in 'simplify' argument. Be sure to provide 'fill' argument matching the type and shape of results returned by the your function. Use simplify=FALSE to obtain a list instead.\n%s")
  } else if (isTRUE(simplify)) {
    err.simplify = gettext("frollapply completed successfully but raised an error when attempting to simplify results using our internal 'simplifylist' function. Be sure to provide 'fill' argument matching the type and shape of results returned by the your function. Use simplify=FALSE to obtain a list instead. If you believe your results could be automatically simplified please submit your use case as new issue in our issue tracker.\n%s")
    warn.simplify = gettext("frollapply completed successfully but raised a warning when attempting to simplify results using our internal 'simplifylist' function. Be sure to provide 'fill' argument matching the type and shape of results returned by the your function. Use simplify=FALSE to obtain a list instead. If you believe your results could be automatically simplified please submit your use case as new issue in our issue tracker.\n%s")
  }

  ans = vector("list", nx*nn)
  use.parallel0 = use.parallel ## before the loop so it can be re-set for each iteration
  ## vectorized x
  for (i in seq_len(nx)) {
    thisx = X[[i]]
    thislen = len[i]
    if (thislen) {
      use.parallel = use.parallel0
      if (use.parallel0) { ## reset parallel for every element, so list(1:10, 1:1025) can run parallel for the second one.
        ## throttle threads, 1024 get 1th, 1025 get 2ths.
        DTths = getDTthreadsC(thislen, TRUE)
        use.parallel = DTths > 1L
        if (verbose) {
          if (DTths < DTths0)
            catf("frollapply run on %d CPU threads throttled to %d threads, input length %d\n", DTths0, DTths, thislen)
          else
            catf("frollapply running on %d CPU threads\n", DTths)
        }
      }
    }
    ## altrep pointer to shared memory, input of frollapply
    if (use.mirai) thisx0 = mori::share(thisx)
    ## vectorized n
    for (j in seq_len(nn)) {
      if (!thislen) {
        ans[[(i-1L)*nn+j]] = vector(
          ### FUN.VALUE support
          mode = out_type %||% typeof(thisx),
          length=0L)
        next
      }
      thisn = N[[j]]
      w = allocWindow(thisx, thisn) ## prepare window, handles adaptive
      ansmask = ansMask(thislen, thisn)
      ansi = which(ansmask)
      tightFUN = if (adaptive || thisn) { ## handle n==0 for !adaptive, for !adaptive thisn should be scalar
        tight
      } else {
        tight0
      }
      ## align
      if (leftadaptive) {
        o_sgn = -1L; o_off = thislen + 1L
      } else {
        o_sgn = 1L
        o_off = if (align=="right" || !thisn) 0L else if (align=="left") 1L-thisn else -as.integer(floor(thisn/2L))
      }
      ## shmvec
      if (is.null(out_type)) {
        thisans = NULL
        thisans_name = NULL
      } else if (!use.shm) {
        thisans_name = NULL
        thisans = vector(out_type, thislen)
      } else {
        thisans_name = shm_name()
        thisans = shm_double(thislen, thisans_name)
        ## could not create shared vector, most likely /dev/shm too small, use regular vector from now on
        if (is.null(thisans)) { # nocov start
          if (verbose)
            catf("frollapply could not allocate shared vector of length %d, regular vector will be used.\n", thislen)
          use.shm = FALSE
          thisans_name = NULL
          thisans = vector(out_type, thislen)
        } # nocov end
        ## user can compare to their `address(frollapply(verbose=T))` to see if it matches.
        thisans_addr = address(thisans)
        if (use.shm && verbose)
          catf("frollapply uses FUN.VALUE to pre-allocate shared vector shmvec %s\n", thisans_addr)
      }
      if (use.parallel) { ## linux: fork|mirai, windows: mirai; getDTthreads()>1L, and then throttle using getDTthreadsC(thislen, TRUE)
        if (verbose)
          catf("frollapply runs multi threaded up to %d threads\n", DTths)
        ths = min(DTths, length(ansi))
        ## assign row indexes to threads - this must be proper index, it is never checked for in-range of NA!
        ii = split(ansi, sort(rep_len(seq_len(ths), length(ansi))))
        if (use.fork) {
          if (verbose)
            catf("frollapply running on fork.pid=%s\n", Sys.getpid())
          jobs = vector("integer", ths)
          for (th in seq_len(ths)) {
            jobs[th] = parallel::mcparallel({
              # nocov start ## fork processes seem not to be tracked by codecov, at least when parallel not in suggests
              setDTthreads(1L)         ## disable nested parallelism
              ii_th = ii[[th]]
              if (is.null(out_type)) { ## FUN.VALUE missing or NULL
                lapply(ii_th,          ## loops over indexes for that thread
                       FUN = tightFUN, ## handles adaptive and by.column
                       dest = cpy(w),  ## allocate own window for each thread, if we would not copy here, then copy would be handled later on by fork's copy-on-write
                       src = thisx,    ## full input
                       n = thisn)      ## scalar or in adaptive case a vector
              } else if (!use.shm) {
                vapply(ii_th, FUN = tightFUN, FUN.VALUE = FUN.VALUE, dest = cpy(w), src = thisx, n = thisn)
              } else {
                ## equivalent of thisans[ii_th] = vapply(ii_th, FUN = tightFUN, FUN.VALUE = FUN.VALUE, dest = cpy(w), src = thisx, n = thisn)
                .eval_into_shmvec(thisans, ii_th, tightFUN, FUN.VALUE, cpy(w), thisx, thisn, o_sgn, o_off)
              }
              # nocov end
            })[["pid"]]
          }
        } else if (use.mirai) { # nocov start # nocov because mirai tests are disabled on nanonext <= 1.10.4 nanonext#367, remove nocov when nanonext update is on CRAN
          .compute = .frollapply_compute()
          if (verbose)
            catf("frollapply running on mirai.compute=%s\n", .compute)
          ## altrep pointer to shared memory, input of frollapply, `n` also shared because for adaptive=TRUE it is same length as `x`
          thisn0 = mori::share(thisn)
          jobs = vector("list", ths)
          for (th in seq_len(ths)) {
            jobs[[th]] = mirai::mirai({
              # TODO: check if nocov required here
              setDTthreads(1L)    ## disable nested parallelism
              if (is.null(out_type)) { ## FUN.VALUE missing or NULL
                lapply(
                  ii_th,          ## loops over indexes for that thread
                  FUN = tightFUN, ## handles adaptive and by.column
                  dest = cpy(w),  ## fresh window: needed as growable in adaptive mode, restores data.table over-allocation, and must never be a mori-shared object since the memcpy helpers write through C pointers.
                  src = thisx,    ## mori shared object as input
                  n = thisn       ## mori shared, scalar or in adaptive case a vector
                )
              } else if (!use.shm) {
                vapply(ii_th, FUN = tightFUN, FUN.VALUE = FUN.VALUE, dest = cpy(w), src = thisx, n = thisn)
              } else {
                thisans = shm_attach(thisans_name, thislen) ## attach in the worker, by name
                # equivalent of thisans[ii_th] = vapply(ii_th, FUN = tightFUN, FUN.VALUE = FUN.VALUE, dest = cpy(w), src = thisx, n = thisn)
                .eval_into_shmvec(thisans, ii_th, tightFUN, FUN.VALUE, cpy(w), thisx, thisn, o_sgn, o_off)
              }
            },
            ii_th = ii[[th]], w = w, ## this copy happens once per worker, ii is all indexes for this worker
            thisx = thisx0, thisn = thisn0, ## mori::share is created early as those symbols must live at least till mirai results are collected, unlike creation passed as argument directly here
            out_type = out_type, FUN.VALUE = FUN.VALUE, use.shm = use.shm, ## memory optimizations via FUN.VALUE
            thisans_name = thisans_name, thislen = thislen, ## shmvec name and length only, no data that serialize costs
            o_sgn = o_sgn, o_off = o_off,
            .args = list(tightFUN = tightFUN, cpy = cpy, setDTthreads = setDTthreads, .eval_into_shmvec = .eval_into_shmvec, shm_attach = shm_attach),
            .compute = .compute) ## datatable.frollapply.compute.PID
          } # nocov end
        } else {
          internal_error("only fork and mirai should be valid at that point") # nocov
        }
        if (length(ansi)) {
          if (!use.fork && !use.mirai) internal_error("only fork and mirai should be valid at that point") # nocov ## no point to raise it inside tryCatch so extra check here
          parallel.res = withCallingHandlers( ## collect results early to minimize time when user could raise SIGINT
            tryCatch(
              if (use.fork) parallel::mccollect(jobs) else if (use.mirai) mirai::collect_mirai(jobs),
              error = function(e) stopf(err.collect, e[["message"]]),
              warning = function(w) stopf(err.lost, w[["message"]]) # nocov ## results are incomplete, never return them
            ),
            interrupt = function(e) {
              # nocov start
              suspendInterrupts({
                if (use.fork) {
                  lapply(jobs[.Call(Cis_direct_child, jobs)], function(pid) try(tools::pskill(pid), silent = TRUE))
                  parallel::mccollect(jobs)
                } else if (use.mirai) {
                  pending = jobs[vapply_1b(jobs, mirai::unresolved)]
                  if (length(pending))
                    try(mirai::stop_mirai(pending), silent = TRUE)
                  try(mirai::collect_mirai(jobs), silent = TRUE)
                }
              })
              # nocov end
              ## Let the interrupt continue without invoking restarts
            }
          ) ## FUN.VALUE=double(1) will be: list(num, num), without it as list(list(num), list(num))
          parallel.err = vapply_1b(parallel.res, inherits, c("miraiError", "try-error", "errorValue"), use.names = FALSE)
          if (any(parallel.err)) {
            ## check for any errors in FUN, warnings are silently ignored
            parallel_err_msg = function(e) {
              if (inherits(e, "miraiError"))  ## mirai
                return(attr(e, "message", exact = TRUE)) # nocov # nocov because mirai tests are disabled on nanonext <= 1.10.4 nanonext#367, remove nocov when nanonext update is on CRAN
              if (inherits(e, "try-error"))   ## parallel::mcparallel
                return(attr(e, "condition", exact = TRUE)[["message"]])
              # nocov start # nocov because mirai tests are disabled on nanonext <= 1.10.4 nanonext#367, remove nocov when nanonext update is on CRAN
              if (inherits(e, "errorValue"))  ## mirai internal
                return(sprintf("mirai errorValue %d", as.integer(e)))
              paste(format(e), collapse = "\n")
              # nocov end
            }
            stopf("frollapply received an error(s) when evaluating FUN:\n%s",
                  parallel_err_msg(parallel.res[parallel.err][[1L]]))
          }
          if (is.null(out_type)) {
            ## unlist parallel::mccollect(jobs)
            thisans_sub = unlist(parallel.res, recursive = FALSE, use.names = FALSE)
            ## default: list(num, num, ..., num) of  length(x)-n+1 elements
            ## fix selfref after serializing data.table from forked process
            thisans_sub = fixselfref(thisans_sub)
          } else if (!use.shm) {
            ## one double vector per worker, in order of ansi
            thisans_sub = unlist(parallel.res, recursive = FALSE, use.names = FALSE)
          } else {
            ## FUN.VALUE: num, parallel.res is 0|1 return code flag
            if (!all(parallel.res == 0L))
              stopf("some workers had non-success return codes") # nocov
          }
        }
      } else { ## getDTthreads()==1L || backend=="none"
        if (verbose)
          catf("frollapply runs single threaded\n")
        h = list2env(list(warning=NULL, error=NULL)) ## pretty printing errors/warnings
        oldDTthreads = setDTthreads(1L) ## for consistency, anyway window size is unlikely to be big enough to benefit any parallelism
        thisans_sub = withCallingHandlers(
          tryCatch(
            if (is.null(out_type)) {
              lapply(ansi, FUN = tightFUN, dest = cpy(w), src = thisx, n = thisn)
            } else if (!use.shm) {
              vapply(ansi, FUN = tightFUN, FUN.VALUE = FUN.VALUE, dest = cpy(w), src = thisx, n = thisn)
            } else {
              ## equivalent of thisans[ansi] = vapply(ansi, FUN = tightFUN, FUN.VALUE = FUN.VALUE, dest = cpy(w), src = thisx, n = thisn)
              .eval_into_shmvec(thisans, ii_th = ansi, tightFUN = tightFUN, FUN.VALUE = FUN.VALUE, dest = cpy(w), thisx = thisx, thisn = thisn, sgn = o_sgn, off = o_off)
              invisible(0L)
            },
            error = function(e) h$err = conditionMessage(e)
          ), warning = function(w) {
            #h$warn = c(h$warn, conditionMessage(w)) ## warnings are suppressed for consistency to parallel processing code
            invokeRestart("muffleWarning")
          }
        )
        setDTthreads(oldDTthreads)
        #if (!is.null(h$warn)) ## warnings are suppressed for consistency to parallel processing code
        #  warningf("frollapply received a warning(s) when evaluating FUN:\n%s", paste(unique(h$warn), collapse="\n"))
        if (!is.null(h$err))
          stopf("frollapply received an error(s) when evaluating FUN:\n%s", h$err)
      }
      ## shmvec nobody attaches anymore
      shm.private = !use.shm || isTRUE(shm_drop_name(thisans, private=TRUE)) ## make it private so later forks cannot write into it

      ## align
      if (leftadaptive) {
        ansmask = rev(ansmask)
        ansi = which(ansmask)
      } else if (align!="right" && thisn) { ## must be non-adaptive bc adaptive don't support align=center # thisn protects when N=0 with align="left"
        ansmask = shift(ansmask, if (align=="left") 1L-thisn else -floor(thisn/2L), fill=FALSE, type="shift")
        ansi = which(ansmask)
      }
      ## allocate or set pointer to shared memory vector
      thisansi = (i-1L)*nn+j
      if (is.null(out_type)) {
        thisans = vector("list", thislen) # was NULL for out_type=NULL
        if (length(ansi)) thisans[ansi] = thisans_sub
      } else {
        ## FUN.VALUE provided so force disable simplify
        simplify = FALSE
        ## without shared vector workers did not write into thisans, ansi is already aligned here
        if (!use.shm && length(ansi)) {
          thisans[ansi] = if (leftadaptive) rev(thisans_sub) else thisans_sub
        }
      }
      ## fill
      filli = which(!ansmask)
      if (is.null(out_type)) { ## results nested in list
        thisans[filli] = rep_len(list(fill), length(filli))
      } else if (!use.shm) {
        thisans[filli] = as.double(fill)
      } else { ## FUN.VALUE provided, shmvec handle writing to original thisans
        shm_set(thisans, filli, fill)
        if (verbose)
          catf("frollapply fill non-compute indices in shmvec %s\n", address(thisans))
      }
      if (length(ansi) && leftadaptive) {
        if (is.null(out_type)) { ## non-FUN.VALUE
          thisans[ansi] = rev(thisans_sub)
        } else { ## FUN.VALUE
          #setfrev(thisans) ## updates in place no longer needed because workers already wrote at reversed positions via sgn = o_sgn, off = o_off
          #if (verbose)
          #  catf("frollapply uses FUN.VALUE to rev in-place for left adaptive post-processing in shmvec %s\n", address(thisans))
        }
        ## FUN.VALUE no need extra processing, results are already in place in shmvec
      }
      if (!shm.private) { # nocov start ## could not make it private: return a plain vector, and stop using shared vectors in this call
        if (verbose)
          catf("frollapply could not make shared vector private, copying to regular vector and using regular vectors from now on.\n")
        thisans = copy(thisans)
        use.shm = FALSE
      } # nocov end
      ans[[thisansi]] = thisans

      ## simplify
      if (is.function(simplify)) {
        ans[[thisansi]] = tryCatch(
          simplify(ans[[thisansi]]),
          error = function(e) stopf(err.simplify, e[["message"]]),
          warning = function(w) warningf(warn.simplify, w[["message"]])
        )
      } else if (isTRUE(simplify)) {
        ans[[thisansi]] = tryCatch(
          simplifylist(ans[[thisansi]], fill, ansmask),
          error = function(e) stopf(err.simplify, e[["message"]]),
          warning = function(w) warningf(warn.simplify, w[["message"]])
        )
      }
    }
  }

  if (length(ans)) {
    if (!xvec && length(ans)==1L) {
      ans = ans[[1L]] ## unpack atomic input
    } else if (isTRUE(give.names) || is.character(give.names)) {
      ## dynamic names based on `FUN` symbol passed, like plot's x, y axes labels
      fun_anonymous = is.call(fun_arg) && identical(fun_arg[[1L]], as.name("function"))
      ## handle :: and ::: nicely
      fun_ns = is.call(fun_arg) && (
        identical(fun_arg[[1L]], as.name("::")) || identical(fun_arg[[1L]], as.name(":::"))
      )
      if (fun_anonymous) {
        fun_name = "apply"
      } else if (fun_ns) {
        fun_name = fun_arg[[3L]]
      } else if (is.name(fun_arg)) {
        fun_name = as.character(fun_arg)
      } else {
        fun_name = "apply"
      }
      fun_name = gsub(".", "_", fun_name, fixed = TRUE) # we don't want dots in column names
      set.roll.names(ans, give.names, make.roll.names(x.len=nx, n.len=nn, n=orig$N, x.nm=xnam, n.nm=nnam, fun=fun_name, adaptive=orig$adaptive))
    }
  }
  ans
}
