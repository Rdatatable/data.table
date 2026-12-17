shift = function(x, n=1L, fill, type=c("lag", "lead", "shift", "cyclic"), give.names=FALSE) {
  type = match.arg(type)
  if (type == "cyclic" && !missing(fill)) warningf("Provided argument fill=%s will be ignored since type='cyclic'.", fill)
  if (missing(fill)) fill = NA
  stopifnot(is.numeric(n))
  ans = .Call(Cshift, x, as.integer(n), fill, type)
  if (give.names && is.list(ans)) {
    if (is.null(names(x))) {
      xsub = substitute(x)
      if (is.atomic(x) && is.name(xsub)) nx = deparse(xsub, 500L)
      else nx = paste0("V", if (is.atomic(x)) 1L else seq_along(x))
    }
    else nx = names(x)
    if (!(type %chin% c("shift", "cyclic"))) {
      # flip type for negative n, #3223
      neg = (n<0L)
      if (type=="lead" && length(unique(sign(n))) == 3L) neg[ n==0L ] = TRUE   # lead_0 should be named lag_0 for consistency (if mixing signs of n, #3832)
      if (any(neg)) {
        type = rep(type,length(n))
        type[neg] = if (type[1L]=="lead") "lag" else "lead"
        n[neg] = -n[neg]
      }
    }
    setattr(ans, "names",  paste(rep(nx,each=length(n)), type, n, sep="_"))
  }
  ans
}

nafill = function(x, type=c("const", "locf", "nocb"), fill=NA, nan=NA, limit=Inf) {
  type = match.arg(type)
  if (!is.numeric(limit) || length(limit) != 1L || is.na(limit) || limit < 0)
     stopf("limit must be a non-negative scalar numeric")
  .Call(CnafillR, x, type, fill, nan_is_na(nan), FALSE, NULL, as.double(floor(limit)))
}

setnafill = function(x, type=c("const", "locf", "nocb"), fill=NA, nan=NA, cols=seq_along(x), limit=Inf) {
  type = match.arg(type)
  if (is.logical(cols)) {
    if (length(cols) != length(x)) stopf("'cols' is a logical vector of length %d but there are %d columns", length(cols), length(x))
    if (anyNA(cols)) stopf("'cols' contains NA at position %d", which(is.na(cols))[1L])
    cols = which(cols)
  }
  if (!is.numeric(limit) || length(limit) != 1L || is.na(limit) || limit < 0)
     stopf("limit must be a non-negative scalar numeric")
  .Call(CnafillR, x, type, fill, nan_is_na(nan), TRUE, cols, as.double(floor(limit)))
  # columns were updated in place, so a key or index involving them may no longer be valid, #7982
  if (is.data.table(x)) drop_stale_order_attrs(x, names(x)[colnamesInt(x, cols)])
  invisible(x)
}

# drop or shorten a key and any secondary index that sorts by one of cols
drop_stale_order_attrs = function(x, cols) {
  k = key(x)
  hit = k %chin% cols
  if (length(k) && any(hit)) {
    keylength = which.first(hit) - 1L # check if any key can be retained or not
    setattr(x, "sorted", if (keylength > 0L) head(k, keylength) else NULL)
  }
  index = attr(x, "index", exact=TRUE)
  if (!is.null(index)) for (nm in names(attributes(index))) {
    if (any(strsplit(nm, "__", fixed=TRUE)[[1L]][-1L] %chin% cols)) setattr(index, nm, NULL)
  }
  invisible(x)
}
