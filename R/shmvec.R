.shm = new.env()
# counter for unique shmvec names
.shm$k = 0L

# creates shared vector double
shm_double = function(n) {
  .shm$k = .shm$k + 1L
  .Call(Cshm_map, sprintf("/shmvec-%d-%d", Sys.getpid(), .shm$k), as.double(n), TRUE)
}

# unsafe to call with random input
# does not check i range - neither here, nor low level - for speed
# see "validate index range" below for safety requirements
shm_set = function(x, i, v) {
  stopifnot(length(v) == 1L || length(v) == length(i))
  #i = as.double(i) # keep integer, shm_set supports directly
  v = as.double(v)
  # validate index range is expensive
  #stopifnot(!anyNA(i), i >= 1, i <= length(x))
  invisible(.Call(Cshm_set, x, i, v))
}
