.shm = new.env()
# counter for unique shmvec names
.shm$k = 0L

# unique name for a new shared vector
shm_name = function() {
  .shm$k = .shm$k + 1L
  sprintf("/shmvec-%d-%d", Sys.getpid(), .shm$k)
}

# creates shared vector double under given name
shm_double = function(n, name=shm_name()) {
  .Call(Cshm_map, name, as.double(n), TRUE)
}

# opens existing shared vector by name, used by workers
shm_attach = function(name, n) {
  .Call(Cshm_map, name, as.double(n), FALSE)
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

# free by name
shm_drop_name = function(x, private=FALSE) invisible(.Call(Cshm_drop_name, x, private))
