
## These functions create a special matrix object
## that caches the inverse of the matrix to avoid
## recalculating it repeatedly.

makeCacheMatrix <- function(x = matrix()) {
  m <- NULL

  set <- function(y) {
    x <<- y
    m <<- NULL
  }

  get <- function() x

  setinverse <- function(solve) {
    m <<- solve
  }

  getinverse <- function() m

  list(
    set = set,
    get = get,
    setinverse = setinverse,
    getinverse = getinverse
  )
}

## This function calculates the inverse of a matrix
## or returns the cached inverse if already calculated.

cacheSolve <- function(x, ...) {
  m <- x$getinverse()

  if (!is.null(m)) {
    message("getting cached data")
    return(m)
  }

  data <- x$get()
  m <- solve(data, ...)
  x$setinverse(m)

  m
}
