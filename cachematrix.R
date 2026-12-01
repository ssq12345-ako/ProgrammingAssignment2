## These two functions work together to avoid recomputing a matrix inverse.
## makeCacheMatrix wraps a matrix in a special object that can store its
## inverse, and cacheSolve computes the inverse only if it isn't cached yet.

## makeCacheMatrix creates a special "matrix" object, which is really a list
## of four functions: set/get for the matrix, and setinverse/getinverse for
## the cached inverse. The matrix (x) and the cached inverse (inv) live in
## the enclosing environment and are modified with the <<- operator.
makeCacheMatrix <- function(x = matrix()) {
  inv <- NULL
  set <- function(y) {
    x <<- y
    inv <<- NULL          # new matrix, so old cached inverse is invalid
  }
  get <- function() x
  setinverse <- function(inverse) inv <<- inverse
  getinverse <- function() inv
  list(set = set,
       get = get,
       setinverse = setinverse,
       getinverse = getinverse)
}


## cacheSolve returns the inverse of the special "matrix" created by
## makeCacheMatrix. If the inverse is already cached, it returns the cached
## value (with a message). Otherwise it computes the inverse with solve(),
## caches it, and returns it.
cacheSolve <- function(x, ...) {
  ## Return a matrix that is the inverse of 'x'
  inv <- x$getinverse()
  if (!is.null(inv)) {
    message("getting cached data")
    return(inv)
  }
  data <- x$get()
  inv <- solve(data, ...)
  x$setinverse(inv)
  inv
}