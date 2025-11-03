## This function creates a special "matrix" object that can cache its inverse.

makeCacheMatrix <- function(x = matrix()) {
  
  # 'i' will store the cached inverse. We initialize it to NULL.
  i <- NULL
  
  # This is the 'set' function. It sets the value of the matrix.
  # It also resets the cached inverse 'i' to NULL, 
  # because the old inverse is no longer valid.
  set <- function(y) {
    x <<- y
    i <<- NULL
  }
  
  # This is the 'get' function. It just returns the matrix 'x'.
  get <- function() x
  
  # This function sets the value of the inverse 'i'.
  # It's called by cacheSolve.
  setinverse <- function(inverse) i <<- inverse
  
  # This function gets the value of the inverse 'i'.
  getinverse <- function() i
  
  # This returns a list of all the functions, giving them names.
  # This is the "special matrix object" that cacheSolve will use.
  list(set = set, 
       get = get,
       setinverse = setinverse,
       getinverse = getinverse)
}

## This function computes the inverse of the special "matrix" returned by 
## makeCacheMatrix above. If the inverse has already been calculated 
## (and the matrix has not changed), then cacheSolve should retrieve 
## the inverse from the cache.

cacheSolve <- function(x, ...) {
  
  # 1. Try to get the cached inverse using the $getinverse() function
  i <- x$getinverse()
  
  # 2. Check if the inverse 'i' is NOT NULL.
  # If it's not NULL, we have a cached value!
  if (!is.null(i)) {
    message("getting cached data")
    return(i) # Return the cached inverse and skip the rest.
  }
  
  # 3. If 'i' was NULL (no cache), we must compute the inverse.
  # Get the matrix using the $get() function.
  data <- x$get()
  
  # Calculate the inverse using the solve() function.
  i <- solve(data, ...)
  
  # Cache this newly computed inverse using the $setinverse() function.
  x$setinverse(i)
  
  # Return the new inverse.
  i
}