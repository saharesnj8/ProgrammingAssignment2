## These functions create a special matrix object that can store
## the inverse of a matrix and reuse it without recalculating.

## Creates a special matrix object that stores the matrix and its inverse.

makeCacheMatrix <- function(x = matrix()) {
 inverse <- NULL
        
        set <- function(y) {
                x <<- y
                inverse <<- NULL
        }
        
        get <- function() x
        
        setinverse <- function(solve) 
                inverse <<- solve
        
        getinverse <- function() inverse
        
        list(set = set,
             get = get,
             setinverse = setinverse,
             getinverse = getinverse)
}


## Calculates the inverse of the special matrix. If the inverse is
## already cached, it returns the cached value instead of recalculating.

cacheSolve <- function(x, ...) {
        ## Return a matrix that is the inverse of 'x'
        inverse <- x$getinverse()
        
        if (!is.null(inverse)) {
                message("getting cached data")
                return(inverse)
        }
        
        data <- x$get()
        inverse <- solve(data, ...)
        
        x$setinverse(inverse)
        
        inverse
}
