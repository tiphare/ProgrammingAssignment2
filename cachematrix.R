
## These functions create a special object that stores a matrix and 
## caches its inverse to avoid redundant, costly computations.

## This function creates a special "matrix" object, which is actually a list 
## containing functions to set and get the value of the matrix and its inverse.
makeCacheMatrix <- function(x = matrix()) {
    # 'inv' will store the cached inverse matrix; initialized as NULL
    inv <- NULL  
    
    # Function to set a new matrix value
    set <- function(y) {
        x <<- y       # Use '<<-' to assign value to 'x' in the parent environment
        inv <<- NULL  # If the matrix changes, reset the cached inverse to NULL
    }
    
    # Function to get/return the current matrix
    get <- function() x
    
    # Function to manually set the inverse (usually called by cacheSolve)
    setinverse <- function(inverse) {
        inv <<- inverse
    }
    
    # Function to retrieve the cached inverse
    getinverse <- function() inv
    
    # Return a list of the four functions so they can be accessed via the $ operator
    list(
        set = set,
        get = get,
        setinverse = setinverse,
        getinverse = getinverse
    )
}


## This function computes the inverse of the special "matrix" returned by makeCacheMatrix.
## If the inverse has already been calculated (and the matrix hasn't changed),
## it retrieves the inverse from the cache.
cacheSolve <- function(x, ...) {
    # Try to get the inverse from the 'x' object
    inv <- x$getinverse()
    
    # If 'inv' is not NULL, we have a cached result! 
    if (!is.null(inv)) {
        message("getting cached data")
        return(inv) # Return the cached version and exit the function
    }
    
    # If we are here, it means there was no cache. 
    # 1. Get the original matrix
    data <- x$get()
    
    # 2. Calculate the inverse using the solve() function
    inv <- solve(data, ...)
    
    # 3. Save the result back into the object's cache for next time
    x$setinverse(inv)
    
    # Return the newly calculated inverse
    inv
}
