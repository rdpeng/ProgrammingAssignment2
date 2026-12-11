## pair of functions to calculate inverse matrix and cache for other calculations. 
## Creates a special object that stores matrix and caches inverse.

## a list of functions to set get matrix then set get inverse

makeCacheMatrix <- function(x = matrix()) {
  b <- NULL
  set <- function(y) {
    x <<- y
    b <<- NULL
  }
  get <- function() x
  setinverse <- function(inverse) b <<- inverse
  getinverse <- function() b
  list(set = set,
       get = get,
       setinverse = setinverse,
       getinverse = getinverse)
}


## Takes the object, the list of functions, from machCacheMatrix().
## 1 call getinverse(), if inverse matrix is not null then it'll 
## bring _b_. If null then calculated and stored in setinverse()
## and then gives inverse.

cacheSolve <- function(x, ...) {
        ## Return a matrix that is the inverse of 'x'
  b <- x$getinverse()
  if(!is.null(b)) {
    message("cached inverse matrix found, getting the matrix...")
    return(b)
  }
  data <- x$get()
  b <- solve(data, ...)
  x$setinverse(b)
  b        
}

## Testing, worked with this example
## special_matrix <- makeCacheMatrix(matrix(1:4, 2, 2))
## cacheSolve(special_matrix)
##       [,1] [,2]
## [1,]   -2  1.5
## [2,]    1 -0.5
