# The makeCacheMatrix function creates a special "matrix", which is really a list
# containing a function to set the value of the matrix, get the value of the 
# matrix, set the value of the inverse and finally get the value of the inverse.


# The function creates a special "matrix" object that can cache its inverse.

makeCacheMatrix <- function(x = matrix()) {
  inv<-NULL
  set<-function(y){
    x<<-y
    inv<<-NULL
  }
  get<-function()x
  setInverse<-function(inverse)inv<<-inverse
  getInverse<-function()inv
  list(set=set, get=get, setInverse=setInverse, getInverse=getInverse)
}


# This function computes the inverse of the special "matrix" returned by the
# makeCacheMatrix. If the inverse has already been calculated (and the matrix has
# not changed), then the cachesolve should retrieve the inverse from the cache.

cacheSolve <- function(x, ...) {
  m<-x$getInverse()
  if(!is.null(inv)){
    message("getting cache data")
    return(inv)
  }
  data<-x$get()
  inv<-solve(data, ...)
  x$setInverse(inv)
  inv
}
