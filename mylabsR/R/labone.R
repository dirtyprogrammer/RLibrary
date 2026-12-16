is_valid_triangle<- function(a,b,c){
  return((a+b>c)&(b+c>a)&(a+c>b))
}
triangle_type <- function(a,b,c){
  if(a==b && b==c){
    return("equilateral")
  }
  else if(a==b || b==c || a==c){
    retuen("isosceles")
  }
  else{
    return("scalene")
  }
}
triangle_area <- function(a,b,c){
  s <- (a+b+c)/2
  area <-sqrt(s*(s-a)*(s-b)*(s-c))
  return(area)
}
validate_input <- function(x){
  if(!is.numeric(x) || x<=0){
    stop("ERROR: Input must be a positive number.")
  }
  return(TRUE)
}
cat("Enter the length of the side of the triangle: \n")
## Enter the length of the side of the triangle:
## Enter the length of the side of the triangle:
a <- 4
b <- 3
c <- 2
tryCatch({
  validate_input(a)
  validate_input(b)
  validate_input(c)
  if(!is_valid_triangle(a,b,c)){
    stop("ERROR:The given side do not form a valid triangle.")
  }
  type_of_triangle <- triangle_type(a,b,c)
  cat("The triangle is:",type_of_triangle,"\n")
})

## The triangle is: scalene