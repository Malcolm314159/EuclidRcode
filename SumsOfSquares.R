options(scipen = 999)

BigSum <- function(x){
  sum <- 0
  for (n in 0:x) {
    sum <- sum + n
  }
  return(sum)
}

BiggerSum <- function(x){
  sum <- 0
  for (n in 0:x){
    sum <- sum + n^3
  }
  return(sum)
}

x <- c()
y <- c()
for (i in 0:10) {
  x <- c(x, i)
  y <- c(y, BiggerSum(i))
}
plot(x,y)