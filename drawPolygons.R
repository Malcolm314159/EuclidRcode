source("EuclidToolkit.R")
blank.euclid.plot(1.5, show.axes = FALSE)
O <- c(0,0)

draw.euclid.circle(c(0,0),1, color = "red")


n <- 6
  
  
  
xvals <- c(1)
yvals <- c(0)
for (i in 1:n) {
  xvals <- c(xvals, cos(i*2*pi/n))
  yvals <- c(yvals, sin(i*2*pi/n))
}

for (i in 1:n) {
  A <- c(xvals[i], yvals[i])
  B <- c(xvals[i+1], yvals[i+1])
  draw.euclid.line(A, B)
}

label.euclid.point2(O, paste(n,"sides"), 0)