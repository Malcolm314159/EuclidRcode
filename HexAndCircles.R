source("EuclidToolkit.R")
blank.euclid.plot(2, show.axes = FALSE)
O <- c(0,0)

draw.euclid.circle(c(0,0),1, color = "black")

draw.euclid.circle(c(1,0),1)

draw.euclid.circle(c(cos(pi/3), sin(pi/3)), 1)

draw.euclid.line(c(1,0), c(cos(pi/3),sin(pi/3)))

draw.euclid.line(c(cos(pi/3),sin(pi/3)), c(cos(2*pi/3),sin(2*pi/3)))
points(1,0)
