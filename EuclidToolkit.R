#MATH 130
#Toolkit for drawing diagrams in Euclidean geometry
#Be sure this file is in your default directory (set in Tools/Global Options)
#To use it, insert the line
#source("EuclidToolkit.R")
#install.packages("beepr")   #run this once, than comment it out
#library(beepr)

#Distance between points 
euclid.distance <- function(P,Q){
  sqrt(sum((P-Q)^2))
}

#Angle between BA and BC, found by using the Law of Cosines
euclid.angle <- function(A,B,C,degrees = TRUE){
  x <- sum((A-B)*(C-B))/(euclid.distance(A,B)*euclid.distance(C,B))
  if (degrees) return(acos(x)*180/pi)
  return(acos(x))
}

#Create a blank plot that extends from -xylim to xylim in both x and y
blank.euclid.plot <- function(xylim, show.axes = FALSE)
{
  if(show.axes) {par(mar=c(3,3,1,1))} else {par(mar=c(0.1,0.1,0.1,0.1))}
  plot(NULL, xlim = c(-xylim,xylim), ylim = c(-xylim,xylim), axes = show.axes, asp = 1, pch = 20)             
}

#Draws a segment from start to end on a line where P is at 0, Q is at 1
draw.euclid.line <- function(P, Q, start = 0, end = 1, color = par("fg"), style = par("lty"), width = par("lwd")){
  A <- P+start*(Q-P)
  B <- P + end*(Q-P)
  segments(A[1],A[2],B[1],B[2], col = color, lty = style, lwd = width)
}

#Draws a circle
#radius can be either a number or a vector of the endpoints of a segment (center first).
draw.euclid.circle <- function(center, radius, color = par("fg"), style = par("lty"), width = par("lwd")){
  if(length(radius) >1 ){radius = sqrt(sum((radius-center)*(radius-center))) }
  angles = (0:360)*pi/180
  x <- center[1]+radius*cos(angles)
  y <- center[2]+radius*sin(angles)
  points(x,y, type = "l", col = color, lty = style, lwd = width)
}

#Erases a previously drawn circle
erase.euclid.circle <- function(center, radius){
  draw.euclid.circle(center, radius, color = "white" )
}

#These are enough letters for the Pythagorean Theorem
chLatin <- c("A","B","C","D","E","F","G","H","K","L")
chGreek <- c(expression(alpha),expression(beta),expression(gamma),expression(delta),
             expression(epsilon),expression(zeta),expression(eta),expression(theta),
             expression(kappa),expression(lambda))

#Prints a label next to a single point, with offset being a clock face number
label.euclid.point <- function(pt, name, offset, scale = 0.1, greek = FALSE){
  x <- pt[1] + scale*sin(offset*pi/6)
  y <- pt[2] + scale*cos(offset*pi/6)
  points(pt[1],pt[2])
  if (!greek)
    text(x,y,name)
  else {
    pos <- which(chLatin == name)[1]
    grName <- chGreek[pos]
    text(x,y,grName)
  }
}

#Prints a label next to a single point, with offset being a clock face number
#without the little circle marking the point
label.euclid.point2 <- function(pt, name, offset, scale = 0.1, greek = FALSE){
  x <- pt[1] + scale*sin(offset*pi/6)
  y <- pt[2] + scale*cos(offset*pi/6)
  if (!greek)
    text(x,y,name)
  else {
    pos <- which(chLatin == name)[1]
    grName <- chGreek[pos]
    text(x,y,grName)
  }
}

#Labels multiple points, which are columns of the matrix pts
label.euclid.points <- function(pts, names, offsets, scale = 0.1, greek = FALSE){
  x <- pts[1,] + scale*sin(offsets*pi/6)
  y <- pts[2,] + scale*cos(offsets*pi/6)
  points(pts[1,],pts[2,])
  if (!greek)
    text(x,y,names)
  else {
    grNames <- character(0)
    for (i in 1:length(names)) {
      pos <- which(chLatin == names[i])[1]
      grNames <- c(grNames,chGreek[pos])
    }
    text(x,y,grNames)
  }
}

#Returns a point specified by a mouse click.
#Don't use this in an R Shiny app.
locate.euclid.point <- function(){
  beep()
  pt <- locator(1)
  thePoint <- c(pt$x, pt$y)
  points(pt$x,pt$y)
  return (thePoint)
}

#Returns the third vertex of an equilateral triangle in which ABC go counterclockwise.
#Justified by Proposition 1.
complete.euclid.triangle <- function(ptA, ptB){
  v <- ptB - ptA
  len <- sqrt(sum(v^2)) #length of the segment
  angle <- atan2(v[2],v[1])  #angle with the positive x-axis
  theta <- angle + 2*pi/3    #add 60 degrees
  ptC <- c(ptB[1]+len*cos(theta), ptB[2]+len*sin(theta))
  return(ptC)
}

#Returns a point on the line that joins P and Q.
#If t is negative or greater than 1, the point is outside the segment PQ.
#Justified by postulate 2.
euclid.interpolate <- function(P,Q,t){
  return(t*Q+(1-t)*P)
}

euclid.midpoint <- function(P,Q){
  return (euclid.interpolate(P,Q, 0.5))
}

#Returns a unit vector along the direction from P toward Q
euclid.direction <- function(P,Q){
    return ( (Q-P)/sqrt(sum(Q-P)^2))
}

#Assumes that C is not on the line AB.
#Returns the point where a perpendicular from C intersects line AB.
#Justified by Proposition 12.
euclid.drop.perpendicular <- function(A,B,C){
  theta <- euclid.angle(C,A,B, degrees = FALSE)
  return(euclid.interpolate(A,B,euclid.distance(A,C)*cos(theta)/euclid.distance(A,B)))
}



