# (projective) geometry
#

# library(pracma)

# returns a vector that defines a plane passing through three specified points, positive direction determined by
# right-hand rule of p3-p2 rotating to p1-p2, i.e. the vector is rotating from p3 to p1 about p2
createPlaneVector <- function(point1, point2, point3, normalize = TRUE) {

  # define the plane through three points:
  # https://en.wikipedia.org/wiki/Euclidean_planes_in_three-dimensional_space#Describing_a_plane_with_a_point_and_two_vectors_lying_on_it
  # 1) form two vectors with same origin in point2
  b <- point1 - point2 # vec.2->1
  a <- point3 - point2 # vec.3->1

  # 2) use cross-product rule to find the normal
  # https://en.wikipedia.org/wiki/Cross_product
  #
  pi1 <- a[2]*b[3] - a[3]*b[2] # a
  pi2 <- a[3]*b[1] - a[1]*b[3] # b
  pi3 <- a[1]*b[2] - a[2]*b[1] # c


  pi4 <- - (c(pi1, pi2, pi3) %*% point2) # d


  plane.vector <- c(pi1, pi2, pi3, pi4) # or cbind?
  names(plane.vector) <- c("a", "b", "c", "d")
  if (normalize) {
    vec.norm <- sqrt(sum(plane.vector[-4]^2))
    plane.vector <- plane.vector/vec.norm
  }

  plane.vector # in homogeneous coordinates

}


# output a sequence of vectors that define a plane passing through three specified body parts
planeSequence <- function(rat.coord.data, part1, part2, part3) {

  point1.vars <- paste(part1,   coords.labels.3d, sep = ".")
  point2.vars <- paste(part2,   coords.labels.3d, sep = ".")
  point3.vars <- paste(part3,   coords.labels.3d, sep = ".")

  # print(point1.vars)

  vec.seq <- matrix(numeric(), ncol = 4)
  for (frame in 1:3) { # nrow(rat.coord.data)
    # frame.coords <- rat.coord.data[frame, ]
    print(frame)
    point1.coords <- rat.coord.data[frame, point1.vars]
    point2.coords <- rat.coord.data[frame, point2.vars]
    point3.coords <- rat.coord.data[frame, point3.vars]
    print(point1.coords)
    print(point2.coords)
    print(point3.coords)

    plane.vec <- createPlaneVector(point1.coords, point2.coords, point3.coords)
    print(plane.vec)
    vec.seq <- rbind(vec.seq, plane.vec)
    print("")
  }
  vec.seq
}


# vect3d.array is a array of 3D coordinates, 3d vectors are in columns
rotateCoords <- function(RotMat, vect3d.array) {
  if (dim(vect3d.array)[1] != 3) print("incorrect number of dimensions!")
  return (RotMat %*% vect3d.array)
}




rotationMatrix <- function(vect1, vect2) {
  # found here: https://stackoverflow.com/questions/45142959/calculate-rotation-matrix-to-align-two-vectors-in-3d-space

  # make sure the vectors are normalized
  a <- drop(vect1/sqrt(sum(vect1^2)))
  b <- drop(vect2/sqrt(sum(vect2^2)))

  # print(a)
  # print(b)
  # cat("\n")

  v <- cross(a, b)
  # print(v)

  c <- drop(a %*% b)
  # print(c)

  s <- sqrt(sum(v^2))
  # print(s)

  kmat <- matrix( c(    0, -v[3],  v[2],
                        v[3],     0, -v[1],
                        -v[2],  v[1],    0),
                  byrow = TRUE, ncol = 3)

  # print(kmat)
  rotation_matrix <- diag(3) + kmat +  (kmat %*% kmat) * ((1 - c) / (s^2))
  rotation_matrix
}


crossV <- function(a, b) { # I thought that crossV in package pracma does not work for collinear vectors
  s1 <- a[2]*b[3] - a[3]*b[2]
  s2 <- a[3]*b[1] - a[1]*b[3]
  s3 <- a[1]*b[2] - a[2]*b[1]

  c(s1, s2, s3)

}


getPoint <- function(array.data, frame, parts) {
  # array.data -- the array of coordinates for every frame, as read from csv file
  # frame -- frame, 1-based, but 0-based if read in python/opencv
  # part -- body part of the animal
  vars <- outer(parts, coords.labels.3d, FUN = paste, sep = ".")
  # vars <- paste(parts, coords.labels.3d, sep = ".")
  # print(vars)
  points <- matrix(numeric(), nrow = 3, ncol = 1)
  for (var in 1:nrow(vars)) {
    point <- matrix(array.data[frame, vars[var, ]], ncol = 1)
    # print(point)
    points <- cbind(points, point)
  }
  points <- as.matrix(points[, -1]) ## to remove the first (empty, NA) column
  # print(points)
  rownames(points) <- coords.labels.3d
  colnames(points) <- parts
  return(points) # TODO: should I make it into homogeneous coordinates? a column vector?


}



findRotationMatrix <- function(coords.data, frame = 1,
                               body.parts = c("tip of tail", "right hind paw", "left hind paw")) {

  # determines rotation matrix for a specific frame and set of body parts of the animal
  p2 <- getPoint(coords.data, frame, body.parts[1])

  p3 <- getPoint(coords.data, frame, body.parts[2])

  p1 <- getPoint(coords.data, frame, body.parts[3])

  # print(p1)
  # print(p2)
  # print(p3)
  #
  foot.plane.coords <- createPlaneVector(p1, p2, p3, normalize = TRUE)
  # print(foot.plane.coords)

  rot.mat <- rotationMatrix(foot.plane.coords[-4], c(0, 0, 1))
  # rot.mat <- rotationMatrix(c(0, -1, 0), c(0, 0, 1))

  # print(rot.mat)
  # print(rot.mat %*% t(rot.mat))
  #
  rot.mat
}

rotateAllFrames <- function(coords.data, rot.mat) {
  #### IMPORTANT
  #### re-shapes the coordinates into 3 x frames x body.parts, 3-dimensional array
  #### where rows are x, y, z coordinates
  #### columns are frames, and
  #### 3rd dimension(depth) is body parts
  ####

  # print("############ ROTATING ALL FRAMES ####################")
  rows <- length(coords.labels.3d)
  cols <- nrow(coords.data)
  # cols <- 4
  n.parts <- length(body.parts)
  coords <- array(numeric(), dim = c(rows, cols, n.parts),
                  dimnames = list("coords" = coords.labels.3d, "frames" = 1:cols, "body.parts" = body.parts))
  for (frame in 1:cols) { #

    point.set <- getPoint(coords.data, frame, body.parts)
    rot.points <- rotateCoords(rot.mat, point.set)
    # print(rot.points[, "tip of tail"])
    coords[, frame, ] <- rot.points
  }

  # print("############ END ROTATING ALL FRAMES ####################")

  coords
}


rotateAllAnimals <- function(rat.coords.list, rot.mat) {
  print("#### ROTATING ALL ANIMALSS ############")
  rotated.coords.list <- list()
  for (rat in names(rat.coords.list)){
    print(rat)
    temp <- rat.coords.list[[rat]]

    rotated.coords.list[[rat]] <- rotateAllFrames(temp, rot.mat)

  }

  print("#### END ROTATING ALL ANIMALS ############")
  cat("\n\n")
  rotated.coords.list


}


########### TESTING PROCEDURES ##############

test_getPoint <- function() {
  p1 <- getPoint(body.coords.3d.data[[1]], 985, "nose")
  print(p1)

}


testRotateRat <- function() {
  # determine the rotation matrix:
  # 1) identify the frame where specific body parts, like tail/base of tail and the two hind paws,
  # are in the horizontal plane
  # 2) get the coordinates for the three parts defining the plane
  # 3) determine the rotation matrix to bring the horiontal plane to (0, 0, 1) plane.


  p2 <- getPoint(body.coords.3d.data[[1]], 985, "tip of tail")

  p3 <- getPoint(body.coords.3d.data[[1]], 985, "right hind paw")

  p1 <- getPoint(body.coords.3d.data[[1]], 985, "left hind paw")

  print(p1)
  print(p2)
  print(p3)
  #
  foot.plane.coords <- createPlaneVector(p1, p2, p3, normalize = TRUE)
  print(foot.plane.coords)

  rot.mat <- rotationMatrix(foot.plane.coords[-4], c(0, 0, 1))

  temp.rot.mat <<- rot.mat

  print(rot.mat)
  print(rot.mat %*% t(rot.mat))

  new.coords <- rotateCoords(rot.mat, cbind(p1, p2, p3))

  print(new.coords)
}



testRotationMatrix <- function() {

  vect1 = c(1, 0, 0)
  vect2 = c(0, 1, 0)

  crossV(c(1, 0, 0), c(0, 1, 0)) # == c(0, 0, 1)
  # cross(c(1, 2, 3), c(4, 5, 6))  # -3  6 -3
  r <- rotationMatrix(vect1, vect2)
  print(r)
  cat("\n\n")

  print("######### Another test ############")
  # from https://stackoverflow.com/questions/45142959/calculate-rotation-matrix-to-align-two-vectors-in-3d-space
  #
  vec1 <- rbind(2, 3, 2.5)
  vec1 <- vec1/norm(vec1, type = "E")
  vec2 <- rbind(-3, 1, -3.4)
  vec2 <- vec2/norm(vec2, type = "E")

  mat = rotationMatrix(vec1, vec2)
  vec1_rot = drop(mat %*% vec1)
  print(vec1)
  print(vec1_rot)
  print(vec2)
  print(all.equal(vec1_rot, vec2))

}



testPlaneVector <- function() {

  # points lie on the coordinate axes
  pt1 <- c(1, 0, 0) # x
  pt2 <- c(0, 1, 0) # y
  pt3 <- c(0, 0, 1) # z

  res.norm <- createPlaneVector(pt1, pt2, pt3) # should be c(0.5773503, 0.5773503, 0.5773503  -0.5773503) normalized or
  print(res.norm)
  res.not.norm <- createPlaneVector(pt1, pt2, pt3, normalize = FALSE)  # c(-1, -1, -1, 1) not normalized
  print(res.not.norm)

  res <- res.norm
  # using origin (0, 0, 0) the closes point on the plane is
  # https://en.wikipedia.org/wiki/Euclidean_planes_in_three-dimensional_space#Distance_from_a_point_to_a_plane
  a <- res[1]
  b <- res[2]
  c <- res[3]
  d <- res[4]

  denom <- a^2 + b^2 + c^2
  x <- a*d/denom
  y <- b*d/denom
  z <- c*d/denom

  dist <- sqrt(x^2 + y^2 + z^2)
  print(dist) # which should be equal to d/norm(n), ie res[4] in normalized coordinates
}




