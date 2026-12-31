# process the body coordinates to determine things like
# 1) pairwise distances between all body parts
# 2) distance and direction of travel between successive frames for all body parts
# 3) ???





removeMiscCols3D <- function(body.label.data, cols.remove) {

  for (col in cols.remove) {
    body.label.data[[col]] <- NULL
  }

  simplify2array(body.label.data)
}

removeAllMiscCols3D <- function(labels.data, cols.remove) {

  print("############ START REMOVING MISCELLANEOUS COLUMNS FROM 3D LABEL DATA #############")
  print(cols.remove)

  coords.data <- list()
  for (rat in names(labels.data)){
    print(rat)
    temp <- labels.data[[rat]]
    coords.data[[rat]] <- removeMiscCols3D(temp, cols.remove = cols.remove)

  }
  print("############ END REMOVING MISCELLANEOUS COLUMNS FROM 3D LABEL DATA #############")

  cat("\n\n")
  coords.data


}


extractAllErrors <- function(labels.data, body.parts) {


  print("############ START EXTRACTING ERRORS FROM 3D LABEL DATA #############")
  print(body.parts)

  error.data <- list()
  for (rat in names(labels.data)){
    print(rat)
    temp <- labels.data[[rat]]
    error.data[[rat]] <- extractErrors(temp, body.parts)

  }
  print("############ END EXTRACTING ERRORS FROM 3D LABEL DATA #############")

  cat("\n\n")
  error.data


}

extractErrors <- function(body.label.data, body.parts) {
  # print(colnames(body.label.data))
  cols <- paste(body.parts, "error", sep = ".")
  # print(cols)
  errors <- list()
  for (bpe in cols) {
    errors[[bpe]] <- mean(body.label.data[[bpe]], na.rm = TRUE)
  }
  errors
}

createAllDistances3D <- function(rat.coords.data, max_cutoff = 600) {

  print("#### CREATING 3D DISTANCE MATRICES ############")
  print(paste("Using max cutoff:", max_cutoff))
  dist.data <- list()
  for (rat in names(rat.coords.data)){
    print(rat)
    temp <- rat.coords.data[[rat]]
    dist.data[[rat]] <- createDistanceMatrix3D(temp)
    dist.data[[rat]][dist.data[[rat]] >= max_cutoff] <- NA

  }

  print("#### END CREATING 3D DISTANCE MATRICES ############")
  cat("\n\n")
  dist.data


}


createDistanceMatrix3D <- function(coord.data, scale = TRUE) {
  ### this uses original coordinates from a data frame, NOT from a (rotated) coordinate array
  xs.names <- paste(body.parts, "x", sep = ".")
  ys.names <- paste(body.parts, "y", sep = ".")
  zs.names <- paste(body.parts, "z", sep = ".")
  distmatrix.list <- list()
  # calculate Euclidean distances for each frame
  for (f in 1:nrow(coord.data)) {
    # scale.dist <- ? # not sure what I wanted here, to scale on the fly?
    coords <- coord.data[f, ]
    xs <- coords[xs.names]
    # print(xs)
    ys <- coords[ys.names]
    # print(ys)
    zs <- coords[zs.names]
    # print(zs)
    xdiffs <- outer(xs, xs, FUN = "-")
    ydiffs <- outer(ys, ys, FUN = "-")
    zdiffs <- outer(zs, zs, FUN = "-")
    dist <- sqrt(xdiffs^2 + ydiffs^2 + zdiffs^2)
    colnames(dist) <- body.parts
    rownames(dist) <- body.parts
    # print(coords) ### too much to print!!
    distmatrix.list[[f]] <- dist
    # if (f > 10) break # for debugging
  }

  simplify2array(distmatrix.list)
}


scaleAllDistances <- function(dist.data) {
  print("#### START SCALING DISTANCES")
  for (rat in names(dist.data)){
    print(rat)
    temp <- dist.data[[rat]]
    dist.data[[rat]] <- scaleDistanceMatrices(temp)
  }
  print("#### END SCALING DISTANCES")
  cat("\n\n")
  dist.data
}




