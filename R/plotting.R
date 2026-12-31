# plotting

#library(lattice) # strangely xyplot() does not plot inside functions
# see also https://sportstatisticsrsweet.wordpress.com/2016/06/07/analysing-repeated-measures-data/

# library(stringi)
# library(stringr)

# library(scatterplot3d)

basic.Plots <- function(rat.data, activity) {

  cols <- paste(basic.stats, activity, sep = " ")

  for (c in cols) {

    # boxplot(data[[c]] ~ data[["condition"]], ylab = c, xlab = "Condition") # NOT for dependent/repeated measures data!
    # form.str <- paste(c, " ~ yesno|substance", sep = "")
    form.str <- paste("`", c, "`",  " ~ yesno|substance", sep = "")
    print(as.formula(form.str))
    file.name <- paste("Plots/", c, ".pdf", sep = "")
    # pdf(file = file.name)
    xyplot(as.formula(form.str), group = ratid, data = rat.data,
           type = "b", outer = TRUE,
           subset = camera =="camera 1", file = file.name)
    # dev.off()
  }

}


################# DISTANCE PLOTTING ############################

## plot distribution of distances for two given body parts in a single animal, called by plotAllBDHist()
plotDistanceHist <- function(dist.array, body.part.1, body.part.2) {
  # print(paste(body.part.1, body.part.2))
  data <- dist.array[body.part.1, body.part.2, ]
  # title main = paste(body.part.1, "vs", body.part.2
  hist(data, main = paste(body.part.1, "vs", body.part.2), breaks = seq(0, 600, by = 10))
  # lines(density(data))

}


## plots distribution of all pairwise body part distances for a single animal, one distance per plot per file. Hence, many files

plotAllDistanceHist <- function(dist.array) {
  plot.folder <- "Plots/HISTOGRAMS/"
  for (i in 1:(length(body.parts) - 1)) {
    for (j in (i+1):length(body.parts)) {
      pdf(paste(plot.folder, body.parts[i], " vs ", body.parts[j], ".pdf", sep = ""))
      plotDistanceHist(dist.array, body.parts[i], body.parts[j])
      dev.off()
    }
  }
}



# plots distributions of distances between two body parts for two animals. Hence, two plots on one sheet.
plotTwoAnimalsDistanceHist <- function(dist.array.1, dist.array.2, body.part.1, body.part.2) {

  # dev.off()
  split.screen(c(2, 1))
  screen(1)
  plotDistanceHist(dist.array.1, body.part.1, body.part.2)

  screen(2)
  plotDistanceHist(dist.array.2, body.part.1, body.part.2)
  close.screen(all.screens  = TRUE)
  # dev.off()
}


# obtain distribution (no plot) of distances for two given body parts in a single animal, used by plotTwoDist()
getDistanceDensity <- function(dist.array, body.part.1, body.part.2, x_lims = c(0, 350), band = 10) {
  ### !!!! bandwidth is really important especially if we are couting rare events, say with particularly large or small distance.
  ### check distance frequency at distances > 500,  (or really close to 0)
  data <- dist.array[body.part.1, body.part.2, ]
  # print(head(data))
  # print(bandwidth)
  if (sum(!is.na(data)) > 50) { # if we have at least 50 data points
    d <- density(data, bw = band, from = x_lims[1], to = x_lims[2], na.rm = TRUE)
  } else {
    d <- NULL
  }
  d
}



# plot ALL pairwise distance distributions (as separate files) for two given (treat vs control) rats

plotAllTwoAnimalDistanceHist <- function(dist.arrays, cfa.rat.label, ref.label, thresh = NULL, save.plot = FALSE) {
  plot.folder <- "Plots/HISTOGRAMS/"
  sub.folder <- paste0(plot.folder, cfa.rat.label, "/")
  print(sub.folder)
  if (!dir.exists(sub.folder))  dir.create(sub.folder)

  for (i in 1:(length(body.parts) - 1) ) {
    for (j in (i+1):length(body.parts)) {
      if (save.plot) pdf(paste(sub.folder, cfa.rat.label, " vs ", ref.label, " ", body.parts[i], " vs ", body.parts[j], ".pdf", sep = ""))
      ### to convert to PNG/SVG later. use convert at the terminal
      # if (save.plot) png(paste(sub.folder, cfa.rat.label, " vs ", ref.label, " ", body.parts[i], " vs ", body.parts[j], ".png", sep = ""), res = 600,
       #                   width = 3600, height = 3600)
      plotTwoAnimalDistanceHist(dist.array.1 = dist.arrays[[ref.label]], dist.array.2 = dist.arrays[[cfa.rat.label]],
                  body.parts[i], body.parts[j], thresh = thresh)
      if (save.plot) dev.off()
    }
  }
}


################# COMPARISON MATRICES ############################
#################

createLocationComparisonMatrix <- function(loc.array = rotated.body.coords.3d.array, rat_set = "",
                                           coord = "", r_colors = NULL, folder = NULL,
                                           x_lims = c(-100, 150), y_lims = c(0, 0.03), band = 10) {  # lims depend on the coordinate, pass as a parameter?
  plotFolder <- paste0("Plots/", folder, "/")
  fn = paste0(rat_set[1], " Coord-", coord,  " -- Body Part ", folder, " Density.pdf")


  # body.parts <- dimnames(loc.array[[ rat_set[1] ]])[["body.parts"]]
  body.parts <- dimnames(loc.array[[ rat_set[1] ]])[[3]]
  # print(body.parts)
  #
  # fill the matrix with values
  # fill the square space with as square layout as possible
  n_parts <- length(body.parts)
  h <- ceiling(sqrt(n_parts))
  w <- ceiling(n_parts/h)
  # print(h)
  # print(w)
  layout.mat <- matrix(0, nrow = h, ncol = w)


  # filling order
  ord <- 1
  for (i in 1:h ) {
    for (j in 1:w) {
      layout.mat[i, j] <- ord
      ord <- ord + 1
    }
  }

  pdf(paste(plotFolder, fn, sep = ""), height = 25, width = 25, onefile = FALSE)
  par(omi = c(0.5, 0.5, 1.0, 0.1))
  # par(mfrow = c(length(body.parts), length(body.parts)))
  layout(layout.mat)
  # print(par("mar"))
  par(mar = c(3, 3, 0, 0) + 0.1)
  for (i in 1:length(body.parts)) { # must be same order  as in order filling above
    plot1CoordGroupDens(rotated.coords.list = loc.array, rat_group = rat_set,
                        body.parts[i], coord = coord, r_colors = r_colors,
                        x_lims = x_lims, y_lims = y_lims, band = band) # lims depend on the coordinate, pass as a parameter?

  }

  # set the title
  mtext(paste0("Distribution of Body Part Location for", rat_set[1], " rats"),
        side = 3, outer = TRUE, cex = 3, line = 1)


  dev.off()

}


plot1CoordGroupDens <- function(rotated.coords.list, rat_group, body.part = "",
                                coord = "", r_colors, x_lims = c(-Inf, Inf), y_lims = c(0, 0.06), band = 10) {



  # dev.off()
  # par(mai = c(1.2, 1.2, 0.2, 0.2)) # need to accommodate larger font
  # par(cex = 1.5)
  par(cex = 0.66)
  # y_lims = c(0, 0.06)
  # plot(NULL, xlim = c(0, 30), ylim = c(0, 0.5), main = paste(body.part.1, "vs", body.part.2),) # this is for scaled data
  plot(NULL, xlim = x_lims, ylim = y_lims, ylab = NULL, xlab = NULL) # this is for unscaled 3D data

  for (rat in rat_group) {
    ###
    dens <- get1CoordRotDensity(rotated.coords.list[[rat]], body.part = body.part, coord = coord,
                                lims = x_lims, bandwidth = band) # bw = 10 for unscaled data and 0.5 for scaled
    if (is.null(dens)) {
      abline(h = 0, col = r_colors[rat]) #
    } else {
      lines(dens, col = r_colors[rat], lwd = 2) #
    }
  }

  # MAY need later
  # for (thresh.i in thresh) {
  #   abline(v = thresh.i, lty = 2)
  # }
  # legend("topleft", lty = 1, col = c("red", "blue"), legend = c("Treat", "Contr"))
  text(0.8*x_lims[2], 0.9*y_lims[2], labels = paste0(body.part, ", ", coord), cex = 2)

}



# create a matrix of plots the show distribution of all pairwise distances for two (CFA vs control) rats
# use rats c("2597 CFA camera 1", "2597 no CFA camera 1") for comparison
createDistancePlotMatrix <- function (dist.arrays = body.distance.3d.data, rat_set = "",
                                      r_colors = NULL, folder = NULL,
                                      x_lims = c(-Inf, Inf), y_lims = c(0, 0.03), band = 10) {
  plotFolder <- paste0("Plots/", folder, "/")
  fn = paste0(rat_set[1], " Body Part ", folder, " Density.pdf")

  # body.parts <- dimnames(dist.arrays[[ rat_set[1] ]])[["coords"]]
  body.parts <- dimnames(dist.arrays[[ rat_set[1] ]])[[1]]
  # print(body.parts)

  # fill the matrix with values
  layout.mat <- matrix(0, nrow = length(body.parts), ncol = length(body.parts))


  ord <- 1
  for (i in 2:length(body.parts) ) { # order filling
    for (j in 1:(i-1)) {
      layout.mat[i, j] <- ord
      ord <- ord + 1
    }
  }

  # now the diagonal
  for (i in 1:length(body.parts)) {
    layout.mat[i, i] <- ord
    ord <- ord + 1
  }

  pdf(paste(plotFolder, fn, sep = ""), height = 25, width = 25, onefile = FALSE)
  par(omi = c(0.5, 0.5, 1.0, 0.1))
  # par(mfrow = c(length(body.parts), length(body.parts)))
  layout(layout.mat)
  # print(par("mar"))
  par(mar = c(3, 3, 0, 0) + 0.1)
  for (i in 2:length(body.parts)) { # must be same order  as in order filling above
    for (j in 1:(i-1)) {
      plotSetDistanceDens(dist.arrays, rat_set, body.parts[i], body.parts[j], r_colors, x_lims, y_lims, band)
    }

  }

  # plot the variable names on the diagonal
  for (i in 1:length(body.parts)) {

    plot(NULL, xlim = c(0, 1), ylim = c(0, 1), axes = FALSE, type = "n")
    # par(cex = 1.5)
    text(0.5, 0.5, labels = body.parts[i], cex = 1.5)

  }

  # set the title
  mtext(paste("Distribution of Pairwise Distances Between Body Parts for \n", rat_set[1], "rats"),
        side = 3, outer = TRUE, cex = 3)


  dev.off()
}


# plots a inter-part distance distribution for the specified body parts, one per rat.
# accepts the pairwise distance array which is a set of symmetric distance matrices, one per frame
# thresh is a set of values to show as vertical dashed lines

plotSetDistanceDens <- function(dist.arrays, rat_set, body.part.1, body.part.2, r_colors,
                                x_lims = c(0, 300), y_lims = c(0, 0.03), band = 10, thresh = NULL ) {

  # dev.off()
  # par(mai = c(1.2, 1.2, 0.2, 0.2)) # need to accommodate larger font
  # par(cex = 1.5)
  par(cex = 0.66)
  # plot(NULL, xlim = c(0, 30), ylim = c(0, 0.5), main = paste(body.part.1, "vs", body.part.2),) # this is for scaled data
  plot(NULL, xlim = x_lims, ylim = y_lims, ylab = "density", xlab = "distance") # this is for unscaled 3D data

  for (rat in rat_set) {
    # print(rat)
    # print(body.part.1)
    # print(body.part.2)

    dens <- getDistanceDensity(dist.arrays[[rat]],
                               body.part.1, body.part.2, x_lims = x_lims, band = band) # bw = 10 for unscaled data and 0.5 for scaled

    if (is.null(dens)) {
      abline(h = 0, col = r_colors[rat]) #
    } else {
      lines(dens, col = r_colors[rat]) #
    }

  }

  for (thresh.i in thresh) {
    abline(v = thresh.i, lty = 2)
  }

  # legend("topleft", lty = 1, col = c("red", "blue"), legend = c("Treat", "Contr")) ### TODO:  Need to make it optional
  legend("topleft", legend = rat_set, lty = 1,
         col = c(r_colors[rat_set[1]], r_colors[rat_set[2]])) ### TODO:  Need to make it optional



}

################################### RAW COORDINATE PLOTTING ##########################

################# ONE COORDINATE ##########

# plot absolute coordinates (x or y, NOT distances) given in vars parameter for two (CFA vs control) rats
plot2Coords2Animals <- function(coords.data = body.coords.data, cfa.rat.label, ref.label, r.colors = rat.colors, vars = c("nose.y"), thresh = 0, save.plots = TRUE) {
  plot.folder <- "Plots/COORDINATES/"

  # cfa.rat.label <- rat.pair[1] # ASSUMES the first rat is CFA
  # ref.label <- rat.pair[2] # ASSUMES the second rat is reference/control
  sub.folder <- paste0(plot.folder, cfa.rat.label, "/")
  if (!dir.exists(sub.folder))  dir.create(sub.folder)

  # plot the nose height for a pair of rats
  for (var in vars) {
    if (save.plots) pdf(paste(sub.folder, cfa.rat.label, " vs ", ref.label, " ", var, ".pdf", sep = ""))
    par(mai = c(1.2, 1.2, 0.2, 0.2)) # need to accommodate larger font
    par(cex = 1.5)

    plot(density(coords.data[[cfa.rat.label]][, var], na.rm = TRUE), col = rat.colors[cfa.rat.label], main = "",
         xlab = paste0(var, "-coordinate"), ylab = "density")
    lines(density(coords.data[[ref.label]][, var], na.rm = TRUE), col = rat.colors[ref.label], pch = "")
    for (thresh.i in thresh) {
      abline(v = thresh.i, lty = 2)
    }
    legend("topright", lty = 1, col = c("red", "blue"), legend = c("CFA", "no CFA"))
    if (save.plots) dev.off()

  }
}


# plot a histogram of a particular coordinate for a particular body part for a coordinate data
plot1CoordHist <- function(rat.coords.data, body.part = "", coord = "") {
  var <- paste(body.part, coord, sep = ".")
  print(var)
  data <- rat.coords.data[, var]
  # print(head(data))
  hist(data, freq = FALSE, main = paste("Histogram of", var))


}


plot1CoordRotHist <- function(rotated.coords.data, body.part = "", coord = "") {
  # takes an array of coordinates/frames/bodyparts, NOT a list of them
  # plot a distribution of a particular coordinate for a particular body part for a *rotated* coordinate data
  data <- rotated.coords.data[coord, , body.part]
  # print(head(data))
  hist(data, freq = FALSE, main = paste("Histogram of", paste(body.part, coord, sep = ".")))



}

get1CoordRotDensity <- function(rotated.coords.data, body.part = "", coord = "", lims, bandwidth = 10) {
  # get density (not plot) for a specified *rotated* coordinate

  data <- rotated.coords.data[coord, , body.part]

  if (sum(!is.na(data)) > 50) { # if we have at least 50 data points
    d <- density(data, bw = bandwidth, from = lims[1], to = lims[2], na.rm = TRUE)
  } else {
    d <- NULL
  }
  d

}

plot1Coord2AnimalsDens <- function(rotated.coords.list, cfa.label = "",
                                   ref.label = "Naive", body.part = "", coord = "", lims = c(-Inf, Inf), band = 10) {


  coord.array.cfa <- rotated.coords.list[[cfa.label]]
  coord.array.ref <- rotated.coords.list[[ref.label]]

  # dev.off()
  # par(mai = c(1.2, 1.2, 0.2, 0.2)) # need to accommodate larger font
  # par(cex = 1.5)
  par(cex = 0.66)
  # plot(NULL, xlim = c(0, 30), ylim = c(0, 0.5), main = paste(body.part.1, "vs", body.part.2),) # this is for scaled data
  plot(NULL, xlim = lims, ylim = c(0, 0.03), ylab = "density", xlab = paste(body.part, coord)) # this is for unscaled 3D data

  ### ASSUMES the dist.array.1 is from a NO PAIN animal
  dens.1 <- get1CoordRotDensity(coord.array.ref, body.part = body.part, coord = coord,
                                lims = lims, bandwidth = band) # bw = 10 for unscaled data and 0.5 for scaled
  if (is.null(dens.1)) {
    abline(h = 0, col = "blue") # no PAIN/CFA
  } else {
    lines(dens.1, col = "blue") # no PAIN/CFA
  }

  ### ASSUMES the dist.array.2 is from a PAIN animal
  dens.2 <- get1CoordRotDensity(coord.array.cfa, body.part = body.part, coord = coord,
                                lims = lims, bandwidth = band)
  if (is.null(dens.2)) {
    abline(h = 0, col = "red") # PAIN/CFA
  } else {
    lines(dens.2, col = "red") # PAIN/CFA
  }

  # MAY need later
  # for (thresh.i in thresh) {
  #   abline(v = thresh.i, lty = 2)
  # }
  legend("topleft", lty = 1, col = c("red", "blue"), legend = c("Treat", "Contr"))


}





plotAll2AnimalCoordDens <- function(rotated.coords.list, cfa.label, ref.label, coord = "",
                                    lims = c(-Inf, Inf), band = 10,
                                    save.plot = FALSE) {
  plot.folder <- "Plots/HISTOGRAMS/"
  sub.folder <- paste0(plot.folder, cfa.label, "/")
  print(sub.folder)
  if (!dir.exists(sub.folder))  dir.create(sub.folder)

  for (bp in body.parts ) {
      if (save.plot) pdf(paste(sub.folder, cfa.label, " vs ", ref.label, " ", bp, " ", coord, ".pdf", sep = ""))
      ### to convert to PNG/SVG later. use convert at the terminal
      # if (save.plot) png(paste(sub.folder, cfa.rat.label, " vs ", ref.label, " ", body.parts[i], " vs ", body.parts[j], ".png", sep = ""), res = 600,
      #                   width = 3600, height = 3600)
      plot1Coord2AnimalsDens(rotated.coords.list = rotated.coords.list,
                             cfa.label = cfa.label, ref.label = ref.label,
                             body.part = bp, coord = coord,
                             lims = lims, band = band)
      if (save.plot) dev.off()
    }

}


################## TWO COORDINATES ########

plot2Coords1Animal <- function(rat.coords.data, body.part = "", coords = c("x", "y"), frame.range = NULL) {
  # plot two coordinates for the animal over time range
  var.1 <- paste(body.part, coords[1], sep = ".")
  var.2 <- paste(body.part, coords[2], sep = ".")

  if (is.null(frame.range)) frame.range <- 1:nrow(rat.coords.data)

  data.1 <- rat.coords.data[frame.range, var.1]
  data.2 <- rat.coords.data[frame.range, var.2]
  # print(head(data))
  plot(data.1, data.2, type = "l", main = paste(body.part, paste(coords, collapse = ", ")),
       xlim = c(-200, 200), ylim = c(400, 800)
       )

}


plotRot2Coords1Animal <- function(rat.coords.array, body.part = "", coords = c("x", "y"), frame.range = NULL) {
  # plot two coordinates for the animal over time range

  if (is.null(frame.range)) frame.range <- 1:dim(rat.coords.array)[2]

  # print(frame.range)
  data <- rat.coords.array[coords, frame.range, body.part]

  # print(dim(data))
  # print(head(data))

  plot(data[1, ], data[2, ], type = "l", main = paste(body.part, paste(coords, collapse = ", ")),
       xlim = c(-200, 200), ylim = c(400, 800)
       )

}


#################### THREE COORDINATES ##########

# plot the 3D points of a particular body part over time/frames
plot3Coords1Animal <- function(rat.coords.data, body.part = "", frame.range = NULL) {
  # see https://stackoverflow.com/questions/22150235/multidimensional-2d-function-plot-in-r
  vars <- paste(body.part, coords.labels.3d, sep = ".")
  # print(vars)
  if (is.null(frame.range)) frame.range <- 1:nrow(rat.coords.data)

  data.1 <- rat.coords.data[frame.range, vars[1]] # X
  data.2 <- rat.coords.data[frame.range, vars[2]] # Y
  data.3 <- rat.coords.data[frame.range, vars[3]] # Z

  # print(head(data))
  scatterplot3d(data.1, data.3, -data.2,  type = "l", main = body.part,
                xlim = c(-400, 200), ylim = c(500, 900), zlim = c(-200, 200)
                )

}

# plot the 3D points of a particular body part over time/frames
plotRot3Coords1Animal <- function(rat.coords.array, plot.body.parts = "", body.part.col = body.part.colors,
                                  frame.range = NULL, file.name = "") {
  plot.folder <- "Plots/3D Tracing/"
  # see https://stackoverflow.com/questions/22150235/multidimensional-2d-function-plot-in-r
  vars <- paste(plot.body.parts[1], coords.labels.3d, sep = ".")
  # print(vars)
  if (is.null(frame.range)) frame.range <- 1:dim(rat.coords.array)[2]

  # data.1 <- rat.coords.data[frame.range, vars[1]] # X
  # data.2 <- rat.coords.data[frame.range, vars[2]] # Y
  # data.3 <- rat.coords.data[frame.range, vars[3]] # Z
  data <- rat.coords.array[, frame.range, plot.body.parts[1]] #

  # print(dim(data))

  # print(head(data))
  if (file.name != "") {
    full.file <- paste0(plot.folder, file.name, ".pdf")
    # png(full.file, width = 2000, height = 2025)
    pdf(full.file, width = 10.5, height = 10)
  }
  s3d <- scatterplot3d(t(data),  type = "l", main = "", xlim = c(-200, 200), ylim = c(300, 700), zlim = c(-100, 200),
                       xlab = "Coordinates (camera at 0 degrees)",
                mar = c(3, 3, 1, 0), cex.lab = 2, cex.axis = 2, color = body.part.col[plot.body.parts[1]])
  if (length(plot.body.parts) > 1) {
    for (bp in plot.body.parts[-1])

    data <- rat.coords.array[, frame.range, bp]
    s3d$points3d(t(data),  type = "l", col = body.part.col[bp])


  }


  if (file.name != "") {
    dev.off()
  }
}


################################ EVENT PLOTTING ##########################

plotEventsRats <- function(all.count.data, r.names = names(all.count.data), colors = rat.colors, file.name = "",
                           aggregate = c("individual", "mean", "median"), r.fps = rat.fps) {

  plot.folder <- "Plots/"
  event.name <- attr(all.count.data, "event.label")

  print(paste("##### PLOTTING ALL COUNTING EVENTS:", event.name))
  save.plot = FALSE
  if (file.name != "") {
    save.plot = TRUE
    sub.folder <- paste0(plot.folder, event.name, "/")
    if (!dir.exists(sub.folder))  dir.create(sub.folder)
    print(sub.folder)
  }

  # determine max number of events among all rats in the list
  max.count <- 0
  cum.count.data <- list()
  for (rat in r.names){

    cum.count.data[[rat]] <- cumsum(all.count.data[[rat]])
    # print(paste(rat, length(cum.count.data[[rat]])))

  }



  # convert "ragged" list to a matrix by filling the missing values, this introduces NA's
  count.array <- do.call(cbind, lapply(cum.count.data, ts)) # taken from https://stat.ethz.ch/pipermail/r-help/2009-June/395126.html
  # colnames(count.array) <- names(all.count.data)
  # print(class(count.array))
  # print(head(count.array))

  # fill the tail ends of each rat time series that are currently NA with the max value attained
  for (rat in r.names) {
    # print(paste("Rat:", rat, "Dims:", dim(count.array)))
    m <- max(count.array[, rat], na.rm = TRUE)
    missing.idx <- is.na(count.array[, rat])
    count.array[missing.idx, rat] <- m
  }


  max.count <- max(count.array, na.rm = TRUE)
  # max.count <- 8000 # just for the SfN graph

  # stop()
  if (save.plot) pdf(paste(sub.folder, event.name, " ", file.name, " ", aggregate, " count",  ".pdf", sep = ""))
  par(mai = c(1.2, 1.2, 0.2, 0.2)) # need to accommodate larger font
  par(cex = 1.5)


  mean.fps <- mean(r.fps)
  if (is.na(mean.fps)) {
    print("############ FPS is NA!!!! #################")
    stop()
  }
  # print(r.fps)
  max.frame <- 120000
  # print(max.frame/mean.fps)
  plot(NULL, xlim = c(0, max.frame/mean.fps),
       ylim = c(0, (max.count + 1000)/mean.fps),
       xlab = "Observation time, s", ylab = paste("Cumulative", event.name, "Time, s"))

  if (aggregate == "mean")  { # using parametric stats: mean and Std.Dev
    # cfa.rats <- getCFARats(r.names = r.names)
    # control.rats <- getControlRats(r.names = r.names)
    #
    cfa.rats <- getTreatmentRats(r.names = r.names)
    control.rats <- getNaiveRats(r.names = r.names)

    means.cfa <- apply(count.array[, cfa.rats], MARGIN = 1, FUN = mean, na.rm = TRUE)
    sds.cfa <- apply(count.array[, cfa.rats], MARGIN = 1, FUN = sd, na.rm = TRUE)

    ### TODO:
    # frame.times <- ????
    stop()

    lines(1:length(means.cfa), means.cfa, col = "red")
    lines(1:length(means.cfa), means.cfa + sds.cfa, col = "red", lwd = 0.25)
    lines(1:length(means.cfa), means.cfa - sds.cfa, col = "red", lwd = 0.25)


    means.control <- apply(count.array[, control.rats], MARGIN = 1, FUN = mean, na.rm = TRUE)
    sds.control <- apply(count.array[, control.rats], MARGIN = 1, FUN = sd, na.rm = TRUE)

    lines(1:length(means.control), means.control, col = "blue")
    lines(1:length(means.control), means.control + sds.control, col = "blue", lwd = 0.25)
    lines(1:length(means.control), means.control - sds.control, col = "blue", lwd = 0.25)

  } else if (aggregate == "median") { # using non-parametric stats: median and IQR

    # cfa.rats <- getCFARats(r.names = r.names)
    # control.rats <- getControlRats(r.names = r.names)

    cfa.rats <- getTreatmentRats(r.names = r.names)
    control.rats <- getNaiveRats(r.names = r.names)

    medians.cfa <- apply(count.array[, cfa.rats], MARGIN = 1, FUN = median, na.rm = TRUE)
    # iqrs.cfa <- apply(count.array[, cfa.rats], MARGIN = 1, FUN = IQR, na.rm = TRUE)
    iqr25.cfa <- apply(count.array[, cfa.rats], MARGIN = 1, FUN = quantile, probs = 0.25, na.rm = TRUE)
    iqr75.cfa <- apply(count.array[, cfa.rats], MARGIN = 1, FUN = quantile, probs = 0.75, na.rm = TRUE)

    ### TODO:
    # frame.times <- ????
    stop()

    lines(1:length(medians.cfa), medians.cfa, col = "red")
    # lines(1:length(medians.cfa), medians.cfa + iqrs.cfa/2, col = "red", lwd = 0.5)
    # lines(1:length(medians.cfa), medians.cfa - iqrs.cfa/2, col = "red", lwd = 0.5)
    lines(1:length(iqr25.cfa), iqr25.cfa, col = "red", lwd = 0.25)
    lines(1:length(iqr75.cfa), iqr75.cfa, col = "red", lwd = 0.25)


    medians.control <- apply(count.array[, control.rats], MARGIN = 1, FUN = median, na.rm = TRUE)
    # iqrs.control <- apply(count.array[, control.rats], MARGIN = 1, FUN = IQR, na.rm = TRUE)
    iqr25.control <- apply(count.array[, control.rats], MARGIN = 1, FUN = quantile, probs = 0.25, na.rm = TRUE)
    iqr75.control <- apply(count.array[, control.rats], MARGIN = 1, FUN = quantile, probs = 0.75, na.rm = TRUE)

    lines(1:length(medians.control), medians.control, col = "blue")
    # lines(1:length(medians.control), medians.control + iqrs.control/2, col = "blue", lwd = 0.5)
    # lines(1:length(medians.control), medians.control - iqrs.control/2, col = "blue", lwd = 0.5)
    lines(1:length(iqr25.control), iqr25.control, col = "blue", lwd = 0.25)
    lines(1:length(iqr75.control), iqr75.control, col = "blue", lwd = 0.25)

  } else if (aggregate == "individual") { # just draw individual animals
    for (rat in r.names) {
      print(rat)
      count.data <- count.array[, rat]/r.fps[rat] # already cumulative

      frame.times <- 1:length(count.data)/r.fps[rat]
      lines(frame.times, count.data, col = colors[rat], lwd = 2)
    }
  } else {
    print("NO AGGREGATE MODE SUPPLIED!")
  }





  # legend("topleft", lty = 1, col = c(2, 4, 5), legend = c("CFA", "no CFA", "CFA, alt camera"))
  # legend("topleft", lty = 1, col = c("red", "blue"), legend = c("7 Days Post-VZV", "Naive"))
  # legend("topleft", lty = 1, col = c("blue", "red"), legend = r.names) # Make sure the order of Naive and Treated are correct
  legend("topleft", lty = 1, col = rat.colors[r.names], legend = r.names, cex = 0.5, lwd = 2) # Make sure the order of Naive and Treated are correct

  if (save.plot) dev.off()

  print("##### END PLOTTING ALL COUNTING")
  cat("\n\n")

}

plot_AllEvents <- function(event_lists, unique_rat_names) {


  # plot individual results, all rat sessions on one graph (one type of event on a graph)
  for (event_list in event_lists) {

    for (rat in unique_rat_names) {

      plotEventsRats(all.count.data = event_list, r.names = session_groups[[rat]],
                                     colors = rat.colors, file.name = session_groups[[rat]][1],
                                     aggregate = "individual")
    }

  }




}



################### PLOT MOTION #############################

####### BODY PART MOTION

plotBodyPartMotion <- function(rat_motion_data, body_parts, frames = NULL, frame_rate = 30, file_name = NULL) {

  max.frame <- 120000 # to be consistent/comparable with the event counting plot

  original_dim <- dim(rat_motion_data)
  if (is.null(frames)) {
    data <- matrix(rat_motion_data["abs_velocity", , body_parts],
                   nrow = original_dim[2],
                   ncol = length(body_parts),
                   dimnames = list(frames = NULL, body.parts = body_parts))
    # print(head(data))
    xs <- (1:(dim(data)[1]))/frame_rate
    xlims <- c(0, max.frame/frame_rate)
  } else {
    data <- matrix(rat_motion_data["abs_velocity", frames, body_parts],
                   nrow = length(frames),
                   ncol = length(body_parts),
                   dimnames = list(frames = NULL, body.parts = body_parts))
    xs <- frames/frame_rate
    xlims <- range(xs)
  }
  # print(dim(data))

  if (!is.null(file_name)) pdf(paste0("Plots/MOTION/", file_name, ".pdf"))
  par(mai = c(1.2, 1.2, 0.2, 0.2)) # need to accommodate larger font
  par(cex = 1.5)

    # ylim = c(0, max(data))
  plot(NULL, xlim = xlims, ylim = c(0, 350), xlab = "Observation Time, s", ylab = "Velocity, mm/s")
  for (bp in body_parts) {
    lines(xs, runmed(data[, bp], k = 3, endrule = "keep"), type = "l", col = body.part.colors[bp])
  }

  legend("topleft", body_parts, lty = 1, col = body.part.colors[body_parts])

  if (!is.null(file_name)) dev.off()

}


# comparison of speed distributions for two animals
plot2AnimalSpeedHist <- function(rat_motion_list, session_names, body_part, r_colors,
                                 frames = NULL,
                             frame_rate1 = 30, frame_rate2 = 30) {
  max.frame <- 120000
  original_dim1 <- dim(rat_motion_list[[session_names[1]]])
  if (is.null(frames)) {
    data1 <- matrix(rat_motion_list[[session_names[1]]]["abs_velocity", , body_part],
                   nrow = original_dim1[2],
                   ncol = length(body_part),
                   dimnames = list(frames = NULL, body.parts = body_part))
    # print(head(data))
    xs <- (1:(dim(data1)[1]))/frame_rate1
    xlims <- c(0, max.frame/frame_rate1)
  } else {
    data1 <- matrix(rat_motion_list[[session_names[1]]]["abs_velocity", frames, body_part],
                   nrow = length(frames),
                   ncol = length(body_part),
                   dimnames = list(frames = NULL, body.parts = body_part))
    xs <- frames/frame_rate1
    xlims <- range(xs)
  }


  original_dim2 <- dim(rat_motion_list[[session_names[2]]])
  if (is.null(frames)) {
    data2 <- matrix(rat_motion_list[[session_names[2]]]["abs_velocity", , body_part],
                    nrow = original_dim2[2],
                    ncol = length(body_part),
                    dimnames = list(frames = NULL, body.parts = body_part))
    # print(head(data))
    xs <- (1:(dim(data2)[1]))/frame_rate2
    xlims <- c(0, max.frame/frame_rate2)
  } else {
    data1 <- matrix(rat_motion_list[[session_names[2]]]["abs_velocity", frames, body_part],
                    nrow = length(frames),
                    ncol = length(body_part),
                    dimnames = list(frames = NULL, body.parts = body_part))
    xs <- frames/frame_rate2
    xlims <- range(xs)
  }

  data1[data1[,1] == 0,1] <- NA
  data2[data2[,1] == 0,1] <- NA


  dens1 <- density(log(data1[,1]), na.rm = TRUE)
  dens2 <- density(log(data2[,1]), na.rm = TRUE)

  max_dens <- max(dens1$y, dens2$y)
  plot(dens1, col = r_colors[session_names[1]], main = "", xlab = "log(abs. speed)",
       ylim = c(0, max_dens + 0.05))
  lines(dens2, col = r_colors[session_names[2]])

  legend("topleft", legend = session_names, lty = 1,
          col = c(r_colors[session_names[1]], r_colors[session_names[2]]))


}

############ RATE OF CHANGE OF DISTANCE BETWEEN PARTS ##################

plotPoseDynamics <- function(rat_distance_data, body_parts, frames = NULL, frame_rate = 30, file_name = NULL) {

  max.frame <- 120000 # to be consistent/comparable with the event counting plot

  if (is.null(frames)) {
    data <- rat_distance_data[body_parts[1], body_parts[2], ]
    xs <- (1:length(data))/frame_rate
    xlims <- c(0, max.frame/frame_rate)
  } else {
    data <- rat_distance_data[body_parts[1], body_parts[2], frames]
    xs <- frames/frame_rate
    xlims <- range(xs)
  }
  # print(dim(data))

  if (!is.null(file_name)) pdf(paste0("Plots/POSE/", file_name, ".pdf"))
  par(mai = c(1.2, 1.2, 0.2, 0.2)) # need to accommodate larger font
  par(cex = 1.5)

  # ylim = c(-abs(max(data)), abs(max(data))) # possible


  plot(NULL, xlim = xlims, ylim = c(-15, 15), xlab = "Observation Time, s", ylab = "Rate of Change, mm/s")
  # for (bp in body_parts) {
  lines(xs, runmed(data, k = 3, endrule = "median"), type = "l", col = body.part.colors[body_parts[1]]) # how to make it both colors? dashes, dot-dashes of alternating colors?
  # }

  legend("topleft", body_parts, lty = 1, col = body.part.colors[body_parts])

  if (!is.null(file_name)) dev.off()

}


plotBouts <- function(series_list, rat_names = NULL, frame_rates, save_to_file = FALSE) {

  event.label <- attr(series_list, "event.label")
  plot_folder <- paste0("Plots/", event.label, "/")
  if (is.null(rat_names)) {
    rat_names <- names(series_list)
  }
  breaks <- seq(0, 16, by = 2)

  for (rat in rat_names) {
    print(rat)
    if (save_to_file) {
      pdf(paste0(plot_folder, event.label, " ", rat, " Bout Histogram", ".pdf"))
    }
    bouts <- determineBouts(series_list[[rat]], frame_rate = frame_rates[rat])
    breaks <- seq(0, 16, by = 2)
    if (max(bouts) > 16) breaks <- 8
    hist(bouts, breaks = breaks, main = NULL, ylim = c(0, 20), xlab = 'Bout Duration, s',
         ylab = paste0(event.label, " Bout Frequency"))
    text(ifelse(max(bouts) < 17, 12, max(bouts)/2), 16, paste0("N = ", length(bouts)), cex = 2)
    if (save_to_file) {
      dev.off()
    }
  }


}

# calculate and plot differences between treated and naive animals
plotTreatmentDifferences <- function(event_lists, session_groups, rat_names, tx_sub_folder = "",
                                     oper = "diff", coeffs = c()) {
  plot_folder <- "./Plots/"
  stats_folder <- "./Stats/"


  common_fr <- 30

  for (event_list in event_lists) {
    diff_list <- list()
    rc <- (1:length(rat_names))+1 # rat colors
    names(rc) <- rat_names

    yranges <- numeric()
    title <- attr(event_list, "event.label")
    print(paste("******** Event type:", title))

    sub_stats_folder <- paste0(stats_folder, tx_sub_folder, "/")
    if (!dir.exists(sub_stats_folder))  dir.create(sub_stats_folder)

    sub_plots_folder <- paste0(plot_folder, tx_sub_folder, "/")
    if (!dir.exists(sub_plots_folder))  dir.create(sub_plots_folder)


    file_name_txt <- paste0(stats_folder, "/", tx_sub_folder, "/", "Differences from baseline_",
                            "treatment_", tx_sub_folder, "_for_", title, "_events.txt")
    hr_df <- matrix(numeric(), ncol = 6)

    common_sampling_times <- seq(1, 55 * 60, by = 1/common_fr)

    mean_counts <- numeric(length(common_sampling_times)) # <- 0

    for (rat_name in rat_names) {
      # calc the difference
      diff_list[[rat_name]] <- cumulativeEventsArithmetic(event_list,
                                                          session_names = session_groups[[rat_name]],
                                                          op = oper, ccoeffs = coeffs,
                                                          sample_points = common_sampling_times)
      # ... they should all have the same sampling points at this point
      #
      mean_counts <- mean_counts + diff_list[[rat_name]][["stat"]]

      # keep track of the max and min
      yranges <- c(yranges, attr(diff_list[[rat_name]], "range_stat"))
      # calc stats/tests
      hr <- basicHazardRateCumulStats(diff_list[[rat_name]])
      print(paste0("Hazard rate for: ", rat_name))
      print(hr)
      cat("\n")
      hr_df <- rbind(hr_df, hr)
    }

    # print(names(diff_list))
    # print(dimnames(diff_list[[1]]))
    # find the mean cumulative step function

    mean_stepfun <- list()
    mean_stepfun[["time"]] <- common_sampling_times
    mean_stepfun[["stat"]] <- mean_counts/length(diff_list)

    mean_stepfun <- data.frame(mean_stepfun)

    attr(mean_stepfun, "frame_rate") <- common_fr


    # here is the place to calculate summary stats for all rats in the group


    mean_stats <- basicHazardRateCumulStats(mean_stepfun)

    print(paste("*************** MEAN GROUP STATS FOR", title, "*************"))
    print(mean_stats)

    # Add to the output?

    hr_df <- rbind(hr_df, mean_stats)

    hr_df <- data.frame(hr_df, row.names = c(rat_names, "MEAN"))

    write.csv(hr_df, file = file_name_txt)
    cat("\n")
    # now plot
    #
    file_name <- paste0(plot_folder, "/", tx_sub_folder, "/", "Differences from baseline_",
                        "treatment_", tx_sub_folder, "_for_", title, "_events.pdf")
    pdf(file = file_name, height = 10, width = 10, onefile = FALSE, useDingbats = TRUE)
    par(mai = c(1.2, 1.2, 0.2, 0.2)) # need to accommodate larger font
    par(cex = 1.5)

    plot(NULL, xlim = c(0, 55*60), ylim = range(yranges),
         main = NULL, xlab = "Observation time, s",
         ylab = paste("Tx - Baseline in cumulative behavior time, s for", title))
    abline(h = 0, lty = 2)
    for (rat_name in rat_names) {
      lines(diff_list[[rat_name]], col = rc[rat_name], lwd = 2)

    }
    lines(mean_stepfun, col = 1, lty = 2, lwd = 3)

    legend("topleft", lty = 1, col = c(rc, 1), legend = c(rat_names, "MEAN"), cex = 0.5, lwd = 2)
    dev.off()
  }


}

