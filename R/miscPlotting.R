# extra plotting functions for specific purposes
#





createRatColors <- function(rat.names) {

  color.names <- character(length(rat.names))
  color.names[grepl("CFA", rat.names, fixed = TRUE)] <- "red"
  color.names[grepl("no CFA", rat.names, fixed = TRUE)] <- "blue"
  names(color.names) <- rat.names
  color.names
}

createRatColors3D <- function(rat.names) {

  # print("aaa")
  color.names <- character(length(rat.names))
  color.names <- rep("red", length(color.names))
  # color.names[grepl("CFA", rat.names, fixed = TRUE)] <- "red"
  color.names[grepl("(?i)Naive|Pre", rat.names, fixed = FALSE)] <- "blue"
  color.names[grepl("Pre-Treatment 1", rat.names, fixed = FALSE)] <- "lightblue"
  color.names[grepl("Pre-Ketoprophen", rat.names, fixed = FALSE)] <- "pink"
  names(color.names) <- rat.names
  color.names
}

getCFARats <- function(r.names) {
  temp <- str_extract(r.names, "(\\d{4} CFA.+)")
  temp <- temp[!is.na(temp)]
  temp
}

getTreatmentRats <- function(r.names) {
  stop("Figure out the pattern matching to get the treatment rats")
  temp <- str_extract(r.names, "(Rat \\d{4} !(Naive).+)")
  temp <- temp[!is.na(temp)]
  temp
}


getNaiveRats <- function(r.names) {
  temp <- str_extract(r.names, "(Rat \\d{4} Naive.+)")
  temp <- temp[!is.na(temp)]
  temp
}



layoutTest <- function() {
  def.par <- par(no.readonly = TRUE) # save default, for resetting...

  ##-- Create a scatterplot with marginal histograms -----

  x <- pmin(3, pmax(-3, stats::rnorm(50)))
  y <- pmin(3, pmax(-3, stats::rnorm(50)))
  xhist <- hist(x, breaks = seq(-3,3,0.5), plot = FALSE)
  yhist <- hist(y, breaks = seq(-3,3,0.5), plot = FALSE)
  top <- max(c(xhist$counts, yhist$counts))
  xrange <- c(-3, 3)
  yrange <- c(-3, 3)
  nf <- layout(matrix(c(2,0,1,3),2,2,byrow = TRUE), c(3,1), c(1,3), TRUE)
  layout.show(nf)

  par(mar = c(3,3,1,1))
  plot(x, y, xlim = xrange, ylim = yrange, xlab = "", ylab = "")
  par(mar = c(0,3,1,1))
  barplot(xhist$counts, axes = FALSE, ylim = c(0, top), space = 0)
  par(mar = c(3,0,1,1))
  barplot(yhist$counts, axes = FALSE, xlim = c(0, top), space = 0, horiz = TRUE)

  par(def.par)  #- reset to default


}








