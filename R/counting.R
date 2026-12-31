# counting functions


########### EVENT COUNTING #################


# this is for events that are determined by a multi-frame pattern or condition
eventCountingComplex3D <- function(dist.array, coord.array,
                                   dist.deriv = NULL, coord.deriv = NULL,
                                   window, # the size/length of the frame sequence within which to look for a pattern
                                   complex.event.label) {


}


basicCoordCount <- function(rotated.coords, var.name, coord = c("x", "y", "z"), thresh = c(-Inf, Inf)) {
  # return a timeseries of (0, 1)
  # check if a value falls within the threshold

}

basicDistCount <- function(dist.array, body.parts, thresh = c(0, Inf)) {
  # return a timeseries of (0, 1)
  # check if a value falls within the threshold

}

# single-frame events
eventCounting3D <- function(dist.array, coord.array,
                            dist.deriv = NULL, coord.deriv = NULL,
                            event.label =
                              c("REARING", "NOSE TO HIND PAW", "NOSE TO FRONT PAW", "EYE TO FRONT PAW",
                                "NOSE TO BASE OF TAIL", "NOSE TO TAIL TIP", "EYE TO HIND PAW",
                                "BASE TAIL SPEED", "NOSE SPEED", "TAIL TIP SPEED",
                                "FRON PAW NOSE MOTION"),
                                 frame_rate = 30) { # + second derivatives?
  # right now the thresholds are hard-baked into the count
  #
  # Also, remember that frame dimension is different for (rotated) coods data (2nd) and distance data (3rd)
  # distance matrix is now in metric (mm) coordinates
  # for reference nose-lower jaw distance is 18mm, nose-right eye is 24.5mm, and nose-right ear is 52mm
  nframes <- min(dim(dist.array)[3], dim(coord.array)[2], dim(dist.deriv)[3], dim(coord.deriv)[2], na.rm = TRUE)
  frames <- 1:nframes # PROBLEM
  print(nframes)
  # stop()
  times <- frames/frame_rate

  # vector to hold event counts
  total.count <- numeric(nframes)

  print(paste("#### COUNTING ", event.label, " EVENTS #######"))
  # print("#### COUNTING HIND PAW TO NOSE DISTANCE EVENTS #######")


  #### TODO:
  #### simplify to use basicCounting functions
  for (frame in frames) {

    ## define lists for all kinds of events
    rearing.event <- 0
    nose.front.paw.event <- 0
    eye.front.paw.event <- 0
    face.wiping.event <- 0
    # tail.curling.event <- 0
    nose.hind.paw.event <- 0
    nose.base.tail.event <- 0
    nose.tip.tail.event <- 0

    base.tail.speed.event <- 0
    nose.speed.event <- 0
    tail.tip.speed.event <- 0

    front.paw.nose.motion.event <- 0



    coord.mat <- coord.array[ , frame, ]



    ############ IMPORTTANT!!!! #################
    ############
    ### thresholds are based on the pilot control vs treatment body part distance distributions
    ####################


    ### first, count events from the distance matrix

    # print(paste("frame:", frame))
    dist.mat <- dist.array[ , , frame]

    # print(dist.mat)

    if (event.label == "NOSE TO FRONT PAW") { # or < 100?
      nose.front.paw.event <- as.numeric( (dist.mat["nose", "right front paw"] < 50) |
                                            (dist.mat["nose", "left front paw"] < 50) )

      if (is.na(nose.front.paw.event)) nose.front.paw.event <- 0
      # print(nose.front.paw.event)
    }


    if (event.label == "EYE TO FRONT PAW") { # or < 100?
      eye.front.paw.event <- as.numeric( (dist.mat["right eye", "right front paw"] < 20) |
                                           (dist.mat["left eye", "left front paw"] < 20) )

      if (is.na(eye.front.paw.event)) eye.front.paw.event <- 0
      # print(eye.front.paw.event)
    }

    ### TODO: play with thresholds
    if (event.label == "FACE WIPING") { # or < 100?
      face.wiping.event <- as.numeric( (
        (dist.mat["right front paw", "right eye"] < 20) | ## originally 40
          (dist.mat[ "left front paw", "left eye"] < 20) |
          (dist.mat["right front paw", "left eye"] < 20) |
          (dist.mat[ "left front paw", "right eye"] < 20) |

          (dist.mat["right front paw", "right ear tip"] < 30) |
          (dist.mat["left front paw", "left ear tip"] < 30) |
          (dist.mat["right front paw", "left ear tip"] < 30) | # originally 70
          (dist.mat["left front paw", "right ear tip"] < 30) |

          (dist.mat["right front paw, lower jaw"] < 20) |
          (dist.mat["left front paw, lower jaw"] < 20) |
          (dist.mat["right front paw, nose"] < 20) |
          (dist.mat["left front paw, nose"] < 20 ) ) & (coord.mat["z", "nose"] > -50)  # 50 originally
      )

      if (is.na(face.wiping.event)) face.wiping.event <- 0
      # print(face.wiping.event)
    }



    if (event.label == "NOSE TO HIND PAW") {
      nose.hind.paw.event <- as.numeric(
        (dist.mat["nose", "right hind paw"] > 125) |
          (dist.mat["nose", "left hind paw"] < 100)   )

      if (is.na(nose.hind.paw.event)) nose.hind.paw.event <- 0
      # print(nose.hind.paw.event)
    }

    if (event.label == "EYE TO HIND PAW") {
      nose.hind.paw.event <- as.numeric(
        (dist.mat["right eye", "right hind paw"] > 100) |
          (dist.mat["left eye", "left hind paw"] > 100)  |
          (dist.mat["right eye", "left hind paw"] > 110) |
          (dist.mat["left eye", "right hind paw"] > 110)
      )

      if (is.na(nose.hind.paw.event)) nose.hind.paw.event <- 0
      # print(nose.hind.paw.event)
    }


    if (event.label == "NOSE TO BASE OF TAIL") {
      nose.base.tail.event <- as.numeric( (dist.mat["nose", "base of tail"] > 400 & dist.mat["nose", "base of tail"] < 600) )

      if (is.na(nose.base.tail.event))  nose.base.tail.event <- 0
      # print(nose.base.tail.event)
    }

    if (event.label == "NOSE TO TAIL TIP") {
      nose.tip.tail.event <- as.numeric( dist.mat["nose", "tip of tail"] < 250 )

      if (is.na(nose.tip.tail.event))  nose.tip.tail.event <- 0
      # print(nose.tip.tail.event)
    }


    #############
    # 2), second, count the events from coordinates, REMEMBER, the coordinates are metric and SHOULD BE rotated
    # ############

    # coord.mat <- coord.array[ , frame, ]

    if (event.label == "REARING") {
      rearing.event <- (coord.mat["z", "nose"] > 50 | # 50 originally, best is -50
                          coord.mat["z", "right front paw"] > 50 | coord.mat["z", "left front paw"] > 50  |
                          coord.mat["z", "right eye"] > 50 | coord.mat["z", "left eye"] > 50 |
                          coord.mat["z", "right ear tip"] > 50 | coord.mat["z", "left ear tip"] > 50 |
                          coord.mat["z", "lower jaw"] > 50)
      if (is.na(rearing.event)) rearing.event <- 0

    }


    #############
    # 3), second, count the events from inter-part distance changes (derivative),
    # REMEMBER, the coordinates are metric and SHOULD BE rotated
    # ############

    pose.change.mat <- dist.deriv[ , , frame]

    if (event.label == "FRONT PAW NOSE MOTION") {

      front.paw.nose.motion.event <- (abs(pose.change.mat["right front paw", "nose"]) > 1 |
                                      abs(pose.change.mat["left front paw", "nose"]) > 1)

      if (is.na(front.paw.nose.motion.event)) front.paw.nose.motion.event <- 0
    }

    #############
    # 4), second, count the events from body part coordinate changes (derivative/speed),
    # REMEMBER, the coordinates are metric and SHOULD BE rotated
    # ############

    speed.mat <- coord.deriv[, frame, ]

    if (event.label == "BASE TAIL SPEED") {
      base.tail.speed.event <- (speed.mat["abs_velocity", "base of tail"] > 10)

      if (is.na(base.tail.speed.event)) base.tail.speed.event <- 0

    }

    if (event.label == "NOSE SPEED") {
      nose.speed.event <- as.numeric(speed.mat["abs_velocity", "nose"] > 10)

      if (is.na(nose.speed.event)) nose.speed.event <- 0

    }

    if (event.label == "TAIL TIP SPEED") {
      tail.tip.speed.event <- (speed.mat["abs_velocity", "tip of tail"] > 10)

      if (is.na(tail.tip.speed.event)) tail.tip.speed.event <- 0

    }

    ### total events for the frame:

    e.count <-  rearing.event + nose.hind.paw.event + nose.front.paw.event +
      eye.front.paw.event + face.wiping.event + nose.base.tail.event + nose.tip.tail.event +
      front.paw.nose.motion.event +
      base.tail.speed.event + nose.speed.event + tail.tip.speed.event

    # e.count <- nose.hind.paw.event
    # + nose.front.paw.event
    # + eye.front.paw.event
    # + nose.base.tail.event + nose.tip.tail.event

    total.count[frame] <- e.count

    # if (frame > 3) stop()
  }

  attr(total.count, "frame_rate") <- frame_rate
  # attr(total.count, "times") <- times # can be easily reprodueces based on the frame and frame_rate
  total.count
  # or
  # list(event.count, times)
  ##### TODO: convert to a time series object (ts)?
  # maybe better to create multivariate ts obejcts for each session with different kinds of events as variates,
  # and the whole object shares the same frame rate
}

countAllData <- function(dist.data = body.distance.3d.data, coords.data = rotated.body.coords.3d.array,
                         dist.deriv= animal.pose.change.array, coord.deriv = animal.motion.array,
                         event.label = "", sess_names = session_names, frame_rates) {

  print("#### COUNTING EVENTS ###########")
  event.counts <- list()
  for (ssn in sess_names) { # loop over all sessions
    print(ssn)
    temp.d <- dist.data[[ssn]]
    temp.c <- coords.data[[ssn]]
    temp.dist.deriv <- dist.deriv[[ssn]]
    temp.coord.deriv <- coord.deriv[[ssn]]
    # event.counts[[ssn]] <- eventCounting(temp.d, temp.c, event.label = event.label) # old way, 2D
    event.counts[[ssn]] <- eventCounting3D(temp.d, temp.c,
                                           temp.dist.deriv, temp.coord.deriv,
                                           event.label = event.label, frame_rate = frame_rates[ssn])

  }
  print("#### END COUNTING EVENTS ###########")
  cat("\n\n")

  attr(event.counts, "event.label") <- event.label

  # TODO: convert to a time series object (ts)?
  # maybe better to create multivariate ts objects for each session with different kinds of events as variates,
  # and the whole object shares the same frame rate
  event.counts
}

