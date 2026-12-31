# process data into several analyzeable datasets

# library(stringi)
# library(stringr)

# create a dataset/dataframe with rat info: ratID, sex, condition: CFA, no CFA, etc, and aggregate stats per file/video: total fraction of each activity (rearing, scratching, etc), number of separate bouts of each activity, and average time per bout for each activity
#


create.aggregate.Data <- function(file.list, rat.obs.list) {

  temp <- matrix(ncol = 18)
  rat.sex <- numeric()
  for (i in 1:nrow(file.list)) {
    # print(paste("row:", i))

    rat.line <- file.list[i, ]
    rat.file <- rat.obs.list[[i]]

    row <- character()
    ratid <- file.list[["ratid"]][i]
    # row["ratid"] <- ratid
    genderRow <- which(ratid.sex[["ratid"]] == ratid)
    rat.sex[i] <- ratid.sex[["sex"]][genderRow]
    # row["ratsex"] <- rat.sex

    rat.cond <- file.list[["condition"]][i]
    # row["condition"] <- rat.cond

    act.summary <- matrix()
    for (a in specific.activities) {
      # print(a)
      act.summary <- cbind(act.summary, getAggregateActivity(rat.file, a))
      # cat("\n")
    }
    act.summary <- act.summary[, -1]
    # print(act.summary)
    # row <- c(row, act.summary)
    # print(row)

    # temp[[i]] <- row
    temp <- rbind(temp, act.summary)
    # cat("\n\n")
  }
  # col.names <- names(temp[[1]])
  col.names <- colnames(temp)
  rownames(temp) <- NULL
  # print(temp)
  # stop()
  temp <- temp[-1, ]

  # convert to matrix and orient
  #
  # temp <- t(sapply(temp, rbind))
  # colnames(temp) <- col.names
  temp <- as.data.frame(temp)


  # for (c in 4:ncol(temp)) {
  #   temp[[c]] <- as.numeric(temp[[c]])
  # }
  temp[["yesno"]] <- as.factor(file.list[["yesno"]])
  temp[["substance"]] <- as.factor(file.list[["substance"]])
  temp[["ratid"]] <- as.factor(file.list[["ratid"]])
  temp[["condition"]] <- as.factor(file.list[["condition"]])
  temp[["camera"]] <- as.factor(file.list[["camera"]])
  temp[["ratsex"]] <- rat.sex
  temp[["full.fn"]] <- file.list[["full.filename"]]

  temp
}




# given the list of XLSX files and behaviors to extract, go to each video and extract the fragments corresponding to the desired behavior
# behavior list is in "specific.activities" variable
# MUST specify the video.folder with original videos to extract fragments from, and
# the fragment.folder to place fragments into
extractBehaviors <- function(file.list, rat.obs.list, behavior.list, video.folder = "", fragment.folder = "") {


  # video.folder <- "./data/3d tracking/"
  # fragment.folder <- "./data/3d tracking/fragments"


  for (i in 1:nrow(file.list)) {
      # print(paste("row:", i))

      rat.line <- file.list[i, ]
      rat.file.name <- rat.line["full.filename"]
      # remove "xlsx extension
      rat.file.name <- str_replace(rat.file.name, "\\.xlsx", "")
      rat.file.name <- str_replace(rat.file.name, " +\\(.\\) *", "")

      # video subfolder name: recreate the original video file name by stripping everything added to the video labels file name.
      rat.video.file.name <- str_replace(rat.file.name, " +-.+", "")
      print(rat.video.file.name)

      # common name for the fragments extracted from a specific video

      write.subfolder <- paste(fragment.folder, rat.video.file.name, sep = "/")
      dir.create(write.subfolder, showWarnings = FALSE)

      # find the video file on the media. check if it exists
      full.rat.video.file.name <- paste0(video.folder, "/", rat.video.file.name, ".mp4")
      print(paste(full.rat.video.file.name, ":     ", file.exists(full.rat.video.file.name)))

      # print(rat.video.file.name)

      if (file.exists(full.rat.video.file.name)) {

        rat.file <- rat.obs.list[[i]]
        for (behavior in behavior.list) {
          # create a folder for that specific activity
          print(behavior)

          # create file name for that specific activity
          rat.video.file.name.activity <- paste(rat.video.file.name, behavior, sep = " ")
          print(rat.video.file.name.activity)
          # extract all start times and durations for that activity
          behavior.rows_idx <- rat.file[[behavior]]
          behavior.start_time <- rat.file[["start.dur"]][behavior.rows_idx]
          behavior.duration <- rat.file[["duration"]][behavior.rows_idx]

          # create file name for that bout of activity
          rat.file.name.activity.specific <- paste(rat.video.file.name.activity, behavior.start_time)
          # print(rat.file.name.activity.specific)

          source.file.name <- full.rat.video.file.name
          target.file.names <- paste(write.subfolder, "/", rat.file.name.activity.specific, ".mp4", sep = "")
          # print(target.file.names)
          #
          j <- 1
          for (target.file.name in target.file.names) {
            print(target.file.name)

            cmd <- paste("ffmpeg7 -y -v 0 -accurate_seek", # "-noaccurate_seek", # -accurate_seek is not required as we do not need great precision,
                                            # -v 0 sets output log messages to none -- no clutter
                         " -ss ", behavior.start_time[j],
                         " -i ", "'", full.rat.video.file.name, "'",
                         " -t ", behavior.duration[j],
                         " -vcodec libx264 -preset veryslow -crf 0 -an ",  # "-vcodec copy" creates corrupted files that QT plays fine but VLC shows artifacts

                         " ", "'", target.file.name, "'",
                         sep = "")
            # print(cmd)

            # execute the command
            system(cmd)
            j <- j + 1

            #
          }
        } # behavior

      } # if video file exists

      # for debugging: if (i > 1) return(0)
  }

}


getAggregateActivity <- function(data, activity) {
  # temp <- list()
  # basic.stats <<- c("fraction", "frequency", "average")
  obs.period <- as.numeric(data[["stop.dur"]][nrow(data)], units = "secs")
  total.time.fraction <- as.numeric(sum(data[["duration"]][ data[["activity"]] == activity ]), units = "secs")/obs.period
  frequency.bouts <- length(data[["duration"]][ data[["activity"]] == activity ])/obs.period
  average.bout.fraction <- total.time.fraction/frequency.bouts

  temp <- matrix(c(total.time.fraction, frequency.bouts, average.bout.fraction), nrow = 1)
  colnames(temp) <- paste(basic.stats, activity)

  temp

}


importTransformRotate <- function(body.label.3d.folder = './data/3d tracking/Combined 3D data/') {
  # body.label.3d.folder <- './data/3d tracking/Combined 3D data/'
  print(body.label.3d.folder)

  body.parts <<- makeBodyParts() # in importData.R

  body.part.colors <<- makeBodyPartColors(body.parts) # in importData.R

  coords.labels.3d <<- c("x", "y", "z")

  motion.labels.3d <<- c(coords.labels.3d, "abs_velocity")

  extra.part.labels <- c("error", "ncms", "score")

  data.labels.3d <- c(coords.labels.3d, extra.part.labels)

  misc.cols.3d <- c("M_00","M_01","M_02","M_10","M_11","M_12","M_20","M_21","M_22","center_0","center_1","center_2","frame")


  col.names.3d <- c(sapply(body.parts, FUN = function(x) paste(x, data.labels.3d, sep = ".")), misc.cols.3d)
  # print(col.names.3d)

  # number of frames to skip, ideally per file, because the rat is not there (usually 30-60 secs worth)
  frames.to.skip <- 30 * 60 * 3 # fps x sec per min x min # was 1000.
  ##### NEED to record the frames.to.skip value!!! attributes?

  ##### IMPORT RAW DATA
  body.labels.3d.data <<- import3DBodyLabelData(folder = body.label.3d.folder, col.names = col.names.3d,
                                                frames.to.skip = frames.to.skip)
  #
  rat.names <<- names(body.labels.3d.data) ### !!!! THOSE ARE NOT RAT NAMES, REALLY, THEY ARE SESSION NAMES!!!!

  # print(head(body.labels.3d.data))
  #
  ### get unique rat names and unique conditions
  #
  session_names <<- names(body.labels.3d.data)



  unique_rat_names <<- unique(str_extract(session_names, "(?i)(Rat|Mouse) \\d{1,4}")) # avoids space at the end of name
  print(paste("Unique animals:", paste(unique_rat_names, collapse = ", ") ))

  session_groups <<- list() #sessions by rat
  for (urn in unique_rat_names) {
    session_groups[[urn]] <<- grepv(urn, session_names, fixed = TRUE)
  }

  print(paste("Session groups:", paste(session_groups, collapse = ", ") ))

  all_errors <<- extractAllErrors(body.labels.3d.data, body.parts)

  cols.to.remove <- c(sapply(body.parts, FUN = function(x) paste(x, extra.part.labels, sep = ".")), misc.cols.3d)
  # print(cols.to.remove)

  ### TODO: how about to remove any column whose name partially matched the extra.part.labels?

  ###### REMOVE UNUSED COLUMNS TO REDUCE FOOTPRINT AND SIMPLIFY METADATA
  body.coords.3d.data <<- removeAllMiscCols3D(body.labels.3d.data, cols.remove = cols.to.remove)

  ### IMPORTANT it seems like the coordinates are defined per Camera 1 view, x: left to right, y: top to bottom, and z: perpendicular to (x, y) plane
  # to the xy plane and away from the camera

  # determine the rotation matrix:
  #
  # existing xy plane seem roughly parallel to the image plane (and xz plane roughly perpendicular to the image plane), so
  # we can just rotate the coordinates over the y-axis counter-clockwise
  #
  #####
  #
  rotation.mat <- rotationMatrix(c(0, -1, 0), c(0, 0, 1))
  # print(rotation.mat)
  ###### ROTATE COORDINATES, if desired/necessary
  rotated.body.coords.3d.array <<- rotateAllAnimals(body.coords.3d.data, rotation.mat)


  #### Currently, the floor is at -6 to -9 cm (z < 0)
  ####
  #### based on the z-coordinate of the hind paws an tip of tail

  # print(dim(rotated.body.coords.3d.array[[1]]))

  ######## CREATE DISTANCES BETWEEN BODY PARTS BASED ON 3D COORDINATES
  body.distance.3d.data <<- createAllDistances3D(body.coords.3d.data)

  rat.colors <<- createRatColors3D(rat.names) # in miscPlotting.R # replaced names(body.distance.3d.data)

  ### RAT FPS, IMPORTANT!!!! ########

  #
  fr_file <- paste0(body.label.3d.folder, "/partial frame rates.txt")
  rat.fps <<- importRatFPS(rat.names, fr_file)  # in importData.R, partially importing from a file



  ##### CREATE MOTION DATA
  animal.motion.array <<- createAllMotionData(rotated.body.coords.3d.array, rat.fps)

  ##### CREATE CHANGES IN BODY PART DISTANCES DATA
  animal.pose.change.array <<- createAllPoseDynamics(body.distance.3d.data, rat.fps)

  # the following provides with unique rat numbers and unique conditions
  # Need to get them some other way. From frame rate files?
  # recording_file_name_processing() # in importData.R do I really need it?
}



######## MOVEMENT SPEED ###############

createMotionData <- function(rot.coord.array, frame_rate, normalize = TRUE) {

  motion_array <- list()
  body.parts <- dimnames(rot.coord.array)[["body.parts"]]
  for (bp in body.parts) {
    # print(bp)
    bp_series <- rot.coord.array[, , bp]
    diff_array <- t(diff(t(bp_series), lag = 1, differences = 1  ))
    # print(diff_array[, 1:6])
    diff_array <- diff_array*frame_rate
    # print(rownames(diff_array))
    #
    # calculate the absolute magnitude speed value?
    squared_array <- diff_array^2
    sums_array <- colSums(squared_array)
    abs_velocity <- sqrt(sums_array)

    # calculate the normalized direction vector?
    if (normalize) {
      for (f in 1:dim(diff_array)[2]) {
        diff_array[, f] <- diff_array[, f]/abs_velocity[f]
      }
    }

    comp_array <- rbind(diff_array, abs_velocity) # "abs_velocity" MUST match motion.labels.3d content

    motion_array[[bp]] <- comp_array
  }
  temp <- simplify2array(motion_array, higher = TRUE)
  dimnames(temp) <- list(coords = motion.labels.3d, frames = c(), body.parts = body.parts)
  temp
}


createAllMotionData <- function(rat.rot.coords, rat_fps) {
  motion_list <- list()
  print("########### STARTING TO CALCULATE ANIMAL MOTION #############")
  for (animal in names(rat.rot.coords)) {
    print(animal)
    motion_list[[animal]] <- createMotionData(rat.rot.coords[[animal]], rat_fps[animal])
  }

  print("########### FINISHED TO CALCULATE ANIMAL MOTION #############")

  motion_list

}

######## SPEED OF CHANGING THE POSTURE ##############
# calculate the speed of change of distances between different body parts
createPoseDynamicsArray <- function(dist.mat.array, frame_rate) {
  new_dims <- c(dim(dist.mat.array)[1], dim(dist.mat.array)[2], dim(dist.mat.array)[3]-1)
  new_dimnames <- dimnames(dist.mat.array)
  new_dimnames[[3]] <- new_dimnames[[3]][-1]
  pose_change_array <- array(dim = new_dims, dimnames = new_dimnames)
  for (f in 2:dim(dist.mat.array)[3]) {

    pose_change_array[, , f-1] <- dist.mat.array[, , f] - dist.mat.array[, , f-1]
  }
  pose_change_array

}


createAllPoseDynamics <- function(distance_array, rat_fps) {

  pose_dynamics_list <- list()
  print("########### STARTING TO CALCULATE ANIMAL POSE CHANGES #############")

  for (animal in names(distance_array)) {
    print(animal)
    pose_dynamics_list[[animal]] <- createPoseDynamicsArray(distance_array[[animal]], rat_fps[animal])
  }

  print("########### FINISHED TO CALCULATE ANIMAL POSE CHANGES #############")

  pose_dynamics_list


}


