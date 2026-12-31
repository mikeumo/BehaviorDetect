# import all the data


# library(foreign)
# library(stringr)
# library(readxl)

####
#### verify that all files have the correct/same order of columns for the activities scoring



makeBodyParts <- function() {
  print("#### BETTER READ BODY PARTS FROM A FILE")
  print("### GENERATING PRE-SET BODY PARTS. MAY NOT MATCH THE PARTS IN THE 3D COORD .CSV FILES AND GIVE ERROR")
  ###


  return(c("nose", "lower jaw", "right ear tip", "left ear tip", "right eye",
                   "left eye", "right front paw", "left front paw",
                   "right hind paw", "left hind paw",
                   "base of tail", "tip of tail"

           ))
}

makeBodyPartColors <- function(bp) {
  tempcols <- 1:length(bp)
  names(tempcols) <- bp
  tempcols
}

# import DLC-processed csv files, containing (x,y) screen coordinates
importBodyLabelData <- function(folder, col.names) {

  print("#### IMPORTING DATA #########")

  print(col.names)

  list.orig <- list.files(folder, pattern = "^\\d{4}.+\\.csv")
  # print(list.orig)
  data.list <- list()
  for (file.name in list.orig) {
    rat.name <- str_match(file.name, "^(.+)DLC")[1,2]
    print(file.name)
    print(rat.name)
    data <- importBodyLabelFile(file.name = paste(folder, file.name, sep = ""), col.names = col.names)
    data.list[[rat.name]] <- data
  }
  print("#### END IMPORTING DATA #########")
  cat("\n\n")
  rat.names <<- names(data.list)
  data.list
}

importBodyLabelFile <- function(file.name, col.names) {
  data <- read.csv(file = file.name, sep = ",", skip = 2)
  # col.names <- c("frame", c(outer(body.parts, data.values, FUN = paste, sep = ".")))
  colnames(data) <- col.names
  data
}


# import DLC and Anipose-processed data containing (x,y,z) coordinates
import3DBodyLabelData <- function(folder = "", col.names, frames.to.skip = 0) {


  print("#### IMPORTING 3D DATA #########")
  # only files conforming to the naming pattern: "Rat 0000 ... .csv" are imported
  list.orig <- list.files(folder, pattern = "^Rat \\d{1,4}.+\\.csv")
  print(list.orig)
  data.list <- list()
  for (file.name in list.orig) {
    # frame.skips[file.name] = 0 # do not skip any frames, even with no rat there
    rat.name <- str_match(file.name, "^(Rat \\d{1,4} .+)\\.csv")[1,2]

    print(paste("Processing:", file.name))
    print(paste("Animal label:", rat.name))
    data <- import3DBodyLabelFile(file.name = paste(folder, file.name, sep = ""),
                                  col.names = col.names,
                                  frames.to.skip = frames.to.skip)
    data.list[[rat.name]] <- data
    attr(data.list, "skipped.frames") <- frames.to.skip
  }
  print("#### END IMPORTING 3D DATA #########")
  cat("\n\n")
  # rat.names <<- names(data.list)
  data.list


}


import3DBodyLabelFile <- function(file.name, col.names, frames.to.skip = 0) {
  data <- read.csv(file = file.name, sep = ",", skip = 1)
  # col.names <- c("frame", c(outer(body.parts, data.values, FUN = paste, sep = ".")))
  #
  # skip frames with no rat
  if (frames.to.skip > 0)
    data <- data[-(1:frames.to.skip), ]
  colnames(data) <- col.names
  data
}


importRatFPS <- function(r_names = NULL, fps_file) {
  # must not conform to the 3D coord file naming pattern:
  # "Rat 000 ... .csv"
  print(fps_file)
  # print(r_names)

  # temp <- read.table(fps.file, sep = ":", comment.char = "#")
  # rn <- temp[[1]]
  #
  # rn <- str_remove(rn, "\\.csv")
  # temp1 <- temp[[2]]
  # names(temp1) <- rn
  #
  # if (is.null(r_names)) {
  #   return(temp1)
  # } else {
  #   return(temp1[r_names])
  # }

  # import from a file 'partial frame rates.txt'

  if (!file.exists(fps_file)) {
    stop("file 'partial frame rates.txt' does not exist. \nRun collect_frame_rates.py file")

  }
  partial_fr <- read.csv(fps_file, sep = ":", header = FALSE)
  temp <- partial_fr[, 2]
  names(temp) <- partial_fr[, 1]
  # temp <- c(temp, temp1)

  # compare the assigned names and the full list of r.names
  # if there is a discrepancy, abort
  for (name in r_names) {
    if ( any(name %in% names(temp)) & is.finite(temp[name]) ) {
      next
    } else {
      print(paste("Frame rate for:", name, "is not defined!"))
      stop()
    }

  }

  temp

}



# determine all conditions based on file names of the video recordings
#
recording_file_name_processing <- function(file_name = "") { # takes a listing of all sessions

  # ./data/Contents_KramerAll_Time.txt
  if (length(file_name) == 0 ) {
    stop("Empty file name provided!")

  }
  temp <- scan(file = file_name, what = "character", sep = "\n")
  temp <- grepv("Rat \\d{4}", temp)
  temp <- str_extract(temp, "(?i)(Rat.*)\\.avi", group = 1)

  # extract the conditions between rat tag number and "lab calibration" or "camera"
  #

  rat_numbers <- str_extract(temp, "(?i)Rat (\\d{4})", group = 1)
  urat_numbers <<- sort(unique(rat_numbers))
  write(urat_numbers, "Stats/rat_numbers.txt")

  top_idx <- which(urat_numbers == '3235')
  print(top_idx)

  temp1 <- temp
  # remove rats with tags <= 3235
  for (num in urat_numbers[1: top_idx]) {
    cond_idx <- grep(paste("Rat", num), temp)
    temp1[cond_idx] <- NA

  }
  # print(temp1)
  # stop()
  conditions <- str_extract(temp1, "(?i)Rat \\d{4} (.+) (Camera .*)", group = 1)
  # print(head(conditions))

  conditions <- str_replace_all(conditions, "(?i)(Calibr.*)", "")
  # print(head(conditions))

  conditions <- str_replace_all(conditions, "(?i)(Lab.*)", "")

  # print(head(temp))
  # print(head(conditions))

  ucond <<- unique(conditions)
  print(ucond)

}


read_treatment_differences <- function(event_type, treatment_set) {
  # file name like: Differences from baseline_treatment_FEMALE_LIG_for_FACE WIPING_events.txt
  # "Differences from baseline_treatment_FEMALE_VZV_for_FACE WIPING_events.txt"
  stat_folder <- "Stats/"


  exper_mat <- data.frame(mean = numeric(), label = character(), subject = character())
  for (treat in treatment_set) {
    file_name <- paste0(stat_folder, treat, "/", "Differences from baseline_treatment_",
                        treat, "_for_", event_type, "_events.txt")
    # print(file_name)
    temp <- read.csv(file = file_name, header = TRUE, sep = ",", row.names = 1)
    n <- nrow(temp)
    means <- temp[["mean"]][1:(n-1)] # exclude overall mean
    # print(means)
    labels <- rep(treat, n-1)
    block <- cbind(mean = means, label = labels, subject = rownames(temp)[-n])
    treat_parts <- str_split_fixed(treat, "_", n = 3)

    # print(treat_parts)
    treat_sex <- treat_parts[1, 1]
    # treat_pain <- treat_parts[1, 2] #####
    treat_pain = "NOPAIN"
    treat_drug <- treat_parts[1, 2]
    if ((treat_pain == "LIG") & (treat_drug == ""))
      treat_drug <- "NOKETO"

    if ((treat_pain == "VZV") & (treat_drug == ""))
      treat_drug <- "NOGABA"

    if (treat_drug == "POST-KETO")
      treat_drug <- "KETO"

    if (treat_drug == "PRE-KETO")
      treat_drug <- "NOKETO"

    # print(treat_drug)

    sex_column <- rep(treat_sex, n-1)
    pain_column <- rep(treat_pain, n-1)
    drug_column <- rep(treat_drug, n-1)

    block <- cbind(block, sex = sex_column, pain = pain_column, drug = drug_column)


    exper_mat <- rbind(exper_mat, block)

  }

  exper_mat[["mean"]] <- as.numeric(exper_mat[["mean"]])
  exper_mat[["mean"]] <- exper_mat[["mean"]] * 3600 # convert to cumulative seconds per hour
  exper_mat[["subject"]] <- as.factor(exper_mat[["subject"]])

  exper_mat[["sex"]] <- factor(exper_mat[["sex"]], levels = c("MALE", "FEMALE"))
  exper_mat[["pain"]] <- factor(exper_mat[["pain"]], levels = c("NOPAIN", "VZV", "LIG"))
  # exper_mat[["drug"]] <- factor(exper_mat[["drug"]], levels = c("NOKETO", "NOGABA", "KETO", "GABA"))
  exper_mat[["drug"]] <- factor(exper_mat[["drug"]], levels = c("KETO", "GABA"))


  exper_mat
}



