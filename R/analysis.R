# analysis

# library(kSamples)
# library(goftest)
# library(WRS2)

basic.Stats <- function(data) {


}

basic.Analysis <- function(data) {


}

testDistanceDistAllParts <- function(dist.arrays = body.distance.3d.data,
                                     cfa.rat.label = "",
                                     ref.label = "", test.kind = "KS") {



  test.mat <- matrix(NA, nrow = length(body.parts), ncol = length(body.parts))

  for (i in 2:length(body.parts)) { # must be same order  as in order filling above
    # print(paste("i:", i))

    for (j in 1:(i-1)) {

      vec1 <- dist.arrays[[ref.label]][body.parts[i], body.parts[j], ]

      vec2 <- dist.arrays[[cfa.rat.label]][body.parts[i], body.parts[j], ]

      cat(paste("row:", i, ", col:", j), "\r")

      test.res <- switch(test.kind,
          "KS" = ks.test(vec1, vec2, exact = FALSE, simulate.p.value = FALSE),
          "wilcox" = wilcox.test(vec1, vec2, exact = FALSE, correct = FALSE, digits.rank = 7, alternative = "less"),
          "ttest" = t.test(vec1, vec2, var.equal = FALSE, alternative = "less"),
          "AD" = list(p.value = kSamples::ad.test(vec1, vec2, method = "asymptotic")$ad[1,3])
      )


      ### ALSO, look at KS statistic itself, Anderson-Darling test, and Cremer-von Mises tests,
      ### also, at one-sided tests if I want simplicity of "greater vs shorter"
      ### distances for event counting and explanation. In that case I could use Mann-Witney for simple median differences
      # test.res <- ks.test(dist.arrays[[ref.label]][body.parts[i], body.parts[j], ],
      #                     dist.arrays[[cfa.rat.label]][body.parts[i], body.parts[j], ],
      #                     exact = FALSE, simulate.p.value = FALSE, B = 10000)
      #

      # test.mat[i, j] <- test.res$p.value
      test.mat[i, j] <- diff(test.res$estimate) # for difference between means in t-test

    }
  }
  cat("\n\n")

  colnames(test.mat) <- body.parts
  rownames(test.mat) <- body.parts

  return(test.mat)

}




################## BASIC TESTS ############
#########


# expects a series of 0's and 1's
determineBouts <- function(series, frame_rate) {
  if (length(unique(series)) > 2 ) {
    stop(paste("unexpected values in a series:", unique(series)))
  }

  runs <- rle(series)

  # print(runs)

  bouts <- runs$lengths[runs$values == 1]

  bouts/frame_rate
}

basicHazardRateEvents <- function(event.data,  window = NULL) { # fps = NULL,
  if (is.null(window)) {
    count <- sum(event.data)
    time <- length(event.data)
  }
  else {
    count <- sum(event.data[window[1]:window[2]])
    time <- window[2] - window[1]
  }

  fps <- attr(event.data, "frame_rate")
  cumul_time <- count/fps # convert frame count to cumulative event duration for comparability
  total_time <- time/fps # convert to total time for comparability

  rate <- cumul_time/total_time
  se.rate <- rate/sqrt(cumul_time)

  res <- c(rate, se.rate, rate + c(-1.96, 1.96) * se.rate, total_time, fps)
  names(res) <- c("mean", "se", "lower 95% CI", "upper 95% CI", "total time", "frame rate")
  res

}

basicHazardRateCumulStats <- function(step_fun_df) {

  len <- nrow(step_fun_df)
  frame_rate <- attr(step_fun_df, "frame_rate")

  total_time <- step_fun_df[["time"]][len]
  cumul_time <- step_fun_df[["stat"]][len]
  if (is.nan(cumul_time)) {
    print(paste(len, cumul_time))
    stop()
  }

  rate <- cumul_time/total_time
  se_rate <- rate/sqrt(abs(cumul_time))

  # or, use the diff series, random walk model with a drift, MA(1)
  # use difference to make data stationary
  diff_series <- diff(step_fun_df[["stat"]])
  mean_diff_series <- mean(diff_series, na.rm = TRUE) # drift/trend per frame
  rate_diff <- mean_diff_series * frame_rate # ??? # convert to common units of behavior time trend per second
  se_diff_series <- sd(diff_series,  na.rm = TRUE) # can do this because removed drift by differencing
  se_rate_diff_series <- se_diff_series * frame_rate # ??? common scale?

  res <- c(rate, se_rate, rate + c(-1.96, 1.96) * se_rate, total_time, frame_rate)
  names(res) <- c("mean", "se", "lower 95% CI", "upper 95% CI", "total time", "frame rate")

  res_diff <- c(rate_diff, se_rate_diff_series, rate_diff + c(-2.0, 2.0) * se_rate_diff_series, total_time, frame_rate) # approximate
  names(res_diff) <- c("mean", "se", "lower 95% CI (approx)", "upper 95% CI (approx)", "total time", "frame rate")



  # res
  res_diff


}

####
cumulativeEventsArithmetic <- function(events_list, session_names,
                                       op = c("sum", "diff", "mean", "median", "contrast"), ccoeffs = NULL,
                                   common_fr = 30, sample_points = NULL) {

  #### IMPORTANT!!!!!
  #### when using contrasts, make sure that the treatment level sequence is consistent in all treatment groups
  cum_event_list <- list()
  step_fun_list <- list()
  sampled_cumevent_list <- list()

  if (is.finite(common_fr) & is.null(sample_points)) {
    common_sample_times <- seq(1, 55 * 60, by = 1/common_fr) # sample first 55 min, should make all same length
  } else {
    common_sample_times <- sample_points

  }

  # print(head(common_sample_times))

  # print(session_names)
  for (ssn in session_names) {
    # print(ssn)
    fr <- attr(events_list[[ssn]], "frame_rate")

    # convert events to cumulative events
    cum_event_list[[ssn]] <- cumsum(events_list[[ssn]])/fr # must convert to time because of different frame rates
    # print(length(cum_event_list[[ssn]]))

    # convert cumulative events to step function
    times <- (1:(length(cum_event_list[[ssn]])-1))/fr
    step_fun_list[[ssn]] <- stepfun(times, cum_event_list[[ssn]])

    # sample step functions at the common frame rate
    sampled_cumevent_list[[ssn]] <- step_fun_list[[ssn]](common_sample_times)
  }

  # print(sampled_cumevent_list)

  # sampled_cumevent_df <- as.data.frame(sampled_cumevent_list)
  # or
  sampled_cumevent_df <- matrix(unlist(sampled_cumevent_list), ncol = length(session_names), byrow = FALSE)

  # perform the operation
  op_result <- switch(op,
    "sum" = {
      rowSums(sampled_cumevent_df, na.rm = FALSE)
      },

    "diff" = {
      sampled_cumevent_df[, 1] <- - sampled_cumevent_df[, 1] # implies the first session is subtracted from the second
      rowSums(sampled_cumevent_df, na.rm = FALSE)
    },

    "mean" = {
      rowMeans(sampled_cumevent_df, na.rm = FALSE)
    },

    "median" = {
      apply(sampled_cumevent_df, MARGIN = 1, FUN = median, na.rm = FALSE)
    },

    "contrast" = {
      for (c in 1:length(ccoeffs)) {
        sampled_cumevent_df[, c] <- ccoeffs[c] * sampled_cumevent_df[, c]
      }

      rowSums(sampled_cumevent_df, na.rm = FALSE)
    }

  )
  range_stat <- range(op_result, na.rm = TRUE)

  # what os the last nonNA value?
  # rather, fill the NA values with the previous value
  for (i in 1:length(op_result)) {
    if (is.na(op_result[i])) {
      op_result[i] <- op_result[i-1]
    }
  }


  res <- data.frame(time = common_sample_times, stat = op_result)
  attr(res, "range_stat") <- range_stat
  attr(res, "stat_type") <- op
  attr(res, "frame_rate") <- common_fr
  res

}

getSpeedStatDiffs <- function(speed_array_list, session_names1, session_names2, body_part) {

  # verify the session names are equal in length
  if (length(session_names1) != length(session_names2)) {
    stop("Session names are uneqal length")
  }
  diffs <- numeric(length(session_names1))
  for (i in 1:length(session_names1)) {
    #
    plot2AnimalSpeedHist(animal.motion.array, c(session_names1[i], session_names2[i]), body_part)

    res <- animalSpeedStats(animal.motion.array, c(session_names1[i], session_names2[i]), body_part,
                            stat = "mom", use.log = FALSE) # use "mom" because that's what pd2gen() uses by default
    diffs[i] <- diff(res)
    # print(names(diff(res)))
    names(diffs)[i] <- names(diff(res))
    # print(diffs[i])
  }
  diffs
}

# library(WRS2) -- load in the main program to access robust stats

animalSpeedStats <- function(rat_motion_list, session_names, body_part,
                             stat = c("mean", "sd", "median", "MAD", "IQR", "mest", "mom", "mestse"),
                             speed_comp = "abs_velocity", frames = NULL, use.log = FALSE) {

  ### use "mom" because it is what is used by pb2gen() from WRS2 package

  max.frame <- 120000

  data_list <- list()
  for (sn in session_names) {
    original_dim <- dim(rat_motion_list[[sn]])
    # print(original_dim)
    if (is.null(frames)) {
      data_list[[sn]] <- matrix(rat_motion_list[[sn]][speed_comp, , body_part], # ALL frames
                                nrow = original_dim[2],
                                ncol = length(body_part),
                                dimnames = list(frames = NULL, body.parts = body_part))
      # print(str(data_list[[sn]]))
    } else {
      data_list[[sn]] <- matrix(rat_motion_list[[sn]][speed_comp, frames, body_part],
                                nrow = length(frames),
                                ncol = length(body_part),
                                dimnames = list(frames = NULL, body.parts = body_part))
    }

  }

  # upper cutoff?
  cutoff <- exp(6.5) # empirically from the density plots
  print(paste("######### UPPER CUTOFF:", cutoff, "#########"))
  data_list <- lapply(data_list, function(x) {x[x[,1] > cutoff, ] <- NA; x} )

  if (use.log) {
    data_list <- lapply(data_list, function(x) {x[x[,1] == 0, ] <- NA; x} )
    data_list <- lapply(data_list, "log")
  }


  res <- sapply(data_list, stat, na.rm = TRUE)

  res

}






