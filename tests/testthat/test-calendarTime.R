library(testthat)

test_that("a calendar-time design matrix has a row per month when a segment has one column", {
  # two knots give a segment of one linear spline column; months outside the knots repeat the boundary rows
  for (knotsPerSegment in list(list(c(5, 15)), list(c(5, 15), c(25, 30, 35)))) {
    designMatrix <- createMultiSegmentDesignMatrix(x = 0:40, knotsPerSegment = knotsPerSegment)
    expect_equal(nrow(designMatrix), 41)
    expect_equal(designMatrix[1:5, ], designMatrix[rep(6, 5), ], ignore_attr = TRUE)
  }
  designMatrix <- createMultiSegmentDesignMatrix(x = 0:40, knotsPerSegment = list(c(5, 15)))
  expect_equal(designMatrix[17:41, ], designMatrix[rep(16, 25), ], ignore_attr = TRUE)
})

test_that("checkTimeStabilityAssumption adjusts for a calendar-time spline of one column", {
  settings <- createSccsSimulationSettings(includeAgeEffect = FALSE, includeSeasonality = FALSE,
                                           includeCalendarTimeEffect = TRUE)
  set.seed(123)
  sccsData <- simulateSccsData(200, settings)
  studyPop <- createStudyPopulation(sccsData, outcomeId = settings$outcomeId,
                                    createStudyPopulationArgs = createCreateStudyPopulationArgs())
  sccsIntervalData <- createSccsIntervalData(
    studyPop,
    sccsData,
    createSccsIntervalDataArgs = createCreateSccsIntervalDataArgs(
      eraCovariateSettings = createEraCovariateSettings(includeEraIds = settings$eraIds, label = "exposure"),
      calendarTimeCovariateSettings = createCalendarTimeCovariateSettings(calendarTimeKnots = 2)
    )
  )
  model <- fitSccsModel(sccsIntervalData, fitSccsModelArgs = createFitSccsModelArgs())
  expect_equal(model$status, "OK")
  # the months the cases cover reach beyond the knots: the adjustment lost those rows and stopped with an error
  diagnostic <- checkTimeStabilityAssumption(studyPop, model)
  expect_equal(nrow(diagnostic), 1)
})
