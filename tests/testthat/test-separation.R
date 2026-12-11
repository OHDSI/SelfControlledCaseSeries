library(testthat)
library(dplyr)

# 31 cases observed for 300 days, each with one outcome. Exposure 11 covers days 101-200 of cases 1-30, 12 of whom have
# their outcome in it; exposure 12 covers days 101-200 of case 31 alone, whose outcome is in it, so its estimate goes to
# +infinity (separation). Exposure 13, optionally regularized, covers days 251-280 of cases 1-30, 3 of whom have their
# outcome in it
createSeparatedIntervalData <- function(regularized) {
  cases <- tibble(
    observationPeriodId = as.character(1:31),
    caseId = 1:31,
    personId = as.character(1:31),
    ageAtObsStart = 30,
    observationPeriodStartDate = as.Date("2000-1-1"),
    startDay = 1,
    endDay = 300,
    noninformativeEndCensor = 0
  )
  eras <- bind_rows(
    tibble(eraType = "hoi", caseId = 1:31, eraId = 10, eraValue = 1,
           eraStartDay = c(rep(150, 12), rep(260, 3), rep(50, 15), 150),
           eraEndDay = c(rep(150, 12), rep(260, 3), rep(50, 15), 150)),
    tibble(eraType = "rx", caseId = 1:30, eraId = 11, eraValue = 1, eraStartDay = 101, eraEndDay = 200),
    tibble(eraType = "rx", caseId = 31, eraId = 12, eraValue = 1, eraStartDay = 101, eraEndDay = 200),
    tibble(eraType = "rx", caseId = 1:30, eraId = 13, eraValue = 1, eraStartDay = 251, eraEndDay = 280)
  ) |>
    arrange(.data$caseId, .data$eraStartDay)
  sccsData <- Andromeda::andromeda(
    cases = cases,
    eras = eras,
    eraRef = eras |>
      distinct(.data$eraId, .data$eraType) |>
      mutate(eraName = "")
  )
  attr(sccsData, "metaData") <- list(
    outcomeIds = 10,
    attrition = tibble(outcomeId = 10),
    prevalences = tibble(outcomeId = 10)
  )
  class(sccsData) <- "SccsData"
  attr(class(sccsData), "package") <- "SelfControlledCaseSeries"
  studyPop <- createStudyPopulation(
    sccsData = sccsData,
    outcomeId = 10,
    createStudyPopulationArgs = createCreateStudyPopulationArgs()
  )
  createSccsIntervalData(
    studyPopulation = studyPop,
    sccsData = sccsData,
    createSccsIntervalDataArgs = createCreateSccsIntervalDataArgs(
      eraCovariateSettings = list(
        createEraCovariateSettings(label = "Exposures", includeEraIds = c(11, 12), stratifyById = TRUE,
                                   start = 0, end = 0, endAnchor = "era end"),
        createEraCovariateSettings(label = "Other", includeEraIds = 13, start = 0, end = 0, endAnchor = "era end",
                                   allowRegularization = regularized)
      ),
      endOfObservationEraLength = 0
    )
  )
}

expectSeparatedExposure <- function(model) {
  expect_equal(model$status, "OK")
  estimates <- model$estimates
  estimable <- estimates[estimates$originalEraId == 11, ]
  separated <- estimates[estimates$originalEraId == 12, ]
  expect_equal(nrow(estimable), 1)
  expect_true(all(is.finite(c(estimable$logRr, estimable$logLb95, estimable$logUb95, estimable$seLogRr))))
  expect_equal(nrow(separated), 1)
  expect_true(is.na(separated$logRr))
  expect_true(is.na(separated$seLogRr))
  expect_true(is.na(separated$logUb95)) # going to +infinity: no upper bound
  return(separated)
}

test_that("A separated exposure leaves the others' estimates when nothing is regularized", {
  skip_if(packageVersion("Cyclops") < "4.0.0", "Cyclops detects separation from version 4.0")
  sccsIntervalData <- createSeparatedIntervalData(regularized = FALSE)
  model <- fitSccsModel(sccsIntervalData, fitSccsModelArgs = createFitSccsModelArgs())
  expectSeparatedExposure(model)
})

test_that("A separated exposure has no estimate but a lower bound when other covariates are regularized", {
  skip_if(packageVersion("Cyclops") < "4.0.0", "Cyclops detects separation from version 4.0")
  sccsIntervalData <- createSeparatedIntervalData(regularized = TRUE)
  model <- fitSccsModel(sccsIntervalData,
                        fitSccsModelArgs = createFitSccsModelArgs(prior = createPrior("laplace", variance = 1)))
  separated <- expectSeparatedExposure(model)
  expect_true(is.finite(separated$logLb95))
})
