library(testthat)
library(SelfControlledCaseSeries)

test_that("The log likelihood ratio does not depend on regularizing other covariates", {
  # The llr subtracted a penalized profile (includePenalty = TRUE) from the unpenalized log likelihood, so the log prior
  # of the regularized covariates entered it: under a Laplace prior of variance 1e6 their normalizing constants add about
  # 7.3 each, while the penalty itself is negligible
  set.seed(123)
  settings <- createSccsSimulationSettings(
    simulationRiskWindows = list(
      createSimulationRiskWindow(relativeRisks = 1.5),
      createSimulationRiskWindow(relativeRisks = 1)
    ),
    eraIds = c(1, 2),
    outcomeId = 10
  )
  sccsData <- simulateSccsData(1000, settings)
  studyPop <- createStudyPopulation(
    sccsData = sccsData,
    outcomeId = 10,
    createStudyPopulationArgs = createCreateStudyPopulationArgs()
  )
  fitModel <- function(regularizeOther) {
    sccsIntervalData <- createSccsIntervalData(
      studyPopulation = studyPop,
      sccsData = sccsData,
      createSccsIntervalDataArgs = createCreateSccsIntervalDataArgs(
        eraCovariateSettings = list(
          createEraCovariateSettings(label = "Exposure of interest", includeEraIds = 1, endAnchor = "era end"),
          createEraCovariateSettings(
            label = "Other exposure",
            includeEraIds = 2,
            endAnchor = "era end",
            allowRegularization = regularizeOther
          )
        )
      )
    )
    fitSccsModel(
      sccsIntervalData,
      fitSccsModelArgs = createFitSccsModelArgs(prior = createPrior("laplace", variance = 1e6))
    )
  }
  regularized <- fitModel(regularizeOther = TRUE)
  unregularized <- fitModel(regularizeOther = FALSE)
  llr <- function(model) model$estimates$llr[model$estimates$covariateName == "Exposure of interest"]
  expect_gt(llr(unregularized), 1)
  expect_equal(llr(regularized), llr(unregularized), tolerance = 1e-4)
})
