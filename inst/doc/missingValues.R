## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>",
  message = FALSE
)

## -----------------------------------------------------------------------------
summary(
  x <- talib::SMA(
    talib::BTC,
    timePeriod = 10L
  )
)

## -----------------------------------------------------------------------------
summary(
  x <- talib::EMA(
    x$SMA,
    timePeriod = 10L
  )
)

## -----------------------------------------------------------------------------
summary(
  x <- do.call(
    cbind,
    lapply(
      c(14L, 21L, 28L), 
      function(timePeriod) {
        x <- talib::RSI(
          x = talib::BTC,
          timePeriod = timePeriod
        )

        names(x) <- paste0(
          "RSI", timePeriod
        )

        x
      })
  )
)

## -----------------------------------------------------------------------------
summary(
  talib::accelerationBands(
    x = x,
    cols = ~RSI14 + RSI21 + RSI28
  )
)

## -----------------------------------------------------------------------------
summary(
  talib::ATOM
)

## -----------------------------------------------------------------------------
summary(
  talib::bollingerBands(
    talib::ATOM
  )
)

## -----------------------------------------------------------------------------
summary(
  talib::bollingerBands(
  talib::ATOM,
  na.bridge = TRUE
)
)

## -----------------------------------------------------------------------------
set.seed(1903)
actual <- runif(
  n = 10,
  min = 150,
  max = 200
)

observed <- c(actual[1:4], NA, actual[6:10])

cbind(
  "actual(2)"   = talib::SMA(x = actual,   timePeriod = 2L, na.bridge = TRUE),
  "observed(2)" = talib::SMA(x = observed, timePeriod = 2L, na.bridge = TRUE),
  "actual(3)"   = talib::SMA(x = actual,   timePeriod = 3L, na.bridge = TRUE),
  "observed(3)" = talib::SMA(x = observed, timePeriod = 3L, na.bridge = TRUE)
)

