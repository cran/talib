## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(
	collapse = TRUE,
	comment = "#>",
	out.width = "100%",
	out.height = "680",
	fig.align = "center"
)

## ----eval=FALSE---------------------------------------------------------------
# foo(
# 	x,         	## (required): OHLC-V
# 	cols,      	## (optional): Column selectors
# 	fooBar,    	## (optional): Additional parameters
# 	na.bridge,	## (optional): <NA>-control
# 	...			## (optional): Additional arguments passed to model.frame
# )

## -----------------------------------------------------------------------------
tail(
	talib::MACDV(
		talib::SPY,
		fastPeriod   = 12L,
		slowPeriod   = 26L,
		signalPeriod = 9L,
		na.bridge    = TRUE
	)
)

## ----eval=FALSE---------------------------------------------------------------
# BBANDS()

## ----eval=FALSE---------------------------------------------------------------
# bollingerBands()

## ----eval=FALSE---------------------------------------------------------------
# bollinger_bands()

## -----------------------------------------------------------------------------
tail(
	bb <- talib::bollingerBands(
		talib::SPY
	)
)

## -----------------------------------------------------------------------------
tail(
	bbp <- talib::bollingerBandsPercentB(
		talib::SPY
	)
)

## -----------------------------------------------------------------------------
head(
	talib::BTC
)

## -----------------------------------------------------------------------------
tail(
	talib::SMA(
		talib::BTC,
		cols = ~close
	)
)

## -----------------------------------------------------------------------------
tail(
	talib::SMA(
		talib::BTC$close
	)
)

## -----------------------------------------------------------------------------
tail(
	talib::MACD(
		talib::BTC$close
	)
)

## -----------------------------------------------------------------------------
tail(
	talib::MACD(
		talib::BTC,
		cols = ~open
	)
)

## -----------------------------------------------------------------------------
tail(
	talib::fastStochastic(
		talib::BTC,
		cols = ~high + low + close
	)
)

## -----------------------------------------------------------------------------
tail(
	talib::dojiStar(
		talib::BTC,
		cols = ~open + high + low + close
	)
)

## -----------------------------------------------------------------------------
tail(
   talib::accelerationBands(
       talib::SPY
   )
)

## -----------------------------------------------------------------------------
tail(
   talib::accelerationBands(
       talib::SPY,
       cols = ~high + low + close
   )
)

## -----------------------------------------------------------------------------
tail(
   talib::accelerationBands(
       talib::SPY,
       cols = ~close + low + high
   )
)

