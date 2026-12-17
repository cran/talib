## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(
	collapse = TRUE,
	message = FALSE,
	warning = FALSE,
	comment = "#>",
	out.width = "100%",
	out.height = "520",
	fig.align = "center"
)

## ----eval = FALSE-------------------------------------------------------------
# foo(
# 	x,         	## (required): OHLC-V
# 	cols,      	## (optional): Column selectors
# 	penetration,## (optional): Additional pattern-specific parameter
# 	na.bridge,	## (optional): <NA>-control
# 	...			## (optional): Additional arguments passed to model.frame
# )

## -----------------------------------------------------------------------------
tail(
	talib::dojiStar(
		talib::BTC
	)
)

## ----eval=FALSE---------------------------------------------------------------
# CDLDOJISTAR()

## ----eval=FALSE---------------------------------------------------------------
# dojiStar()

## ----eval=FALSE---------------------------------------------------------------
# doji_star()

## -----------------------------------------------------------------------------
table(
	talib::dojiStar(
		talib::BTC
	)
)

## -----------------------------------------------------------------------------
## store pattern
patterns <- talib::dojiStar(
	talib::BTC
)

talib::BTC[
	min(which(patterns$DojiStar == -1)),
]

## ----eval=FALSE---------------------------------------------------------------
# options(
# 	talib.BodyLong.N 	 = 10L,
# 	talib.BodyLong.alpha = 1
# )

## ----eval=FALSE---------------------------------------------------------------
# options(
# 	talib.BodyLong.N	 = NULL,
# 	talib.BodyLong.alpha = NULL
# )

## -----------------------------------------------------------------------------
table(
	talib::engulfing(
		talib::BTC
	)
)

## -----------------------------------------------------------------------------
options(talib.normalize = FALSE)

table(
	talib::engulfing(
		talib::BTC
	)
)

## -----------------------------------------------------------------------------
table(
	talib::doji(
		talib::BTC
	)
)

## -----------------------------------------------------------------------------
sapply(
	X = c(0.01, 0.1, 0.15, 0.2),
	function(alpha) {

		options(talib.BodyDoji.alpha = alpha)

		sum(
			talib::doji(talib::BTC)$Doji != 0,
			na.rm = TRUE
		)
	
	}
)

## -----------------------------------------------------------------------------
sapply(
	X = c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10),
	function(lookback) {

		options(talib.BodyDoji.N = lookback)

		sum(
			talib::doji(talib::BTC)$Doji != 0,
			na.rm = TRUE
		)
	
	}
)

## -----------------------------------------------------------------------------
table(
	talib::threeWhiteSoldiers(
		talib::BTC
	)
)

## -----------------------------------------------------------------------------
sapply(
	X = c(0.15, 0.2, 0.3, 0.4),
	function(alpha) {

		options(talib.ShadowVeryShort.alpha = alpha)

		sum(
			talib::threeWhiteSoldiers(talib::BTC)$ThreeWhiteSoldiers != 0,
			na.rm = TRUE
		)
	
	}
)

