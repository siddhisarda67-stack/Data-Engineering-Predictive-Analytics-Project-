# ARIMA
# autoregressive integrated moving average

setwd("~/classes/FALL25/Forecasting")
options(digits = 3, scipen = 9999, stringasFactors = FALSE)
remove(list = ls())
graphics.off()

# Rev: October 2025

#Load libraries ======================

pacman::p_load(
  tidyverse,
  lubridate,
  ggthemes,
  cowplot,
  tsbox, #convert xts to tsibble
  TSstudio,
  tsutils,
  rio,
  forecast,
  forecastHybrid,
  randomForest,
  e1071,  #for SVMs
  quantmod,
  TSstudio,
  dygraphs,
  tseries,
  pdfetch)

#************
#*
    # Secondary packages        
    library(tsibble)
    library(fable)
    library(tsibbledata)
    library(feasts)
    library(fpp2)
    library(fpp3)
    library(ggthemes)
    library(xts)
    library(zoo)
    library(ggthemes)
    library(ahead)
    library(vars)
    library(stargazer)
    library(CausalImpact)
    library(tempdisagg) # altering data frequency

# Data ==========

                    getSymbols("DCOILWTICO", 
                               src = "FRED", 
                               freq = "monthly",
                               return.class = "xts",
                               from = "2010-01-01",
                               to = Sys.Date()
                                )

                    oil = DCOILWTICO
      
        oil = pdfetch_FRED("DCOILWTICO")

        head(oil)
        ts_info(oil)
        
      ## Aggregate xts daily series to monthly ========
      oil.m = to.monthly(oil, indexAt = "yearmon")[,4]
        plot(oil.m)
          ts_info(oil.m)
            ##convert to time series ===========
                oil.ts = ts(oil.m, start = c(2010,1),frequency = 12) 
            oil.ts = ts(oil.m, start = c(1986,1),frequency = 12) 
                oil.ts = tsbox::ts_ts(oil.m) # equivalent
            ts_info(oil.ts) 
            
            oil.ts = window(oil.ts, start = c(2010,1),
                            end = c(2025,10),
                            frequency = 12) 
      
## split for modeling ===================
          h = 36
split_ts_oil <- ts_split(oil.ts, sample.out  = 36)
train_oil <- split_ts_oil$train
test_oil <- split_ts_oil$test

# Fit ==
h = 36
fit = ets(train_oil)
  fit = HoltWinters(train_oil, beta = FALSE, gamma = FALSE)
      fit = HoltWinters(train_oil)

fc = forecast(fit, h)
autoplot(fc) + autolayer(train_oil) + autolayer(test_oil)
      
      #equivalent
      TSstudio::test_forecast(actual = oil.ts, 
                    forecast.obj = fc, 
                    test = test_oil)

      plot_forecast(fc)
      #### ###

    forecast::accuracy(fit)
    checkresiduals(fit)
    forecast::accuracy(as.numeric(test_oil), fc$mean)

    g1 = autoplot(forecast(ets(oil.ts)), h = 36)
    g2 = autoplot(forecast(HoltWinters(oil.ts,
                                       beta = TRUE,
                                       gamma = TRUE)), h = 36)
    cowplot::plot_grid(g1, g2)
    
    
    #Manual & Auto =============
        ##Manual =======
    ndiffs(oil.ts)
    ndiffs(test_oil)
    acf(diff(test_oil))
    pacf(diff(test_oil))
    
    model_h = Arima(train_oil, order= c(0,1,0))
    autoplot(forecast(model_h, h)) + autolayer(train_oil) + autolayer(test_oil)
    accuracy(model_h)
    
    g1 = autoplot(forecast(model_h, h)) + autolayer(train_oil) + autolayer(test_oil)
    
    ## Auto Arima ============
    model_hh = auto.arima(train_oil)
    model_hh
    checkresiduals(model_hh)
    autoplot(forecast(model_hh), h)
    autoplot(forecast(model_hh),h) + autolayer(train_oil) + autolayer(test_oil)
    
    accuracy(model_hh)
    
    g2 = autoplot(forecast(model_hh),h) + autolayer(train_oil) + autolayer(test_oil)
      
    cowplot::plot_grid(g1, g2, nrow = 2)
    
    #Problems ====
    
    #Problem 1
    
    # Download data for Personal Consumption Expenditures (PCE)
    # ticker = PCE
    # shorten to January 2010 to December 2023
    # Plot 
    # and convert to ts

    
    
    # Problem 2
    # Create Training and Testing set for PCE
    ## split for modeling ===================
    # assume a 3 year horizon
          # plot both chunks
    
    
    
    
    # 
    
    # Problem 3
    # Test for stationarity and if necessary render the series stationary
    # use (augmented dickey-fuller; i.e. adf.test())
    # test the treated series for stationarity

    
    
    
    # Problem 4
    # Repeat the split and testing but with the series now stationary.
    
    
    
    
    
    # Problem 5
    # Examine the acf to determine order then 
    # fit an AR model and determine its accuracy
    # identify the "optimal" order
    
    
    
    
    # Problem 6
    # Examine the acf to determine order then 
    # fit an MA model and determine its accuracy
    # identify the "optimal" order
    
    
    
    
    # Problem 7
    # fit an ARIMA model and determine its accuracy
    # using the optimal parameters from above
    
    
    
    
    
    # Problem 8
    # fit a model using auto.arima and determine its accuracy
    
    
    
    
    
    # Problem 9
    # fit a Holt-Winters and determine its accuracy
    
    
    
    
    
    # QED ================== 
    # Homework:  Download the historical series of the Cass Shipments Index
    
    # Fit an ARIMA model.  forecast 18 months. plot.  upload the plot to 
    # bucket CASS_ARIMA.
    # Due Friday 31 of Oct
    # what does it portend for the near future?
    



      #************


