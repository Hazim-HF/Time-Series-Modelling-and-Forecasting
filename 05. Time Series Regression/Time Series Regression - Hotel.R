library(fpp3)

###Example 1###

hotel <- readr::read_csv("hotel.csv")

hotel <- hotel %>%
  as_tsibble(index = t)

hotel

autoplot(hotel)

ln_hotel <- hotel %>%
  mutate(ln_y = log(y))

autoplot(ln_hotel, ln_y)

fit_lnhotel <- ln_hotel %>%
  model(TSLM(ln_y ~ trend() + season(period = 12)))

report(fit_lnhotel)

augment(fit_lnhotel) %>%
  ggplot(aes(x = t)) +
  geom_line(aes(y = ln_y, colour = "Observation")) +
  geom_line(aes(y = .fitted, colour = "Fitted")) +
  xlab("Time(Month)") + ylab("ln(Room Averages)") +
  ggtitle("Hotel Room Averages") +
  guides(colour=guide_legend(title=NULL))

fit_lnhotel %>% gg_tsresiduals()

fc_lnhotel <- forecast(fit_lnhotel, h=12)

fc_lnhotel

fc_lnhotel %>%
  autoplot(ln_hotel) + 
  ggtitle("Forecast of Hotel Room Averages") + 
  xlab("Time (Month") +
  ylab(NULL)

###Lab 2###
sqrt_hotel <- hotel %>%
  mutate(sqrt_y = sqrt(y))

autoplot(sqrt_hotel, sqrt_y)

fit_sqrthotel <- sqrt_hotel %>%
  model(TSLM(sqrt_y ~ trend() + season(period = 12)))

report(fit_sqrthotel)

augment(fit_sqrthotel) %>%
  ggplot(aes(x = t)) +
  geom_line(aes(y = sqrt_y, colour = "Observation")) +
  geom_line(aes(y = .fitted, colour = "Fitted")) +
  xlab("Time(Month)") + ylab("sqrt(Room Averages)") +
  ggtitle("Hotel Room Averages") +
  guides(colour=guide_legend(title=NULL))

fit_sqrthotel %>% gg_tsresiduals()

fc_sqrthotel <- forecast(fit_sqrthotel, h=12)

fc_sqrthotel

fc_sqrthotel %>%
  autoplot(sqrt_hotel) + 
  ggtitle("Forecast of Hotel Room Averages") + 
  xlab("Time (Month") +
  ylab(NULL)



########

fit_trends <- hotel %>%
  model(
    linear = TSLM(y ~ trend() + season(period=12)),
    exponential = TSLM(log(y) ~ trend() + season(period=12)),
    squareroot = TSLM(sqrt(y) ~ trend() + season(period=12)),
    quarticroot = TSLM(y^(1/4) ~ trend() + season(period=12))
  )
fc_trends <- fit_trends %>% forecast(h=10)

hotel %>%
  autoplot(y) +
  geom_line(aes(y=.fitted, colour=.model), data = fitted(fit_trends)) +
  autolayer(fc_trends, alpha = 0.5, level = 95) +
  xlab("time (Monthly)") +  ylab("Room Averages") +
  ggtitle("Monthly Hotel Room Averages") +
  guides(colour=guide_legend(title="Model"))

report(select(fit_trends, linear))


###Example 2###

fit_fourierhotel <- hotel %>%
  model(TSLM(log(y) ~ trend() + fourier(period=12,K=2)))

report(fit_fourierhotel)

augment(fit_fourierhotel) %>%
  ggplot(aes(x = t)) +
  geom_line(aes(y = y, colour = "Observation")) +
  geom_line(aes(y = .fitted, colour = "Fitted")) +
  xlab("Time(Month)") + ylab("Room Averages") +
  ggtitle("Hotel Room Averages") +
  guides(colour=guide_legend(title=NULL))

glance(fit_fourierhotel) %>% select(adj_r_squared, CV, AIC, AICc, BIC)

glance(fit_lnhotel) %>% select(adj_r_squared, CV, AIC, AICc, BIC)