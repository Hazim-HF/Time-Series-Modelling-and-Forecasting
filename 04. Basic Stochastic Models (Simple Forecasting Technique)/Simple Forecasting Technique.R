install.packages("fpp3")

library(fpp3)


###2.1 tsibble objects###

x <- ts(c(123,39,78,52,110),start=c(2015))
y <- tsibble(Year=2015:2019, Observation=c(123,39,78,52,110), index=Year)
y

w <- data.frame(Month = c(1,2,3), Obb=c(2,2,2))

z <- tibble(Month=c("2019 Jan", "2019 Feb","2019 Mar", "2019 Apr", "2019 May"), Obs=c(50,23,34,30,25))
z

z %>% mutate(Month=yearmonth(Month)) %>%
  as_tsibble(index=Month)

olympic_running
PBS

PBS %>% 
  filter(ATC2=="A10")

PBS %>% 
  filter(ATC2=="A10") %>%
  select(Month, Concession, Type, Cost)

PBS %>%
  filter(ATC2=="A10") %>%
  select(Month, Concession, Type, Cost) %>%
  summarise(TotalC = sum(Cost))

PBS %>%
  filter(ATC2=="A10") %>%
  select(Month, Concession, Type, Cost) %>%
  summarise(TotalC = sum(Cost)) %>%
  mutate(Cost=TotalC/1e6)


PBS %>%
  filter(ATC2=="A10") %>%
  select(Month, Concession, Type, Cost) %>%
  summarise(TotalC = sum(Cost)) %>%
  mutate(Cost=TotalC/1e6) -> a10  

a10

prison <- readr::read_csv("https://OTexts.com/fpp3/extrafiles/prison_population.csv") 

prison <- prison %>%
  mutate(Quarter = yearquarter(Date)) %>%
  select(-Date) %>%
  as_tsibble(key = c(State, Gender, Legal, Indigenous), index = Quarter)

prison

###time plots###

ansett

melsyd_eco <- ansett %>%
  filter(Airports == "MEL-SYD", Class =="Economy")

melsyd_eco

melsyd_eco %>%
  autoplot(Passengers) +
  labs(title="Ansett economy class passengers", subtitle="Mel-Syd") +
  xlab("Year")


a10 %>% autoplot(Cost) + 
  ggtitle("Antidiabetic drug sales") + 
  ylab("$ mil") + xlab("Year")


###Seasonal plots###

a10 %>% gg_season(Cost, labels = "both") +
  ylab("$ million") +
  ggtitle("Seasonal plot: antidiabetic drug sales")

a10 %>%
  gg_subseries(Cost) +
  ylab("$ million") +
  xlab("Year") +
  ggtitle("Seasonal subseries plot: antidiabetic drug sales")

vic_elec %>% gg_season(Demand, period="week") + theme(legend.position = "none")

holiday <- tourism %>% filter(Purpose == "Holiday") %>%
  group_by(State) %>%
  summarise(Trips = sum(Trips))


holiday %>% autoplot(Trips) +
  ylab("thousands of trips") + xlab("Year") +
  ggtitle("Australian domestic holiday nights")

holiday %>% gg_season(Trips, labels = "both") +
  ylab("Trips") +
  ggtitle("Seasonal plot: holidays")

holiday %>%
  gg_subseries(Trips) +
  ylab("Trips") +
  xlab("Year") +
  ggtitle("Seasonal subseries plot: holiday")

###Scatterplots###

vic_elec 

vic_elec %>%
  filter(year(Time) == 2014) %>%
  autoplot(Demand) +
  xlab("Year 2014") + ylab(NULL) +
  ggtitle("Half-hourly electricity demand: Victoria, Australia")

vic_elec %>%
  filter(year(Time) == 2014) %>%
  ggplot(aes(x = Temperature, y = Demand)) +
  geom_point() +
  ylab("Demand (GW)") + xlab("Temperature (Celsius)")

tourism 

visitors <- tourism %>%
  group_by(State) %>%
  summarise(Trips = sum(Trips))

visitors

visitors %>%
  ggplot(aes(x = Quarter, y = Trips)) +
  geom_line() +
  facet_grid(vars(State), scales = "free_y") +
  ylab("Number of visitor nights each quarter (millions)")

visitors %>%
  spread(State, Trips) %>%
  GGally::ggpairs(columns = 2:9)

###Lag plots###
recent_production <- aus_production %>%
  filter(year(Quarter) >= 1992)

recent_production

recent_production %>% gg_lag(Beer, geom="point")

###Autocorrelation###
recent_production %>% ACF(Beer) %>% autoplot()

a10 %>% ACF(Cost, lag_max = 48) %>% autoplot()


###white noise###
set.seed(30)
y <- tsibble(sample = 1:50, wn = rnorm(50), index = sample)
y %>% autoplot(wn) + ggtitle("White noise")

y %>% ACF(wn) %>% autoplot()

###avg method###
bricks <- aus_production %>%
  filter_index("1970 Q1" ~ "2004 Q4")
bricks_fit <- bricks %>% model(MEAN(Bricks))
bricks_fc <- forecast(bricks_fit, h=10)
bricks_fc
mean(bricks$Bricks)
bricks_fc %>% autoplot(bricks) +
  ggtitle("Bricks production in Australia")

###naive method###
bricks_fit_n <- bricks %>% model(NAIVE(Bricks))
bricks_fc_n <- forecast(bricks_fit_n, h="3 years")
bricks_fc_n
bricks$Bricks[length(bricks$Bricks)]
bricks_fc_n %>% autoplot(bricks) +
  ggtitle("Bricks production in Australia")

###seasonal naive method###
bricks_fit_sn <- bricks %>% model(SNAIVE(Bricks ~ lag("year")))
bricks_fc_sn <- forecast(bricks_fit_sn, h="3 years")
bricks_fc_sn
bricks$Bricks[(length(bricks$Bricks)-3): length(bricks$Bricks)]
bricks_fc_sn %>% autoplot(bricks) +
  ggtitle("Bricks production in Australia")

###drift method###
bricks_fit_d <- bricks %>% model(RW(Bricks ~ drift()))
bricks_fc_d <- forecast(bricks_fit_d, h="3 years")
bricks_fc_d
bricks_fc_d %>% autoplot(bricks) +
  ggtitle("Bricks production in Australia")


###Example###
# Set training data from 1992 to 2006
train <- aus_production %>% filter_index("1992 Q1" ~ "2006 Q4")
# Fit the models
beer_fit <- train %>%
  model(
    Mean = MEAN(Beer),
    `Na ve` = NAIVE(Beer),
    `Seasonal na ve` = SNAIVE(Beer)
  )
# Generate forecasts for 14 quarters
beer_fc <- beer_fit %>% forecast(h=14)
# Plot forecasts against actual values
beer_fc %>%
  autoplot(train, level = NULL) +
  autolayer(filter_index(aus_production, "2007 Q1" ~ .), color = "black") +
  ggtitle("Forecasts for quarterly beer production") +
  xlab("Year") + ylab("Megalitres") +
  guides(colour=guide_legend(title="Forecast"))


###Example 2###
# Re-index based on trading days
google_stock <- gafa_stock %>%
  filter(Symbol == "GOOG") %>%
  mutate(day = row_number()) %>%
  update_tsibble(index = day, regular = TRUE)
# Filter the year of interest
google_2015 <- google_stock %>% filter(year(Date) == 2015)
# Fit the models
google_fit <- google_2015 %>%
  model(
    Mean = MEAN(Close),
    `Na ve` = NAIVE(Close),
    Drift = NAIVE(Close ~ drift())
  )
# Produce forecasts for the 19 trading days in January 2015
google_fc <- google_fit %>% forecast(h = 19)
# A better way using a tsibble to determine the forecast horizons
google_jan_2016 <- google_stock %>%
  filter(yearmonth(Date) == yearmonth("2016 Jan"))
google_fc <- google_fit %>% forecast(google_jan_2016)
# Plot the forecasts
google_fc %>%
  autoplot(google_2015, level = NULL) +
  autolayer(google_jan_2016, Close, color='black') +
  ggtitle("Google stock (daily ending 31 Dec 2015)") +
  xlab("Day") + ylab("Closing Price (US$)") +
  guides(colour=guide_legend(title="Forecast"))

###RW model###
# Set training data from 1992 to 2006
train <- aus_production %>% filter_index("1992 Q1" ~ "2006 Q4")
# Fit the models
cement_fit <- train %>%
  model(
    `random walk` = RW(Cement),
    `random walk with drift` = RW(Cement ~ drift())
  )
# Generate forecasts for 14 quarters
cement_fc <- cement_fit %>% forecast(h=14)
# Plot forecasts against actual values
cement_fc %>%
  autoplot(train, level=NULL) +
  autolayer(filter_index(aus_production,  "2007 Q1" ~ .), Cement, color = "black") +
  ggtitle("Forecasts for quarterly cement production") +
  xlab("Year")  +
  guides(colour=guide_legend(title="Forecast"))


google_2015 %>%
  model(NAIVE(Close)) %>%
  forecast(h = 10) %>%
  hilo()
google_2015 %>%
  model(NAIVE(Close)) %>%
  forecast(h = 10) %>%
  autoplot(google_2015)