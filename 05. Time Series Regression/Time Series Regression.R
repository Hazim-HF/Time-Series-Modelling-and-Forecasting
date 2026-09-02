install.packages("remotes")
remotes::install_github("robjhyndman/fpp3-package")
library(fpp3)


###Example 1###

y <- tsibble(t=1:24, cod_catch=c(362,381,317,297,399,402,375,349,386,328,389,343,
                                 276,334,394,334,384,314,344,337,345,362,314,365), index=t)
y

autoplot(y, cod_catch)+
  ylab("cod catch")+
  xlab("time")+
  autolayer(y,mean(cod_catch),color="red")

fit_y <- y %>% 
  model(TSLM(cod_catch)) 

report(fit_y)

augment(fit_y) %>%
  ggplot(aes(x = t)) +
  geom_line(aes(y = cod_catch, colour = "Observation")) +
  geom_line(aes(y = .fitted, colour = "Fitted")) +
  xlab("Time(Month)") + ylab(NULL) +
  ggtitle("Cod Catch (in Tons)") +
  guides(colour=guide_legend(title=NULL))

fc_y <- forecast(fit_y, h=10)

fc_y

fc_y %>%
  autoplot(y) + 
  ggtitle("Forecast of Cod Catch") + 
  xlab("Time (Month") +
  ylab(NULL)

###Example 2###
calc = tsibble(t=1:24, sales=c(197,211,203,247,239,269,308,262,258,256,261,288,
                               296,276,305,308,356,393,363,386,443,308,358,384),
               index = t)
autoplot(calc, sales) + 
  xlab("Time (Monthly)") + 
  ylab("Sales") + 
  autolayer(calc, mean(sales), color="red")

fit_calc <- calc %>% 
  model(TSLM(sales ~ trend() )) 

report(fit_calc)

augment(fit_calc) %>%
  ggplot(aes(x = t)) +
  geom_line(aes(y = sales, colour = "Observation")) +
  geom_line(aes(y = .fitted, colour = "Fitted")) +
  xlab("Time(Monthly)") + ylab(NULL) +
  ggtitle("Calculator Sales") +
  guides(colour=guide_legend(title=NULL))

fc_calc <- forecast(fit_calc, h=5)

fc_calc

fc_calc %>%
  autoplot(calc) + 
  ggtitle("Forecast of Calculator Sales") + 
  xlab("Time (Month") +
  ylab(NULL)

###Example 3###
Loan <- tsibble(t=1:24, t2=(1:24)^2, 
                req = c(297,249,340,406,464,481,549,553,556,642,670,712,
                        808,809,867,855,965,921,956,990,1019,1021,1033,1127),
                index=t)

fit.loan <- Loan %>%
  model(TSLM(req ~ t + t2))

report(fit.loan)

augment(fit.loan) %>%
  ggplot(aes(x = t)) +
  geom_line(aes(y = req, colour = "Data")) +
  geom_line(aes(y = .fitted, colour = "Fitted")) +
  xlab("Time (Monthly") + ylab(NULL) +
  ggtitle("Monthly Loan Request") +
  guides(colour=guide_legend(title=NULL))


future_loan <- new_data(Loan, n=6) %>%
  mutate(t=25:30,
         t2=(25:30)^2)

fc.loan <- forecast(fit.loan, new_data = future_loan)

fc.loan

Loan %>%
  autoplot(req) + 
  autolayer(fc.loan)
ggtitle("Forecast of Loan Request") + 
  xlab("Time (Month") +
  ylab(NULL)

fit.loan %>% gg_tsresiduals()

augment(fit.loan) %>%
  ggplot(aes(x=.fitted, y=.resid)) + 
  geom_point() +
  labs(x = "Fitted", y="Residuals")


###Example 4###
X <- cbind(rep(1,24), seq(1,24), seq(1,24)^2)
y <- c(297,249,340,406,464,481,549,553,556,642,670,712,
       808,809,867,855,965,921,956,990,1019,1021,1033,1127)
Beta <- solve(t(X)%*%X) %*% (t(X)%*%y)
var.r <- t(y-X%*%Beta) %*% (y-X%*%Beta)/24-2-1
var.r
fc.y <- c(1,25,25^2)%*%Beta
fc.y
var.fc <- var.r*(1 + c(1,25,25^2) %*% solve(t(X)%*%X) %*% c(1,25,25^2))
LPI.fc <- fc.y - 1.96*sqrt(var.fc)
UPI.fc <- fc.y + 1.96*sqrt(var.fc)

fc.loan %>%
  hilo(level=95)