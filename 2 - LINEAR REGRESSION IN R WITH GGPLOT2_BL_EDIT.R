#######################################
##IMPLEMENTING LINEAR REGRESSION IN R##
##WITH GGPLOT2 FOR DATA VISUALIZATION##
#######################################

##LOAD LIBRARIES
library(tidyverse) #includes dplyr and ggplot2
library(tseries) #for the J-B test
library(ggthemes) #for pre-loaded themes for ggplot2

##LOADING PREINSTALLED DATA FROM GGPLOT2 LIBRARY
data() #LOADS THE LIST OF PRELOADED DATASETS
df<-mpg #STORE IN NEW VARIABLE
View(df) #VIEW THE DATA IN LONG FORM

######################################
###CONTROLLING THE THEME IN GGPLOT2###
######################################

##A CROSS-SECTIONAL RELATIONSHIP:
ggplot(df, aes(x = displ, y = hwy)) + 
  geom_point()
#aes - aesthetic mapping, tells which one goes where x/y, also need to add different elements to plot
#+ geom_point tells what kind of data are we plotting
#+ 
#+ 
##ADDING A CLASSIC THEME
ggplot(df, aes(x = displ, y = hwy)) + 
  geom_point() +
  theme_classic()

##THEME FROM THE ECONOMIST MAGAZINE
ggplot(df, aes(x = displ, y = hwy)) + 
  geom_point() +
  theme_economist()

##THEME FROM THE WSJ
ggplot(df, aes(x = displ, y = hwy)) + 
  geom_point() +
  theme_wsj()

##VOID THEME FOR MINIMALISTS PLOTS OF DATA
ggplot(df, aes(x = displ, y = hwy)) + 
  geom_point() +
  theme_void()

#A FEW PRELOADED THEMES:
#theme_dark()
#theme_minimal()
#theme_classic()
#theme_void()
#theme_tufte()
#theme_economist()
#theme_wsj()
#theme_stata()
#theme_hc()

#inverse relationship

##HOW CAN WE QUANTIFY THIS RELATIONSHIP?  LINEAR REGRESSION!

##LET'S BUILD THE MODEL:  hwy = B0 + B1*displ+u
MODEL1<-lm(hwy ~ displ, df) #BUILD THE MODEL OBJECT USING lm()
summary(MODEL1) #REPORT SUMMARY OUTPUT OF THE MODEL OBJECT

#predict lose around 7mph per increase of 1 liter of displacement.

##PULL INDIVIDUAL OBJECT ELEMENTS
MODEL1$coefficients #RETURNS BETA ESTIMATES
MODEL1$residuals #RETURNS RESIDUALS
MODEL1$fitted.values #RETURNS FITTED (PREDICTED) VALUES

#QUESTION:  ARE THE RESIDUALS NORMAL?
ggplot(data.frame(MODEL1$residuals), aes(x=MODEL1.residuals)) + 
  geom_histogram(aes(y=..density..)) + #PLOT THEM USING THE HISTOGRAM GEOMETRY LAYER
  geom_density(col='red') + #ADD NONPARAMETRIC DENSITY PLOT
  geom_vline(aes(xintercept=0))+
  theme_void()

#TEST FOR NORMLAITY!
jarque.bera.test(MODEL1$residuals)
#able to reject the null hypothesis, it is not normal.

##ADD A (LINEAR) SMOOTHER  AND SOME FORMATTING TO THE SCATTER
ggplot(df, aes(x = displ, y = hwy)) + 
  geom_point() +
  geom_smooth(method =) +
  theme_tufte() +
  ggtitle('Highway Fuel Efficiency vs. Engine Size') +
  xlab('Displacement (Litres)') +
  ylab('Fuel Efficiency (Miles / Gallon)')

#QUESTION: HOW DOES TRANSMISSION TYPE AFFECT HWY MILEAGE?

#length function counts amount in a code
 
##CREATING A NEW BINARY VARIABLE CALLED "TRANSMISSION" FOR TRANSMISSION TYPE
df$transmission <- NA #INITIALIZE NEW COLUMN (YOU WILL GET A WARNING OTHERWISE)

#USE AN (INEFFICIENT) FOR LOOP (COULD ALSO USE SUBSETTING [])
for (i in 1:length(df$trans)) {
  if (df$trans[i]=='auto(av)' || df$trans[i]=='auto(l3)' || df$trans[i]=='auto(l4)' || df$trans[i]=='auto(l5)' || df$trans[i]=='auto(l6)' || df$trans[i]=='auto(s4)' || df$trans[i]=='auto(s5)' || df$trans[i]=='auto(s6)') {
    df$transmission[i] <- "Automatic"
  } else {
    df$transmission[i] <- "Manual"
  }
}

#goes row by row and assigns appropriate to the new column.

df$transmission<- as.factor(df$transmission) #CONVERTS TO FACTOR VARIABLE

##VISUALIZING THE RELATIONSHIP BY TRANSMISSION TYPE
ggplot(df, aes(x = displ, y = hwy, color = transmission)) + 
  geom_point() +
  geom_smooth(method ='lm') +
  theme_tufte()

##A LAYERED EXPLORATORY PLOT
mean_mpg <- df %>%
  group_by(transmission) %>%
  summarise(mean_mpg=mean(hwy))

ggplot(df, aes(x = hwy, fill = transmission)) + 
  geom_histogram(aes(y=..density..), position = "identity") + 
  geom_density(alpha = .5) +
  geom_vline(data = mean_mpg, aes(xintercept=mean_mpg,  col=factor(transmission)), linetype="dashed", size=1, show.legend = FALSE)

#LET'S BUILD A DUMMY VARIABLE MODEL: hwy = B0 + B1*transmission + u
MODEL2 <- lm(hwy ~ transmission, df)
summary(MODEL2)

#QUESTION: HOW IS ENGINE SIZE RELATED TO TRANSMISSION TYPE?

mean_displ <- df %>%
  group_by(transmission) %>%
  summarise(mean_displ=mean(displ))

ggplot(df, aes(x = displ, fill=transmission)) + 
  geom_histogram(aes(y=..density..), position = "identity") +
  facet_wrap(~transmission) +
  geom_vline(data = mean_displ, aes(xintercept=mean_displ,  col=factor(transmission)), linetype="dashed", size=1, show.legend = FALSE) +
  geom_density(alpha = 1/2) + 
  theme_tufte()

#LET'S BUILD A MODEL WITH MULTIPLE INDEPENDENT VARIABLES:
#hwy = B0 + B1*displ + B2*transmission + u
MODEL3 <- lm(hwy ~ displ + transmission, df)
summary(MODEL3)

#A REGRESSION THAT INCLUDES ALL OF THE OTHER VARIABLES AS REGRESSORS:
MODEL4 <- lm(hwy ~ ., df)
summary(MODEL4)

#REMOVING SOME VARIABLES:
MODEL5 <- lm(hwy ~ . -manufacturer - model - trans, df)
summary(MODEL5)

#INCORPORATING NONLINEAR TRANSFORMATIONS (A QUADRATIC EXAMPLE)

#MANUALLY ADD A NEW VARIABLE (FEATURE) THAT IS THE SQUARE OF displ TO df
df$displ2<-df$displ^2 

#BUILD MODEL:  hwy = B0 + B1*displ + B2*displ^2 + u
MODEL6 <- lm(hwy ~ displ + displ2, df)
summary(MODEL6)

#########################################################
#REPLOT THE DATA WITH THE NEW FITTED CURVE (BASE SYSTEM)#
#########################################################

x_grid <- seq(0,8,.01) #CREATES GRID OF X-AXIS VALUES

#GENERATE MODEL PREDICTIONS ON THE GRID
predictions <- predict(MODEL6, list(displ=x_grid, displ2=x_grid^2))

plot(df$hwy ~ df$displ)
lines(x_grid, predictions, col='blue', lwd=3)

#####################################################
#REPLOT THE DATA WITH THE NEW FITTED CURVE (GGPLOT2)#
#####################################################

#CREATE DATAFRAME OF X-Y PREDICTIONS
new_df<-data.frame(predictions, x_grid)
view(new_df)
#CREATE DATAFRAME OF X-Y DATA RENAMED AS SAME COLUMNS AS PREDICTIONS DF
old_df<-data.frame(x_grid=mpg$displ, predictions=mpg$hwy)

#USING NESTED FUNCTION CALL
ggplot(new_df, aes(x_grid, predictions)) +
  geom_line(color='green', lwd=1) + 
  geom_point(data=old_df, color='blue') + 
  theme_fivethirtyeight()

#SAME THING BUT USING THE "PIPE-IN" OPERATOR %>%
new_df %>% ggplot(aes(x_grid, predictions)) +
  geom_line(color='red', lwd=1) + 
  geom_point(data=old_df, color='orange') + 
  theme_fivethirtyeight()
