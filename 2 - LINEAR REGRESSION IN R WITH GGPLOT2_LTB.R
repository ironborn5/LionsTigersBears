#######################################
##IMPLEMENTING LINEAR REGRESSION IN R##
##WITH GGPLOT2 FOR DATA VISUALIZATION##
#######################################
install.packages("readxl")
install.packages("janitor")
##LOAD LIBRARIES
library(tidyverse) #includes dplyr and ggplot2
library(tseries) #for the J-B test
library(ggthemes) #for pre-loaded themes for ggplot2
library(readxl) #for loading from ecel
library(janitor) #cleaning up columns

##LOADING PREINSTALLED DATA FROM GGPLOT2 LIBRARY
##data() #LOADS THE LIST OF PRELOADED DATASETS
#df <- read_excel("LTB_Sample_Donor_Dataset.xlsx", sheet = "Donor Data") 
#The above caused an issue where the row 1 is not the correct 1
setwd("C:/Users/btleo/Downloads")
df <- read_excel("LTB_Sample_Donor_Dataset.xlsx", sheet = "Donor Data", skip = 1)
##df<-mpg #STORE IN NEW VARIABLE
View(df) #VIEW THE DATA IN LONG FORM
df <- clean_names(df)
View(df)
######################################
###CONTROLLING THE THEME IN GGPLOT2###
######################################

#Cleaning up the database variables:

df$age            <- as.numeric(df$age)
df$lifetime_donation <- as.numeric(df$lifetime_donation)
df$avg_gift_size  <- as.numeric(df$avg_gift_size)
df$number_of_gifts <- as.numeric(df$number_of_gifts)
df$acquisition_channel <- as.factor(df$acquisition_channel)
df$subscription   <- as.factor(df$subscription)
df$sponsorship    <- as.factor(df$sponsorship)

##A CROSS-SECTIONAL RELATIONSHIP:

MODEL_LTB <- lm(lifetime_donation ~ age + acquisition_channel + 
                  number_of_gifts + subscription + sponsorship, df)
summary(MODEL_LTB)

##A CROSS-SECTIONAL RELATIONSHIP:
# ggplot(df, aes(x = displ, y = hwy)) + 
#   geom_point()
# 
# ##ADDING A CLASSIC THEME
# ggplot(df, aes(x = displ, y = hwy)) + 
#   geom_point() +
#   theme_classic()
# 
# ##THEME FROM THE ECONOMIST MAGAZINE
# ggplot(df, aes(x = displ, y = hwy)) + 
#   geom_point() +
#   theme_economist()
# 
# ##THEME FROM THE WSJ
# ggplot(df, aes(x = displ, y = hwy)) + 
#   geom_point() +
#   theme_wsj()
# 
# ##VOID THEME FOR MINIMALISTS PLOTS OF DATA
# ggplot(df, aes(x = displ, y = hwy)) + 
#   geom_point() +
#   theme_void()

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

##HOW CAN WE QUANTIFY THIS RELATIONSHIP?  LINEAR REGRESSION!

##LET'S BUILD THE MODEL:  hwy = B0 + B1*displ+u
# MODEL1<-lm(hwy ~ displ, df) #BUILD THE MODEL OBJECT USING lm()
# summary(MODEL1) #REPORT SUMMARY OUTPUT OF THE MODEL OBJECT

##PULL INDIVIDUAL OBJECT ELEMENTS
MODEL_LTB$coefficients #RETURNS BETA ESTIMATES
MODEL_LTB$residuals #RETURNS RESIDUALS
MODEL_LTB$fitted.values #RETURNS FITTED (PREDICTED) VALUES

#QUESTION:  ARE THE RESIDUALS NORMAL?
ggplot(data.frame(MODEL_LTB$residuals), aes(x=MODEL_LTB.residuals)) + 
  geom_histogram(aes(y=..density..)) + #PLOT THEM USING THE HISTOGRAM GEOMETRY LAYER
  geom_density(col='red') + #ADD NONPARAMETRIC DENSITY PLOT
  geom_vline(aes(xintercept=0))+
  theme_void()

#TEST FOR NORMLAITY!
jarque.bera.test(MODEL_LTB$residuals)

# data: MODEL_LTB$residuals
# It is testing the residuals from your LTB donation model, meaning the errors between what your model predicted and what actually happened in the data.
# X-squared = 608.5
# This is the test statistic. Think of it as a measure of how far your residuals are from a normal bell curve. The larger the number the further away from normal they are. 608.5 is extremely large, meaning your residuals are very far from normally distributed.
# df = 2
# Degrees of freedom. This is always 2 for the Jarque-Bera test because it tests two things simultaneously: skewness (whether the distribution leans left or right) and kurtosis (whether the distribution has fat or thin tails).
# p-value < 2.2e-16
# This is essentially zero. In scientific notation 2.2e-16 means 0.00000000000000022. Since this is far below the standard threshold of 0.05, you reject the null hypothesis that the residuals are normal.
# ##ADD A (LINEAR) SMOOTHER  AND SOME FORMATTING TO THE SCATTER
# # ggplot(df, aes(x = displ, y = hwy)) + 
# #   geom_point() +
#   geom_smooth(method ='lm') +
#   theme_tufte() +
#   ggtitle('Highway Fuel Efficiency vs. Engine Size') +
#   xlab('Displacement (Litres)') +
#   ylab('Fuel Efficiency (Miles / Gallon)')

# Try a log transformation on your outcome variable
df$log_lifetime <- log(df$lifetime_donation)

MODEL_LTB2 <- lm(log_lifetime ~ age + acquisition_channel + 
                   number_of_gifts + subscription + sponsorship, df)
summary(MODEL_LTB2)
jarque.bera.test(MODEL_LTB2$residuals)

#Here is the R code to plot that:
  ggplot(df, aes(x = acquisition_channel, y = lifetime_donation, fill = acquisition_channel)) +
  geom_boxplot(alpha = 0.7) +
  geom_jitter(width = 0.2, alpha = 0.5, color = "black", size = 1.5) +
  theme_tufte() +
  ggtitle("Lifetime Donation by Acquisition Channel") +
  xlab("Acquisition Channel") +
  ylab("Lifetime Donation ($)") +
  scale_y_continuous(labels = scales::dollar) +
  theme(legend.position = "none",
        axis.text.x = element_text(angle = 45, hjust = 1))
  
  install.packages("broom")
  library(broom)
  
  # Get model coefficients into a clean dataframe
  model_coefs <- tidy(MODEL_LTB, conf.int = TRUE) %>%
    filter(term != "(Intercept)") %>%
    mutate(significant = ifelse(p.value < 0.05, "Significant", "Not Significant"))
  
    
ggplot(model_coefs, aes(x = reorder(term, estimate), y = estimate, color = significant)) +
    geom_point(size = 3) +
    geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = 0.3) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
    coord_flip() +
    theme_tufte() +
    scale_color_manual(values = c("Significant" = "darkgreen", "Not Significant" = "gray60")) +
    ggtitle("Factors Affecting Lifetime Donations at LTB") +
    xlab("") +
    ylab("Effect on Lifetime Donation ($)") +
    labs(color = "")  

# How to read this chart:
#   
#   Each dot is a variable from your model
# The horizontal lines through each dot are confidence intervals
# If the line crosses zero the variable is not statistically significant, meaning it may not truly affect donations
# If the line does not cross zero the variable has a meaningful effect
# Positive estimate means that factor increases lifetime donations
# Negative estimate means it decreases lifetime donations

ggplot(model_coefs, aes(x = reorder(term, estimate), y = estimate, fill = significant)) +
  geom_col(alpha = 0.85) +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = 0.3, color = "gray30") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray40") +
  coord_flip() +
  theme_tufte() +
  scale_fill_manual(values = c("Significant" = "#1B2A4A", "Not Significant" = "#BFCAE0")) +
  ggtitle("What Drives Lifetime Donations at Lions, Tigers & Bears?") +
  xlab("") +
  ylab("Estimated Effect on Lifetime Donation ($)") +
  labs(fill = "", caption = "Dark bars = statistically significant at 95% confidence level") +
  theme(
    plot.title   = element_text(size = 13, face = "bold"),
    axis.text.y  = element_text(size = 10),
    legend.position = "bottom",
    plot.caption = element_text(color = "gray50", size = 8)
  )



# 
# #QUESTION: HOW DOES TRANSMISSION TYPE AFFECT HWY MILEAGE?
#  
# ##CREATING A NEW BINARY VARIABLE CALLED "TRANSMISSION" FOR TRANSMISSION TYPE
# df$transmission <- NA #INITIALIZE NEW COLUMN (YOU WILL GET A WARNING OTHERWISE)
# 
# #USE AN (INEFFICIENT) FOR LOOP (COULD ALSO USE SUBSETTING [])
# for (i in 1:length(df$trans)) {
#   if (df$trans[i]=='auto(av)' || df$trans[i]=='auto(l3)' || df$trans[i]=='auto(l4)' || df$trans[i]=='auto(l5)' || df$trans[i]=='auto(l6)' || df$trans[i]=='auto(s4)' || df$trans[i]=='auto(s5)' || df$trans[i]=='auto(s6)') {
#     df$transmission[i] <- "Automatic"
#   } else {
#     df$transmission[i] <- "Manual"
#   }
# }
# 
# df$transmission<- as.factor(df$transmission) #CONVERTS TO FACTOR VARIABLE
# 
# ##VISUALIZING THE RELATIONSHIP BY TRANSMISSION TYPE
# ggplot(df, aes(x = displ, y = hwy, color = transmission)) + 
#   geom_point() +
#   geom_smooth(method ='lm') +
#   theme_tufte()
# 
# ##A LAYERED EXPLORATORY PLOT
# mean_mpg <- df %>%
#   group_by(transmission) %>%
#   summarise(mean_mpg=mean(hwy))
# 
# ggplot(df, aes(x = hwy, fill = transmission)) + 
#   geom_histogram(aes(y=..density..), position = "identity") + 
#   geom_density(alpha = .5) +
#   geom_vline(data = mean_mpg, aes(xintercept=mean_mpg,  col=factor(transmission)), linetype="dashed", size=1, show.legend = FALSE)
# 
# #LET'S BUILD A DUMMY VARIABLE MODEL: hwy = B0 + B1*transmission + u
# MODEL2 <- lm(hwy ~ transmission, df)
# summary(MODEL2)
# 
# #QUESTION: HOW IS ENGINE SIZE RELATED TO TRANSMISSION TYPE?
# 
# mean_displ <- df %>%
#   group_by(transmission) %>%
#   summarise(mean_displ=mean(displ))
# 
# ggplot(df, aes(x = displ, fill=transmission)) + 
#   geom_histogram(aes(y=..density..), position = "identity") +
#   facet_wrap(~transmission) +
#   geom_vline(data = mean_displ, aes(xintercept=mean_displ,  col=factor(transmission)), linetype="dashed", size=1, show.legend = FALSE) +
#   geom_density(alpha = 1/2) + 
#   theme_tufte()
# 
# #LET'S BUILD A MODEL WITH MULTIPLE INDEPENDENT VARIABLES:
# #hwy = B0 + B1*displ + B2*transmission + u
# MODEL3 <- lm(hwy ~ displ + transmission, df)
# summary(MODEL3)
# 
# #A REGRESSION THAT INCLUDES ALL OF THE OTHER VARIABLES AS REGRESSORS:
# MODEL4 <- lm(hwy ~ ., df)
# summary(MODEL4)
# 
# #REMOVING SOME VARIABLES:
# MODEL5 <- lm(hwy ~ . -manufacturer - model - trans, df)
# summary(MODEL5)
# 
# #INCORPORATING NONLINEAR TRANSFORMATIONS (A QUADRATIC EXAMPLE)
# 
# #MANUALLY ADD A NEW VARIABLE (FEATURE) THAT IS THE SQUARE OF displ TO df
# df$displ2<-df$displ^2 
# 
# #BUILD MODEL:  hwy = B0 + B1*displ + B2*displ^2 + u
# MODEL6 <- lm(hwy ~ displ + displ2, df)
# summary(MODEL6)

#########################################################
#REPLOT THE DATA WITH THE NEW FITTED CURVE (BASE SYSTEM)#
#########################################################
# 
# x_grid <- seq(0,8,.01) #CREATES GRID OF X-AXIS VALUES
# 
# #GENERATE MODEL PREDICTIONS ON THE GRID
# predictions <- predict(MODEL6, list(displ=x_grid, displ2=x_grid^2))
# 
# plot(df$hwy ~ df$displ)
# lines(x_grid, predictions, col='blue', lwd=3)
# 
# #####################################################
# #REPLOT THE DATA WITH THE NEW FITTED CURVE (GGPLOT2)#
# #####################################################
# 
# #CREATE DATAFRAME OF X-Y PREDICTIONS
# new_df<-data.frame(predictions, x_grid)
# 
# #CREATE DATAFRAME OF X-Y DATA RENAMED AS SAME COLUMNS AS PREDICTIONS DF
# old_df<-data.frame(x_grid=mpg$displ, predictions=mpg$hwy)
# 
# #USING NESTED FUNCTION CALL
# ggplot(new_df, aes(x_grid, predictions)) +
#   geom_line(color='green', lwd=1) + 
#   geom_point(data=old_df, color='blue') + 
#   theme_fivethirtyeight()
# 
# #SAME THING BUT USING THE "PIPE-IN" OPERATOR %>%
# new_df %>% ggplot(aes(x_grid, predictions)) +
#   geom_line(color='red', lwd=1) + 
#   geom_point(data=old_df, color='orange') + 
#   theme_fivethirtyeight()

