##############################################################################################################
# 
# 
# Program to form a calibration curve from all the GC standards collected from the analysis of the 2021 and 2022
# 
# sampling seasons and analyzed using from Professor Lauren McPhillips Agilent 8890 Gas Chromatograph
# 
#    
#  Felipe Montes 2026/18/26
# 
# 
# 
# 
############################################################################################################### 


###############################################################################################################
#                            Install the packages that are needed                       
###############################################################################################################

# install.packages("openxlsx",  dependencies = T)

# install.packages("Rtools",  dependencies = T)

# install.packages("pdftools",  dependencies = T)

# install.packages("askpass",  dependencies = T)

# install.packages("cli",  dependencies = T)

# install.packages("utf8",  dependencies = T)

# install.packages("quantreg",  dependencies = T)

# install.packages("HMR",  dependencies = T)

# install.packages("Viridis",  dependencies = T)

# install.packages("MetBrewer",  dependencies = T)

# install.packages("paletteer", dependencies = T)

# install.packages("MASS", dependencies = T) 

###############################################################################################################
#                           load the libraries that are needed   
###############################################################################################################

library(openxlsx)

library(lattice)

library(quantreg)

library(paletteer)

library(MASS) 

library(MetBrewer)

###############################################################################################################
#                             Setting up working directory  Loading Packages and Setting up working directory                        
###############################################################################################################


#      set the working directory

# readClipboard() 

Working.Directory.File.Path <- file.path("C:\\Users\\frm10\\OneDrive - The Pennsylvania State University\\",

"Current_Projects\\CCC Based Experiments\\StrategicTillage_NitrogenLosses_OrganicCoverCrops\\DataAnalysis\\",

"RCode\\GCResultsAnalysis\\FluxDataAnalysisResults");

setwd(Working.Directory.File.Path)

###############################################################################################################
#               Read curated GC Standards data from 2021 and 20222                        
###############################################################################################################


C.GC.Standards.2021 <- read.csv(file = "Standards2021_2026_12_11_12_44_27.csv" , header = T);

str(C.GC.Standards.2021)

head(C.GC.Standards.2021, 20)

tail(C.GC.Standards.2021, 20)


C.GC.Standards.2022 <- read.csv(file = "Standards2022_2026_12_11_19_28_21.csv" , header = T);

str(C.GC.Standards.2022)

head(C.GC.Standards.2022, 20)

tail(C.GC.Standards.2022, 20)

names(C.GC.Standards.2021)

names(C.GC.Standards.2022)

######### C.GC.Standards.2022 have columns names that do not match C.GC.Standards.2021 #####

######### "X" and "Factor.Name" ########

names(C.GC.Standards.2022)

names(C.GC.Standards.2021)

which(names(C.GC.Standards.2022) %in%  names(C.GC.Standards.2021))

which(!names(C.GC.Standards.2021) %in%  names(C.GC.Standards.2022))  #  1 , 2

names(C.GC.Standards.2021)[ c( 1 , 2 )] # "X.1" "X" 

which(!names(C.GC.Standards.2022) %in%  names(C.GC.Standards.2021)) # 11 , 12

names(C.GC.Standards.2022)[ c( 11 , 12 )] # "AnalysisName" "Factor.Name"


###### Add a factor name that identifies the year of sampling ########

C.GC.Standards.2021$YEAR <- 2021 ;

C.GC.Standards.2022$YEAR <- 2022 ;


###############################################################################################################
#                           
#        Merge the two standards data set to get a universal calibration line
#
###############################################################################################################

str(C.GC.Standards.2021)

str(C.GC.Standards.2022)


C.GC.Standards.All <- rbind(C.GC.Standards.2021[ , -c( 1 )], C.GC.Standards.2022[ , -c( 11 , 12)] ) ;

str(C.GC.Standards.All)

C.GC.Standards.All$YEAR <- as.factor(C.GC.Standards.All$YEAR) ;

######## Column P. ID has IDs from 2021 and 2022 and they repeat #######

duplicated(C.GC.Standards.All$P.ID)

C.GC.Standards.All$New.ID <- row.names(C.GC.Standards.All) ;



###### Plot Standards  #####

xyplot(CO2 ~ CO2.ppm,
       
       data = C.GC.Standards.All, 
       
       main = "CO2",
       
       groups = YEAR,
       
       pch = c(16, 1),
       
       cex = c(1, 1.5),
       
       col = c("red" , "blue"),
       
       key = list(
         
         space = "top",
         
         columns = 2,
         
         text = list(c("2021" , "2022")),
         
         points = list(pch = c(16, 1),
                       
                       col = c("red" , "blue")
                       
         )
       ))


xyplot(N2O ~ N2O.ppm,
       
       data = C.GC.Standards.All, 
       
       main = "N2O",
       
       groups = YEAR,
       
       pch = c(16, 1),
       
       cex = c(1, 1.5),
       
       col = c("red" , "blue"),
       
       key = list(
         
         space = "top",
         
         columns = 2,
         
         text = list(c("2021" , "2022")),
         
         points = list(pch = c(16, 1),
                       
                       col = c("red" , "blue")
                       
         )
       ))


xyplot(CH4 ~ CH4.ppm,
       
       data = C.GC.Standards.All, 
       
       main = "CH4",
       
       groups = YEAR,
       
       pch = c(16, 1),
       
       cex = c(1, 1.5),
       
       col = c("red" , "blue"),
       
       key = list(
         
         space = "top",
         
         columns = 2,
         
         text = list(c("2021" , "2022")),
         
         points = list(pch = c(16, 1),
                       
                       col = c("red" , "blue")
                       
         )
       ))


######   There are points in 2021 that are well below other points, in all three analytes , CO2, N2O, CH4 #####


##### Do quantile regression to differentiate the points that are out of range  ######


####################################### CO2 #############################################

Quantile.Reg.CO2 <- rq( CO2 ~ CO2.ppm, data = C.GC.Standards.All, tau = c(0.05 , 0.25, 0.50 , 0.75 , 0.95)) ;

summary(Quantile.Reg.CO2)

plot(NULL, xlim = range(C.GC.Standards.All$CO2.ppm , na.rm = T),
     
     ylim = range(C.GC.Standards.All$CO2, na.rm = T),
     
     main = "CO2", xlab = "CO2" , ylab = "CO2.ppm" ) ;


# plot(NULL, xlim = c(4900, 5100),
#      
#      ylim = c(1500, 3000),
#      
#      main = "CO2", xlab = "CO2" , ylab = "CO2.ppm" ) ;
# 

####### calculations to plot quantile bands  #######

range(C.GC.Standards.All$CO2.ppm)
min(C.GC.Standards.All$CO2.ppm)


##### 95% confidence quartile polygon envelope   #########

polygon.x <- c(min(C.GC.Standards.All$CO2.ppm) , max(C.GC.Standards.All$CO2.ppm) ,max(C.GC.Standards.All$CO2.ppm) , min(C.GC.Standards.All$CO2.ppm)) ;

polygon.y <- c(y = Quantile.Reg.CO2$coefficients[,"tau= 0.95"][1],  Quantile.Reg.CO2$coefficients[,"tau= 0.95"][1] +
                 
                 (Quantile.Reg.CO2$coefficients[,"tau= 0.95"][2] * max(C.GC.Standards.All$CO2.ppm)),
               
               Quantile.Reg.CO2$coefficients[,"tau= 0.05"][1] + (Quantile.Reg.CO2$coefficients[,"tau= 0.05"][2] * max(C.GC.Standards.All$CO2.ppm)),
               
               Quantile.Reg.CO2$coefficients[,"tau= 0.05"][1] ) ;

points(polygon.x,polygon.y, pch = 16 , col = "magenta")

polygon(x = polygon.x ,  y = polygon.y, col = adjustcolor( col = "gray", alpha.f = 0.1), border = NA)


####### All points in gray  #######

points(CO2 ~ CO2.ppm , data = C.GC.Standards.All,
       
       pch = 16 , 
       
       main="CO2", 
       
       col = "gray")

Quantile.Reg.CO2$coefficients[,"tau= 0.05"][1]

abline(a = Quantile.Reg.CO2$coefficients[,"tau= 0.05"][1] , b = Quantile.Reg.CO2$coefficients[,"tau= 0.05"][2],
       
       col = "red1")

abline(a = Quantile.Reg.CO2$coefficients[,"tau= 0.95"][1] , b = Quantile.Reg.CO2$coefficients[,"tau= 0.95"][2],
       
       col = "red1")

abline(a = Quantile.Reg.CO2$coefficients[,"tau= 0.25"][1] , b = Quantile.Reg.CO2$coefficients[,"tau= 0.25"][2],
       
       col = "red4")

abline(a = Quantile.Reg.CO2$coefficients[,"tau= 0.75"][1] , b = Quantile.Reg.CO2$coefficients[,"tau= 0.75"][2],
       
       col = "red4")

abline(a = Quantile.Reg.CO2$coefficients[,"tau= 0.50"][1] , b = Quantile.Reg.CO2$coefficients[,"tau= 0.50"][2],
       
       col = "blue")
text(x = C.GC.Standards.All$CO2.ppm , y = C.GC.Standards.All$CO2, labels = C.GC.Standards.All$New.ID)


############ Points out of range in CO2 and N2O #####################

Out.Range.Points.CO2 <- as.character(c( 75 , 81 , 93 , 87 , 64 , 156 , 76 , 82 , 88 ,  162 , 168 , 94 )) ;


##### ad out of range points to the plot  ############


points(CO2 ~ CO2.ppm , data = C.GC.Standards.All[C.GC.Standards.All$New.ID %in% Out.Range.Points.CO2, ] ,
       
       pch = 16 , 
       
       main="CO2", 
       
       col = "red")




####################################### N2O #############################################

Quantile.Reg.N2O <- rq( N2O ~ N2O.ppm, data = C.GC.Standards.All, tau = c(0.05 , 0.25, 0.50 , 0.75 , 0.95)) ;

summary(Quantile.Reg.N2O)

range(C.GC.Standards.All$N2O.ppm)

range(C.GC.Standards.All$N2O)

which(is.na(C.GC.Standards.All$N2O))

names(C.GC.Standards.All)

C.GC.Standards.All[which(is.na(C.GC.Standards.All$N2O)) ,]

C.GC.Standards.All[which(is.na(C.GC.Standards.All$N2O)) , c("Sample.Name" , "CH4" , "CO2" , "N2O" ,  "Sampling.Date" , 
                                                            
                                                            "CH4.ppm" , "CO2.ppm" , "N2O.ppm" , "P.ID" , "YEAR")]

# There are three samples without N2O data 
# 
# 
# Sample.Name   CH4     CO2 N2O Sampling.Date CH4.ppm CO2.ppm N2O.ppm P.ID YEAR
# 317           0 1.914 188.711  NA    2022-06-23     0.0       0     0.0  138 2022
# 430         L50 1.879 278.501  NA    2022-07-19     2.5     250     0.5  268 2022
# 463           0 1.225 387.675  NA    2022-08-19     0.0       0     0.0  303 2022






plot(NULL, xlim = range(C.GC.Standards.All$N2O.ppm , na.rm = T),
     
     ylim = range(C.GC.Standards.All$N2O, na.rm = T),
     
     main = "N2O", xlab = "N2O" , ylab = "N2O.ppm" ) ;

####### calculations to plot quantile bands  #######

range(C.GC.Standards.All$N2O.ppm)
min(C.GC.Standards.All$N2O.ppm)


##### 95% confidence quartile polygon envelope   #########

polygon.x <- c(min(C.GC.Standards.All$N2O.ppm) , max(C.GC.Standards.All$N2O.ppm) ,max(C.GC.Standards.All$N2O.ppm) , min(C.GC.Standards.All$N2O.ppm)) ;

polygon.y <- c(y = Quantile.Reg.N2O$coefficients[,"tau= 0.95"][1],  Quantile.Reg.N2O$coefficients[,"tau= 0.95"][1] +
                 
                 (Quantile.Reg.N2O$coefficients[,"tau= 0.95"][2] * max(C.GC.Standards.All$N2O.ppm)),
               
               Quantile.Reg.N2O$coefficients[,"tau= 0.05"][1] + (Quantile.Reg.N2O$coefficients[,"tau= 0.05"][2] * max(C.GC.Standards.All$N2O.ppm)),
               
               Quantile.Reg.N2O$coefficients[,"tau= 0.05"][1] ) ;

points(polygon.x,polygon.y, pch = 16 , col = "magenta")

polygon(x = polygon.x ,  y = polygon.y, col = adjustcolor( col = "gray", alpha.f = 0.1), border = NA)


####### All points in gray  #######

points(N2O ~ N2O.ppm , data = C.GC.Standards.All,
       
       pch = 16 , 
       
       main="N2O", 
       
       col = "gray")

Quantile.Reg.N2O$coefficients[,"tau= 0.05"][1]

abline(a = Quantile.Reg.N2O$coefficients[,"tau= 0.05"][1] , b = Quantile.Reg.N2O$coefficients[,"tau= 0.05"][2],
       
       col = "red1")

abline(a = Quantile.Reg.N2O$coefficients[,"tau= 0.95"][1] , b = Quantile.Reg.N2O$coefficients[,"tau= 0.95"][2],
       
       col = "red1")

abline(a = Quantile.Reg.N2O$coefficients[,"tau= 0.25"][1] , b = Quantile.Reg.N2O$coefficients[,"tau= 0.25"][2],
       
       col = "red4")

abline(a = Quantile.Reg.N2O$coefficients[,"tau= 0.75"][1] , b = Quantile.Reg.N2O$coefficients[,"tau= 0.75"][2],
       
       col = "red4")

abline(a = Quantile.Reg.N2O$coefficients[,"tau= 0.50"][1] , b = Quantile.Reg.N2O$coefficients[,"tau= 0.50"][2],
       
       col = "blue")
text(x = C.GC.Standards.All$N2O.ppm , y = C.GC.Standards.All$N2O, labels = row.names(C.GC.Standards.All) )


########## Add points out of range from CO2 #################

points(N2O ~ N2O.ppm , data = C.GC.Standards.All[C.GC.Standards.All$New.ID %in% Out.Range.Points.CO2, ],
       
       pch = 16 , 
       
       main = "N2O", 
       
       col = "red")



############  The points out of range in CO2 are the same in N2O #####################

############  Remove out of range points #############

str(C.GC.Standards.All)

C.GC.Standards.All.1 <- C.GC.Standards.All[!C.GC.Standards.All$New.ID %in% Out.Range.Points.CO2, ] ;

str(C.GC.Standards.All.1)

C.GC.Standards.All <- C.GC.Standards.All.1 ;

str(C.GC.Standards.All)

rm(C.GC.Standards.All.1)

###############################################################################################################
#                           
#        Do a regression with Ordinary least squares OLS 
#
###############################################################################################################



##############################################  CO2  ########################################################

OLS.regression.CO2 <- lm(CO2 ~ CO2.ppm, 
                     
                     data = C.GC.Standards.All) ;

summary(OLS.regression.CO2)

#plot(OLS.regression.CO2)

str(OLS.regression.CO2)

plot(OLS.regression.CO2$fitted.values, OLS.regression.CO2$residuals)

plot(C.GC.Standards.All$CO2.ppm , OLS.regression.CO2$residuals ) 

anyNA(C.GC.Standards.All$CO2.ppm)

which(is.na(C.GC.Standards.All$CO2.ppm))

C.GC.Standards.All[which(is.na(C.GC.Standards.All$CO2.ppm)) ,]

##### There is something wrong with the plot above C.GC.Standards.All$CO2.ppm is longer than

##### OLS.regression.CO2$residuals ???





dim(C.GC.Standards.All) 

length(OLS.regression.CO2$residuals)



##### it seems that the residuals grow as the level of CO2 increases. Heteroscedasticity.  Try log transformation

C.GC.Standards.All$log.CO2 <- log(C.GC.Standards.All$CO2) ; 

C.GC.Standards.All$log.CO2.ppm <- log(C.GC.Standards.All$CO2.ppm) ; 


#### CO2 ~ log.CO2.ppm  ####


xyplot(log.CO2 ~ CO2.ppm,
       
       data = C.GC.Standards.All, 
       
       main = "CO2",
       
       groups = YEAR,
       
       pch = c(16, 1),
       
       cex = c(1, 1.5),
       
       col = c("red" , "blue"),
       
       key = list(
         
         space = "top",
         
         columns = 2,
         
         text = list(c("2021" , "2022")),
         
         points = list(pch = c(16, 1),
                       
                       col = c("red" , "blue")
                       
         )
       ))

OLS.regression.Log <- lm(log.CO2 ~ CO2.ppm , 
                     
                     data = C.GC.Standards.All) ;

summary(OLS.regression.Log)

#plot(OLS.regression.Log)



#### Not Good fit, residuals are all over the place ###

##### the residuals still grow as the level of CO2 increases. Heteroscedasticity.  Try log log transformation

str(C.GC.Standards.All)

# OLS.regression.Log.log <- lm(log.CO2 ~ log.CO2.ppm , 
#                              
#                              data = C.GC.Standards.All) ;

# Error in lm.fit(x, y, offset = offset, singular.ok = singular.ok, ...) : 
#   NA/NaN/Inf in 'x'

# There are zeros in the standards , CO2.ppm therefore log transform does not work for the CO2.ppm 

# and option is to try log(CO2.ppm +1) to bypass the zeroes. 

#Another option is the inverse hyperbolic sine function IHS asinh(), but it has also disadvantages, 
# especially in the back transformation


C.GC.Standards.All$CO2.ppm.plus.1 <- C.GC.Standards.All$CO2.ppm +1 ;

C.GC.Standards.All$log.CO2.ppm.plus.1 <- log(C.GC.Standards.All$CO2.ppm.plus.1) ;

OLS.regression.Log.plus.1 <- lm(log.CO2 ~ log.CO2.ppm.plus.1 , 
                         
                         data = C.GC.Standards.All) ;


summary(OLS.regression.Log.plus.1)

# plot(OLS.regression.Log.plus.1)

##### Not very good fit either, the the residuals are all over the place and the fit is worst.



# ###############################################################################################################
# 
# 
#    Using the Box-Cox transformation analysis to find the data transformation that best reduces Heteroscedasticity 
#  
#     Draper and Smith, 1998. Applied regression Analysis, Page 280. Using the R package MASS from the Book
#
#     Venables and Ripley, "Modern Applied Statistics with S" (4th edition, 2002), page 170
#
#    https://cran.r-project.org/web/packages/MASS/index.html  
#
#    https://cran.r-project.org/web/packages/MASS/refman/MASS.html
#
#    https://cran.r-project.org/web/packages/MASS/MASS.pdf
# 
# 
# ################################################################################################################


anyNA(C.GC.Standards.All$CO2)

anyNA(C.GC.Standards.All$CO2.ppm)





#### ratio of the largest to smallest response data  ####

max(C.GC.Standards.All$CO2)/min(C.GC.Standards.All$CO2)



### Transformation is granted and recommended!!!! #####

boxcox(OLS.regression.CO2)

boxcox(CO2 ~ CO2.ppm , data = C.GC.Standards.All , lambda = seq(from = -2, to = 2 , by = 0.25),
       
       plotit = T )

boxcox(OLS.regression.CO2 , data = C.GC.Standards.All , lambda = seq(from = -2, to = 2 , by = 0.25),
       
       plotit = T )


boxcox(OLS.regression.CO2 , data = C.GC.Standards.All , lambda = seq(from = 0, to = 1 , by = 0.01),
       
       plotit = T )

boxcox(OLS.regression.CO2 , data = C.GC.Standards.All , lambda = seq(from = 0.3, to = 0.6 , by = 0.01),
       
       plotit = T )


OLS.regression.CO2.BoxCox <- boxcox(OLS.regression.CO2 , lambda = seq(from = 0.3, to = 0.6 , by = 0.01),
       
       plotit = T) ;

str(OLS.regression.CO2.BoxCox)

max(OLS.regression.CO2.BoxCox$y)

which(OLS.regression.CO2.BoxCox$y == max(OLS.regression.CO2.BoxCox$y))

OLS.regression.CO2.BoxCox$x[59]

##### The best lambda is OLS.regression.CO2.BoxCox$x[59] = 0.4757576 , which is very close to 0.5  ######

##### Considering the transformation Yt = Log(Y+alpha])  the function logtrans of the pakage MASS helps determine the 
##### optimal alpha. Venables and Ripley, "Modern Applied Statistics with S" (4th edition, 2002), page 170

logtrans(OLS.regression.CO2)

logtrans(OLS.regression.CO2, alpha = seq(from = 0, to = 10, by = 1 ) )

logtrans(OLS.regression.CO2, alpha = seq(from = 0, to = 100, by = 10) )

logtrans(OLS.regression.CO2, alpha = seq(from = 0, to = 1000, by = 100) )

##### The likelihood function explodes as alpha increases... best not to use that transformation ######

#### The optimal transformation according to the Box-Cox transformation analysis is sqrt(y) = a + X1...

C.GC.Standards.All$sqrt_CO2 <- sqrt(C.GC.Standards.All$CO2) ;

str(C.GC.Standards.All)


OLS.regression.sqrt_CO2 <- lm(sqrt_CO2 ~ CO2.ppm, 
                              
                              data = C.GC.Standards.All) ;

summary(OLS.regression.sqrt_CO2)  
  
# plot(OLS.regression.sqrt_CO2) 

str(OLS.regression.sqrt_CO2)

#### The best model for calibration of the CO2 GC data is 

summary(OLS.regression.sqrt_CO2) 

# Call:
#   lm(formula = sqrt_CO2 ~ CO2.ppm, data = C.GC.Standards.All)
# 
# Residuals:
#   Min      1Q  Median      3Q     Max 
# -39.204  -5.497   0.577   5.345  36.231 
# 
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)    
# (Intercept) 3.556e+01  5.495e-01   64.72   <2e-16 ***
#   CO2.ppm     2.012e-02  2.395e-04   84.02   <2e-16 ***
#   ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 10.93 on 645 degrees of freedom
# Multiple R-squared:  0.9163,	Adjusted R-squared:  0.9162 
# F-statistic:  7060 on 1 and 645 DF,  p-value: < 2.2e-16
# 

# sqrt_CO2 = 3.556e+01 + 2.012e-02 * CO2.ppm
# 
# sqrt_CO2 = 35.56 + 0.0201 * CO2.ppm 
# 
# The calibration curve is then 
# 
# (sqrt_CO2 - 35.56) / 0.0201 = CO2.ppm 
#
#  CO2.ppm = (sqrt_CO2 - 35.56) / 0.0201 



plot(CO2 ~ CO2.ppm,
         
         data = C.GC.Standards.All, 
         
         main = "CO2",
         
         pch = 16,
         
         cex = 1,
         
         col = "red")

points(predict(OLS.regression.CO2)  ~  C.GC.Standards.All$CO2.ppm  , pch = 17 , cex = 1.5 , col = "green")

points((predict(OLS.regression.sqrt_CO2))^2  ~  C.GC.Standards.All$CO2.ppm  , pch = 16 , cex = 1.5 , col = "blue")

points(exp(predict(OLS.regression.Log)) ~ C.GC.Standards.All$CO2.ppm  , pch = 17 , cex = 1.5 , col = "cyan")

       
legend("topleft", legend = c("CO2.ppm", "OLS-CO2", "OLS-Sqrt(CO2)"), col = c("red" , "blue", "green"), pch = c(16, 17,16))


###############################################################################################################
#                           
#        Use quantile regression for the standards
#
###############################################################################################################


############## quantile regression  CO2 ###########

Quantile.Reg.CO2 <- rq( CO2 ~ CO2.ppm, data = C.GC.Standards.All, tau = seq(from = 0.1, to = 0.9 , by = 0.1) ) ;

str(Quantile.Reg.CO2 )

plot(Quantile.Reg.CO2)

summary(Quantile.Reg.CO2)

str(dimnames(coefficients(Quantile.Reg.CO2)))

coefficients(Quantile.Reg.CO2)


xyplot(CO2 ~ CO2.ppm ,
       
       data = C.GC.Standards.All, 
       
       main = "CO2",
       
       groups = YEAR,
       
       pch = c(16, 1),
       
       cex = c(1, 1.5),
       
       col = c("red" , "blue"),
       
       key = list(
         
         space = "top",
         
         columns = 2,
         
         text = list(c("2021" , "2022")),
         
         points = list(pch = c(16, 1),
                       
                       col = c("red" , "blue"))),
       
       panel = function(x,y,...) {
         
         panel.xyplot(x,y, ...)
         
         panel.xyplot(C.GC.Standards.All$CO2.ppm , C.GC.Standards.All$CO2, col = "black", lwd =2)
         
         panel.abline(a = coefficients(Quantile.Reg.CO2)[1,1] , b = coefficients(Quantile.Reg.CO2)[2,1],
                      
                      col = "gray" , lwd = 1.5)
         
         panel.abline(a = coefficients(Quantile.Reg.CO2)[1,2] , b = coefficients(Quantile.Reg.CO2)[2,2],
                      
                      col = "gray" , lwd = 1.5)
        
         panel.abline(a = coefficients(Quantile.Reg.CO2)[1,3] , b = coefficients(Quantile.Reg.CO2)[2,3],
                      
                      col = "gray" , lwd = 1.5)
         
         panel.abline(a = coefficients(Quantile.Reg.CO2)[1,4] , b = coefficients(Quantile.Reg.CO2)[2,4],
                      
                      col = "gray" , lwd = 1.5)
         
         panel.abline(a = coefficients(Quantile.Reg.CO2)[1,5] , b = coefficients(Quantile.Reg.CO2)[2,5],
                      
                      col = "gray" , lwd = 1.5)
         
         panel.abline(a = coefficients(Quantile.Reg.CO2)[1,6] , b = coefficients(Quantile.Reg.CO2)[2,6],
                      
                      col = "gray" , lwd = 1.5)
         
         panel.abline(a = coefficients(Quantile.Reg.CO2)[1,7] , b = coefficients(Quantile.Reg.CO2)[2,7],
                      
                      col = "gray" , lwd = 1.5)
         
         panel.abline(a = coefficients(Quantile.Reg.CO2)[1,8] , b = coefficients(Quantile.Reg.CO2)[2,8],
                      
                      col = "gray" , lwd = 1.5)
         
         panel.abline(a = coefficients(Quantile.Reg.CO2)[1,9] , b = coefficients(Quantile.Reg.CO2)[2,9],
                      
                      col = "gray" , lwd = 1.5)
         
         panel.text(x = 1000,  y = 10000, 
                    
                    labels = paste0("OLS: ",round(OLS.regression.CO2$coefficients[1],3), "+" ,
                                   
                                   round(OLS.regression.CO2$coefficients[2],3), "CO2"),
                    
                    col = "black" ,
                    
                    cex = 2)
         
         panel.text(x = 1000,  y = 20000, 
                    
                    labels = paste0("QUANT: " ,round(Quantile.Reg.CO2$coefficients[1,5],3), "+" ,
                                   
                                   round(Quantile.Reg.CO2$coefficients[2,5],3), "CO2"),
                    
                    col = "black" ,
                    
                    cex = 2)
         
       }
       
)




Quantile.Reg.CO2.05 <- rq( CO2 ~ CO2.ppm, data = C.GC.Standards.All, tau = 0.5 )

summary(Quantile.Reg.CO2.05)



plot(CO2 ~ CO2.ppm,
     
     data = C.GC.Standards.All, 
     
     main = "CO2",
     
     pch = 16,
     
     cex = 1,
     
     col = "red")

points(predict(OLS.regression.CO2)  ~  C.GC.Standards.All$CO2.ppm  , pch = 17 , cex = 1.5 , col = "green")

abline(a = OLS.regression.CO2$coefficients[1], b = OLS.regression.CO2$coefficients[2], col = "green")

points((predict(OLS.regression.sqrt_CO2))^2  ~  C.GC.Standards.All$CO2.ppm  , pch = 16 , cex = 1.5 , col = "blue")


points(exp(predict(OLS.regression.Log)) ~ C.GC.Standards.All$CO2.ppm  , pch = 17 , cex = 1.5 , col = "cyan")

points(predict(Quantile.Reg.CO2.05) ~ C.GC.Standards.All$CO2.ppm  , pch = 18 , cex = 1.5 , col = "magenta") 

abline(a = Quantile.Reg.CO2.05$coefficients[1], b = Quantile.Reg.CO2.05$coefficients[2], col = "magenta")


legend("topleft", legend = c("CO2.ppm", "OLS-CO2", "OLS-Sqrt(CO2)", "Quant 50"), 
       
       col = c("red" , "blue", "green", "magenta" ), pch = c(16, 17, 16 , 18))



###############################################################################################################
#                           
#       The best regression analysis for the GC calibration is the Quantile regression at 0.5
#     
#       But the errors grow with the values of the standards. Heteroscedasticity.
#
#       It is very similar to the regular OLS regression, but is less affected  by extreme values.
#
#       Quantile regression is a more robust and conservative option
#
###############################################################################################################



# ###############################################################################################################
# 
#                      Best calibration equation for CO2
# 
# ###############################################################################################################
# 
# 
# Call: rq(formula = CO2 ~ CO2.ppm, tau = 0.5, data = C.GC.Standards.All)
# 
# tau: [1] 0.5
# 
# Coefficients:
#   coefficients lower bd  upper bd 
# (Intercept) 780.52553    728.42348 820.06204
# CO2.ppm       3.39109      3.26413   3.49989# 
# 
# ###############################################################################################################


#####  Collect regression coefficients to write them out and record them separate from this code

summary(Quantile.Reg.CO2.05)

str(summary(Quantile.Reg.CO2.05))

Calibration.coeff.CO2 <- data.frame(coef(summary(Quantile.Reg.CO2.05))) ;

rownames(Calibration.coeff.CO2)[1:2] <- c("CO2.Intercept", "CO2.Slope")


##############################################  N2O  ########################################################


anyNA(C.GC.Standards.All$N2O)

anyNA(C.GC.Standards.All$N2O.ppm)


##### There are NA records in N2O data   ####

which(is.na(C.GC.Standards.All$N2O))

C.GC.Standards.All[which(is.na(C.GC.Standards.All$N2O)),]

##### All records with NA are from 2022   #####

##### Do the calibration without NA  records ###


C.GC.Standards.no.NA.N2O <- C.GC.Standards.All[which(!is.na(C.GC.Standards.All$N2O)),]  ;

which(is.na(C.GC.Standards.no.NA.N2O$N2O))


OLS.regression.N2O <- lm(N2O ~ N2O.ppm, 
                         
                         data = C.GC.Standards.no.NA.N2O) ;

summary(OLS.regression.N2O)

# plot(OLS.regression.N2O)


plot(OLS.regression.N2O$fitted.values, OLS.regression.N2O$residuals)

plot(C.GC.Standards.no.NA.N2O$N2O.ppm , OLS.regression.N2O$residuals ) 


##### Residuals grow as the level of CO2 increases. Heteroscedasticity . Do Box-Cox method like CO2 


# ###############################################################################################################
# 
# 
#    Using the Box-Cox transformation analysis to find the data transformation that best reduces Heteroscedasticity 
#  
#     Draper and Smith, 1998. Applied regression Analysis, Page 280. Using the R package MASS from the Book
#
#     Venables and Ripley, "Modern Applied Statistics with S" (4th edition, 2002), page 170
#
#    https://cran.r-project.org/web/packages/MASS/index.html  
#
#    https://cran.r-project.org/web/packages/MASS/refman/MASS.html
#
#    https://cran.r-project.org/web/packages/MASS/MASS.pdf
# 
# 
# ################################################################################################################



 
#### ratio of the largest to smallest response data  ####

max(C.GC.Standards.no.NA.N2O$N2O)/min(C.GC.Standards.no.NA.N2O$N2O)
  
  
boxcox(OLS.regression.N2O)

boxcox(N2O ~ N2O.ppm , data = C.GC.Standards.no.NA.N2O , lambda = seq(from = 0, to = 1 , by = 0.01),
       
       plotit = T )
 

OLS.regression.N2O.BoxCox <-boxcox(N2O ~ N2O.ppm , data = C.GC.Standards.no.NA.N2O , lambda = seq(from = 0.2, to = 0.4 , by = 0.01),
       
       plotit = T )

str(OLS.regression.N2O.BoxCox)

max(OLS.regression.N2O.BoxCox$y)

which(OLS.regression.N2O.BoxCox$y == max(OLS.regression.N2O.BoxCox$y))

OLS.regression.N2O.BoxCox$x[53]

##### The best lambda is OLS.regression.N2O.BoxCox$x[53] = 0.3050505 , which is very close to 0.3  ######

#### The optimal transformation according to the Box-Cox transformation analysis is y^0.3 = a + X1...

C.GC.Standards.no.NA.N2O$N2O.pwr.0_3 <- (C.GC.Standards.no.NA.N2O$N2O)^0.3 ;

str(C.GC.Standards.no.NA.N2O)


OLS.regression.N2O.pwr.0_3 <- lm(C.GC.Standards.no.NA.N2O$N2O.pwr.0_3 ~ N2O.ppm, 
                              
                              data = C.GC.Standards.no.NA.N2O) ;

summary(OLS.regression.N2O.pwr.0_3)  

# plot(OLS.regression.N2O.pwr.0_3) 



#### The best model for N2O GC data is 

summary(OLS.regression.N2O.pwr.0_3)

# Call:
#   lm(formula = C.GC.Standards.no.NA$N2O.pwr.0_3 ~ N2O.ppm, data = C.GC.Standards.no.NA)
# 
# Residuals:
#   Min      1Q  Median      3Q     Max 
# -5.0528 -1.3603 -0.1184  0.9312  6.4156 
# 
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)    
# (Intercept) 6.203021   0.095474   64.97   <2e-16 ***
#   N2O.ppm     0.351243   0.004174   84.15   <2e-16 ***
#   ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 1.991 on 641 degrees of freedom
# Multiple R-squared:  0.917,	Adjusted R-squared:  0.9169 
# F-statistic:  7082 on 1 and 641 DF,  p-value: < 2.2e-16



plot(N2O ~ N2O.ppm,
     
     data = C.GC.Standards.no.NA.N2O, 
     
     main = "N2O",
     
     pch = 16,
     
     cex = 1,
     
     col = "red")

points(predict(OLS.regression.N2O) ~ C.GC.Standards.no.NA.N2O$N2O.ppm, pch = 16, cex = 1.5 , col = "blue")

abline( a = OLS.regression.N2O$coefficients[1] , b = OLS.regression.N2O$coefficients[2] , col = "blue")

points((predict(OLS.regression.N2O.pwr.0_3))^(10/3) ~ C.GC.Standards.no.NA.N2O$N2O.ppm, pch = 16, cex = 1.5 , col = "green")

legend("topleft", legend = c("N2O.ppm", "OLS" , "OLS 0.3 power"), col = c("red" , "blue" , "green"), pch = c(16, 16 , 16))



################## TESTING SQUARE ROOT FOR N2O #####################

C.GC.Standards.no.NA.N2O$N2O.sqrt <- sqrt(C.GC.Standards.no.NA.N2O$N2O) ;


OLS.regression.sqrt_N2O <- lm(C.GC.Standards.no.NA.N2O$N2O.sqrt ~ N2O.ppm, 
                                 
                                 data = C.GC.Standards.no.NA.N2O) ;

summary(OLS.regression.sqrt_N2O)

# plot(OLS.regression.sqrt_N2O)

plot(OLS.regression.sqrt_N2O$fitted.values, OLS.regression.sqrt_N2O$residuals)

plot(C.GC.Standards.no.NA.N2O$N2O.ppm , OLS.regression.sqrt_N2O$residuals ) 

plot(C.GC.Standards.no.NA.N2O$N2O.ppm , OLS.regression.sqrt_N2O$residuals ) 


plot(C.GC.Standards.no.NA.N2O$N2O.ppm , OLS.regression.sqrt_N2O$fitted.values ) 


plot(N2O ~ N2O.ppm,
     
     data = C.GC.Standards.no.NA.N2O, 
     
     main = "N2O",
     
     pch = 16,
     
     cex = 1,
     
     col = "red")

points(predict(OLS.regression.N2O) ~ C.GC.Standards.no.NA.N2O$N2O.ppm, pch = 16, cex = 1.5 , col = "blue")

points(predict(OLS.regression.sqrt_N2O)^2 ~ C.GC.Standards.no.NA.N2O$N2O.ppm, pch = 16, cex = 1.5 , col = "green")


legend("topleft", legend = c("N2O.ppm", "OLS" , "SQRT OLS"), col = c("red" , "blue" , "green"), pch = c(16, 16 , 16))



############## quantile regression  N2O ###########

Quantile.Reg.N2O <- rq( N2O ~ N2O.ppm, data = C.GC.Standards.no.NA.N2O, tau = seq(from = 0.1, to = 0.9 , by = 0.1) ) ;

str(Quantile.Reg.N2O )

plot(Quantile.Reg.N2O)

summary(Quantile.Reg.N2O)

coefficients(Quantile.Reg.N2O)


xyplot(N2O ~ N2O.ppm ,
       
       data = C.GC.Standards.no.NA.N2O, 
       
       main = "N2O",
       
       groups = YEAR,
       
       pch = c(16, 1),
       
       cex = c(1, 1.5),
       
       col = c("red" , "blue"),
       
       key = list(
         
         space = "top",
         
         columns = 2,
         
         text = list(c("2021" , "2022")),
         
         points = list(pch = c(16, 1),
                       
                       col = c("red" , "blue"))),
       
       panel = function(x,y,...) {
         
         panel.xyplot(x,y, ...)
         
         panel.xyplot(C.GC.Standards.no.NA.N2O$N2O.ppm ,C.GC.Standards.no.NA.N2O$N2O, col = "black", lwd =2)
         
         panel.abline(a = coefficients(Quantile.Reg.N2O)[1,1] , b = coefficients(Quantile.Reg.N2O)[2,1],
                      
                      col = "gray" , lwd = 1.5)
         
         panel.abline(a = coefficients(Quantile.Reg.N2O)[1,2] , b = coefficients(Quantile.Reg.N2O)[2,2],
                      
                      col = "gray" , lwd = 1.5)
         
         panel.abline(a = coefficients(Quantile.Reg.N2O)[1,3] , b = coefficients(Quantile.Reg.N2O)[2,3],
                      
                      col = "gray" , lwd = 1.5)
         
         panel.abline(a = coefficients(Quantile.Reg.N2O)[1,4] , b = coefficients(Quantile.Reg.N2O)[2,4],
                      
                      col = "gray" , lwd = 1.5)
         
         panel.abline(a = coefficients(Quantile.Reg.N2O)[1,5] , b = coefficients(Quantile.Reg.N2O)[2,5],
                      
                      col = "gray" , lwd = 1.5)
         
         panel.abline(a = coefficients(Quantile.Reg.N2O)[1,6] , b = coefficients(Quantile.Reg.N2O)[2,6],
                      
                      col = "gray" , lwd = 1.5)
         
         panel.abline(a = coefficients(Quantile.Reg.N2O)[1,7] , b = coefficients(Quantile.Reg.N2O)[2,7],
                      
                      col = "gray" , lwd = 1.5)
         
         panel.abline(a = coefficients(Quantile.Reg.N2O)[1,8] , b = coefficients(Quantile.Reg.N2O)[2,8],
                      
                      col = "gray" , lwd = 1.5)
         
         panel.abline(a = coefficients(Quantile.Reg.N2O)[1,9] , b = coefficients(Quantile.Reg.N2O)[2,9],
                      
                      col = "gray" , lwd = 1.5)
         
         panel.text(x = 10,  y = 20000, 
                    
                    labels = paste0("OLS: ",round(OLS.regression.N2O$coefficients[1],3), "+" ,
                                    
                                    round(OLS.regression.N2O$coefficients[2],3), "N2O"),
                    
                    col = "black" ,
                    
                    cex = 2)
         
         panel.text(x = 10,  y = 30000, 
                    
                    labels = paste0("QUANT: " ,round(Quantile.Reg.N2O$coefficients[1,5],3), "+" ,
                                    
                                    round(Quantile.Reg.N2O$coefficients[2,5],3), "N2O"),
                    
                    col = "black" ,
                    
                    cex = 2)
         
       }
       
)




Quantile.Reg.N2O.05 <- rq( N2O ~ N2O.ppm, data = C.GC.Standards.no.NA.N2O, tau = 0.5 )

summary(Quantile.Reg.N2O.05)



plot(N2O ~ N2O.ppm,
     
     data = C.GC.Standards.no.NA.N2O, 
     
     main = "N2O",
     
     pch = 16,
     
     cex = 1,
     
     col = "red")

points(predict(OLS.regression.N2O)  ~  C.GC.Standards.no.NA.N2O$N2O.ppm  , pch = 17 , cex = 1.5 , col = "green")

abline(a = OLS.regression.N2O$coefficients[1], b = OLS.regression.N2O$coefficients[2], col = "green")

points(predict(OLS.regression.sqrt_N2O)^2 ~ C.GC.Standards.no.NA.N2O$N2O.ppm, pch = 16 , cex = 1.5 , col = "blue")

points(predict(Quantile.Reg.N2O.05) ~ C.GC.Standards.no.NA.N2O$N2O.ppm  , pch = 18 , cex = 1.5 , col = "magenta") 

abline(a = Quantile.Reg.N2O.05$coefficients[1], b = Quantile.Reg.N2O.05$coefficients[2], col = "magenta")


legend("topleft", legend = c("N2O.ppm", "OLS-N2O", "OLS-Sqrt(N2O)", "Quant 50"), 
       
       col = c("red" , "blue", "green", "magenta" ), pch = c(16, 17, 16 , 18))



###############################################################################################################
#                           
#       The best regression analysis for the GC calibration is the Quantile regression at 0.5
#     
#       But the errors grow with the values of the standards. Heteroscedasticity.
#
#       It is very similar to the regular OLS regression, but is less affected  by extreme values.
#
#       Quantile regression is a more robust and conservative option
#
###############################################################################################################



# ###############################################################################################################
# 
#                      Best calibration equation for N2O
# 
# ###############################################################################################################
# 
# 
# Call: rq(formula = N2O ~ N2O.ppm, tau = 0.5, data = C.GC.Standards.no.NA.N2O)
# 
# tau: [1] 0.5
# 
# Coefficients:
#   coefficients lower bd upper bd
# (Intercept) 132.5570     121.8779 140.0965
# N2O.ppm     621.8412     608.1284 634.2923
# 
# ###############################################################################################################

#####  Collect regression coefficients to write them out and record them separate from this code

summary(Quantile.Reg.N2O.05)

data.frame(coef(summary(Quantile.Reg.N2O.05)))



Calibration.coeff.N2O <- data.frame(coef(summary(Quantile.Reg.N2O.05))) ;

rownames(Calibration.coeff.N2O)[1:2] <- c("N2O.Intercept", "N2O.Slope")


Calibration.coeff <- rbind(Calibration.coeff.CO2,Calibration.coeff.N2O) ;


##### export calibration coefficients as a CSV

# Working.Date <- format(Sys.time() , "%Y_%m_%d_%H_%M_%S") ;
# 
# write.csv(x = Calibration.coeff, file = paste0("C:\\Users\\frm10\\OneDrive - The Pennsylvania State University\\",
# 
# "Current_Projects\\CCC Based Experiments\\StrategicTillage_NitrogenLosses_OrganicCoverCrops\\" ,
# 
# "DataAnalysis\\RCode\\GCResultsAnalysis\\FluxDataAnalysisResults\\Calibration_coeff",
# 
# Working.Date , ".csv"), row.names = T )


################################################################################################################
# 
# 
#        Armen's suggestion: C scores and Z distribution envelope'
# 
#        Z-scores observation - median / standard deviation or standardization or normalizing
# 
################################################################################################################

#################################################################################################################
# 
# 
# Z-scores for CO2
# 
################################################################################################################


str(C.GC.Standards.All)

C.GC.Standards.All$CO2.ppm.F <- as.factor(C.GC.Standards.All$CO2.ppm) ;

levels(C.GC.Standards.All$CO2.ppm.F)


######## Z-scores can also be computed using the scale(function)

(C.GC.Standards.All[C.GC.Standards.All$CO2.ppm.F == "500", "CO2" ] - 
    
    mean(C.GC.Standards.All[C.GC.Standards.All$CO2.ppm.F == "500", "CO2" ])) /
  
  sd(C.GC.Standards.All[C.GC.Standards.All$CO2.ppm.F == "500", "CO2" ])

scale(C.GC.Standards.All[C.GC.Standards.All$CO2.ppm.F == "500", "CO2" ], center = T, scale = T)



########################################################################################


CO2.ppm.mean <- by( data = C.GC.Standards.All[, "CO2"] , INDICES = C.GC.Standards.All[,"CO2.ppm.F"] , 
                    
                    FUN = function(x) mean(x) ) ;

CO2.ppm.sd <- by( data = C.GC.Standards.All[, "CO2"] , INDICES = C.GC.Standards.All[,"CO2.ppm.F"] , 
                  
                  FUN = function(x) sd(x) ) ;

CO2.ppm.Z <- by(data = C.GC.Standards.All[, "CO2"] , INDICES = C.GC.Standards.All[,"CO2.ppm.F"],
                
                FUN = function(x) {(x - mean(x) ) / sd(x) })  ;


#### Calculate densities for plotting ####


CO2.ppm.Z.density <- lapply(CO2.ppm.Z , function (x) density(x) ) ;

str(CO2.ppm.Z.density, max.level = 1)





####### initialize dataframe for the range values needed for plotting  ##########

Range.CO2.Z.Density <- data.frame(Min.x = double() , Max.x = double(), Min.y = double() , Max.y = double() ) ;

levels(C.GC.Standards.All$CO2.ppm.F)


for (i in seq(from = 1, to = length(CO2.ppm.Z.density), by = 1)) {
  
  #i=1
  
  Range.CO2.Z.Density[i,c("Min.x" , "Max.x")] <- range(CO2.ppm.Z.density[[i]]["x"])
  
  Range.CO2.Z.Density[i,c("Min.y" , "Max.y")] <- range(CO2.ppm.Z.density[[i]]["y"])
  
}


xlim = c(min(Range.CO2.Z.Density[,"Min.x"]), max(Range.CO2.Z.Density[,"Max.x"]))

ylim = c(min(Range.CO2.Z.Density[,"Min.y"]), max(Range.CO2.Z.Density[,"Max.y"]))

##### plot z-scores densities  ###

Z.Colo <- met.brewer(name = "Austria", n = 7 , type = "discrete") 

Z.Colo



plot(CO2.ppm.Z.density[[1]], xlim = c(min(Range.CO2.Z.Density[,"Min.x"]), max(Range.CO2.Z.Density[,"Max.x"])),
     
     
     ylim = c(min(Range.CO2.Z.Density[,"Min.y"]), max(Range.CO2.Z.Density[,"Max.y"])), 
     
     main = "CO2 - Z-Scores Distribution Density " , xlab = "",
     
     col = Z.Colo[1] , lwd = 2)  ;


lines(CO2.ppm.Z.density[[2]], col = Z.Colo[2], lwd = 2)

lines(CO2.ppm.Z.density[[3]], col = Z.Colo[3], lwd = 2)  

lines(CO2.ppm.Z.density[[4]], col = Z.Colo[4], lwd = 2) 

lines(CO2.ppm.Z.density[[5]], col = Z.Colo[5], lwd = 2) 

lines(CO2.ppm.Z.density[[6]], col = Z.Colo[6], lwd = 2) 

lines(CO2.ppm.Z.density[[7]], col = Z.Colo[7], lwd = 2) 

names(CO2.ppm.Z.density)

legend("topleft", legend = paste0(names(CO2.ppm.Z.density), " ppm"),
       
       text.col = Z.Colo )

#################################################################################################################
# 
# 
# Z-scores for N2O
# 
################################################################################################################


str(C.GC.Standards.no.NA.N2O)

C.GC.Standards.no.NA.N2O$N2O.ppm.F <- as.factor(C.GC.Standards.no.NA.N2O$N2O.ppm) ;

levels(C.GC.Standards.no.NA.N2O$N2O.ppm.F)

########################################################################################


N2O.ppm.mean <- by( data = C.GC.Standards.no.NA.N2O[, "N2O"] , INDICES = C.GC.Standards.no.NA.N2O[,"N2O.ppm.F"] , 
                    
                    FUN = function(x) mean(x) ) ;

N2O.ppm.sd <- by( data = C.GC.Standards.no.NA.N2O[, "N2O"] , INDICES = C.GC.Standards.no.NA.N2O[,"N2O.ppm.F"] , 
                  
                  FUN = function(x) sd(x) ) ;

N2O.ppm.Z <- by(data = C.GC.Standards.no.NA.N2O[, "N2O"] , INDICES = C.GC.Standards.no.NA.N2O[,"N2O.ppm.F"],
                
                FUN = function(x) {(x - mean(x) ) / sd(x) })  ;


#### Calculate densities for plotting ####


N2O.ppm.Z.density <- lapply(N2O.ppm.Z , function (x) density(x) ) ;

str(N2O.ppm.Z.density, max.level = 1)





####### initialize dataframe for the range values needed for plotting  ##########

Range.N2O.Z.Density <- data.frame(Min.x = double() , Max.x = double(), Min.y = double() , Max.y = double() ) ;

levels(C.GC.Standards.no.NA.N2O$N2O.ppm.F)


for (i in seq(from = 1, to = length(N2O.ppm.Z.density), by = 1)) {
  
  #i=1
  
  Range.N2O.Z.Density[i,c("Min.x" , "Max.x")] <- range(N2O.ppm.Z.density[[i]]["x"])
  
  Range.N2O.Z.Density[i,c("Min.y" , "Max.y")] <- range(N2O.ppm.Z.density[[i]]["y"])
  
}


xlim = c(min(Range.N2O.Z.Density[,"Min.x"]), max(Range.N2O.Z.Density[,"Max.x"]))

ylim = c(min(Range.N2O.Z.Density[,"Min.y"]), max(Range.N2O.Z.Density[,"Max.y"]))

##### plot z-scores densities  ###

Z.Colo <- met.brewer(name = "Austria", n = 7 , type = "discrete") 

Z.Colo



plot(N2O.ppm.Z.density[[1]], xlim = c(min(Range.N2O.Z.Density[,"Min.x"]), max(Range.N2O.Z.Density[,"Max.x"])),
     
     
     ylim = c(min(Range.N2O.Z.Density[,"Min.y"]), max(Range.N2O.Z.Density[,"Max.y"])), 
     
     main = "N2O - Z-Scores Distribution Density " , xlab = "",
     
     col = Z.Colo[1] , lwd = 2)  ;


lines(N2O.ppm.Z.density[[2]], col = Z.Colo[2], lwd = 2)

lines(N2O.ppm.Z.density[[3]], col = Z.Colo[3], lwd = 2)  

lines(N2O.ppm.Z.density[[4]], col = Z.Colo[4], lwd = 2) 

lines(N2O.ppm.Z.density[[5]], col = Z.Colo[5], lwd = 2) 

lines(N2O.ppm.Z.density[[6]], col = Z.Colo[6], lwd = 2) 

lines(N2O.ppm.Z.density[[7]], col = Z.Colo[7], lwd = 2) 

names(N2O.ppm.Z.density)

legend("topleft", legend = paste0(names(N2O.ppm.Z.density), " ppm"),
       
       text.col = Z.Colo )


#################################################################################################################
# 
# 
# Z-scores for CH4 
# 
################################################################################################################


str(C.GC.Standards.All)

which(is.na(C.GC.Standards.All$CH4))

C.GC.Standards.All[which(is.na(C.GC.Standards.All$CH4)),]

C.GC.Standards.no.NA.CH4 <- C.GC.Standards.All[which(!is.na(C.GC.Standards.All$CH4)),]  ;

str(C.GC.Standards.no.NA.CH4)

C.GC.Standards.no.NA.CH4$CH4.ppm.F <- as.factor(C.GC.Standards.no.NA.CH4$CH4.ppm) ;

levels(C.GC.Standards.no.NA.CH4$CH4.ppm.F)


######## Z-scores can also be computed using the scale(function)

(C.GC.Standards.no.NA.CH4[C.GC.Standards.no.NA.CH4$CH4.ppm.F == "5", "CH4" ] - 
    
    mean(C.GC.Standards.no.NA.CH4[C.GC.Standards.no.NA.CH4$CH4.ppm.F == "5", "CH4" ])) /
  
  sd(C.GC.Standards.no.NA.CH4[C.GC.Standards.no.NA.CH4$CH4.ppm.F == "5", "CH4" ])

scale(C.GC.Standards.no.NA.CH4[C.GC.Standards.no.NA.CH4$CH4.ppm.F == "5", "CH4" ], center = T, scale = T)



########################################################################################


CH4.ppm.mean <- by( data = C.GC.Standards.no.NA.CH4[, "CH4"] , INDICES = C.GC.Standards.no.NA.CH4[,"CH4.ppm.F"] , 
    
    FUN = function(x) mean(x) ) ;

CH4.ppm.sd <- by( data = C.GC.Standards.no.NA.CH4[, "CH4"] , INDICES = C.GC.Standards.no.NA.CH4[,"CH4.ppm.F"] , 
                  
                  FUN = function(x) sd(x) ) ;

CH4.ppm.Z <- by(data = C.GC.Standards.no.NA.CH4[, "CH4"] , INDICES = C.GC.Standards.no.NA.CH4[,"CH4.ppm.F"],
                
                FUN = function(x) {(x - mean(x) ) / sd(x) })  ;

CH4.ppm.Z


#### Calculate densities for plotting ####


CH4.ppm.Z.density <- lapply(CH4.ppm.Z , function (x) density(x) ) ;

str(CH4.ppm.Z.density, max.level = 1)





####### initialize dataframe for the range values needed for plotting  ##########

Range.CH4.Z.Density <- data.frame(Min.x = double() , Max.x = double(), Min.y = double() , Max.y = double() ) ;

levels(C.GC.Standards.no.NA.CH4$CH4.ppm.F)


for (i in seq(from = 1, to = length(CH4.ppm.Z.density), by = 1)) {
  
  #i=1
  
  Range.CH4.Z.Density[i,c("Min.x" , "Max.x")] <- range(CH4.ppm.Z.density[[i]]["x"])
  
  Range.CH4.Z.Density[i,c("Min.y" , "Max.y")] <- range(CH4.ppm.Z.density[[i]]["y"])
  
  }


xlim = c(min(Range.CH4.Z.Density[,"Min.x"]), max(Range.CH4.Z.Density[,"Max.x"]))

ylim = c(min(Range.CH4.Z.Density[,"Min.y"]), max(Range.CH4.Z.Density[,"Max.y"]))

##### plot z-scores densities  ###

#  colors for plotting

Z.Colo <- met.brewer(name = "Austria", n = 7 , type = "discrete") 

Z.Colo



plot(CH4.ppm.Z.density[[1]], xlim = c(min(Range.CH4.Z.Density[,"Min.x"]), max(Range.CH4.Z.Density[,"Max.x"])),
     
     
     ylim = c(min(Range.CH4.Z.Density[,"Min.y"]), max(Range.CH4.Z.Density[,"Max.y"])), 
     
     main = "CH4 Z-Scores Distribution Density" , xlab = "",
     
     col = Z.Colo[1] , lwd = 2)  ;


lines(CH4.ppm.Z.density[[2]], col = Z.Colo[2], lwd = 2)

lines(CH4.ppm.Z.density[[3]], col = Z.Colo[3], lwd = 2)  

lines(CH4.ppm.Z.density[[4]], col = Z.Colo[4], lwd = 2) 
         
lines(CH4.ppm.Z.density[[5]], col = Z.Colo[5], lwd = 2) 

lines(CH4.ppm.Z.density[[6]], col = Z.Colo[6], lwd = 2) 

lines(CH4.ppm.Z.density[[7]], col = Z.Colo[7], lwd = 2) 

names(CH4.ppm.Z.density)

legend("topleft", legend = paste0(names(CH4.ppm.Z.density), " ppm"),
       
       text.col = Z.Colo )



