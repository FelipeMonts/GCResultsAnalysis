###############################################################################################################
#
#     Program to be run in R console to check HMR errors in series   
#
# Calculation of flux rates based on the paper:
# 
# Pedersen, A. R., S. O. Petersen, and K. Schelde. “A Comprehensive Approach to Soil-Atmosphere Trace-Gas Flux 
# 
# Estimation with Static Chambers.” European Journal of Soil Science 61, no. 6 (2010): 888–902. 
# 
# https://doi.org/10.1111/j.1365-2389.2010.01291.x.
# 
# 
# and the r package : 

# Pedersen, Asger R. “HMR: Flux Estimation with Static Chamber Data,” May 20, 2020. https://CRAN.R-project.org/package=HMR.
#
# Version 1.0.5  	2025-12-17
#
# Updated on 2023 by :
#
#Pullens, Johannes Wilhelmus Maria, Diego Abalos, Søren O. Petersen, and Asger R. Pedersen. 
#
# “Identifying Criteria for Greenhouse Gas Flux Estimation with Automatic and Manual Chambers: 

# A Case Study for N2O.” European Journal of Soil Science 74, no. 1 (2023): e13340. https://doi.org/10.1111/ejss.13340.

# 
# Felipe Montes 2023, Updated 2026/11/26
###############################################################################################################

###############################################################################################################
#                            Install the packages that are needed                       
###############################################################################################################

# install.packages("HMR",  dependencies = T)

# install.packages("nlstools",  dependencies = T)

# install.packages("nls2",  dependencies = T)

###############################################################################################################
#                           load the libraries that are needed   
###############################################################################################################


library(HMR)

library(nlstools)

library(nls2)

library(lattice)

# readClipboard() 

setwd("C:\\Users\\frm10\\OneDrive - The Pennsylvania State University\\Current_Projects\\CCC Based Experiments\\StrategicTillage_NitrogenLosses_OrganicCoverCrops\\DataAnalysis\\RCode\\GCResultsAnalysis\\FluxDataAnalysisResults")

getwd()



###############################################################################################################
#                           load the working data from GCAnalysis 
###############################################################################################################

read.csv(file = "HMR.Data.2021_2026_12_14_12_04_50.csv", header = T) ;

HMR.Data.2021 <- read.csv(file = "HMR.Data.2021_2026_12_14_12_04_50.csv", header = T) ;

str(HMR.Data.2021)

HMR.Data.2021[HMR.Data.2021$Sampling.Date == "2021-07-02" & HMR.Data.2021$BLOCK == 2 &
                
                HMR.Data.2021$CoverCrop == "3Spp" & HMR.Data.2021$Treatment == "A" ,]


###############################################################################################################
#                           CO2 Series with Warning "Data Error" to check 
###############################################################################################################



###############################################################################################################
#
#               Reference data taken from Allison Kohele's Calculations Excel Files
#
###############################################################################################################



Chamber.Dimensions <- data.frame(DIMENSION = c("Length", "Width" , "Height", "Volume" , "Surface.Area"),
                                 
                                 VALUE.cm = c(52.705, 32.385, 10.16 , NA , NA )) ;
                           

Chamber.Dimensions$VALUE.m <- c((52.705/100) , (32.385/100) , (10.16/100), NA ,NA ) ;


Chamber.Dimensions[Chamber.Dimensions$DIMENSION == "Volume", c("VALUE.cm")] <- 
  
  Chamber.Dimensions[1,2]*Chamber.Dimensions[2,2]*Chamber.Dimensions[3,2] ;


Chamber.Dimensions[Chamber.Dimensions$DIMENSION == "Surface.Area", c("VALUE.cm")] <- 
  
  Chamber.Dimensions[1,2]*Chamber.Dimensions[2,2] ;


Chamber.Dimensions[Chamber.Dimensions$DIMENSION == "Volume", c("VALUE.m")] <- 
  
  Chamber.Dimensions[1,3]*Chamber.Dimensions[2,3]*Chamber.Dimensions[3,3] ;


Chamber.Dimensions[Chamber.Dimensions$DIMENSION == "Surface.Area", c("VALUE.m")] <- 
  
  Chamber.Dimensions[1,3]*Chamber.Dimensions[2,3] ;


Chamber.Dimensions



###########################################################################################################################
#                           Format concentration data for HMR
# 
# HMR data files are semicolon or comma separated files organised in five columns with, respectively, the data series names, 
# 
# chamber volumes, chamber cross-sectional areas, observation time-points, and the observed chamber concentrations.
# 
# Series;V;A;Time;Concentration
# k0d;140.625;0.5625;0;15.60
# k0d;140.625;0.5625;10;15.62
# k0d;140.625;0.5625;20;16.53
# k0d;140.625;0.5625;30;16.90
###############################################################################################################

###########################################################################################################################
##### read Sigma02.all.CO2 and Sigma02.all.N2O to be the pfvar parameter in HMR #####
###########################################################################################################################

Pfvar.2021 <- read.csv(file = "Pfvar.2021_2026_12_14_16_17_02.csv", header = T , sep = "," ) ;

Pfvar.2021


read.table(file = "Gas_Series_2021_CO2_2026_12_11_20_05_22.csv", header = T, sep = ",")


str(read.csv(file = "Gas_Series_2021_CO2_2026_12_11_20_05_22.csv", header = T, sep = ","))


# With RStudio, HMR in interactive mode (FollowHMR=FALSE) is not supported by the standard GUI,
# but by the X11() GUI. Interactive mode is also supported by the standard R GUI.
# initilalize and open a X11() graphical device



Data.Error.2021.CO2 <- HMR(filename = "Gas_Series_2021_CO2_2026_12_11_20_05_22.csv",
                           
                           series = c( dec = "." , sep = ",", SatPct = NA,
                                
                                SatTimeMin = NA, pfvar = Sigma02.all.CO2, pfalpha = 0.05,  LR.always = T , FollowHMR = F,
                                
                                IfNoValidHMR = 'LR', IfNoFlux = 'No flux',  IfNoSignal = 'No flux') ;

str(Gas.HRM.Results.2021.CO2)


plot(Gas.HRM.Results.2021.CO2$LR.f0)




###############################################################################################################
#                          Calculate N2O flux with the HMR package
###############################################################################################################





read.table(file = "Gas_Series_2021_N2O_2026_12_11_20_05_22.csv", header = F, sep = ",")


str(read.csv(file = "Gas_Series_2021_N2O_2026_12_11_20_05_22.csv", header = T, sep = ","))


# With RStudio, HMR in interactive mode (FollowHMR=FALSE) is not supported by the standard GUI,
# but by the X11() GUI. Interactive mode is also supported by the standard R GUI.
# initilalize and open a X11() graphical device


Gas.HRM.Results.2021.N2O <- HMR(filename = "Gas_Series_2021_N2O_2026_12_11_20_05_22.csv", dec = "." , sep = ",", SatPct = NA,
                                
                                SatTimeMin = NA, pfvar = Sigma02.all.N2O, pfalpha = 0.05,  LR.always = T , FollowHMR = T,
                                
                                IfNoValidHMR = 'LR', IfNoFlux = 'No flux',  IfNoSignal = 'No flux') ;

str(Gas.HRM.Results.2021.N2O)


plot(Gas.HRM.Results.2021.N2O$LR.f0)


browser()

###############################################################################################################
#                           
#                                     Check HMR results CO2
#
###############################################################################################################


str(Gas.HRM.Results.2021.CO2)



unique(Gas.HRM.Results.2021.CO2$Warning) 

# [1] "None"                                    "Standard error could not be computed"   
# [3] "Data error"                              "No residual degrees of freedom with n=3"

Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Warning == "Data error" , ]

Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Warning == "No residual degrees of freedom with n=3" , ]

Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Warning == "Standard error could not be computed" , ]



str(Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Warning == "Data error" , ])

Data.error.2021.CO2 <- Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Warning == "Data error" , "Series"]  ;

# [1] "2021-06-01_1_3Spp_B"   "2021-07-02_2_3Spp_A"   "2021-07-02_2_3Spp_B"   "2021-07-02_2_3Spp_C"  
# [5] "2021-07-02_2_Clover_A" "2021-07-02_2_Clover_B" "2021-07-02_2_Clover_C" "2021-07-02_2_Clover_D"
# [9] "2021-07-02_2_Trit_A"   "2021-07-02_2_Trit_B"   "2021-07-02_2_Trit_C" 

############### "checking Series with Data error"  #########

#### "2021-06-01_1_3Spp_B"   Only two data points 

Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-06-01_1_3Spp_B" , c("Sampling.Time.min" , "CO2.mg.m3" ) ]


### "2021-07-02_2_3Spp_A" bad data #### 

Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-07-02_2_3Spp_A" , c("Sampling.Time.min" , "CO2.mg.m3" ) ]

plot(CO2.mg.m3 ~ Sampling.Time.min , 
     
     data = Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-07-02_2_3Spp_A" , 
                                
                                c("Sampling.Time.min" , "CO2.mg.m3" ) ] )

### "2021-07-02_2_3Spp_B" 

Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-07-02_2_3Spp_B" , c("Sampling.Time.min" , "CO2.mg.m3" ) ]





###############################################################################################################
#                           
#                               Writing out data series for Data error
#
###############################################################################################################


Working.Date <- format(Sys.time() , "%Y_%m_%d_%H_%M_%S") ;

write.csv(x = Gas.Series.2021.CO2.Data.error,

          file = paste0("C:\\Users\\frm10\\OneDrive - The Pennsylvania State University\\",

"Current_Projects\\CCC Based Experiments\\StrategicTillage_NitrogenLosses_OrganicCoverCrops\\" ,

"DataAnalysis\\RCode\\GCResultsAnalysis\\FluxDataAnalysisResults\\Data_error_2021_CO2","_",

Working.Date , ".csv") , row.names = F )


read.csv(file = "Data_error_2021_CO2_2026_12_07_13_26_29.csv" )


Gas.HRM.Results.2021.CO2.Data.error <- HMR(filename = "Data_error_2021_CO2_2026_12_07_13_26_29.csv", dec = "." , sep = ",", SatPct = NA,
                                           
                                           SatTimeMin = NA, pfvar = Sigma02.all.CO2, pfalpha = 0.05,  LR.always = T , FollowHMR = F,
                                           
                                           IfNoValidHMR = 'LR', IfNoFlux = 'No flux',  IfNoSignal = 'No flux') ;




unique(Gas.HRM.Results.2021.CO2$Prefilter)

# "Signal" "None"   "Noise" 

unique(Gas.HRM.Results.2021.CO2$Method)

# "HMR"     "LR"      "None"    "No flux"


unique(Gas.HRM.Results.2021.CO2$LR.Warning)

# "None"       "Data error" "C0<=0" 







######## Results that have errors  #########

str(Gas.HRM.Results[Gas.HRM.Results$Warning == "Data error" ,]) ;


Gas.HRM.Results[Gas.HRM.Results$Warning == "Data error" , c("Series")] ;


###############################################################################################################
#                   Calculate flux of records with Warning "Data error" 
#                   using manual option of the  HMR package
###############################################################################################################

Gas.HRM.Results.Error <- Gas.HRM.Results[Gas.HRM.Results$Warning == "Data error" , c("Series")]  ;

Gas.Series.HMR.Error <- unique(Gas.Series.HMR[Gas.Series.HMR$Series %in% Gas.HRM.Results.Error, ]) ;

str(Gas.Series.HMR.Error)

unique(Gas.Series.HMR.Error$Series)

length(unique(Gas.Series.HMR.Error$Series))



write.table(x = Gas.Series.HMR.Error , sep = ";", dec = "." , 
            
            file = paste0(Gas,"_" , Year , "_Series_Error.csv"), row.names = F)  ;

read.table(file = paste0(Gas,"_" , Year , "_Series_Error.csv"), header = T, sep = ";")




Gas.HRM.Results.Error <- HMR(filename = paste0(Gas,"_" , Year , "_Series_Error.csv") , sep = ";" , dec = "." , SatPct = NA,
                             SatTimeMin = NA, pfvar = Sigma02.all, pfalpha = 0.05,  LR.always = T , FollowHMR = F,
                             IfNoValidHMR = 'LR', IfNoFlux = 'No flux',  IfNoSignal = 'No flux') ;

str(Gas.HRM.Results)

#series that need revision:
#








###############################################################################################################
#
#  Add the fluxes to complete the database for analysis
#    
###############################################################################################################
str(GC.Data.NoSTD)

str(Gas.HRM.Results)

GC.Data.NoSTD$Series

Flux.Data <- merge(GC.Data.NoSTD, Gas.HRM.Results, by = "Series") ;

str(Flux.Data)

######## Test for the merge operation ######

str(Flux.Data[Flux.Data$Warning== "Data error" ,])

Flux.Data[Flux.Data$Warning == "Data error" , c("Series")]

str(Gas.HRM.Results)

unique(Flux.Data[Flux.Data$Warning == "Data error" , c("Series")])

unique(Flux.Data[!Flux.Data$Warning == "Data error" , c("Series")])

Gas.HRM.Results[Gas.HRM.Results$Warning == "Data error" , c("Series")]

unique(Gas.HRM.Results[Gas.HRM.Results$Warning == "Data error" , c("Series")])

unique(Gas.HRM.Results[!Gas.HRM.Results$Warning == "Data error" , c("Series")])

Flux.Data[Flux.Data$Series == "20220901_3_Trit_C" , c("f0")]

Gas.HRM.Results[Gas.HRM.Results$Series ==  "20220901_3_Trit_C" , c("f0")]


Gas.HRM.Results[is.na(Gas.HRM.Results$Series),]

Flux.Data[is.na(Flux.Data$Series),]


save.image(file = paste0(Gas,"_HMR_Analysis_" , Year, ".RData"))

