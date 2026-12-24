###############################################################################################################
#
#  Calculation of flux rates based on the paper:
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
# Pullens, Johannes Wilhelmus Maria, Diego Abalos, Søren O. Petersen, and Asger R. Pedersen. 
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

###############################################################################################################

# readClipboard() 


###############################################################################################################
#                             Setting up working directory  Loading Packages and Setting up working directory                        
###############################################################################################################


#      set the working directory

# readClipboard() 

setwd("C:\\Users\\frm10\\OneDrive - The Pennsylvania State University\\Current_Projects\\CCC Based Experiments\\StrategicTillage_NitrogenLosses_OrganicCoverCrops\\DataAnalysis\\RCode\\GCResultsAnalysis\\FluxDataAnalysisResults")

getwd()


###############################################################################################################
#                           load the working data from HMRPreprocesing_2021.R
###############################################################################################################

read.csv(file = "HMR_Data_2021_2026_12_23_18_51_23.csv", header = T) ;

HMR.Data.2021 <- read.csv(file = "HMR_Data_2021_2026_12_23_18_51_23.csv", header = T) ;

str(HMR.Data.2021)

HMR.Data.2021[HMR.Data.2021$Sampling.Date == "2021-07-02" & HMR.Data.2021$BLOCK == 2 &
                
                HMR.Data.2021$CoverCrop == "3Spp" & HMR.Data.2021$Treatment == "A" ,]



###############################################################################################################
#                           load the comments for final analysis
###############################################################################################################




Comments.2021 <- read.csv(file = "Comments_2021_2026_12_23_18_44_34.csv", header = T) ;

str(Comments.2021)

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


str(HMR.Data.2021)


###### Create name for the sample series that will be used in the HMR package


HMR.Data.2021$HMR.Series <- paste0( HMR.Data.2021$Sampling.Date, "_", HMR.Data.2021$BLOCK , "_" , 
                                    
                                    HMR.Data.2021$CoverCrop , "_" , HMR.Data.2021$Treatment) ;

Gas.Series.2021 <- data.frame(HMR.Data.2021$HMR.Series, Chamber.Dimensions[Chamber.Dimensions$DIMENSION == "Volume" , c("VALUE.m")],
                         
                         Chamber.Dimensions[Chamber.Dimensions$DIMENSION == "Surface.Area" , c("VALUE.m")], 
                         
                         HMR.Data.2021$Sampling.Time , HMR.Data.2021$CO2.mg.m3 , HMR.Data.2021$N2O.mg.m3, HMR.Data.2021$Note ) ;

head(Gas.Series.2021)

names(Gas.Series.2021) <- c("Series" , "Volume.m3" , "Surface.Area.m2" , "Sampling.Time.min" , "CO2.mg.m3" , "N2O.mg.m3", "Notes");

str(Gas.Series.2021)

head(Gas.Series.2021)

tail(Gas.Series.2021)



#####  Order the series so sampling time are coherent with the series 

head(Gas.Series.2021)   

Gas.Series.2021 <- Gas.Series.2021[order(Gas.Series.2021$Series,Gas.Series.2021$"Sampling.Time.min" ),]


str(Gas.Series.2021)

head(Gas.Series.2021)

tail(Gas.Series.2021,30)

dim(unique(Gas.Series.2021))

anyDuplicated(Gas.Series.2021, MARGIN = 0)

which(duplicated(Gas.Series.2021 , MARGIN = 0 ) )

Gas.Series.2021[233:391,]


browser()



##### Separate series for CO2 and N2O ########

Gas.Series.2021.N2O <- subset( x = Gas.Series.2021 , select = -c(CO2.mg.m3)) ;

Gas.Series.2021.CO2 <- subset( x = Gas.Series.2021 , select = -c(N2O.mg.m3)) ;

###############################################################################################################
#   Calculate the Variance of the ambient concentration measurements to estimate pfvar, 
#   the assumed variance of replicate measurements of the ambient trace gas concentration
#   at the chamber site in case of no gas emission used for prefiltering of data series before analysis
###############################################################################################################

str(Gas.Series.2021.N2O)

######### Variance of the ambient concentration measurements #############

str(HMR.Data.2021)


HMR.Data.2021$Sampling.Date.F <- as.factor(HMR.Data.2021$Sampling.Date );


bwplot(CO2.mg.m3  ~  Sampling.Date.F , 
       
       data = HMR.Data.2021[HMR.Data.2021$Sampling.Time == 0, ] )

plot(CO2.mg.m3 ~ ID , 
     
     data = HMR.Data.2021[HMR.Data.2021$Sampling.Time == 0 , ] )

text( x = HMR.Data.2021[HMR.Data.2021$Sampling.Time == 0 , "ID"] ,
      
      y = HMR.Data.2021[HMR.Data.2021$Sampling.Time == 0 , "CO2.mg.m3"],
      
      labels = HMR.Data.2021[HMR.Data.2021$Sampling.Time == 0 , "ID"] )


########### There are some T zero points that are clearly outliers. Check them!  #####################



########## Convert CO2.mg.m3 into ppm using the same factors that in the initial conversion from ppm to mg.m3 ####
########## See DataCurationGCAnalysis2021.R ##########

#   To convert from ppm(1/10^6) to g/m3;
# 
#   PV = nRT ; PV/RT = n ;
# 
#   P = 1 atm ; T = 273 K + 20°C = 293 K ; V = 1 m3 ;  R = m3-atm/K-Mol  with 1 Mol = MW in g
#   
#   (1 [m3] X * 1 [atm] )/ (293 [K] * 8.205736e-5 [m3-atm/K-Mol ]) = n [Mol] * g / [Mol] = n g
# 
#   n [g] / 10^6 [m3] = n [g] / [m3]
# 
#   n [g] / [m3] * 1000 [mg] / 1 [g] = n [mg] / [m3] 
# 
#   To convert from g.m3. to ppm
#  
#   PV = nRT ; V= nRT/P ;
# 
#   P = 1 atm ; T = 273 K + 20°C = 293 K ; V = 1 m3 ;  R = m3-atm/K-Mol  with 1 Mol = MW in g
#
# ###############################################################################################################
# 
# 
# 1000 mg.m3 CO2 ==  1 g.m3 CO2  ==== > ppm
# 
# (1/44.0095) * (8.205736e-5 * 293/1)  == 0.0005463095 m3 CO2/ m3 air  * 1e6 = 546.3095 ppm
# 
# (500 * 44.0095) / (293 * 8.205736e-5 * 1e6)  = 0.9152322 g CO2   ===> 915.2322 mg CO2  in m3 air
#
#  1000 mg.m3 CO2 =~ 500 ppm
# ###############################################################################################################


####### Select data T0 with CO2.mg.m3 > 1000 ########

T0.Outliers.2021 <- HMR.Data.2021[HMR.Data.2021$Sampling.Time == 0 & HMR.Data.2021$CO2.mg.m3 >= 1500,  ] ; 


plot(CO2.mg.m3 ~ ID , 
     
     data = T0.Outliers.2021 )

text( x = T0.Outliers.2021[T0.Outliers.2021$Sampling.Time == 0 , "ID"] ,
      
      y = T0.Outliers.2021[T0.Outliers.2021$Sampling.Time == 0 , "CO2.mg.m3"],
      
      labels = T0.Outliers.2021[T0.Outliers.2021$Sampling.Time == 0 , "ID"] )


T0.Outliers.2021[ c("ID" , "Sampling.Date" , "HMR.Series", "CO2.mg.m3") ]

# ID Sampling.Date            HMR.Series CO2.mg.m3
# 1420 1441    2021-07-15   2021-07-15_2_3Spp_C  8512.070
# 1894 1923    2021-08-05   2021-08-05_1_Trit_A  1562.837
# 1947 1976    2021-08-05 2021-08-05_3_Clover_D  1950.702
# 2087 2116    2021-08-12   2021-08-12_3_3Spp_B  1916.751
# 2215 2245    2021-08-19 2021-08-19_2_Clover_A  1500.731
# 2440 2472    2021-09-02   2021-09-02_4_3Spp_A  3851.952
# 2570 2604    2021-09-17 2021-09-17_3_Clover_A  2549.268
# 2658 2692    2021-09-29   2021-09-29_2_Trit_B  2797.543
# 2689 2723    2021-09-29 2021-09-29_2_Clover_D  3153.474
# 2715 2749    2021-09-29 2021-09-29_3_Clover_A  2433.485
# 2763 2797    2021-09-29   2021-09-29_3_Trit_A  4713.322


#####It is worth checking theses outliers #####

###### 2021-07-15_2_3Spp_C ######

plot(CO2.mg.m3 ~ Sampling.Time , 
     
     data = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-07-15_2_3Spp_C" , ] )

text( x = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-07-15_2_3Spp_C" , "Sampling.Time"],
      
      y = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-07-15_2_3Spp_C", "CO2.mg.m3" ],
      
      labels = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-07-15_2_3Spp_C", "ID"] , pos = 3 )

HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-07-15_2_3Spp_C" , c("ID" , "Sampling.Date" , "HMR.Series", "CO2.mg.m3") ] 


# ID Sampling.Date          HMR.Series  CO2.mg.m3
# 1420 1441    2021-07-15 2021-07-15_2_3Spp_C  8512.0699
# 1421 1442    2021-07-15 2021-07-15_2_3Spp_C  5206.0813
# 1422 1443    2021-07-15 2021-07-15_2_3Spp_C   512.1757
# 1424 1445    2021-07-15 2021-07-15_2_3Spp_C 11944.5587

###### Something really bad with the data  check the series in the GC report. There is a discontinuity 
###### in the series after 1443


###### 2021-08-05_1_Trit_A ######

plot(CO2.mg.m3 ~ Sampling.Time , 
     
     data = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-08-05_1_Trit_A" , ] )

text( x = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-08-05_1_Trit_A" , "Sampling.Time"],
      
      y = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-08-05_1_Trit_A", "CO2.mg.m3" ],
      
      labels = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-08-05_1_Trit_A", "ID"] , pos = 3 )

HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-08-05_1_Trit_A" , c("ID" , "Sampling.Date" , "HMR.Series", "CO2.mg.m3") ] 


# ID Sampling.Date          HMR.Series CO2.mg.m3
# 1840 1863    2021-08-05 2021-08-05_1_Trit_A  2118.004
# 1894 1923    2021-08-05 2021-08-05_1_Trit_A  1562.837
# 1905 1934    2021-08-05 2021-08-05_1_Trit_A  1591.492
# 1913 1942    2021-08-05 2021-08-05_1_Trit_A  1436.970


###### CO2.mg.m3 data is high throughout the measurement time ??? the ID series is all questionable  #############


###### 2021-08-05_3_Clover_D ######


plot(CO2.mg.m3 ~ Sampling.Time , 
     
     data = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-08-05_3_Clover_D" , ] )

text( x = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-08-05_3_Clover_D" , "Sampling.Time"],
      
      y = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-08-05_3_Clover_D", "CO2.mg.m3" ],
      
      labels = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-08-05_3_Clover_D", "ID"] , pos = 3 )

HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-08-05_3_Clover_D" , c("ID" , "Sampling.Date" , "HMR.Series", "CO2.mg.m3") ] 


# ID Sampling.Date            HMR.Series CO2.mg.m3
# 1947 1976    2021-08-05 2021-08-05_3_Clover_D 1950.7016
# 1948 1977    2021-08-05 2021-08-05_3_Clover_D 1834.5291
# 1949 1978    2021-08-05 2021-08-05_3_Clover_D 2376.6576
# 1950 1979    2021-08-05 2021-08-05_3_Clover_D  538.9472


###### CO2.mg.m3 data is high throughout the measurement time ???


###### 2021-08-12_3_3Spp_B ######

plot(CO2.mg.m3 ~ Sampling.Time , 
     
     data = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-08-12_3_3Spp_B" , ] )

text( x = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-08-12_3_3Spp_B" , "Sampling.Time"],
      
      y = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-08-12_3_3Spp_B", "CO2.mg.m3" ],
      
      labels = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-08-12_3_3Spp_B", "ID"] , pos = 3 )

HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-08-12_3_3Spp_B" , c("ID" , "Sampling.Date" , "HMR.Series", "CO2.mg.m3") ] 


# ID Sampling.Date          HMR.Series CO2.mg.m3
# 2087 2116    2021-08-12 2021-08-12_3_3Spp_B  1916.751
# 2088 2117    2021-08-12 2021-08-12_3_3Spp_B  1691.152
# 2089 2118    2021-08-12 2021-08-12_3_3Spp_B  2502.631
# 2090 2119    2021-08-12 2021-08-12_3_3Spp_B  2608.070


###### CO2.mg.m3 data is high throughout the measurement time ???


###### 2021-08-19_2_Clover_A ######

plot(CO2.mg.m3 ~ Sampling.Time , 
     
     data = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-08-19_2_Clover_A" , ] )

text( x = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-08-19_2_Clover_A" , "Sampling.Time"],
      
      y = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-08-19_2_Clover_A", "CO2.mg.m3" ],
      
      labels = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-08-19_2_Clover_A", "ID"] , pos = 3 )

HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-08-19_2_Clover_A" , c("ID" , "Sampling.Date" , "HMR.Series", "CO2.mg.m3") ] 


# ID Sampling.Date            HMR.Series CO2.mg.m3
# 2215 2245    2021-08-19 2021-08-19_2_Clover_A  1500.731
# 2216 2246    2021-08-19 2021-08-19_2_Clover_A  3679.543
# 2217 2247    2021-08-19 2021-08-19_2_Clover_A  4874.756
# 2218 2248    2021-08-19 2021-08-19_2_Clover_A 10086.717

#####  OK ##########################



###### 2021-09-02_4_3Spp_A ######

plot(CO2.mg.m3 ~ Sampling.Time , 
     
     data = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-09-02_4_3Spp_A" , ] )

text( x = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-09-02_4_3Spp_A" , "Sampling.Time"],
      
      y = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-09-02_4_3Spp_A", "N2O.mg.m3" ],
      
      labels = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-09-02_4_3Spp_A", "ID"] , pos = 3 )

HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-09-02_4_3Spp_A" , c("ID" , "Sampling.Date" , "HMR.Series", "CO2.mg.m3") ] 



# ID Sampling.Date          HMR.Series CO2.mg.m3
# 2440 2472    2021-09-02 2021-09-02_4_3Spp_A  3851.952
# 2441 2473    2021-09-02 2021-09-02_4_3Spp_A  1004.453
# 2442 2474    2021-09-02 2021-09-02_4_3Spp_A  1599.990
# 2443 2475    2021-09-02 2021-09-02_4_3Spp_A  1619.507

##### CO2.mg.m3 data is high throughout the measurement time ???######################



###### 2021-09-17_3_Clover_A ######

plot(CO2.mg.m3 ~ Sampling.Time , 
     
     data = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-09-17_3_Clover_A" , ] )

text( x = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-09-17_3_Clover_A" , "Sampling.Time"],
      
      y = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-09-17_3_Clover_A", "CO2.mg.m3" ],
      
      labels = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-09-17_3_Clover_A", "ID"] , pos = 3 )

HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-09-17_3_Clover_A" , c("ID" , "Sampling.Date" , "HMR.Series", "CO2.mg.m3") ] 

# ID Sampling.Date            HMR.Series CO2.mg.m3
# 2570 2604    2021-09-17 2021-09-17_3_Clover_A  2549.268
# 2571 2605    2021-09-17 2021-09-17_3_Clover_A  2583.861
# 2572 2606    2021-09-17 2021-09-17_3_Clover_A  2952.624
# 2573 2607    2021-09-17 2021-09-17_3_Clover_A  3179.859

##### OK #####


###### 2021-09-02_4_3Spp_A ######

plot(CO2.mg.m3 ~ Sampling.Time , 
     
     data = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-09-02_4_3Spp_A" , ] )

text( x = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-09-02_4_3Spp_A" , "Sampling.Time"],
      
      y = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-09-02_4_3Spp_A", "CO2.mg.m3" ],
      
      labels = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-09-02_4_3Spp_A", "ID"] , pos = 3 )

HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-09-02_4_3Spp_A" , c("ID" , "Sampling.Date" , "HMR.Series", "CO2.mg.m3") ] 


# ID Sampling.Date          HMR.Series CO2.mg.m3
# 2440 2472    2021-09-02 2021-09-02_4_3Spp_A  3851.952
# 2441 2473    2021-09-02 2021-09-02_4_3Spp_A  1004.453
# 2442 2474    2021-09-02 2021-09-02_4_3Spp_A  1599.990
# 2443 2475    2021-09-02 2021-09-02_4_3Spp_A  1619.507


##### Extremely high values throught the series ???


###### 2021-09-17_3_Clover_A ######

plot(CO2.mg.m3 ~ Sampling.Time , 
     
     data = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-09-17_3_Clover_A" , ] )

text( x = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-09-17_3_Clover_A" , "Sampling.Time"],
      
      y = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-09-17_3_Clover_A", "CO2.mg.m3" ],
      
      labels = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-09-17_3_Clover_A", "ID"] , pos = 3 )

HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-09-17_3_Clover_A" , c("ID" , "Sampling.Date" , "HMR.Series", "CO2.mg.m3") ] 

# ID Sampling.Date            HMR.Series CO2.mg.m3
# 2570 2604    2021-09-17 2021-09-17_3_Clover_A  2549.268
# 2571 2605    2021-09-17 2021-09-17_3_Clover_A  2583.861
# 2572 2606    2021-09-17 2021-09-17_3_Clover_A  2952.624
# 2573 2607    2021-09-17 2021-09-17_3_Clover_A  3179.859


##### Extremely high values at the start of the series , But series ok otherwise #####



###### 2021-09-29_2_Trit_B ######

plot(CO2.mg.m3 ~ Sampling.Time , 
     
     data = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-09-29_2_Trit_B" , ] )

text( x = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-09-29_2_Trit_B" , "Sampling.Time"],
      
      y = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-09-29_2_Trit_B", "CO2.mg.m3" ],
      
      labels = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-09-29_2_Trit_B", "ID"] , pos = 3 )

HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-09-29_2_Trit_B" , c("ID" , "Sampling.Date" , "HMR.Series", "CO2.mg.m3") ] 

# ID Sampling.Date          HMR.Series CO2.mg.m3
# 2658 2692    2021-09-29 2021-09-29_2_Trit_B  2797.543
# 2659 2693    2021-09-29 2021-09-29_2_Trit_B  1207.755
# 2660 2694    2021-09-29 2021-09-29_2_Trit_B  1646.749
# 2661 2695    2021-09-29 2021-09-29_2_Trit_B  1932.691
# 


##### T0 seems to be t45 instead data, data looks good otherwise #####

T0.Outliers.2021[ c("ID" , "Sampling.Date" , "HMR.Series", "CO2.mg.m3") ]


###### 2021-09-29_2_Clover_D ######

plot(CO2.mg.m3 ~ Sampling.Time , 
     
     data = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-09-29_2_Clover_D" , ] )

text( x = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-09-29_2_Clover_D" , "Sampling.Time"],
      
      y = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-09-29_2_Clover_D", "CO2.mg.m3" ],
      
      labels = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-09-29_2_Clover_D", "ID"] , pos = 3 )

HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-09-29_2_Clover_D" , c("ID" , "Sampling.Date" , "HMR.Series", "CO2.mg.m3") ] 


# ID Sampling.Date            HMR.Series CO2.mg.m3
# 2689 2723    2021-09-29 2021-09-29_2_Clover_D  3153.474
# 2690 2724    2021-09-29 2021-09-29_2_Clover_D  1149.890
# 2691 2725    2021-09-29 2021-09-29_2_Clover_D  1415.292
# 2692 2726    2021-09-29 2021-09-29_2_Clover_D  1523.677


######## First data point is very high, and afterwards there is very little increase and low concentrations


T0.Outliers.2021[ c("ID" , "Sampling.Date" , "HMR.Series", "CO2.mg.m3") ]


###### 2021-09-29_3_Clover_A ######

plot(CO2.mg.m3 ~ Sampling.Time , 
     
     data = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-09-29_3_Clover_A" , ] )

text( x = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-09-29_3_Clover_A" , "Sampling.Time"],
      
      y = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-09-29_3_Clover_A", "CO2.mg.m3" ],
      
      labels = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-09-29_3_Clover_A", "ID"] , pos = 3 )

HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-09-29_3_Clover_A" , c("ID" , "Sampling.Date" , "HMR.Series", "CO2.mg.m3") ] 


# ID Sampling.Date            HMR.Series CO2.mg.m3
# 2715 2749    2021-09-29 2021-09-29_3_Clover_A  2433.485
# 2716 2750    2021-09-29 2021-09-29_3_Clover_A  1684.358
# 2717 2751    2021-09-29 2021-09-29_3_Clover_A  2637.095
# 2718 2752    2021-09-29 2021-09-29_3_Clover_A  1972.522



#####  high values at throughout  of the series #####



T0.Outliers.2021[ c("ID" , "Sampling.Date" , "HMR.Series", "CO2.mg.m3") ]


###### 2021-09-29_3_Trit_A ######

plot(CO2.mg.m3 ~ Sampling.Time , 
     
     data = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-09-29_3_Trit_A" , ] )

text( x = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-09-29_3_Trit_A" , "Sampling.Time"],
      
      y = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-09-29_3_Trit_A", "CO2.mg.m3" ],
      
      labels = HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-09-29_3_Trit_A", "ID"] , pos = 3 )

HMR.Data.2021[HMR.Data.2021$HMR.Series == "2021-09-29_3_Trit_A" , c("ID" , "Sampling.Date" , "HMR.Series", "CO2.mg.m3") ] 


# ID Sampling.Date          HMR.Series CO2.mg.m3
# 2693 2727    2021-09-29 2021-09-29_3_Trit_A  1722.020
# 2694 2728    2021-09-29 2021-09-29_3_Trit_A  2154.705
# 2763 2797    2021-09-29 2021-09-29_3_Trit_A  4713.322
# 2772 2806    2021-09-29 2021-09-29_3_Trit_A  1567.416

###########################################################################################################
# After reviewing T0 outliers, the points are out of range and it is justifiable 
# to not used them in the calculation of the variance. Data points removed from the calculation of Sigma02 
###########################################################################################################



Data.sigma02.2021 <- HMR.Data.2021[!HMR.Data.2021$ID %in% T0.Outliers.2021$ID,];


Sigma02.2021.CO2  <- var(Data.sigma02.2021[Data.sigma02.2021$Sampling.Time == 0 , "CO2.mg.m3"] , use = "na.or.complete") ;

Sigma02.n.2021.CO2 <- length(Data.sigma02.2021[Data.sigma02.2021$Sampling.Time == 0 , "CO2.mg.m3"] ) ;

Sigma02.2021.N2O  <- var(Data.sigma02.2021[Data.sigma02.2021$Sampling.Time == 0 , "N2O.mg.m3"] , use = "na.or.complete") ;

Sigma02.n.2021.N2O <- length(Data.sigma02.2021[Data.sigma02.2021$Sampling.Time == 0 , "N2O.mg.m3"] ) ;


browser()

###############################################################################################################
#                           
#                   Collect CO2 HMR comments for the statistical analysis later on
#
###############################################################################################################

str(HMR.Data.2021)

head(HMR.Data.2021)

str(Comments.2021)

HMR.Data.2021.Notes.1 <- merge(Comments.2021, HMR.Data.2021[, c( "ID" , "HMR.Series" )], by = "ID" , all.x = T ) 

names(HMR.Data.2021.Notes.1)[7] <- "Series" ;


str(HMR.Data.2021.Notes.1)

head(HMR.Data.2021.Notes.1)



# Working.Date <- format(Sys.time() , "%Y_%m_%d_%H_%M_%S") ;
# 
# writeLines( text = paste(Sigma02.2021.CO2 , Sigma02.n.2021.CO2,
# 
#                          Sigma02.2021.N2O , Sigma02.n.2021.N2O, sep = ",") ,
# 
#             con = paste0("Sigma_2021_",Working.Date ,".txt" )) ;


####### Pooled Variance 2021 & 2022 ##############
# 
# Sp2 = [(n1-1)S1^2 + (n2-1)S2^2 + ... + (nk-1)Sk^2] / [(n1-1) + (n2-1) +...+ (nk-1) ]
# 
###################################################

#### Read variance from 2022

readLines(con = "Sigma_2022_2026_12_17_20_46_40.txt" , n = -1) 

strsplit( x = readLines(con = "Sigma_2022_2026_12_17_20_46_40.txt" , n = -1) , split = "," )

strsplit( x = readLines(con = "Sigma_2022_2026_12_17_20_46_40.txt" , n = -1) , split = "," )[[1]][1]

Sigma02.2022.CO2 <- as.double(strsplit( x = readLines(con = "Sigma_2022_2026_12_17_20_46_40.txt" , n = -1) , 
                                    
                                    split = "," )[[1]][1]) ;

Sigma02.n.2022.CO2 <- as.integer(strsplit( x = readLines(con = "Sigma_2022_2026_12_17_20_46_40.txt" , n = -1) , 
                                       
                                       split = "," )[[1]][2]) ;

Sigma02.2022.N2O <- as.double(strsplit( x = readLines(con = "Sigma_2022_2026_12_17_20_46_40.txt" , n = -1) , 
                                        
                                        split = "," )[[1]][3]) ;

Sigma02.n.2022.N2O <- as.integer(strsplit( x = readLines(con = "Sigma_2022_2026_12_17_20_46_40.txt" , n = -1) , 
                                           
                                           split = "," )[[1]][4]) ;



Sigma02.all.CO2 <- (((Sigma02.n.2021.CO2 - 1) * Sigma02.2021.CO2) + ( (Sigma02.n.2022.CO2 - 1) * Sigma02.2022.CO2 )) / 
  
  (Sigma02.n.2021.CO2 + Sigma02.n.2022.CO2 - 2) ;


Sigma02.all.N2O <- (((Sigma02.n.2021.N2O - 1) * Sigma02.2021.N2O) + ( (Sigma02.n.2022.N2O - 1) * Sigma02.2022.N2O )) / 
  
  (Sigma02.n.2021.N2O + Sigma02.n.2022.N2O - 2) ;

##############################################################################################################
#                           
#       Write Sigma02.all.CO2 and Sigma02.all.N2O to be available as pfVar for other HRM data
#
###############################################################################################################

# Pfvar <- data.frame(CO2 = Sigma02.all.CO2 , N2O = Sigma02.all.N2O ) ;
# 
# Pfvar
# 
# Working.Date <- format(Sys.time() , "%Y_%m_%d_%H_%M_%S") ;
# 
# write.csv(x = Pfvar, file = paste0("C:\\Users\\frm10\\OneDrive - The Pennsylvania State University\\",
# 
# "Current_Projects\\CCC Based Experiments\\StrategicTillage_NitrogenLosses_OrganicCoverCrops\\" ,
# 
# "DataAnalysis\\RCode\\GCResultsAnalysis\\FluxDataAnalysisResults\\Pfvar","_",
# 
# Working.Date , ".csv") , row.names = F ) ;



###############################################################################################################
#                           
#                               Writing out data series for HMR
#
###############################################################################################################


# Working.Date <- format(Sys.time() , "%Y_%m_%d_%H_%M_%S") ;
# 
# write.csv(x = Gas.Series.2021.N2O, file = paste0("C:\\Users\\frm10\\OneDrive - The Pennsylvania State University\\",
# 
# "Current_Projects\\CCC Based Experiments\\StrategicTillage_NitrogenLosses_OrganicCoverCrops\\" ,
# 
# "DataAnalysis\\RCode\\GCResultsAnalysis\\FluxDataAnalysisResults\\Gas_Series_2021_N2O","_",
# 
# Working.Date , ".csv") , row.names = F )
# 
# 
# 
# write.csv(x = Gas.Series.2021.CO2, file = paste0("C:\\Users\\frm10\\OneDrive - The Pennsylvania State University\\",
# 
#                                                  "Current_Projects\\CCC Based Experiments\\StrategicTillage_NitrogenLosses_OrganicCoverCrops\\" ,
# 
#                                                  "DataAnalysis\\RCode\\GCResultsAnalysis\\FluxDataAnalysisResults\\Gas_Series_2021_CO2","_",
# 
#                                                  Working.Date , ".csv") , row.names = F )
# 

###############################################################################################################
#                          Calculate CO2 flux with the HMR package
###############################################################################################################


read.table(file = "Gas_Series_2021_CO2_2026_12_11_20_05_22.csv", header = T, sep = ",")


str(read.csv(file = "Gas_Series_2021_CO2_2026_12_11_20_05_22.csv", header = T, sep = ","))

read.table(file = "Pfvar_2026_12_17_20_54_35.csv", header = T, sep = ",")

Pfvar <- read.table(file = "Pfvar_2026_12_17_20_54_35.csv", header = T, sep = ",")

Pfvar$CO2

Pfvar$N2O

# With RStudio, HMR in interactive mode (FollowHMR=FALSE) is not supported by the standard GUI,
# but by the X11() GUI. Interactive mode is also supported by the standard R GUI.
# initilalize and open a X11() graphical device

browser()

# Gas.HRM.Results.2021.CO2 <- HMR(filename = "Gas_Series_2021_CO2_2026_12_11_20_05_22.csv", dec = "." , sep = ",", SatPct = NA,
# 
#                                 SatTimeMin = NA, pfvar = Pfvar$CO2, pfalpha = 0.05,  LR.always = T , FollowHMR = T,
# 
#                                 IfNoValidHMR = 'LR', IfNoFlux = 'No flux',  IfNoSignal = 'No flux') ;
# 
# # Results are written in the csv file named HRM - "Series data file name"


Gas.HRM.Results.2021.CO2.T <- read.table(file = "HMR - Gas_Series_2021_CO2_2026_12_11_20_05_22.csv", header = T, sep = ",") ;

Gas.HRM.Results.2021.CO2.T[which(is.na(Gas.HRM.Results.2021.CO2.T$Series)),]

str(Gas.HRM.Results.2021.CO2.T)

plot(Gas.HRM.Results.2021.CO2.T$LR.f0)


###### Add plot number and location #

str(HMR.Data.2021)

names(HMR.Data.2021)[13] <- "Series";


Gas.HRM.Results.2021.CO2 <- merge(Gas.HRM.Results.2021.CO2.T , HMR.Data.2021 , by = "Series" , all.x = T ) ;


###############################################################################################################
#                           
#                   Collect CO2 HMR comments for the statistical analysis later on
#
###############################################################################################################

str(HMR.Data.2021.Notes.1)

str(Gas.HRM.Results.2021.CO2)


Gas.HRM.Results.2021.CO2[ , c("Series" , "Warning" , "Prefilter") ]

HMR.Data.2021.Notes.2 <- merge(HMR.Data.2021.Notes.1 , 
                               
                               Gas.HRM.Results.2021.CO2[ , c("Series" , "Warning" , "Prefilter" , "LR.Warning") ],
                               
                               by = "Series" , all.x = T) ;

names(HMR.Data.2021.Notes.2)

names(HMR.Data.2021.Notes.2)[c(8 , 9 , 10)] <- c("Warning.CO2" , "Prefilter.CO2" ,"LR.Warning.CO2") ;



###############################################################################################################
#                           
#                                     Check CO2 HMR results 
#
###############################################################################################################

str(Gas.HRM.Results.2021.CO2)


#### Check NA ####

anyNA(Gas.HRM.Results.2021.CO2$LR.f0)

which(is.na(Gas.HRM.Results.2021.CO2$LR.f0))

Gas.HRM.Results.2021.CO2[which(is.na(Gas.HRM.Results.2021.CO2$LR.f0)) ,]

### All NA are due to "Data error" warning ###


unique(Gas.HRM.Results.2021.CO2$Warning) 

# [1] "None"                                    "Standard error could not be computed"   
# [3] "Data error"                              "No residual degrees of freedom with n=3"




###############################################################################################################
#                           
#                   Check CO2 HMR results with "Data error" Warning and add comments 
#
###############################################################################################################


Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Warning == "Data error" , ]

str(Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Warning == "Data error" , ])

Data.error.2021.CO2 <- Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Warning == "Data error" , "Series"]  ;

# [1] "2021-06-01_1_3Spp_B"   "2021-07-02_2_3Spp_A"   "2021-07-02_2_3Spp_B"   "2021-07-02_2_3Spp_C"  
# [5] "2021-07-02_2_Clover_A" "2021-07-02_2_Clover_B" "2021-07-02_2_Clover_C" "2021-07-02_2_Clover_D"
# [9] "2021-07-02_2_Trit_A"   "2021-07-02_2_Trit_B"   "2021-07-02_2_Trit_C" 



############### "checking Series with Data error"   and add comments ##########

Gas.HRM.Results.2021.CO2$Coment.FM.CO2 <- "None" ;


head(Gas.HRM.Results.2021.CO2)


#### "2021-06-01_1_3Spp_B"   

Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-06-01_1_3Spp_B" , c("Sampling.Time.min" , "CO2.mg.m3" ) ]

plot(CO2.mg.m3 ~ Sampling.Time.min ,
     
     data = Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-06-01_1_3Spp_B" , c("Sampling.Time.min" , "CO2.mg.m3" ) ],
     
     main = "2021-06-01_1_3Spp_B")

plot(N2O.mg.m3 ~ Sampling.Time.min ,
     
     data = Gas.Series.2021.N2O[Gas.Series.2021.N2O$Series == "2021-06-01_1_3Spp_B" , c("Sampling.Time.min" , "N2O.mg.m3" ) ],
     
     main = "2021-06-01_1_3Spp_B")

#### Add coment to the flux data #

Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Series == "2021-06-01_1_3Spp_B" , c("Coment.FM.CO2" ) ] <- "Bad Data" ;

Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Series == "2021-06-01_1_3Spp_B" , ]


### "2021-07-02_2_3Spp_A" #### 


Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-07-02_2_3Spp_A" , c("Sampling.Time.min" , "CO2.mg.m3" ) ]

plot(CO2.mg.m3 ~ Sampling.Time.min , 
     
     data = Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-07-02_2_3Spp_A" , 
                                
                                c("Sampling.Time.min" , "CO2.mg.m3" ) ] , main = "2021-07-02_2_3Spp_A" )

plot(N2O.mg.m3 ~ Sampling.Time.min ,
     
     data = Gas.Series.2021.N2O[Gas.Series.2021.N2O$Series == "2021-07-02_2_3Spp_A" , 
                                
                                c("Sampling.Time.min" , "N2O.mg.m3" ) ] , main = "2021-07-02_2_3Spp_A" )



Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Series == "2021-07-02_2_3Spp_A" , c("Coment.FM.CO2" ) ] <- "Bad Data" ;




### "2021-07-02_2_3Spp_B" 

Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-07-02_2_3Spp_B" , c("Sampling.Time.min" , "CO2.mg.m3" ) ]

plot(CO2.mg.m3 ~ Sampling.Time.min , 
     
     data = Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-07-02_2_3Spp_B" , 
                                
                                c("Sampling.Time.min" , "CO2.mg.m3" ) ] , main = "2021-07-02_2_3Spp_B" )

plot(N2O.mg.m3 ~ Sampling.Time.min ,
     
     data = Gas.Series.2021.N2O[Gas.Series.2021.N2O$Series == "2021-07-02_2_3Spp_B" , 
                                
                                c("Sampling.Time.min" , "N2O.mg.m3" ) ] , main = "2021-07-02_2_3Spp_B" )

Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Series == "2021-07-02_2_3Spp_B" , c("Coment.FM.CO2" ) ] <- "Bad Data" ;




### "2021-07-02_2_3Spp_C"  


Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-07-02_2_3Spp_C" , c("Sampling.Time.min" , "CO2.mg.m3" ) ]

plot(CO2.mg.m3 ~ Sampling.Time.min , 
     
     data = Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-07-02_2_3Spp_C" , 
                                
                                c("Sampling.Time.min" , "CO2.mg.m3" ) ] , main = "2021-07-02_2_3Spp_C" )

plot(N2O.mg.m3 ~ Sampling.Time.min ,
     
     data = Gas.Series.2021.N2O[Gas.Series.2021.N2O$Series == "2021-07-02_2_3Spp_C" , 
                                
                                c("Sampling.Time.min" , "N2O.mg.m3" ) ], main = "2021-07-02_2_3Spp_C" )


Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Series == "2021-07-02_2_3Spp_C" , c("Coment.FM.CO2" ) ] <- "Data OK Use linear" ;



### "2021-07-02_2_Clover_A"

Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-07-02_2_Clover_A" , c("Sampling.Time.min" , "CO2.mg.m3" ) ]

plot(CO2.mg.m3 ~ Sampling.Time.min , 
     
     data = Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-07-02_2_Clover_A" , 
                                
                                c("Sampling.Time.min" , "CO2.mg.m3" ) ] , main = "2021-07-02_2_Clover_A" )

plot(N2O.mg.m3 ~ Sampling.Time.min ,
     
     data = Gas.Series.2021.N2O[Gas.Series.2021.N2O$Series == "2021-07-02_2_Clover_A" , 
                                
                                c("Sampling.Time.min" , "N2O.mg.m3" ) ] , main = "2021-07-02_2_Clover_A" )


Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Series == "2021-07-02_2_Clover_A" , c("Coment.FM.CO2" ) ] <- "Data OK Use linear" ;




### "2021-07-02_2_Clover_B"

Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-07-02_2_Clover_B" , c("Sampling.Time.min" , "CO2.mg.m3" ) ]

plot(CO2.mg.m3 ~ Sampling.Time.min , 
     
     data = Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-07-02_2_Clover_B" , 
                                
                                c("Sampling.Time.min" , "CO2.mg.m3" ) ] , main = "2021-07-02_2_Clover_B" )

plot(N2O.mg.m3 ~ Sampling.Time.min ,
     
     data = Gas.Series.2021.N2O[Gas.Series.2021.N2O$Series == "2021-07-02_2_Clover_B" , 
                                
                                c("Sampling.Time.min" , "N2O.mg.m3" ) ], main = "2021-07-02_2_Clover_B" )


Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Series == "2021-07-02_2_Clover_B" , c("Coment.FM.CO2" ) ] <- "Data OK Use linear" ;


### "2021-07-02_2_Clover_C"

Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-07-02_2_Clover_C" , c("Sampling.Time.min" , "CO2.mg.m3" ) ]

plot(CO2.mg.m3 ~ Sampling.Time.min , 
     
     data = Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-07-02_2_Clover_C" , 
                                
                                c("Sampling.Time.min" , "CO2.mg.m3" ) ] , main = "2021-07-02_2_Clover_C" )

plot(N2O.mg.m3 ~ Sampling.Time.min ,
     
     data = Gas.Series.2021.N2O[Gas.Series.2021.N2O$Series == "2021-07-02_2_Clover_C" , 
                                
                                c("Sampling.Time.min" , "N2O.mg.m3" ) ], main = "2021-07-02_2_Clover_C" )


Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Series == "2021-07-02_2_Clover_C" , c("Coment.FM.CO2" ) ] <- "Data OK Use linear" ;


### "2021-07-02_2_Clover_D"

Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-07-02_2_Clover_D" , c("Sampling.Time.min" , "CO2.mg.m3" ) ]

plot(CO2.mg.m3 ~ Sampling.Time.min , 
     
     data = Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-07-02_2_Clover_D" , 
                                
                                c("Sampling.Time.min" , "CO2.mg.m3" ) ] , main = "2021-07-02_2_Clover_D" )

plot(N2O.mg.m3 ~ Sampling.Time.min ,
     
     data = Gas.Series.2021.N2O[Gas.Series.2021.N2O$Series == "2021-07-02_2_Clover_D" , 
                                
                                c("Sampling.Time.min" , "N2O.mg.m3" ) ], main = "2021-07-02_2_Clover_D" )


Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Series == "2021-07-02_2_Clover_D" , c("Coment.FM.CO2" ) ] <- "Bad Data" ;


### "2021-07-02_2_Trit_A" 

Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-07-02_2_Trit_A" , c("Sampling.Time.min" , "CO2.mg.m3" ) ]

plot(CO2.mg.m3 ~ Sampling.Time.min , 
     
     data = Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-07-02_2_Trit_A" , 
                                
                                c("Sampling.Time.min" , "CO2.mg.m3" ) ] , main = "2021-07-02_2_Trit_A" )

plot(N2O.mg.m3 ~ Sampling.Time.min ,
     
     data = Gas.Series.2021.N2O[Gas.Series.2021.N2O$Series == "2021-07-02_2_Trit_A" ,
                                
                                c("Sampling.Time.min" , "N2O.mg.m3" ) ], main = "2021-07-02_2_Trit_A" )


Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Series == "2021-07-02_2_Trit_A" , c("Coment.FM.CO2" ) ] <- "Data OK Use linear" ;


### "2021-07-02_2_Trit_B"

Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-07-02_2_Trit_B" , c("Sampling.Time.min" , "CO2.mg.m3" ) ]

plot(CO2.mg.m3 ~ Sampling.Time.min , 
     
     data = Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-07-02_2_Trit_B" , 
                                
                                c("Sampling.Time.min" , "CO2.mg.m3" ) ] , main = "2021-07-02_2_Trit_B" )

plot(N2O.mg.m3 ~ Sampling.Time.min ,
     
     data = Gas.Series.2021.N2O[Gas.Series.2021.N2O$Series == "2021-07-02_2_Trit_B" , 
                                
                                c("Sampling.Time.min" , "N2O.mg.m3" ) ], main = "2021-07-02_2_Trit_B" )


Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Series == "2021-07-02_2_Trit_B" , c("Coment.FM.CO2" ) ] <- "Data OK Use linear" ;



### "2021-07-02_2_Trit_C"

Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-07-02_2_Trit_C" , c("Sampling.Time.min" , "CO2.mg.m3" ) ]

plot(CO2.mg.m3 ~ Sampling.Time.min , 
     
     data = Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-07-02_2_Trit_C" , 
                                
                                c("Sampling.Time.min" , "CO2.mg.m3" ) ] , main = "2021-07-02_2_Trit_C" )

plot(N2O.mg.m3 ~ Sampling.Time.min ,
     
     data = Gas.Series.2021.N2O[Gas.Series.2021.N2O$Series == "2021-07-02_2_Trit_C" , 
                                
                                c("Sampling.Time.min" , "N2O.mg.m3" ) ], main = "2021-07-02_2_Trit_C" )

Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Series == "2021-07-02_2_Trit_C" , c("Coment.FM.CO2" ) ] <- "Data OK Use linear" ;


###############################################################################################################
#                           
#                   Check CO2 HMR results with "Standard error could not be computed" Warning and add comments 
#
###############################################################################################################

Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Warning == "Standard error could not be computed" , ]

Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Warning == "Standard error could not be computed" , "Series" ]

# [1] "2021-05-28_1_Trit_B"   "2021-06-01_3_Clover_A" "2021-06-21_1_3Spp_B"  
# [4] "2021-06-23_2_Trit_A"   "2021-07-07_3_3Spp_A"   "2021-07-20_3_Clover_C"
# [7] "2021-08-05_2_Trit_A"   "2021-08-19_2_Trit_B" 


### "2021-05-28_1_Trit_B"

Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-05-28_1_Trit_B" , c("Sampling.Time.min" , "CO2.mg.m3" ) ]

plot(CO2.mg.m3 ~ Sampling.Time.min , 
     
     data = Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-05-28_1_Trit_B" , 
                                
                                c("Sampling.Time.min" , "CO2.mg.m3" ) ] )

plot(N2O.mg.m3 ~ Sampling.Time.min ,
     
     data = Gas.Series.2021.N2O[Gas.Series.2021.N2O$Series == "2021-05-28_1_Trit_B" , c("Sampling.Time.min" , "N2O.mg.m3" ) ])


Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Series == "2021-05-28_1_Trit_B" , c("Coment.FM.CO2" ) ] <- "Data OK Use linear" ;


### "2021-06-01_3_Clover_A"

Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-06-01_3_Clover_A" , c("Sampling.Time.min" , "CO2.mg.m3" ) ]

plot(CO2.mg.m3 ~ Sampling.Time.min , 
     
     data = Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-06-01_3_Clover_A" , 
                                
                                c("Sampling.Time.min" , "CO2.mg.m3" ) ] )

plot(N2O.mg.m3 ~ Sampling.Time.min ,
     
     data = Gas.Series.2021.N2O[Gas.Series.2021.N2O$Series == "2021-06-01_3_Clover_A" , c("Sampling.Time.min" , "N2O.mg.m3" ) ])


Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Series == "2021-06-01_3_Clover_A" , c("Coment.FM.CO2" ) ] <- "Data OK Use linear" ;



### "2021-06-21_1_3Spp_B"

Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-06-21_1_3Spp_B" , c("Sampling.Time.min" , "CO2.mg.m3" ) ]

plot(CO2.mg.m3 ~ Sampling.Time.min , 
     
     data = Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-06-21_1_3Spp_B" , 
                                
                                c("Sampling.Time.min" , "CO2.mg.m3" ) ] )

plot(N2O.mg.m3 ~ Sampling.Time.min ,
     
     data = Gas.Series.2021.N2O[Gas.Series.2021.N2O$Series == "2021-06-21_1_3Spp_B" , c("Sampling.Time.min" , "N2O.mg.m3" ) ])


Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Series == "2021-06-21_1_3Spp_B" , c("Coment.FM.CO2" ) ] <- "Data OK Use linear" ;



### "2021-06-23_2_Trit_A"

Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-06-23_2_Trit_A" , c("Sampling.Time.min" , "CO2.mg.m3" ) ]

plot(CO2.mg.m3 ~ Sampling.Time.min , 
     
     data = Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-06-23_2_Trit_A" , 
                                
                                c("Sampling.Time.min" , "CO2.mg.m3" ) ] )

plot(N2O.mg.m3 ~ Sampling.Time.min ,
     
     data = Gas.Series.2021.N2O[Gas.Series.2021.N2O$Series == "2021-06-23_2_Trit_A" , c("Sampling.Time.min" , "N2O.mg.m3" ) ])


Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Series == "2021-06-23_2_Trit_A" , c("Coment.FM.CO2" ) ] <- "Bad Data" ;


### "2021-07-07_3_3Spp_A"

Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-07-07_3_3Spp_A" , c("Sampling.Time.min" , "CO2.mg.m3" ) ]

plot(CO2.mg.m3 ~ Sampling.Time.min , 
     
     data = Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-07-07_3_3Spp_A" , 
                                
                                c("Sampling.Time.min" , "CO2.mg.m3" ) ] )

plot(N2O.mg.m3 ~ Sampling.Time.min ,
     
     data = Gas.Series.2021.N2O[Gas.Series.2021.N2O$Series == "2021-07-07_3_3Spp_A" , c("Sampling.Time.min" , "N2O.mg.m3" ) ])


Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Series == "2021-07-07_3_3Spp_A" , c("Coment.FM.CO2" ) ] <- "Bad Data" ;



### "2021-07-20_3_Clover_C"

Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-07-20_3_Clover_C" , c("Sampling.Time.min" , "CO2.mg.m3" ) ]

plot(CO2.mg.m3 ~ Sampling.Time.min , 
     
     data = Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-07-20_3_Clover_C" , 
                                
                                c("Sampling.Time.min" , "CO2.mg.m3" ) ] )

plot(N2O.mg.m3 ~ Sampling.Time.min ,
     
     data = Gas.Series.2021.N2O[Gas.Series.2021.N2O$Series == "2021-07-20_3_Clover_C" , c("Sampling.Time.min" , "N2O.mg.m3" ) ])


Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Series == "2021-07-20_3_Clover_C" , c("Coment.FM.CO2" ) ] <- "Data OK Use linear" ;


### "2021-08-05_2_Trit_A"

Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-08-05_2_Trit_A" , c("Sampling.Time.min" , "CO2.mg.m3" ) ]

plot(CO2.mg.m3 ~ Sampling.Time.min , 
     
     data = Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-08-05_2_Trit_A" , 
                                
                                c("Sampling.Time.min" , "CO2.mg.m3" ) ] )

plot(N2O.mg.m3 ~ Sampling.Time.min ,
     
     data = Gas.Series.2021.N2O[Gas.Series.2021.N2O$Series == "2021-08-05_2_Trit_A" , c("Sampling.Time.min" , "N2O.mg.m3" ) ])


Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Series == "2021-08-05_2_Trit_A" , c("Coment.FM.CO2" ) ] <- "Data OK Use linear" ;


### "2021-08-19_2_Trit_B"

Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-08-19_2_Trit_B" , c("Sampling.Time.min" , "CO2.mg.m3" ) ]

plot(CO2.mg.m3 ~ Sampling.Time.min , 
     
     data = Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-08-19_2_Trit_B" , 
                                
                                c("Sampling.Time.min" , "CO2.mg.m3" ) ] )

plot(N2O.mg.m3 ~ Sampling.Time.min ,
     
     data = Gas.Series.2021.N2O[Gas.Series.2021.N2O$Series == "2021-08-19_2_Trit_B" , c("Sampling.Time.min" , "N2O.mg.m3" ) ])


Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Series == "2021-08-19_2_Trit_B" , c("Coment.FM.CO2" ) ] <- "Data OK Use linear" ;




###############################################################################################################
#                           
#                   Check CO2 HMR results with "No residual degrees of freedom with n=3" Warning and add comments 
#
###############################################################################################################

Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Warning == "No residual degrees of freedom with n=3" , ]

Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Warning == "No residual degrees of freedom with n=3" , "Series"]  ;

# [1] "2021-06-01_2_3Spp_A"   "2021-06-01_3_Trit_A"   "2021-06-01_4_Clover_C"
# [4] "2021-06-01_4_Trit_B"   "2021-06-21_3_Trit_C"   "2021-06-29_2_Clover_B"
# [7] "2021-06-29_2_Trit_A"   "2021-06-29_3_Clover_A" "2021-06-29_3_Clover_C"
# [10] "2021-07-02_1_Clover_C" "2021-07-02_3_Trit_B"   "2021-07-20_4_Trit_A"  
# [13] "2021-08-05_1_Clover_D" "2021-08-12_4_Trit_C"   "2021-09-02_1_Trit_C"  
# [16] "2021-09-17_1_3Spp_B"   "2021-09-17_1_Trit_C"   "2021-09-29_1_3Spp_A" 


n3 <- Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Warning == "No residual degrees of freedom with n=3" , "Series"]  ;

i = n3[1]

for (i in n3)  {
  
  Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == i , c("Sampling.Time.min" , "CO2.mg.m3" ) ]
  
  plot(CO2.mg.m3 ~ Sampling.Time.min , 
       
       data = Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == i , 
                                  
                                  c("Sampling.Time.min" , "CO2.mg.m3" ) ], main = i )
  
  plot(N2O.mg.m3 ~ Sampling.Time.min ,
       
       data = Gas.Series.2021.N2O[Gas.Series.2021.N2O$Series == i, 
                                  
                                  c("Sampling.Time.min" , "N2O.mg.m3" ) ] , main = i)
  
  
}
rm(i)



##### Series with bad data: only "2021-07-02_3_Trit_B"  #####

Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Series == "2021-07-02_3_Trit_B" , c("Coment.FM.CO2" ) ] <- "Bad Data" ;




###############################################################################################################
#                           
#                   Check CO2 HMR results with Prefilter "Noise" 
#
###############################################################################################################

unique(Gas.HRM.Results.2021.CO2$Prefilter) 

# "Signal" "None"   "Noise" 

Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Prefilter == "Noise",]


Noise <- Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Prefilter == "Noise" , "Series"]  ;

j = Noise[1]

for (j in Noise)  {
  
  Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == j , c("Sampling.Time.min" , "CO2.mg.m3" ) ]
  
  plot(CO2.mg.m3 ~ Sampling.Time.min , 
       
       data = Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == j , 
                                  
                                  c("Sampling.Time.min" , "CO2.mg.m3" ) ], main = j )
  
  plot(N2O.mg.m3 ~ Sampling.Time.min ,
       
       data = Gas.Series.2021.N2O[Gas.Series.2021.N2O$Series == j, 
                                  
                                  c("Sampling.Time.min" , "N2O.mg.m3" ) ] , main = j)
  
  
}

rm(j)

##### Data with noise prefilter has no flux or bad data ####



###############################################################################################################
#                           
#                   Check CO2 HMR results with LR.Warning ""Data error"" 
#
###############################################################################################################

unique(Gas.HRM.Results.2021.CO2$LR.Warning)

#"None"       "Data error" "C0<=0"  

Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$LR.Warning == "C0<=0","Series"]

#[1] "2021-09-17_4_3Spp_B"

Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-09-17_4_3Spp_B" , c("Sampling.Time.min" , "CO2.mg.m3" ) ]

plot(CO2.mg.m3 ~ Sampling.Time.min , 
     
     data = Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-09-17_4_3Spp_B" , 
                                
                                c("Sampling.Time.min" , "CO2.mg.m3" ) ], main = "2021-09-17_4_3Spp_B" )

plot(N2O.mg.m3 ~ Sampling.Time.min ,
     
     data = Gas.Series.2021.N2O[Gas.Series.2021.N2O$Series == "2021-09-17_4_3Spp_B", 
                                
                                c("Sampling.Time.min" , "N2O.mg.m3" ) ] , main = "2021-09-17_4_3Spp_B")


Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Series == "2021-09-17_4_3Spp_B" , c("Coment.FM.CO2" ) ] <- "Data OK Use linear" ;



browser()

###############################################################################################################
#                           
#                   Collect CO2 HMR comments for the statistical analysis later on
#
###############################################################################################################

str(HMR.Data.2021.Notes.2)

str(Gas.HRM.Results.2021.CO2)




HMR.Data.2021.Notes.3 <- merge(HMR.Data.2021.Notes.2 , Gas.HRM.Results.2021.CO2[ , c("Series" , "Coment.FM.CO2") ],
                               
                               by = "Series" , all.x = T) ;

str(HMR.Data.2021.Notes.3)

names(HMR.Data.2021.Notes.3)[11] <- "Coment.FM.CO2.1" ;


###############################################################################################################
#                           
#                                 Complete CO2 HMR Results 
#
###############################################################################################################

str(Gas.HRM.Results.2021.CO2)

which(!Gas.HRM.Results.2021.CO2$Coment.FM.CO2 == "None", )

Gas.HRM.Results.2021.CO2[which(!Gas.HRM.Results.2021.CO2$Coment.FM.CO2 == "None") , ]

Gas.HRM.Results.2021.CO2[which(!Gas.HRM.Results.2021.CO2$Coment.FM.CO2 == "None") , c("Series" , "Warning" ,"Coment.FM.CO2") ]

# Series                                 Warning                       Coment.FM.CO2
# 9     2021-05-28_1_Trit_B    Standard error could not be computed                  Data OK Use linear
# 22    2021-06-01_1_3Spp_B                              Data error Only two data points in this series
# 44  2021-06-01_3_Clover_A    Standard error could not be computed                  Data OK Use linear
# 180   2021-06-21_1_3Spp_B    Standard error could not be computed                  Data OK Use linear
# 234   2021-06-23_2_Trit_A    Standard error could not be computed                            Bad Data
# 305   2021-07-02_2_3Spp_A                              Data error                            
# 306   2021-07-02_2_3Spp_B                              Data error                            Bad Data
# 307   2021-07-02_2_3Spp_C                              Data error                  Data OK Use linear
# 308 2021-07-02_2_Clover_A                              Data error                  Data OK Use linear
# 309 2021-07-02_2_Clover_B                              Data error                  Data OK Use linear
# 310 2021-07-02_2_Clover_C                              Data error                  Data OK Use linear
# 311 2021-07-02_2_Clover_D                              Data error                            Bad Data
# 312   2021-07-02_2_Trit_A                              Data error                  Data OK Use linear
# 313   2021-07-02_2_Trit_B                              Data error                  Data OK Use linear
# 314   2021-07-02_2_Trit_C                              Data error                  Data OK Use linear
# 322   2021-07-02_3_Trit_B No residual degrees of freedom with n=3                            Bad Data
# 334   2021-07-07_3_3Spp_A    Standard error could not be computed                            Bad Data
# 419 2021-07-20_3_Clover_C    Standard error could not be computed                  Data OK Use linear
# 490   2021-08-05_2_Trit_A    Standard error could not be computed                  Data OK Use linear
# 571   2021-08-19_2_Trit_B    Standard error could not be computed                  Data OK Use linear
# 664   2021-09-17_4_3Spp_B                                    None                  Data OK Use linear


#### Series to be removed for "Bad Data"

Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Coment.FM.CO2 == "Bad Data" , "Series" ] 

HRM.Results.2021.CO2.Bad.Data <- Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Coment.FM.CO2 == "Bad Data" , "Series" ] 

str(HRM.Results.2021.CO2.Bad.Data)

str(Gas.HRM.Results.2021.CO2[!Gas.HRM.Results.2021.CO2$Coment.FM.CO2 == "Bad Data" , "Series" ])


Gas.HRM.Results.2021.CO2.R1 <- Gas.HRM.Results.2021.CO2[!Gas.HRM.Results.2021.CO2$Series %in% 
                                                          
                                                          HRM.Results.2021.CO2.Bad.Data, ] ;

str(Gas.HRM.Results.2021.CO2.R1)

Gas.HRM.Results.2021.CO2 <- Gas.HRM.Results.2021.CO2.R1 ;

rm(Gas.HRM.Results.2021.CO2.R1 )

str(Gas.HRM.Results.2021.CO2)

#### check ###

Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Warning == "Bad Data", "Series"]



#### Series that need to be calculated manually ####    



### Add Column for Manual Calculation ###

Gas.HRM.Results.2021.CO2[which(is.na(Gas.HRM.Results.2021.CO2$LR.f0)) , ]

Gas.HRM.Results.2021.CO2$Manual.LR.f0 <- NA ;


Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Coment.FM.CO2 == "Data OK Use linear" , "Series" ]

HRM.Results.2021.CO2.Manual <- Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Coment.FM.CO2 ==
                                                          
                                                          "Data OK Use linear" , "Series" ] ;
# m = HRM.Results.2021.CO2.Manual[1]

for (m in HRM.Results.2021.CO2.Manual) {
  
  print(Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == m , c("Series" , "Sampling.Time.min" , "CO2.mg.m3" ) ])
  
  plot(CO2.mg.m3 ~ Sampling.Time.min,
       
       data = Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == m , c("Sampling.Time.min" , "CO2.mg.m3" ) ],
       
       main = m)
  
  Manual.LR <- lm(CO2.mg.m3 ~ Sampling.Time.min, 
     
     data = Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == m , c("Sampling.Time.min" , "CO2.mg.m3" ) ]) ;
  
  abline(coef = coefficients(Manual.LR ))
  
  text.y <- mean(Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == m,"CO2.mg.m3" ]) ;
  
  text( x = 15 , y = text.y,  labels = paste0(round(coefficients(Manual.LR )[1]) , " + " , 
                                               
                                               round(coefficients(Manual.LR )[2]), " => ", 
                                              
                                               signif(coefficients(Manual.LR )[2] * 
                                                      
                                                      (Chamber.Dimensions[Chamber.Dimensions$DIMENSION == "Volume" , "VALUE.m"] / 
                                                       
                                                       Chamber.Dimensions[Chamber.Dimensions$DIMENSION == "Surface.Area" , "VALUE.m"]),4)))
                                              
                                            
  
  Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Series == m , "Manual.LR.f0"] <- 
    
    coefficients(Manual.LR )[2] * (Chamber.Dimensions[Chamber.Dimensions$DIMENSION == "Volume" , "VALUE.m"] / 
                                     
                                     Chamber.Dimensions[Chamber.Dimensions$DIMENSION == "Surface.Area" , "VALUE.m"])
  
    
    

 rm(Manual.LR , text.y )

}

rm(m)

Gas.HRM.Results.2021.CO2$Manual.LR.f0 



#### other series that need to be calculated manually #### 

Gas.HRM.Results.2021.CO2[!Gas.HRM.Results.2021.CO2$Coment.FM.CO2 == "None" & 
                           
                           !Gas.HRM.Results.2021.CO2$Coment.FM.CO2 == "Data OK Use linear" ,
                         
                         "Series" ]


browser()

###############################################################################################################
#                          Calculate N2O flux with the HMR package
###############################################################################################################



read.table(file = "Gas_Series_2021_N2O_2026_12_11_20_05_22.csv", header = F, sep = ",")


str(read.csv(file = "Gas_Series_2021_N2O_2026_12_11_20_05_22.csv", header = T, sep = ","))

Pfvar

Pfvar$CO2

Pfvar$N2O


# With RStudio, HMR in interactive mode (FollowHMR=FALSE) is not supported by the standard GUI,
# but by the X11() GUI. Interactive mode is also supported by the standard R GUI.
# initilalize and open a X11() graphical device


# Gas.HRM.Results.2021.N2O <- HMR(filename = "Gas_Series_2021_N2O_2026_12_11_20_05_22.csv", dec = "." , sep = ",", SatPct = NA,
# 
#                                 SatTimeMin = NA, pfvar = Pfvar$N2O, pfalpha = 0.05,  LR.always = T , FollowHMR = T,
# 
#                                 IfNoValidHMR = 'LR', IfNoFlux = 'No flux',  IfNoSignal = 'No flux') ;

# Results are written in the csv file named HRM - "Series data file name"

read.table(file = "HMR - Gas_Series_2021_N2O_2026_12_11_20_05_22.csv", header = T, sep = ",")

Gas.HRM.Results.2021.N2O.T <- read.table(file = "HMR - Gas_Series_2021_N2O_2026_12_11_20_05_22.csv", header = T, sep = ",")

str(Gas.HRM.Results.2021.N2O.T)

plot(Gas.HRM.Results.2021.N2O.T$LR.f0)

str(HMR.Data.2021)

###### Add plot number and location #

str(HMR.Data.2021)


Gas.HRM.Results.2021.N2O <- merge(Gas.HRM.Results.2021.N2O.T , HMR.Data.2021 , by = "Series" , all.x = T ) ;


#browser()


###############################################################################################################
#                           
#                   Collect N2O HMR comments for the statistical analysis later on
#
###############################################################################################################

str(HMR.Data.2021.Notes.3)

str(Gas.HRM.Results.2021.N2O)

names(Gas.HRM.Results.2021.N2O)




HMR.Data.2021.Notes.4 <- merge(HMR.Data.2021.Notes.3 , Gas.HRM.Results.2021.N2O[ , c("Series" ,"Warning", "Prefilter" , "LR.Warning" ) ],
                               
                               by = "Series" , all.x = T) ;


str(HMR.Data.2021.Notes.4)

names(HMR.Data.2021.Notes.4)

names(HMR.Data.2021.Notes.4)[c(12 , 13, 14)] <- c("Warning.N2O" ,  "Prefilter.N2O" , "LR.Warning.N2O" ) ;




###############################################################################################################
#                           
#                                     Check N2O HMR results 
#
###############################################################################################################


str(Gas.HRM.Results.2021.N2O)

unique(Gas.HRM.Results.2021.N2O$Warning) 

# [1] "None"                                    "Standard error could not be computed"   
# [3] "Data error"                              "No residual degrees of freedom with n=3"


###############################################################################################################
#                           
#                   Check N2O HMR results with "Data error" Warning and add comments 
#
###############################################################################################################

Gas.HRM.Results.2021.N2O$Coment.FM.N2O <- "None" ;


Gas.HRM.Results.2021.N2O[Gas.HRM.Results.2021.N2O$Warning == "Data error" , ]

# [1] "2021-06-01_1_3Spp_B"   "2021-07-02_2_3Spp_A"   "2021-07-02_2_3Spp_B"   "2021-07-02_2_3Spp_C"  
# [5] "2021-07-02_2_Clover_A" "2021-07-02_2_Clover_B" "2021-07-02_2_Clover_C" "2021-07-02_2_Clover_D"
# [9] "2021-07-02_2_Trit_A"   "2021-07-02_2_Trit_B"   "2021-07-02_2_Trit_C"

Data.error.2021.N2O <- Gas.HRM.Results.2021.N2O[Gas.HRM.Results.2021.N2O$Warning == "Data error", "Series"] ;


### check which series has already inspected when doing CO2 HRM  

identical(Data.error.2021.N2O , Data.error.2021.CO2 )

# [1] TRUE

#### All N2O HMR results with "Data error" Warnings are the same as the CO2 HMR results with "Data error" Warnings

#### Some CO2 HMR results with "Data error" Warnings were deleted because of bad data and should be deleted in N2O HMR results

str(Gas.HRM.Results.2021.N2O)

HRM.Results.2021.CO2.Bad.Data


Gas.HRM.Results.2021.N2O[which(Gas.HRM.Results.2021.N2O$Series %in% HRM.Results.2021.CO2.Bad.Data) , "Series"]

str(Gas.HRM.Results.2021.N2O[which(Gas.HRM.Results.2021.N2O$Series %in% HRM.Results.2021.CO2.Bad.Data) , "Series"])

str(Gas.HRM.Results.2021.N2O[which(!Gas.HRM.Results.2021.N2O$Series %in% 
                                     
                                     HRM.Results.2021.CO2.Bad.Data) , "Series"])


Gas.HRM.Results.2021.N2O.R1 <- Gas.HRM.Results.2021.N2O[which(!Gas.HRM.Results.2021.N2O$Series %in% 
                                                                
                                                                HRM.Results.2021.CO2.Bad.Data) , ]  ;

Gas.HRM.Results.2021.N2O <- Gas.HRM.Results.2021.N2O.R1 ;

rm(Gas.HRM.Results.2021.N2O.R1)

####### N2O HMR results with "Data error" Warning from the updated Gas.HRM.Results.2021.N2O  

Gas.HRM.Results.2021.N2O[Gas.HRM.Results.2021.N2O$Warning == "Data error", "Series"] ;

# [1] "2021-07-02_2_3Spp_C"   "2021-07-02_2_Clover_A" "2021-07-02_2_Clover_B" "2021-07-02_2_Clover_C"
# [5] "2021-07-02_2_Trit_A"   "2021-07-02_2_Trit_B"   "2021-07-02_2_Trit_C"  

Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Warning == "Data error", "Coment.FM.CO2"] 


##### The rest of the HMR results with "Data error" Warning are "Data OK Use linear"

Gas.HRM.Results.2021.N2O[Gas.HRM.Results.2021.N2O$Warning == "Data error", 
                         
                         "Coment.FM.N2O"] <- "Data OK Use linear" ;


###############################################################################################################
#                           
#                   Check N2O HMR results with "Standard error could not be computed" Warning and add comments 
#
###############################################################################################################

Gas.HRM.Results.2021.N2O[Gas.HRM.Results.2021.N2O$Warning == "Standard error could not be computed" , ]

Gas.HRM.Results.2021.N2O[Gas.HRM.Results.2021.N2O$Warning == "Standard error could not be computed" ,"Series"]

# [1] "2021-06-29_2_Clover_C"

### check which series has already inspected when doing CO2 HRM  

c("2021-06-29_2_Clover_C") %in% 
  
  Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Warning == "Standard error could not be computed" , "Series" ]


### "2021-06-29_2_Clover_C" is not in CO2 HRM

Gas.Series.2021.N2O[Gas.Series.2021.N2O$Series == "2021-06-29_2_Clover_C", c("Sampling.Time.min" , "N2O.mg.m3" ) ]

plot(N2O.mg.m3 ~ Sampling.Time.min , 
     
     data = Gas.Series.2021.N2O[Gas.Series.2021.N2O$Series == "2021-06-29_2_Clover_C" , 
                                
                                c("Sampling.Time.min" , "N2O.mg.m3" ) ], main = "2021-06-29_2_Clover_C" )

plot(CO2.mg.m3 ~ Sampling.Time.min , 
     
     data = Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-06-29_2_Clover_C" , 
                                
                                c("Sampling.Time.min" , "CO2.mg.m3" ) ], main = "2021-06-29_2_Clover_C" )


### "Data point T45 in this series is clearly wrong. Use linear without T 45" ; 

### add column for manual calculation ###

Gas.HRM.Results.2021.N2O$Manual.LR.f0 <- NA ;

Gas.Series.2021.N2O[Gas.Series.2021.N2O$Series == "2021-06-29_2_Clover_C", c("Series" , "Sampling.Time.min" , "N2O.mg.m3" ) ]

Series.2021_06_29_2_Clover_C <- Gas.Series.2021.N2O[Gas.Series.2021.N2O$Series == "2021-06-29_2_Clover_C",
                                                    
                                                    c("Sampling.Time.min" , "N2O.mg.m3" ) ][1:3,] ;

plot(N2O.mg.m3 ~ Sampling.Time.min,
     
     data = Series.2021_06_29_2_Clover_C,
     
     main = "2021-06-29_2_Clover_C")

Manual.LR <- lm(N2O.mg.m3 ~ Sampling.Time.min, 
                   
                   data = Series.2021_06_29_2_Clover_C) ;

abline(coef = coefficients(Manual.LR ))

text.y <- mean(Series.2021_06_29_2_Clover_C$N2O.mg.m3) ;

text( x = 5 , y = text.y , labels = paste0(signif(coefficients(Manual.LR )[1],4) , " + " , 
                                                     
                                                     signif(coefficients(Manual.LR )[2],4), " => ", 
                                                     
                                                     signif(coefficients(Manual.LR )[2] * 
                                                              
                                                              (Chamber.Dimensions[Chamber.Dimensions$DIMENSION == "Volume" , "VALUE.m"] / 
                                                                 
                                                                 Chamber.Dimensions[Chamber.Dimensions$DIMENSION == "Surface.Area" , "VALUE.m"]),4)))


Gas.HRM.Results.2021.N2O[Gas.HRM.Results.2021.N2O$Series == "2021-06-29_2_Clover_C", "Manual.LR.f0"] <- 
  
  coefficients(Manual.LR )[2] * (Chamber.Dimensions[Chamber.Dimensions$DIMENSION == "Volume" , "VALUE.m"] / 
                                   
                                   Chamber.Dimensions[Chamber.Dimensions$DIMENSION == "Surface.Area" , "VALUE.m"]) ;
  
  
  

Gas.HRM.Results.2021.N2O[Gas.HRM.Results.2021.N2O$Series == "2021-06-29_2_Clover_C", "Coment.FM.N2O"]

rm(Series.2021_06_29_2_Clover_C, Manual.LR)
    
   
###############################################################################################################
#                           
#                   Check N2O HMR results with "No residual degrees of freedom with n=3" Warning and add comments 
#
###############################################################################################################

Gas.HRM.Results.2021.N2O[Gas.HRM.Results.2021.N2O$Warning == "No residual degrees of freedom with n=3" , ]

Gas.HRM.Results.2021.N2O[Gas.HRM.Results.2021.N2O$Warning == "No residual degrees of freedom with n=3" ,"Series"]

# [1] "2021-06-01_2_3Spp_A"   "2021-06-01_3_Trit_A"   "2021-06-01_4_Clover_C" "2021-06-01_4_Trit_B"  
# [5] "2021-06-21_3_Trit_C"   "2021-06-29_2_Clover_B" "2021-06-29_2_Trit_A"   "2021-06-29_3_Clover_A"
# [9] "2021-07-02_1_Clover_C" "2021-07-20_4_Trit_A"   "2021-09-02_2_Clover_C"


### check which series has already inspected when doing CO2 HRM 

identical(Gas.HRM.Results.2021.N2O[Gas.HRM.Results.2021.N2O$Warning == "No residual degrees of freedom with n=3" ,"Series"],
          
          Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Warning == "No residual degrees of freedom with n=3" ,"Series"])

# [1] FALSE

which(!Gas.HRM.Results.2021.N2O[Gas.HRM.Results.2021.N2O$Warning == "No residual degrees of freedom with n=3" ,"Series"] %in%
        
        Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Warning == "No residual degrees of freedom with n=3" ,"Series"])


Gas.HRM.Results.2021.N2O[Gas.HRM.Results.2021.N2O$Warning == "No residual degrees of freedom with n=3" ,"Series"][11] 

### "2021-09-02_2_Clover_C" ### 
### data series LR.f0 was calculated manually above ###

Gas.HRM.Results.2021.N2O[Gas.HRM.Results.2021.N2O$Series == "2021-06-29_2_Clover_C", "Coment.FM.N2O"]


###############################################################################################################
#                           
#                   Check N2O HMR results with Prefilter "Noise" 
#
###############################################################################################################

unique(Gas.HRM.Results.2021.N2O$Prefilter) 

# [1] "Signal" "Noise"  "None"

Gas.HRM.Results.2021.N2O[Gas.HRM.Results.2021.N2O$Prefilter == "Noise",]

Gas.HRM.Results.2021.N2O[Gas.HRM.Results.2021.N2O$Prefilter == "Noise", "Series"]


### check which series has already inspected when doing CO2 HRM  


which(Gas.HRM.Results.2021.N2O[Gas.HRM.Results.2021.N2O$Prefilter == "Noise", "Series"] %in%
        
        Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Prefilter == "Noise", "Series"])


which(!Gas.HRM.Results.2021.N2O[Gas.HRM.Results.2021.N2O$Prefilter == "Noise", "Series"] %in%
        
        Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$Prefilter == "Noise", "Series"])

######## Many many series ########


#k = Gas.HRM.Results.2021.N2O[Gas.HRM.Results.2021.N2O$Prefilter == "Noise", "Series"][1]

for (k in Gas.HRM.Results.2021.N2O[Gas.HRM.Results.2021.N2O$Prefilter == "Noise", "Series"]) {
  
 print(Gas.Series.2021.N2O[Gas.Series.2021.N2O$Series == k , c("Series" ,"Sampling.Time.min" , "N2O.mg.m3" ) ])
  
  plot(N2O.mg.m3 ~ Sampling.Time.min , 
       
       data = Gas.Series.2021.N2O[Gas.Series.2021.N2O$Series == k , 
                                  
                                  c("Sampling.Time.min" , "N2O.mg.m3" ) ], main = k )
  
  plot(CO2.mg.m3 ~ Sampling.Time.min ,
       
       data = Gas.Series.2021.CO2[Gas.Series.2021.N2O$Series == k, 
                                  
                                  c("Sampling.Time.min" , "CO2.mg.m3" ) ] , main = k)
  
#  browser()
  
}

rm(k)

# l = "2021-06-04_1_Trit_A"

### Series that might not be noise #####

for (l in c("2021-06-04_1_Trit_A" , "2021-06-21_3_Trit_B" , "2021-06-23_3_Clover_B" , "2021-06-23_3_Trit_C" ,
            
            "2021-06-29_1_Clover_D" , "2021-06-29_3_Trit_A" , "2021-06-29_3_Trit_B" , "2021-06-29_3_Trit_C",
            
            "2021-07-07_3_Clover_C" , "2021-07-30_1_3Spp_B" , "2021-07-30_2_Trit_B" , "2021-08-05_1_Clover_B" ,
            
            "2021-08-05_1_Clover_C" , "2021-08-05_2_Clover_A" ,"2021-08-05_3_3Spp_C" , "2021-08-05_4_Clover_A",
            
            "2021-08-12_4_3Spp_B" , "2021-09-17_3_3Spp_C")) {
  
  print(Gas.Series.2021.N2O[Gas.Series.2021.N2O$Series == l , c("Series" ,"Sampling.Time.min" , "N2O.mg.m3" ) ])
  
  plot(CO2.mg.m3 ~ Sampling.Time.min ,
       
       data = Gas.Series.2021.CO2[Gas.Series.2021.N2O$Series == l, 
                                  
                                  c("Sampling.Time.min" , "CO2.mg.m3" ) ] , main = l)
  
  plot(N2O.mg.m3 ~ Sampling.Time.min , 
       
       data = Gas.Series.2021.N2O[Gas.Series.2021.N2O$Series == l , 
                                  
                                  c("Sampling.Time.min" , "N2O.mg.m3" ) ], main = l )
  
  
#  browser()

}
 rm(l)
  
#### all the series are correctly categorized as noise ####


###############################################################################################################
#                           
#                   Check N2O HMR results with LR.Warning "Data error" 
#
###############################################################################################################

unique(Gas.HRM.Results.2021.N2O$LR.Warning)

# [1] "None"       "Data error" "C0<=0"

Gas.HRM.Results.2021.N2O[Gas.HRM.Results.2021.N2O$LR.Warning == "C0<=0",]

Gas.HRM.Results.2021.N2O[Gas.HRM.Results.2021.N2O$LR.Warning == "C0<=0","Series"]

# [1] "2021-06-04_1_3Spp_C"   "2021-06-04_1_Clover_A" "2021-06-14_1_Clover_A" "2021-06-14_1_Clover_C"
# [5] "2021-06-14_3_Clover_B" "2021-06-14_4_Trit_C"   "2021-07-02_4_Clover_A" "2021-07-02_4_Clover_D"
# [9] "2021-07-15_1_Clover_B" "2021-07-15_4_Clover_D"

### check which series has already inspected when doing CO2 HRM 


which(Gas.HRM.Results.2021.N2O[Gas.HRM.Results.2021.N2O$LR.Warning == "C0<=0","Series"] %in%
  
  Gas.HRM.Results.2021.CO2[Gas.HRM.Results.2021.CO2$LR.Warning == "C0<=0","Series"])

### None of the series was identified in the CO2 HMR 

# m = "2021-06-04_1_3Spp_C"

for (m in Gas.HRM.Results.2021.N2O[Gas.HRM.Results.2021.N2O$LR.Warning == "C0<=0","Series"]) {
  
  print(Gas.Series.2021.N2O[Gas.Series.2021.N2O$Series == m , c("Series" ,"Sampling.Time.min" , "N2O.mg.m3" ) ])
  
  
  plot(CO2.mg.m3 ~ Sampling.Time.min ,
       
       data = Gas.Series.2021.CO2[Gas.Series.2021.N2O$Series == m, 
                                  
                                  c("Sampling.Time.min" , "CO2.mg.m3" ) ] , main = m)
  
  plot(N2O.mg.m3 ~ Sampling.Time.min , 
       
       data = Gas.Series.2021.N2O[Gas.Series.2021.N2O$Series == m , 
                                  
                                  c("Sampling.Time.min" , "N2O.mg.m3" ) ], main = m )
  
#  browser()
  
}

rm(m)

### No issues with the Check N2O HMR results with LR.Warning "Data error" ####


###############################################################################################################
#                           
#                   Collect HMR comments for the statistical analysis later on
#
###############################################################################################################

str(HMR.Data.2021.Notes.4)



str(Gas.HRM.Results.2021.N2O)

names(Gas.HRM.Results.2021.N2O)




HMR.Data.2021.Notes.5 <- merge(HMR.Data.2021.Notes.4 , Gas.HRM.Results.2021.N2O[ , c("Series" , "Coment.FM.N2O") ],
                               
                               by = "Series" , all.x = T) ;


str(HMR.Data.2021.Notes.5)

names(HMR.Data.2021.Notes.5)

names(HMR.Data.2021.Notes.5)[15] <- "Coment.FM.N2O.1" ;

str(HMR.Data.2021.Notes.5)

str(Gas.HRM.Results.2021.N2O)




HMR.Data.2021.Notes.6 <- merge(HMR.Data.2021.Notes.5 , Gas.HRM.Results.2021.CO2[ , c("Series" , "Coment.FM.CO2") ],
                               
                               by = "Series" , all.x = T) ;

str(HMR.Data.2021.Notes.6)

names(HMR.Data.2021.Notes.6)[16] <- "Coment.FM.CO2.2" ;



###############################################################################################################
#                           
#                                 Complete N2O HMR Results 
#
###############################################################################################################

str(Gas.HRM.Results.2021.N2O)

Gas.HRM.Results.2021.N2O$Coment.FM.N2O

which(!Gas.HRM.Results.2021.N2O$Coment.FM.N2O == "None", )

Gas.HRM.Results.2021.N2O[which(!Gas.HRM.Results.2021.N2O$Coment.FM.N2O == "None") , ]

Gas.HRM.Results.2021.N2O[which(!Gas.HRM.Results.2021.N2O$Coment.FM.N2O == "None") , c("Series" , "Warning" ,"Coment.FM.N2O") ]


#### Series that need to be calculated manually ####    


Gas.HRM.Results.2021.N2O[Gas.HRM.Results.2021.N2O$Coment.FM.N2O == "Data OK Use linear" , "Series" ]

HRM.Results.2021.N2O.Manual <- Gas.HRM.Results.2021.N2O[Gas.HRM.Results.2021.N2O$Coment.FM.N2O ==
                                                          
                                                          "Data OK Use linear" , "Series" ] ;
n = HRM.Results.2021.N2O.Manual[1]

for (n in HRM.Results.2021.N2O.Manual) {
  
  print(Gas.Series.2021.N2O[Gas.Series.2021.N2O$Series == n , c("Series" , "Sampling.Time.min" , "N2O.mg.m3" ) ])
  
  plot(N2O.mg.m3 ~ Sampling.Time.min,
       
       data = Gas.Series.2021.N2O[Gas.Series.2021.N2O$Series == n , c("Sampling.Time.min" , "N2O.mg.m3" ) ],
       
       main = n)
  
  Manual.LR <- lm(N2O.mg.m3 ~ Sampling.Time.min, 
                     
                     data = Gas.Series.2021.N2O[Gas.Series.2021.N2O$Series == n , c("Sampling.Time.min" , "N2O.mg.m3" ) ]) ;
  
  abline(coef = coefficients(Manual.LR ))
  
  text.y <- mean(Gas.Series.2021.N2O[Gas.Series.2021.N2O$Series == n,"N2O.mg.m3" ]) ;
  
  text( x = 15 , y = text.y,  labels = paste0(signif(coefficients(Manual.LR )[1] ,4) , " + " , 
                                              
                                              signif(coefficients(Manual.LR )[2] ,4), " => ", 
                                              
                                              signif(coefficients(Manual.LR )[2] * 
                                                       
                                                       (Chamber.Dimensions[Chamber.Dimensions$DIMENSION == "Volume" , "VALUE.m"] / 
                                                          
                                                          Chamber.Dimensions[Chamber.Dimensions$DIMENSION == "Surface.Area" , "VALUE.m"]),4)))
  
  
  Gas.HRM.Results.2021.N2O[Gas.HRM.Results.2021.N2O$Series == n , "Manual.LR.f0"] <- coefficients(Manual.LR )[2] * 
    
    (Chamber.Dimensions[Chamber.Dimensions$DIMENSION == "Volume" , "VALUE.m"] / 
       
       Chamber.Dimensions[Chamber.Dimensions$DIMENSION == "Surface.Area" , "VALUE.m"]) ;
    
    



rm(Manual.LR , text.y )

}

rm(n)

Gas.HRM.Results.2021.N2O$Manual.LR.f0 



###############################################################################################################
#
#                                      Check CO2 Flux Data
#    
###############################################################################################################


str(Gas.HRM.Results.2021.CO2)


which(is.na(Gas.HRM.Results.2021.CO2$LR.f0))

Gas.HRM.Results.2021.CO2[which(is.na(Gas.HRM.Results.2021.CO2$LR.f0)) , ]

Gas.HRM.Results.2021.CO2[which(!is.na(Gas.HRM.Results.2021.CO2$Manual.LR.f0)) , ]


plot(Gas.HRM.Results.2021.CO2$LR.f0, col = "blue")

points(Gas.HRM.Results.2021.CO2$Manual.LR.f0, col = "red")

browser()

####### Select Flux Columns CO2 #######

names(Gas.HRM.Results.2021.CO2)

# [1] "Series"          "f0"              "f0.se"           "f0.p"            "f0.lo95"        
# [6] "f0.up95"         "Method"          "Warning"         "Prefilter"       "Prefilter.p"    
# [11] "SatCrit.Warning" "LR.f0"           "LR.f0.se"        "LR.f0.p"         "LR.f0.lo95"     
# [16] "LR.f0.up95"      "LR.Warning"      "ID"              "Sampling.Date"   "BLOCK"          
# [21] "CoverCrop"       "Treatment"       "Sampling.Time"   "Plot"            "Location"       
# [26] "Field.Notes"     "Note"            "CO2.mg.m3"       "N2O.mg.m3"       "Sampling.Date.F"
# [31] "Coment.FM.CO2"   "Manual.LR.f0"

CO2.Flux.2021 <- Gas.HRM.Results.2021.CO2[ , c("Series" , "LR.f0" , "Manual.LR.f0" , "Prefilter" , "Coment.FM.CO2" )] ;

CO2.Flux.2021$Flux.CO2.mg.min.m2 <- CO2.Flux.2021$LR.f0 ;

#### Prefilter noise is 0 flux ####

CO2.Flux.2021[CO2.Flux.2021$Prefilter == "Noise" , "Flux.CO2.mg.min.m2" ] <- 0;

#### check data with Comment.FM.CO2 ####

CO2.Flux.2021[!CO2.Flux.2021$Coment.FM.CO2 == "None",]

CO2.Flux.2021[which(is.na(CO2.Flux.2021$LR.f0)),]

CO2.Flux.2021[which(is.na(CO2.Flux.2021$LR.f0)), "Flux.CO2.mg.min.m2" ] <- CO2.Flux.2021[which(is.na(CO2.Flux.2021$LR.f0)), "Manual.LR.f0" ] ;


CO2.Flux.2021[CO2.Flux.2021$Coment.FM.CO2 == "Data OK Use linear",]

CO2.Flux.2021[CO2.Flux.2021$Coment.FM.CO2 == "Data OK Use linear" , "Flux.CO2.mg.min.m2"] <- 
  
  CO2.Flux.2021[CO2.Flux.2021$Coment.FM.CO2 == "Data OK Use linear","Manual.LR.f0" ] ;

#### Check for NA ####

anyNA(CO2.Flux.2021$Flux.CO2.mg.min.m2)

which(is.na(CO2.Flux.2021$Flux.CO2.mg.min.m2))


#### Check for negative fluxes #####

CO2.Flux.2021[which(CO2.Flux.2021$Flux.CO2.mg.min.m2 < 0) , "Series" ]

# [1] "2021-06-21_2_Clover_A" "2021-08-05_3_Clover_D" "2021-09-02_4_3Spp_A"   "2021-09-29_2_Clover_D"
# [5] "2021-09-29_2_Trit_B"   "2021-09-29_3_Clover_A" "2021-09-29_3_Trit_A"  


####  "2021-06-21_2_Clover_A" #####

Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-06-21_2_Clover_A" , c("Sampling.Time.min" , "CO2.mg.m3" ) ]

plot(CO2.mg.m3 ~ Sampling.Time.min , 
     
     data = Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-06-21_2_Clover_A" , 
                                
                                c("Sampling.Time.min" , "CO2.mg.m3" ) ] )

plot(N2O.mg.m3 ~ Sampling.Time.min ,
     
     data = Gas.Series.2021.N2O[Gas.Series.2021.N2O$Series == "2021-06-21_2_Clover_A" , c("Sampling.Time.min" , "N2O.mg.m3" ) ])

#### Bad data  ###

str(CO2.Flux.2021)

CO2.Flux.2021[CO2.Flux.2021$Series == "2021-06-21_2_Clover_A" , c("Flux.CO2.mg.min.m2" ) ] <- NA ;


####  "2021-08-05_3_Clover_D" #####

Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-08-05_3_Clover_D" , c("Sampling.Time.min" , "CO2.mg.m3" ) ]

plot(CO2.mg.m3 ~ Sampling.Time.min , 
     
     data = Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-08-05_3_Clover_D" , 
                                
                                c("Sampling.Time.min" , "CO2.mg.m3" ) ] )

plot(N2O.mg.m3 ~ Sampling.Time.min ,
     
     data = Gas.Series.2021.N2O[Gas.Series.2021.N2O$Series == "2021-08-05_3_Clover_D" , c("Sampling.Time.min" , "N2O.mg.m3" ) ])

#### Bad data  ###

str(CO2.Flux.2021)

CO2.Flux.2021[CO2.Flux.2021$Series == "2021-08-05_3_Clover_D" , c("Flux.CO2.mg.min.m2" ) ] <- NA ;


####  "2021-09-02_4_3Spp_A" #####

Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-09-02_4_3Spp_A" , c("Sampling.Time.min" , "CO2.mg.m3" ) ]

plot(CO2.mg.m3 ~ Sampling.Time.min , 
     
     data = Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-09-02_4_3Spp_A" , 
                                
                                c("Sampling.Time.min" , "CO2.mg.m3" ) ] )

plot(N2O.mg.m3 ~ Sampling.Time.min ,
     
     data = Gas.Series.2021.N2O[Gas.Series.2021.N2O$Series == "2021-09-02_4_3Spp_A" , c("Sampling.Time.min" , "N2O.mg.m3" ) ])

#### Bad data  ###

str(CO2.Flux.2021)

CO2.Flux.2021[CO2.Flux.2021$Series == "2021-09-02_4_3Spp_A" , c("Flux.CO2.mg.min.m2" ) ] <- NA ;


####  "2021-09-29_2_Clover_D" #####

Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-09-29_2_Clover_D" , c("Sampling.Time.min" , "CO2.mg.m3" ) ]

plot(CO2.mg.m3 ~ Sampling.Time.min , 
     
     data = Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-09-29_2_Clover_D" , 
                                
                                c("Sampling.Time.min" , "CO2.mg.m3" ) ] )

plot(N2O.mg.m3 ~ Sampling.Time.min ,
     
     data = Gas.Series.2021.N2O[Gas.Series.2021.N2O$Series == "2021-09-29_2_Clover_D" , c("Sampling.Time.min" , "N2O.mg.m3" ) ])

#### Bad data ###

str(CO2.Flux.2021)

CO2.Flux.2021[CO2.Flux.2021$Series == "2021-09-29_2_Clover_D" , c("Flux.CO2.mg.min.m2" ) ] <- NA ;


####  "2021-09-29_2_Trit_B" #####

Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-09-29_2_Trit_B" , c("Sampling.Time.min" , "CO2.mg.m3" ) ]

plot(CO2.mg.m3 ~ Sampling.Time.min , 
     
     data = Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-09-29_2_Trit_B" , 
                                
                                c("Sampling.Time.min" , "CO2.mg.m3" ) ] )

plot(N2O.mg.m3 ~ Sampling.Time.min ,
     
     data = Gas.Series.2021.N2O[Gas.Series.2021.N2O$Series == "2021-09-29_2_Trit_B" , c("Sampling.Time.min" , "N2O.mg.m3" ) ])

#### Bad data  ###

str(CO2.Flux.2021)

CO2.Flux.2021[CO2.Flux.2021$Series == "2021-09-29_2_Trit_B" , c("Flux.CO2.mg.min.m2" ) ] <- NA ;


####  "2021-09-29_3_Clover_A" #####

Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-09-29_3_Clover_A" , c("Sampling.Time.min" , "CO2.mg.m3" ) ]

plot(CO2.mg.m3 ~ Sampling.Time.min , 
     
     data = Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-09-29_3_Clover_A" , 
                                
                                c("Sampling.Time.min" , "CO2.mg.m3" ) ] )

plot(N2O.mg.m3 ~ Sampling.Time.min ,
     
     data = Gas.Series.2021.N2O[Gas.Series.2021.N2O$Series == "2021-09-29_3_Clover_A" , c("Sampling.Time.min" , "N2O.mg.m3" ) ])

#### Bad data ###

str(CO2.Flux.2021)

CO2.Flux.2021[CO2.Flux.2021$Series == "2021-09-29_3_Clover_A" , c("Flux.CO2.mg.min.m2" ) ] <- NA ;



####  "2021-09-29_3_Trit_A" #####

Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-09-29_3_Trit_A" , c("Sampling.Time.min" , "CO2.mg.m3" ) ]

plot(CO2.mg.m3 ~ Sampling.Time.min , 
     
     data = Gas.Series.2021.CO2[Gas.Series.2021.CO2$Series == "2021-09-29_3_Trit_A" , 
                                
                                c("Sampling.Time.min" , "CO2.mg.m3" ) ] )

plot(N2O.mg.m3 ~ Sampling.Time.min ,
     
     data = Gas.Series.2021.N2O[Gas.Series.2021.N2O$Series == "2021-09-29_3_Trit_A" , c("Sampling.Time.min" , "N2O.mg.m3" ) ])

#### Bad data ###

str(CO2.Flux.2021)

CO2.Flux.2021[CO2.Flux.2021$Series == "2021-09-29_3_Trit_A" , c("Flux.CO2.mg.min.m2" ) ] <- NA ;

#### remove bad data ####

which(is.na(CO2.Flux.2021$Flux.CO2.mg.min.m2))

#### Create bad data comment for final Analysis ####

Bad.Data.CO2 <- CO2.Flux.2021[which(is.na(CO2.Flux.2021$Flux.CO2.mg.min.m2)) ,"Series"] ;

###############################################################################################################
#                           
#                   Collect HMR comments for the statistical analysis later on
#
###############################################################################################################

str(HMR.Data.2021.Notes.6)

str(Bad.Data.CO2)

HMR.Data.2021.Notes.6$Bad.Data.CO2 <- NA;


HMR.Data.2021.Notes.6[HMR.Data.2021.Notes.6$Series %in% Bad.Data.CO2 , "Bad.Data.CO2" ] <- "Bad.Data.CO2" ;

str(HMR.Data.2021.Notes.6)


#### remove bad data ####


CO2.Flux.2021[which(!is.na(CO2.Flux.2021$Flux.CO2.mg.min.m2)) ,]


CO2.Flux.2021.R1 <- CO2.Flux.2021[which(!is.na(CO2.Flux.2021$Flux.CO2.mg.min.m2)) ,] ; 


CO2.Flux.2021 <- CO2.Flux.2021.R1 ;

rm(CO2.Flux.2021.R1)

anyNA(CO2.Flux.2021$Flux.CO2.mg.min.m2)

plot(CO2.Flux.2021$Flux.CO2.mg.min.m2)



###############################################################################################################
# 
#        Convert to kg CO2-C /ha / d 
# 
# mg CO2 / (min*m2)
# 
# C/CO2 = (12.0107 / 44.0095)
# 
# mi/h = (24*60/1)
# 
# m2/ha = (10000/1)
# 
# kg/mg = (1 / 10e6)
# 
###############################################################################################################


CO2.Flux.2021$Flux.C.kg.day.ha <- CO2.Flux.2021$Flux.CO2.mg.min.m2 * (12.0107 / 44.0095) * 
  
  (24*60/1) * (10000/1) * (1 / 10e6) ;
  
  
plot(CO2.Flux.2021$Flux.C.kg.day.ha)




###############################################################################################################
#
#                                      Check N2O Flux Data
#    
###############################################################################################################


str(Gas.HRM.Results.2021.N2O)


###### Keep only series in which CO2 flux data is ok ###

str(CO2.Flux.2021$Series)

str(Gas.HRM.Results.2021.N2O$Series)

Gas.HRM.Results.2021.N2O[Gas.HRM.Results.2021.N2O$Series %in% CO2.Flux.2021$Series, "Series"]


Gas.HRM.Results.2021.N2O.R1 <- Gas.HRM.Results.2021.N2O[Gas.HRM.Results.2021.N2O$Series %in% CO2.Flux.2021$Series, ] ;


Gas.HRM.Results.2021.N2O <- Gas.HRM.Results.2021.N2O.R1 ;

rm(Gas.HRM.Results.2021.N2O.R1)

###############################################################################################################
#                           
#                   Collect HMR comments for the statistical analysis later on
#
###############################################################################################################

str(HMR.Data.2021.Notes.6)

head(HMR.Data.2021.Notes.6)

Gas.HRM.Results.2021.N2O[which(is.na(Gas.HRM.Results.2021.N2O$LR.f0)), "Series"]


Gas.HRM.Results.2021.N2O$Bad.Data.N2O <- NA ;


Gas.HRM.Results.2021.N2O[which(is.na(Gas.HRM.Results.2021.N2O$LR.f0)), "Bad.Data.N2O"] <- "Bad.Data.N2O" ;

HMR.Data.2021.Notes.7 <- merge(HMR.Data.2021.Notes.6 ,Gas.HRM.Results.2021.N2O[, c( "Series" ,"Bad.Data.N2O" )],
                               
                               by = "Series" , all.x = T)

str(HMR.Data.2021.Notes.7)

#### Remove bad data ###


Gas.HRM.Results.2021.N2O[which(is.na(Gas.HRM.Results.2021.N2O$LR.f0)) , ]

Gas.HRM.Results.2021.N2O[which(!is.na(Gas.HRM.Results.2021.N2O$Manual.LR.f0)) , ]

plot(Gas.HRM.Results.2021.N2O$LR.f0, col = "blue")

points(Gas.HRM.Results.2021.N2O$Manual.LR.f0, col = "red")


####### Select Flux Columns N2O #######

names(Gas.HRM.Results.2021.N2O)

# [1] "Series"          "f0"              "f0.se"           "f0.p"            "f0.lo95"        
# [6] "f0.up95"         "Method"          "Warning"         "Prefilter"       "Prefilter.p"    
# [11] "SatCrit.Warning" "LR.f0"           "LR.f0.se"        "LR.f0.p"         "LR.f0.lo95"     
# [16] "LR.f0.up95"      "LR.Warning"      "Coment.FM.N2O"   "Manual.LR.f0"   


N2O.Flux.2021 <- Gas.HRM.Results.2021.N2O[ , c("Series" , "LR.f0" , "Manual.LR.f0" , "Prefilter" , "Coment.FM.N2O" )] ;

N2O.Flux.2021$Flux.N2O.mg.min.m2 <- N2O.Flux.2021$LR.f0 ;

#### Prefilter noise is 0 flux ####

N2O.Flux.2021[N2O.Flux.2021$Prefilter == "Noise" , "Flux.N2O.mg.min.m2" ] <- 0 ;

N2O.Flux.2021[N2O.Flux.2021$Prefilter == "Noise" , "Coment.FM.N2O" ] <- "Noise" ;

#### check data with Comment.FM.N2O ####

N2O.Flux.2021[!N2O.Flux.2021$Coment.FM.N2O == "None",]

N2O.Flux.2021[which(is.na(N2O.Flux.2021$LR.f0)),]

N2O.Flux.2021[which(is.na(N2O.Flux.2021$LR.f0)), "Flux.N2O.mg.min.m2" ] <- N2O.Flux.2021[which(is.na(N2O.Flux.2021$LR.f0)), "Manual.LR.f0" ] ;


N2O.Flux.2021[N2O.Flux.2021$Coment.FM.N2O == "Data OK Use linear",]

N2O.Flux.2021[N2O.Flux.2021$Coment.FM.N2O == "Data OK Use linear" , "Flux.N2O.mg.min.m2"]  
  
  N2O.Flux.2021[N2O.Flux.2021$Coment.FM.N2O == "Data OK Use linear","Manual.LR.f0" ] ;

#### Check for NA ####

anyNA(N2O.Flux.2021$Flux.N2O.mg.min.m2)


###############################################################################################################
# 
#        Convert to kg N2O-N /ha / d 
# 
# mg N2O / (min*m2)
# 
# N/N2O = (14.0067 / 44.0128)
# 
# mi/h = (24*60/1)
# 
# m2/ha = (10000/1)
# 
# g/mg = (1 / 1000)
# 
###############################################################################################################



N2O.Flux.2021$Flux.N.g.day.ha <- N2O.Flux.2021$Flux.N2O.mg.min.m2 * (14.0067 / 44.0128) * 
  
  (24*60/1) * (10000/1) * (1 / 1000) ;

plot(N2O.Flux.2021$Flux.N.g.day.ha)



###############################################################################################################
#
#                   Put together the database for analysis 
#    
###############################################################################################################

Flux.Data.2021 <- merge(CO2.Flux.2021[ , c("Series" , "Flux.CO2.mg.min.m2" , "Flux.C.kg.day.ha" )] , 
      
      N2O.Flux.2021[,c("Series" , "Flux.N2O.mg.min.m2" , "Flux.N.g.day.ha" )] , by = "Series") ;

str(Flux.Data.2021)

##############################################################################################################
#                           
#                                         Write 2021 flux Data 
#
###############################################################################################################


# 
# Working.Date <- format(Sys.time() , "%Y_%m_%d_%H_%M_%S") ;
# 
# write.csv(x = Flux.Data.2021, file = paste0("C:\\Users\\frm10\\OneDrive - The Pennsylvania State University\\",
# 
# "Current_Projects\\CCC Based Experiments\\StrategicTillage_NitrogenLosses_OrganicCoverCrops\\" ,
# 
# "DataAnalysis\\RCode\\GCResultsAnalysis\\FluxDataAnalysisResults\\Flux_Data_2021","_",
# 
# Working.Date , ".csv") , row.names = F ) ;
  
# write.csv(x = HMR.Data.2021.Notes.7, file = paste0("C:\\Users\\frm10\\OneDrive - The Pennsylvania State University\\",
# 
# "Current_Projects\\CCC Based Experiments\\StrategicTillage_NitrogenLosses_OrganicCoverCrops\\" ,
# 
# "DataAnalysis\\RCode\\GCResultsAnalysis\\FluxDataAnalysisResults\\Notes_Data_2021","_",
# 
# Working.Date , ".csv") , row.names = F ) ;
# 











