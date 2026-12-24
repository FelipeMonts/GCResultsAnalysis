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

###############################################################################################################

# readClipboard() 


###############################################################################################################
#                             Setting up working directory  Loading Packages and Setting up working directory                        
###############################################################################################################


#      set the working directory

# readClipboard() 

setwd(paste0("C:\\Users\\frm10\\OneDrive - The Pennsylvania State University\\",

"Current_Projects\\CCC Based Experiments\\StrategicTillage_NitrogenLosses_OrganicCoverCrops\\",

"DataAnalysis\\RCode\\GCResultsAnalysis\\FluxDataAnalysisResults"))

getwd()

###############################################################################################################
#                           Select the N2O Sampling year
###############################################################################################################

# Year = 2021

# Year = 2022

####### GAS  HMR analysis ############

# Gas = "CO2"
# 
# Gas = "N2O"
# 
# Gas = "CH4"


###############################################################################################################
#                           load the working data from GCANalysis 
###############################################################################################################

read.csv(file = "HMR.Data.2022_2026_12_18_20_00_14.csv", header = T) ;

HMR.Data.2022 <- read.csv(file = "HMR.Data.2022_2026_12_18_20_00_14.csv", header = T) ;

str(HMR.Data.2022)

HMR.Data.2022[HMR.Data.2022$Sampling.Date == "2022-07-07" & HMR.Data.2022$BLOCK == 3 &
                
                HMR.Data.2022$CoverCrop == "Clover" & HMR.Data.2022$Treatment == "C",]

HMR.Data.2022[HMR.Data.2022$Sampling.Date == "2022-06-15" & HMR.Data.2022$BLOCK == 4 &
                
                HMR.Data.2022$CoverCrop == "Clover" & HMR.Data.2022$Treatment == "D",]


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


str(HMR.Data.2022)


###### Need to create name for the sample series that will be used in the HMR package


HMR.Data.2022$HMR.Series <- paste0( HMR.Data.2022$Sampling.Date, "_", HMR.Data.2022$BLOCK , "_" , 
                                    
                                    HMR.Data.2022$CoverCrop , "_" , HMR.Data.2022$Treatment) ;

Gas.Series.2022 <- data.frame(HMR.Data.2022$HMR.Series, Chamber.Dimensions[Chamber.Dimensions$DIMENSION == "Volume" , c("VALUE.m")],
                         
                         Chamber.Dimensions[Chamber.Dimensions$DIMENSION == "Surface.Area" , c("VALUE.m")], 
                         
                         HMR.Data.2022$Sampling.Time , HMR.Data.2022$CO2.mg.m3 , HMR.Data.2022$N2O.mg.m3  ) ;

head(Gas.Series.2022)

names(Gas.Series.2022) <- c("Series" , "Volume.m3" , "Surface.Area.m2" , "Sampling.Time.min" , "CO2.mg.m3" , "N2O.mg.m3");

str(Gas.Series.2022)

head(Gas.Series.2022)

tail(Gas.Series.2022)



head(Gas.Series.2022)   ### Need to order the series 

Gas.Series.2022 <- Gas.Series.2022[order(Gas.Series.2022$Series,Gas.Series.2022$"Sampling.Time.min" ),]


str(Gas.Series.2022)

head(Gas.Series.2022)

tail(Gas.Series.2022,30)

dim(unique(Gas.Series.2022))

anyDuplicated(Gas.Series.2022, MARGIN = 0)

which(duplicated(Gas.Series.2022 , MARGIN = 0 ) )

Gas.Series.2022[233:391,]


browser()


##### Separate series for CO2 and N2O ########


Gas.Series.2022.N2O <- subset( x = Gas.Series.2022 , select = -c(CO2.mg.m3)) ;

Gas.Series.2022.CO2 <- subset( x = Gas.Series.2022 , select = -c(N2O.mg.m3)) ;

###############################################################################################################
#   Calculate the Variance of the ambient concentration measurements to estimate pfvar, 
#   the assumed variance of replicate measurements of the ambient trace gas concentration
#   at the chamber site in case of no gas emission used for prefiltering of data series before analysis
###############################################################################################################

str(Gas.Series.2022.N2O)

######### Variance of the ambient concentration measurements #############

str(HMR.Data.2022)


HMR.Data.2022$Sampling.Date.F <- as.factor(HMR.Data.2022$Sampling.Date );


bwplot(CO2.mg.m3  ~  Sampling.Date.F , 
       
       data = HMR.Data.2022[HMR.Data.2022$Sampling.Time == 0, ] )

plot(CO2.mg.m3 ~ ID , 
     
     data = HMR.Data.2022[HMR.Data.2022$Sampling.Time == 0 , ] )

text( x = HMR.Data.2022[HMR.Data.2022$Sampling.Time == 0 , "ID"] ,
      
      y = HMR.Data.2022[HMR.Data.2022$Sampling.Time == 0 , "CO2.mg.m3"],
      
      labels = HMR.Data.2022[HMR.Data.2022$Sampling.Time == 0 , "ID"] )


########### There are some T zero points that are cleary outliers. Check them!  #####################



########## Convert CO2.mg.m3 into ppm using the same factors that in the initial conversion from ppm to mg.m3 ####
########## See DataCurationGCAnalysis2022.R ##########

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

T0.Outliers.2022 <- HMR.Data.2022[HMR.Data.2022$Sampling.Time == 0 & HMR.Data.2022$CO2.mg.m3 >= 2000,  ] ; 


plot(CO2.mg.m3 ~ ID , 
     
     data = T0.Outliers.2022 )

text( x = T0.Outliers.2022[T0.Outliers.2022$Sampling.Time == 0 , "ID"] ,
      
      y = T0.Outliers.2022[T0.Outliers.2022$Sampling.Time == 0 , "CO2.mg.m3"],
      
      labels = T0.Outliers.2022[T0.Outliers.2022$Sampling.Time == 0 , "ID"] )


T0.Outliers.2022[ c("ID", "HMR.Series", "CO2.mg.m3") ]

# ID Sampling.Date            HMR.Series CO2.mg.m3
# 336   346    2022-06-23 2022-06-23_1_Clover_B  5068.599
# 431   442    2022-06-23   2022-06-23_3_Trit_A  4389.638
# 874   893    2022-08-02   2022-08-02_1_Trit_C  2226.269
# 962   981    2022-08-19   2022-08-19_1_3Spp_B  4709.237
# 974   993    2022-08-19 2022-08-19_1_Clover_B  2987.635
# 998  1018    2022-08-19   2022-08-19_2_3Spp_A  2333.144
# 1041 1061    2022-08-19   2022-08-19_3_3Spp_B  3034.894
# 1057 1077    2022-08-19 2022-08-19_3_Clover_C  3370.889
# 1105 1125    2022-08-19 2022-08-19_4_Clover_D  2370.936
# 1108 1128    2022-09-01   2022-09-01_1_Trit_B  2074.919
# 1121 1141    2022-09-01   2022-09-01_1_3Spp_B  2463.755
# 1150 1170    2022-09-01   2022-09-01_2_Trit_B  3134.559
# 1197 1217    2022-09-01   2022-09-01_3_3Spp_A  2255.212
# 1234 1254    2022-09-01   2022-09-01_4_Trit_C  2251.895
# 1252 1272    2022-09-01 2022-09-01_4_Clover_A  2310.086
# 1268 1288    2022-09-10   2022-09-10_1_Trit_B  3241.966
# 1277 1297    2022-09-10   2022-09-10_1_3Spp_A  2078.442
# 1361 1385    2022-09-10   2022-09-10_3_3Spp_C  2024.081
# 1394 1418    2022-09-10   2022-09-10_4_3Spp_A  4170.228
# 1589 1613    2022-10-05   2022-10-05_1_Trit_C  4307.644
# 1625 1649    2022-10-05   2022-10-05_1_Trit_A  8533.705
# 1681 1705    2022-10-05   2022-10-05_3_3Spp_C  3281.890
# 1732 1756    2022-10-05 2022-10-05_4_Clover_B  5574.623


#####It is worth checking theses outliers #####

###### 2022-06-23_1_Clover_B ######

plot(CO2.mg.m3 ~ Sampling.Time , 
     
     data = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-06-23_1_Clover_B" , ] ) ;

text( x = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-06-23_1_Clover_B" , "Sampling.Time"],
      
      y = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-06-23_1_Clover_B", "CO2.mg.m3" ],
      
      labels = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-06-23_1_Clover_B", "ID"] , pos = 3 )


HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-06-23_1_Clover_B" , c("ID" , "HMR.Series" , "Sampling.Time" , "CO2.mg.m3") ] 


# ID            HMR.Series Sampling.Time CO2.mg.m3
# 336 346 2022-06-23_1_Clover_B             0  5068.599
# 337 347 2022-06-23_1_Clover_B            15  1763.328
# 338 348 2022-06-23_1_Clover_B            30  3991.384
# 339 349 2022-06-23_1_Clover_B            45  3974.761  



####### CO2.mg.m3 data is high throughout the measurement time ???

###### 2022-06-23_3_Trit_A ######

plot(CO2.mg.m3 ~ Sampling.Time , 
     
     data = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-06-23_3_Trit_A" , ] ) ;

text( x = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-06-23_3_Trit_A" , "Sampling.Time"],
      
      y = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-06-23_3_Trit_A", "CO2.mg.m3" ],
      
      labels = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-06-23_3_Trit_A", "ID"] , pos = 3 )

HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-06-23_3_Trit_A" , c("ID" , "HMR.Series" , "Sampling.Time" , "CO2.mg.m3") ] 


# ID          HMR.Series Sampling.Time CO2.mg.m3
# 431 442 2022-06-23_3_Trit_A             0  4389.638
# 442 453 2022-06-23_3_Trit_A            15  1765.940
# 453 464 2022-06-23_3_Trit_A            30  4582.679
# 459 470 2022-06-23_3_Trit_A            45  1260.585  



####### CO2.mg.m3 data is high throughout the measurement time ???

###### 2022-08-02_1_Trit_C ######


plot(CO2.mg.m3 ~ Sampling.Time , 
     
     data = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-08-02_1_Trit_C" , ] ) ;

text( x = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-08-02_1_Trit_C" , "Sampling.Time"],
      
      y = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-08-02_1_Trit_C", "CO2.mg.m3" ],
      
      labels = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-08-02_1_Trit_C", "ID"] , pos = 3 )

HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-08-02_1_Trit_C" , c("ID" ,  "HMR.Series", "Sampling.Time" , "CO2.mg.m3") ] 


# ID          HMR.Series Sampling.Time CO2.mg.m3
# 874 893 2022-08-02_1_Trit_C             0  2226.269
# 875 894 2022-08-02_1_Trit_C            15  2558.232
# 876 895 2022-08-02_1_Trit_C            30  3700.803
# 877 896 2022-08-02_1_Trit_C            45  4144.882


###### CO2.mg.m3 data is high throughout the measurement time ???


###### 2022-08-19_1_3Spp_B ######

plot(CO2.mg.m3 ~ Sampling.Time , 
     
     data = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-08-19_1_3Spp_B" , ] ) ;

text( x = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-08-19_1_3Spp_B" , "Sampling.Time"],
      
      y = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-08-19_1_3Spp_B", "CO2.mg.m3" ],
      
      labels = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-08-19_1_3Spp_B", "ID"] , pos = 3 )

HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-08-19_1_3Spp_B" , c("ID" ,  "HMR.Series", "Sampling.Time" , "CO2.mg.m3") ] 


# ID          HMR.Series Sampling.Time CO2.mg.m3
# 962 981 2022-08-19_1_3Spp_B             0  4709.237
# 963 982 2022-08-19_1_3Spp_B            15  2574.869
# 964 983 2022-08-19_1_3Spp_B            30  3631.750
# 965 984 2022-08-19_1_3Spp_B            45  4461.765

###### CO2.mg.m3 data is high throughout the measurement time, T0 seems out of place. 
###### Checked the GC Data; It is not out of place ??? . Remove T0 from the data 

HMR.Remove.2022 <- HMR.Data.2022[HMR.Data.2022$ID == 981  ,]  ;


###### 2022-08-19_1_Clover_B ######

plot(CO2.mg.m3 ~ Sampling.Time , 
     
     data = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-08-19_1_Clover_B" , ] ) ;

text( x = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-08-19_1_Clover_B" , "Sampling.Time"],
      
      y = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-08-19_1_Clover_B", "CO2.mg.m3" ],
      
      labels = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-08-19_1_Clover_B", "ID"] , pos = 3 )

HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-08-19_1_Clover_B" ,  c("ID" ,  "HMR.Series", "Sampling.Time" , "CO2.mg.m3") ] 


# ID            HMR.Series Sampling.Time CO2.mg.m3
# 974 993 2022-08-19_1_Clover_B             0  2987.635
# 975 994 2022-08-19_1_Clover_B            15  3052.130
# 976 995 2022-08-19_1_Clover_B            30  2537.357
# 977 996 2022-08-19_1_Clover_B            45  4522.079


##### Bad Data... no flux#########################



###### 2022-08-19_2_3Spp_A ######

plot(CO2.mg.m3 ~ Sampling.Time , 
     
     data = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-08-19_2_3Spp_A" , ] ) ;

text( x = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-08-19_2_3Spp_A" , "Sampling.Time"],
      
      y = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-08-19_2_3Spp_A", "CO2.mg.m3" ],
      
      labels = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-08-19_2_3Spp_A", "ID"] , pos = 3 )

HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-08-19_2_3Spp_A" ,  c("ID" ,  "HMR.Series", "Sampling.Time" , "CO2.mg.m3") ] 


# ID          HMR.Series Sampling.Time CO2.mg.m3
# 998  1018 2022-08-19_2_3Spp_A             0  2333.144
# 999  1019 2022-08-19_2_3Spp_A            15  3729.417
# 1001 1021 2022-08-19_2_3Spp_A            30  6220.128
# 1002 1022 2022-08-19_2_3Spp_A            45  5989.447


##### CO2.mg.m3 data is high but OK ######################



###### 2022-08-19_2_3Spp_A ######

plot(CO2.mg.m3 ~ Sampling.Time , 
     
     data = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-08-19_3_3Spp_B" , ] ) ;

text( x = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-08-19_3_3Spp_B" , "Sampling.Time"],
      
      y = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-08-19_3_3Spp_B", "CO2.mg.m3" ],
      
      labels = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-08-19_3_3Spp_B", "ID"] , pos = 3 )

HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-08-19_3_3Spp_B" ,  c("ID" ,  "HMR.Series", "Sampling.Time" , "CO2.mg.m3") ] 



# ID          HMR.Series Sampling.Time CO2.mg.m3
# 1041 1061 2022-08-19_3_3Spp_B             0  3034.894
# 1042 1062 2022-08-19_3_3Spp_B            15  2016.055
# 1043 1063 2022-08-19_3_3Spp_B            30  4354.021
# 1044 1064 2022-08-19_3_3Spp_B            45  5228.958

###### T0 seem switched with T15. Swich them around ######

T0 <- HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-08-19_3_3Spp_B" & 
                      
                      HMR.Data.2022$Sampling.Time == 15 , c("CO2.mg.m3" , "N2O.mg.m3") ] ;


T15 <- HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-08-19_3_3Spp_B" & 
                      
                      HMR.Data.2022$Sampling.Time == 0 , c("CO2.mg.m3" , "N2O.mg.m3") ] ;


HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-08-19_3_3Spp_B" & 
                
                HMR.Data.2022$Sampling.Time == 15 , c("CO2.mg.m3" , "N2O.mg.m3") ]  <- T15 ;


HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-08-19_3_3Spp_B" & 
                
                HMR.Data.2022$Sampling.Time == 0 , c("CO2.mg.m3" , "N2O.mg.m3") ]  <- T0 ;

rm( T0 , T15 )


##### OK #####


###### 2022-08-19_3_Clover_C ######

plot(CO2.mg.m3 ~ Sampling.Time , 
     
     data = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-08-19_3_Clover_C" , ] ) ;

text( x = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-08-19_3_Clover_C" , "Sampling.Time"],
      
      y = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-08-19_3_Clover_C", "CO2.mg.m3" ],
      
      labels = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-08-19_3_Clover_C", "ID"] , pos = 3 )

HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-08-19_3_Clover_C" ,  c("ID" ,  "HMR.Series", "Sampling.Time" , "CO2.mg.m3") ] 


# ID            HMR.Series Sampling.Time CO2.mg.m3
# 1057 1077 2022-08-19_3_Clover_C             0  3370.889
# 1058 1078 2022-08-19_3_Clover_C            15  3365.065
# 1059 1079 2022-08-19_3_Clover_C            30  4064.015
# 1060 1080 2022-08-19_3_Clover_C            45  5278.705




##### OK #####


###### 2022-08-19_4_Clover_D ######

plot(CO2.mg.m3 ~ Sampling.Time , 
     
     data = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-08-19_4_Clover_D" , ] ) ;

text( x = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-08-19_4_Clover_D" , "Sampling.Time"],
      
      y = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-08-19_4_Clover_D", "CO2.mg.m3" ],
      
      labels = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-08-19_4_Clover_D", "ID"] , pos = 3 )

HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-08-19_4_Clover_D" ,  c("ID" ,  "HMR.Series", "Sampling.Time" , "CO2.mg.m3") ] 


# ID            HMR.Series Sampling.Time CO2.mg.m3
# 1029 1049 2022-08-19_4_Clover_D            45  6197.886
# 1105 1125 2022-08-19_4_Clover_D             0  2370.936
# 1106 1126 2022-08-19_4_Clover_D            15  3174.648
# 1107 1127 2022-08-19_4_Clover_D            30  4329.152



##### OK #####



###### 2022-09-01_1_Trit_B ######

plot(CO2.mg.m3 ~ Sampling.Time , 
     
     data = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-09-01_1_Trit_B" , ] ) ;

text( x = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-09-01_1_Trit_B" , "Sampling.Time"],
      
      y = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-09-01_1_Trit_B", "CO2.mg.m3" ],
      
      labels = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-09-01_1_Trit_B", "ID"] , pos = 3 )

HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-09-01_1_Trit_B" ,  c("ID" ,  "HMR.Series", "Sampling.Time" , "CO2.mg.m3") ] 


# ID          HMR.Series Sampling.Time CO2.mg.m3
# 1108 1128 2022-09-01_1_Trit_B             0  2074.919
# 1110 1130 2022-09-01_1_Trit_B            15  2748.444
# 1111 1131 2022-09-01_1_Trit_B            30  4156.312
# 1112 1132 2022-09-01_1_Trit_B            45  5737.222



##### OK #####


###### 2022-09-01_1_3Spp_B ######

plot(CO2.mg.m3 ~ Sampling.Time , 
     
     data = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-09-01_1_3Spp_B" , ] ) ;

text( x = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-09-01_1_3Spp_B" , "Sampling.Time"],
      
      y = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-09-01_1_3Spp_B", "CO2.mg.m3" ],
      
      labels = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-09-01_1_3Spp_B", "ID"] , pos = 3 )

HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-09-01_1_3Spp_B" ,  c("ID" ,  "HMR.Series", "Sampling.Time" , "CO2.mg.m3") ] 


# ID          HMR.Series Sampling.Time CO2.mg.m3
# 1121 1141 2022-09-01_1_3Spp_B             0  2463.755
# 1122 1142 2022-09-01_1_3Spp_B            15  3213.771
# 1123 1143 2022-09-01_1_3Spp_B            30  4222.808
# 1124 1144 2022-09-01_1_3Spp_B            45  4228.781



##### OK #####

###### 2022-09-01_2_Trit_B ######

plot(CO2.mg.m3 ~ Sampling.Time , 
     
     data = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-09-01_2_Trit_B" , ] ) ;

text( x = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-09-01_2_Trit_B" , "Sampling.Time"],
      
      y = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-09-01_2_Trit_B", "CO2.mg.m3" ],
      
      labels = HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-09-01_2_Trit_B", "ID"] , pos = 3 )

HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-09-01_2_Trit_B" ,  c("ID" ,  "HMR.Series", "Sampling.Time" , "CO2.mg.m3") ] 

# ID          HMR.Series Sampling.Time CO2.mg.m3
# 1150 1170 2022-09-01_2_Trit_B             0  3134.559
# 1151 1171 2022-09-01_2_Trit_B            15  2564.486
# 1152 1172 2022-09-01_2_Trit_B            30  3381.261
# 1153 1173 2022-09-01_2_Trit_B            45  4261.968


#####  T0 seemed to be changed with T15 #####
##### Switch T0 with T15 ##############

T0 <- HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-09-01_2_Trit_B" & 
                      
                      HMR.Data.2022$Sampling.Time == 15 , c("CO2.mg.m3" , "N2O.mg.m3") ] ;


T15 <- HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-09-01_2_Trit_B" & 
                       
                       HMR.Data.2022$Sampling.Time == 0 , c("CO2.mg.m3" , "N2O.mg.m3") ] ;


HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-09-01_2_Trit_B" & 
                
                HMR.Data.2022$Sampling.Time == 15 , c("CO2.mg.m3" , "N2O.mg.m3") ]  <- T15 ;


HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-09-01_2_Trit_B" & 
                
                HMR.Data.2022$Sampling.Time == 0 , c("CO2.mg.m3" , "N2O.mg.m3") ]  <- T0 ;

rm( T0 , T15 )


################# OK #######################################



###### 2022-09-01_3_3Spp_A ######

Series <- "2022-09-01_3_3Spp_A" 

plot(CO2.mg.m3 ~ Sampling.Time , 
     
     data = HMR.Data.2022[HMR.Data.2022$HMR.Series == Series , ] ) ;

text( x = HMR.Data.2022[HMR.Data.2022$HMR.Series == Series , "Sampling.Time"],
      
      y = HMR.Data.2022[HMR.Data.2022$HMR.Series == Series, "CO2.mg.m3" ],
      
      labels = HMR.Data.2022[HMR.Data.2022$HMR.Series == Series, "ID"] , pos = 3 )

HMR.Data.2022[HMR.Data.2022$HMR.Series == Series ,  c("ID" ,  "HMR.Series", "Sampling.Time" , "CO2.mg.m3") ] 


# ID          HMR.Series Sampling.Time CO2.mg.m3
# 1197 1217 2022-09-01_3_3Spp_A             0  2255.212
# 1198 1218 2022-09-01_3_3Spp_A            15  2763.919
# 1199 1219 2022-09-01_3_3Spp_A            30  3435.500
# 1200 1220 2022-09-01_3_3Spp_A            45  4005.586


################# OK #######################################


###### 2022-09-01_4_Trit_C ######

Series <- "2022-09-01_4_Trit_C" 

plot(CO2.mg.m3 ~ Sampling.Time , 
     
     data = HMR.Data.2022[HMR.Data.2022$HMR.Series == Series , ] ) ;

text( x = HMR.Data.2022[HMR.Data.2022$HMR.Series == Series , "Sampling.Time"],
      
      y = HMR.Data.2022[HMR.Data.2022$HMR.Series == Series, "CO2.mg.m3" ],
      
      labels = HMR.Data.2022[HMR.Data.2022$HMR.Series == Series, "ID"] , pos = 3 )

HMR.Data.2022[HMR.Data.2022$HMR.Series == Series ,  c("ID" ,  "HMR.Series", "Sampling.Time" , "CO2.mg.m3") ] 

# ID          HMR.Series Sampling.Time CO2.mg.m3
# 1234 1254 2022-09-01_4_Trit_C             0  2251.895
# 1235 1255 2022-09-01_4_Trit_C            15  2788.330
# 1236 1256 2022-09-01_4_Trit_C            30  3970.635
# 1237 1257 2022-09-01_4_Trit_C            45  4604.470

################# OK #######################################


###### 2022-09-01_4_Clover_A ######

Series <- "2022-09-01_4_Clover_A" 

plot(CO2.mg.m3 ~ Sampling.Time , 
     
     data = HMR.Data.2022[HMR.Data.2022$HMR.Series == Series , ] ) ;

text( x = HMR.Data.2022[HMR.Data.2022$HMR.Series == Series , "Sampling.Time"],
      
      y = HMR.Data.2022[HMR.Data.2022$HMR.Series == Series, "CO2.mg.m3" ],
      
      labels = HMR.Data.2022[HMR.Data.2022$HMR.Series == Series, "ID"] , pos = 3 )

HMR.Data.2022[HMR.Data.2022$HMR.Series == Series ,  c("ID" ,  "HMR.Series", "Sampling.Time" , "CO2.mg.m3") ]


# ID            HMR.Series Sampling.Time CO2.mg.m3
# 1252 1272 2022-09-01_4_Clover_A             0  2310.086
# 1253 1273 2022-09-01_4_Clover_A            15  1740.394
# 1254 1274 2022-09-01_4_Clover_A            30  2630.533
# 1255 1275 2022-09-01_4_Clover_A            45  3203.430

#####  T0 seemed to be changed with T15 #####
##### Switch T0 with T15 ##############

T0 <- HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-09-01_4_Clover_A" & 
                      
                      HMR.Data.2022$Sampling.Time == 15 , c("CO2.mg.m3" , "N2O.mg.m3") ] ;


T15 <- HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-09-01_4_Clover_A" & 
                       
                       HMR.Data.2022$Sampling.Time == 0 , c("CO2.mg.m3" , "N2O.mg.m3") ] ;


HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-09-01_4_Clover_A" & 
                
                HMR.Data.2022$Sampling.Time == 15 , c("CO2.mg.m3" , "N2O.mg.m3") ]  <- T15 ;


HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-09-01_4_Clover_A" & 
                
                HMR.Data.2022$Sampling.Time == 0 , c("CO2.mg.m3" , "N2O.mg.m3") ]  <- T0 ;

rm( T0 , T15 )



###### 2022-09-10_1_Trit_B ######

Series <- "2022-09-10_1_Trit_B" 

plot(CO2.mg.m3 ~ Sampling.Time , 
     
     data = HMR.Data.2022[HMR.Data.2022$HMR.Series == Series , ] ) ;

text( x = HMR.Data.2022[HMR.Data.2022$HMR.Series == Series , "Sampling.Time"],
      
      y = HMR.Data.2022[HMR.Data.2022$HMR.Series == Series, "CO2.mg.m3" ],
      
      labels = HMR.Data.2022[HMR.Data.2022$HMR.Series == Series, "ID"] , pos = 3 )

HMR.Data.2022[HMR.Data.2022$HMR.Series == Series ,  c("ID" ,  "HMR.Series", "Sampling.Time" , "CO2.mg.m3") ]


# ID          HMR.Series Sampling.Time CO2.mg.m3
# 1268 1288 2022-09-10_1_Trit_B             0  3241.966
# 1270 1290 2022-09-10_1_Trit_B            15  3589.999
# 1271 1291 2022-09-10_1_Trit_B            30  4892.510
# 1272 1292 2022-09-10_1_Trit_B            45  2979.874

#####  Not Good data but OK ################################

###### 2022-09-10_1_3Spp_A ######

Series <- "2022-09-10_1_3Spp_A" 

plot(CO2.mg.m3 ~ Sampling.Time , 
     
     data = HMR.Data.2022[HMR.Data.2022$HMR.Series == Series , ] ) ;

text( x = HMR.Data.2022[HMR.Data.2022$HMR.Series == Series , "Sampling.Time"],
      
      y = HMR.Data.2022[HMR.Data.2022$HMR.Series == Series, "CO2.mg.m3" ],
      
      labels = HMR.Data.2022[HMR.Data.2022$HMR.Series == Series, "ID"] , pos = 3 )

HMR.Data.2022[HMR.Data.2022$HMR.Series == Series ,  c("ID" ,  "HMR.Series", "Sampling.Time" , "CO2.mg.m3") ]

# ID          HMR.Series Sampling.Time CO2.mg.m3
# 1277 1297 2022-09-10_1_3Spp_A             0  2078.442
# 1278 1298 2022-09-10_1_3Spp_A            15  1631.954
# 1279 1299 2022-09-10_1_3Spp_A            30  3946.663
# 1280 1300 2022-09-10_1_3Spp_A            45  4865.914



#####  T0 seemed to be changed with T15 #####
##### Switch T0 with T15 ##############

T0 <- HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-09-10_1_3Spp_A" & 
                      
                      HMR.Data.2022$Sampling.Time == 15 , c("CO2.mg.m3" , "N2O.mg.m3") ] ;


T15 <- HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-09-10_1_3Spp_A" & 
                       
                       HMR.Data.2022$Sampling.Time == 0 , c("CO2.mg.m3" , "N2O.mg.m3") ] ;


HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-09-10_1_3Spp_A" & 
                
                HMR.Data.2022$Sampling.Time == 15 , c("CO2.mg.m3" , "N2O.mg.m3") ]  <- T15 ;


HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-09-10_1_3Spp_A" & 
                
                HMR.Data.2022$Sampling.Time == 0 , c("CO2.mg.m3" , "N2O.mg.m3") ]  <- T0 ;

rm( T0 , T15 )



###### 2022-09-10_3_3Spp_C ######

Series <- "2022-09-10_3_3Spp_C" 

plot(CO2.mg.m3 ~ Sampling.Time , 
     
     data = HMR.Data.2022[HMR.Data.2022$HMR.Series == Series , ] ) ;

text( x = HMR.Data.2022[HMR.Data.2022$HMR.Series == Series , "Sampling.Time"],
      
      y = HMR.Data.2022[HMR.Data.2022$HMR.Series == Series, "CO2.mg.m3" ],
      
      labels = HMR.Data.2022[HMR.Data.2022$HMR.Series == Series, "ID"] , pos = 3 )

HMR.Data.2022[HMR.Data.2022$HMR.Series == Series ,  c("ID" ,  "HMR.Series", "Sampling.Time" , "CO2.mg.m3") ]


#####  T30 seemed to be changed with T45 #####
##### Switch T30 with T45 ##############

T30 <- HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-09-10_3_3Spp_C" & 
                      
                      HMR.Data.2022$Sampling.Time == 45 , c("CO2.mg.m3" , "N2O.mg.m3") ] ;


T45 <- HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-09-10_3_3Spp_C" & 
                       
                       HMR.Data.2022$Sampling.Time == 30 , c("CO2.mg.m3" , "N2O.mg.m3") ] ;


HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-09-10_3_3Spp_C" & 
                
                HMR.Data.2022$Sampling.Time == 45 , c("CO2.mg.m3" , "N2O.mg.m3") ]  <- T45 ;


HMR.Data.2022[HMR.Data.2022$HMR.Series == "2022-09-10_3_3Spp_C" & 
                
                HMR.Data.2022$Sampling.Time == 30 , c("CO2.mg.m3" , "N2O.mg.m3") ]  <- T30 ;

rm( T30 , T45 )


###### 2022-09-10_4_3Spp_A ######

Series <- "2022-09-10_4_3Spp_A" 

plot(CO2.mg.m3 ~ Sampling.Time , 
     
     data = HMR.Data.2022[HMR.Data.2022$HMR.Series == Series , ] ) ;

text( x = HMR.Data.2022[HMR.Data.2022$HMR.Series == Series , "Sampling.Time"],
      
      y = HMR.Data.2022[HMR.Data.2022$HMR.Series == Series, "CO2.mg.m3" ],
      
      labels = HMR.Data.2022[HMR.Data.2022$HMR.Series == Series, "ID"] , pos = 3 )

HMR.Data.2022[HMR.Data.2022$HMR.Series == Series ,  c("ID" ,  "HMR.Series", "Sampling.Time" , "CO2.mg.m3") ]


# ID          HMR.Series Sampling.Time CO2.mg.m3
# 1394 1418 2022-09-10_4_3Spp_A             0  4170.228
# 1395 1419 2022-09-10_4_3Spp_A            15  4419.264
# 1397 1421 2022-09-10_4_3Spp_A            30  6067.125
# 1398 1422 2022-09-10_4_3Spp_A            45  7811.482




############## OK ##############################


###### 2022-10-05_1_Trit_C ######

Series <- "2022-10-05_1_Trit_C" 

plot(CO2.mg.m3 ~ Sampling.Time , 
     
     data = HMR.Data.2022[HMR.Data.2022$HMR.Series == Series , ] ) ;

text( x = HMR.Data.2022[HMR.Data.2022$HMR.Series == Series , "Sampling.Time"],
      
      y = HMR.Data.2022[HMR.Data.2022$HMR.Series == Series, "CO2.mg.m3" ],
      
      labels = HMR.Data.2022[HMR.Data.2022$HMR.Series == Series, "ID"] , pos = 3 )

HMR.Data.2022[HMR.Data.2022$HMR.Series == Series ,  c("ID" ,  "HMR.Series", "Sampling.Time" , "CO2.mg.m3") ]


# ID          HMR.Series Sampling.Time CO2.mg.m3
# 1589 1613 2022-10-05_1_Trit_C             0  4307.644
# 1590 1614 2022-10-05_1_Trit_C            15  2057.413
# 1591 1615 2022-10-05_1_Trit_C            30  2564.153
# 1592 1616 2022-10-05_1_Trit_C            45  1632.322


#### Bad Data no Flux ##################

###### 2022-10-05_1_Trit_A ######

Series <- "2022-10-05_1_Trit_A" 

plot(CO2.mg.m3 ~ Sampling.Time , 
     
     data = HMR.Data.2022[HMR.Data.2022$HMR.Series == Series , ] ) ;

text( x = HMR.Data.2022[HMR.Data.2022$HMR.Series == Series , "Sampling.Time"],
      
      y = HMR.Data.2022[HMR.Data.2022$HMR.Series == Series, "CO2.mg.m3" ],
      
      labels = HMR.Data.2022[HMR.Data.2022$HMR.Series == Series, "ID"] , pos = 3 )

HMR.Data.2022[HMR.Data.2022$HMR.Series == Series ,  c("ID" ,  "HMR.Series", "Sampling.Time" , "CO2.mg.m3") ]


# ID          HMR.Series Sampling.Time CO2.mg.m3
# 1625 1649 2022-10-05_1_Trit_A             0  8533.705
# 1636 1660 2022-10-05_1_Trit_A            15  1266.847
# 1647 1671 2022-10-05_1_Trit_A            30  1390.893
# 1653 1677 2022-10-05_1_Trit_A            45  3416.393

#### Bad Data no Flux ##################


###### 2022-10-05_3_3Spp_C ######

Series <- "2022-10-05_3_3Spp_C" 

plot(CO2.mg.m3 ~ Sampling.Time , 
     
     data = HMR.Data.2022[HMR.Data.2022$HMR.Series == Series , ] ) ;

text( x = HMR.Data.2022[HMR.Data.2022$HMR.Series == Series , "Sampling.Time"],
      
      y = HMR.Data.2022[HMR.Data.2022$HMR.Series == Series, "CO2.mg.m3" ],
      
      labels = HMR.Data.2022[HMR.Data.2022$HMR.Series == Series, "ID"] , pos = 3 )

HMR.Data.2022[HMR.Data.2022$HMR.Series == Series ,  c("ID" ,  "HMR.Series", "Sampling.Time" , "CO2.mg.m3") ]


# ID          HMR.Series Sampling.Time CO2.mg.m3
# 1681 1705 2022-10-05_3_3Spp_C             0  3281.890
# 1682 1706 2022-10-05_3_3Spp_C            15  1593.252
# 1683 1707 2022-10-05_3_3Spp_C            30  2121.460
# 1684 1708 2022-10-05_3_3Spp_C            45  2430.894

#### Bad Data no Flux ##################


###### 2022-10-05_4_Clover_B ######

Series <- "2022-10-05_4_Clover_B" 

plot(CO2.mg.m3 ~ Sampling.Time , 
     
     data = HMR.Data.2022[HMR.Data.2022$HMR.Series == Series , ] ) ;

text( x = HMR.Data.2022[HMR.Data.2022$HMR.Series == Series , "Sampling.Time"],
      
      y = HMR.Data.2022[HMR.Data.2022$HMR.Series == Series, "CO2.mg.m3" ],
      
      labels = HMR.Data.2022[HMR.Data.2022$HMR.Series == Series, "ID"] , pos = 3 )

HMR.Data.2022[HMR.Data.2022$HMR.Series == Series ,  c("ID" ,  "HMR.Series", "Sampling.Time" , "CO2.mg.m3") ]

# ID            HMR.Series Sampling.Time CO2.mg.m3
# 1732 1756 2022-10-05_4_Clover_B             0  5574.623
# 1734 1758 2022-10-05_4_Clover_B            15  2949.533
# 1735 1759 2022-10-05_4_Clover_B            30  1897.853
# 1736 1760 2022-10-05_4_Clover_B            45  4191.594

#### Bad Data no Flux ##################


###########################################################################################################
# After reviewing T0 outliers, the points are out of range and it is justifiable 
# to not used them in the calculation of the variance. Data points removed from the calculation of Sigma02 
###########################################################################################################

str(HMR.Data.2022)

str( HMR.Data.2022[!HMR.Data.2022$ID %in% T0.Outliers.2022$ID,])

Data.sigma02.2022 <- HMR.Data.2022[!HMR.Data.2022$ID %in% T0.Outliers.2022$ID,];


Sigma02.2022.CO2 <- var(Data.sigma02.2022[Data.sigma02.2022$Sampling.Time == 0 , "CO2.mg.m3"] , use = "na.or.complete") ;


Sigma02.n.2022.CO2 <- length(Data.sigma02.2022[Data.sigma02.2022$Sampling.Time == 0 , "CO2.mg.m3"] ) ;


Sigma02.2022.N2O <- var(Data.sigma02.2022[Data.sigma02.2022$Sampling.Time == 0 , "N2O.mg.m3"] , use = "na.or.complete") ;


Sigma02.n.2022.N2O <- length(Data.sigma02.2022[Data.sigma02.2022$Sampling.Time == 0 , "N2O.mg.m3"] ) ;

browser()



###############################################################################################################
#                           
#                   Collect CO2 HMR comments for the statistical analysis later on
#
###############################################################################################################



str(HMR.Data.2022)

head(HMR.Data.2022)


HMR.Data.2022[ , c( "HMR.Series" , "GC.Notes" , "Note.GC") ]

HMR.Data.2022.Notes.1 <- HMR.Data.2022[, c( "HMR.Series" , "GC.Notes" , "Note.GC") ] ;

names(HMR.Data.2022.Notes.1)

names(HMR.Data.2022.Notes.1)[1] <- "Series";




# Working.Date <- format(Sys.time() , "%Y_%m_%d_%H_%M_%S") ;
# 
# writeLines( text = paste(Sigma02.2022.CO2 , Sigma02.n.2022.CO2 ,
# 
#                          Sigma02.2022.N2O , Sigma02.n.2022.N2O, sep = ",") ,
# 
#             con = paste0("Sigma_2022_",Working.Date ,".txt" )) ;
# 


####### Pooled Variance 2021 & 2022 ##############
# 
# Sp2 = [(n1-1)S1^2 + (n2-1)S2^2 + ... + (nk-1)Sk^2] / [(n1-1) + (n2-1) +...+ (nk-1) ]
# 
###################################################

#### Read Pfvar from HMR_Analysis_2021.R


###############################################################################################################
#                           
#                               Writing out data series for HMR
#
###############################################################################################################


# Working.Date <- format(Sys.time() , "%Y_%m_%d_%H_%M_%S") ;
# 
# write.csv(x = Gas.Series.2022.N2O, file = paste0("C:\\Users\\frm10\\OneDrive - The Pennsylvania State University\\",
# 
# "Current_Projects\\CCC Based Experiments\\StrategicTillage_NitrogenLosses_OrganicCoverCrops\\" ,
# 
# "DataAnalysis\\RCode\\GCResultsAnalysis\\FluxDataAnalysisResults\\Gas_Series_2022_N2O","_",
# 
# Working.Date , ".csv") , row.names = F )
# 
# 
# 
# write.csv(x = Gas.Series.2022.CO2, file = paste0("C:\\Users\\frm10\\OneDrive - The Pennsylvania State University\\",
# 
#                                                  "Current_Projects\\CCC Based Experiments\\StrategicTillage_NitrogenLosses_OrganicCoverCrops\\" ,
# 
#                                                  "DataAnalysis\\RCode\\GCResultsAnalysis\\FluxDataAnalysisResults\\Gas_Series_2022_CO2","_",
# 
#                                                  Working.Date , ".csv") , row.names = F )
# 




###############################################################################################################
#                          Calculate CO2 flux with the HMR package
###############################################################################################################



read.table(file = "Gas_Series_2022_CO2_2026_12_18_20_04_30.csv", header = F, sep = ",")


str(read.csv(file = "Gas_Series_2022_CO2_2026_12_18_20_04_30.csv", header = T, sep = ","))

read.table(file = "Pfvar_2026_12_17_20_54_35.csv", header = T, sep = ",")

Pfvar <- read.table(file = "Pfvar_2026_12_17_20_54_35.csv", header = T, sep = ",")

Pfvar$CO2

Pfvar$N2O



# With RStudio, HMR in interactive mode (FollowHMR=FALSE) is not supported by the standard GUI,
# but by the X11() GUI. Interactive mode is also supported by the standard R GUI.
# initilalize and open a X11() graphical device

browser()

# Gas.HRM.Results.2022.CO2 <- HMR(filename = "Gas_Series_2022_CO2_2026_12_18_20_04_30.csv", dec = "." , sep = ",", SatPct = NA,
# 
#                        SatTimeMin = NA, pfvar = Pfvar$CO2, pfalpha = 0.05,  LR.always = T , FollowHMR = T,
# 
#                        IfNoValidHMR = 'LR', IfNoFlux = 'No flux',  IfNoSignal = 'No flux') ;
# 
# # Results are written in the csv file named HRM - "Series data file name"

Gas.HRM.Results.2022.CO2 <- read.table(file = "HMR - Gas_Series_2022_CO2_2026_12_18_20_04_30.csv", header = T, sep = ",") ;

Gas.HRM.Results.2022.CO2[which(is.na(Gas.HRM.Results.2022.CO2$Series)),]


str(Gas.HRM.Results.2022.CO2)


plot(Gas.HRM.Results.2022.CO2$LR.f0)



###############################################################################################################
#                           
#                   Collect CO2 HMR comments for the statistical analysis later on
#
###############################################################################################################

str(HMR.Data.2022.Notes.1)

str(Gas.HRM.Results.2022.CO2)


Gas.HRM.Results.2022.CO2[ , c("Series" , "Warning" , "Prefilter") ]

HMR.Data.2022.Notes.2 <- merge(HMR.Data.2022.Notes.1 , Gas.HRM.Results.2022.CO2[ , c("Series" , "Warning" , "Prefilter") ],
                               
                               by = "Series" , all.x = T) ;

names(HMR.Data.2022.Notes.2)

names(HMR.Data.2022.Notes.2)[c(4 , 5)] <- c("Warning.CO2" , "Prefilter.CO2") ;



###############################################################################################################
#                           
#                                     Check CO2 HMR results 
#
###############################################################################################################

str(Gas.HRM.Results.2022.CO2)

#### Check NA ####

anyNA(Gas.HRM.Results.2022.CO2$LR.f0)

which(is.na(Gas.HRM.Results.2022.CO2$LR.f0))

Gas.HRM.Results.2022.CO2[which(is.na(Gas.HRM.Results.2022.CO2$LR.f0)) ,]

### All NA are due to "Data error" warning ###

unique(Gas.HRM.Results.2022.CO2$Warning) 

############### "checking Series with warnings  and add comments ##########

Gas.HRM.Results.2022.CO2$Coment.FM.CO2 <- "None" ;


head(Gas.HRM.Results.2022.CO2)


###############################################################################################################
#                           
#                   Check CO2 HMR results with "Data error" Warning and add comments 
#
###############################################################################################################


Gas.HRM.Results.2022.CO2[Gas.HRM.Results.2022.CO2$Warning == "Data error" , ]

str(Gas.HRM.Results.2022.CO2[Gas.HRM.Results.2022.CO2$Warning == "Data error" , ])


##### No Series with bad data #####


###############################################################################################################
#                           
#                   Check CO2 HMR results with "No residual degrees of freedom with n=3" Warning and add comments 
#
###############################################################################################################

Gas.HRM.Results.2022.CO2[Gas.HRM.Results.2022.CO2$Warning == "No residual degrees of freedom with n=3" , ]

Gas.HRM.Results.2022.CO2[Gas.HRM.Results.2022.CO2$Warning == "No residual degrees of freedom with n=3" , "Series"]  ;

# [1] "2022-06-09_3_Clover_A" "2022-06-09_3_Clover_C" "2022-06-23_2_Trit_C"   "2022-07-07_3_3Spp_A"  
# [5] "2022-07-07_3_3Spp_C"   "2022-07-19_4_Clover_C"


n3 <- Gas.HRM.Results.2022.CO2[Gas.HRM.Results.2022.CO2$Warning == "No residual degrees of freedom with n=3" , "Series"]  ;

# i = n3[1]

for (i in n3)  {
  
  Gas.Series.2022.CO2[Gas.Series.2022.CO2$Series == i , c("Sampling.Time.min" , "CO2.mg.m3" ) ]
  
  plot(CO2.mg.m3 ~ Sampling.Time.min , 
       
       data = Gas.Series.2022.CO2[Gas.Series.2022.CO2$Series == i , 
                                  
                                  c("Sampling.Time.min" , "CO2.mg.m3" ) ], main = i )
  
  plot(N2O.mg.m3 ~ Sampling.Time.min ,
       
       data = Gas.Series.2022.N2O[Gas.Series.2022.N2O$Series == i, 
                                  
                                  c("Sampling.Time.min" , "N2O.mg.m3" ) ] , main = i)
  
  
}
rm(i)


##### No Series with bad data #####


###############################################################################################################
#                           
#                   Check CO2 HMR results with Prefilter "Noise" 
#
###############################################################################################################

unique(Gas.HRM.Results.2022.CO2$Prefilter) 

# "Signal" "None"   "Noise" 

Gas.HRM.Results.2022.CO2[Gas.HRM.Results.2022.CO2$Prefilter == "Noise", ]

Gas.HRM.Results.2022.CO2[Gas.HRM.Results.2022.CO2$Prefilter == "Noise" , "Series"]

# [1] "2022-06-09_2_Trit_A"   "2022-06-09_4_Clover_C" "2022-06-09_4_Clover_D" "2022-06-23_1_Clover_D"
# [5] "2022-09-01_4_Clover_B"



Noise <- Gas.HRM.Results.2022.CO2[Gas.HRM.Results.2022.CO2$Prefilter == "Noise" , "Series"]  ;

#j = Noise[1]

for (j in Noise)  {
  
  Gas.Series.2022.CO2[Gas.Series.2022.CO2$Series == j , c("Sampling.Time.min" , "CO2.mg.m3" ) ]
  
  plot(CO2.mg.m3 ~ Sampling.Time.min , 
       
       data = Gas.Series.2022.CO2[Gas.Series.2022.CO2$Series == j , 
                                  
                                  c("Sampling.Time.min" , "CO2.mg.m3" ) ], main = j )
  
  plot(N2O.mg.m3 ~ Sampling.Time.min ,
       
       data = Gas.Series.2022.N2O[Gas.Series.2022.N2O$Series == j, 
                                  
                                  c("Sampling.Time.min" , "N2O.mg.m3" ) ] , main = j)
  
  
}

rm(j)


#####not all data Data with noise prefilter warning is bad ####



##### Data with noise prefilter that needs to be checked 

# "2022-06-09_2_Trit_A" , "2022-06-23_1_Clover_D" , "2022-09-01_4_Clover_B"


##### "2022-06-09_2_Trit_A" ####

Gas.Series.2022.CO2[Gas.Series.2022.CO2$Series == "2022-06-09_2_Trit_A" , c("Sampling.Time.min" , "CO2.mg.m3" ) ]

plot(CO2.mg.m3 ~ Sampling.Time.min , 
     
     data = Gas.Series.2022.CO2[Gas.Series.2022.CO2$Series == "2022-06-09_2_Trit_A" , 
                                
                                c("Sampling.Time.min" , "CO2.mg.m3" ) ], main = "2022-06-09_2_Trit_A" )

plot(N2O.mg.m3 ~ Sampling.Time.min ,
     
     data = Gas.Series.2022.N2O[Gas.Series.2022.N2O$Series == "2022-06-09_2_Trit_A", 
                                
                                c("Sampling.Time.min" , "N2O.mg.m3" ) ] , main = "2022-06-09_2_Trit_A")

Gas.HRM.Results.2022.CO2[Gas.HRM.Results.2022.CO2$Series == "2022-06-09_2_Trit_A" , "Coment.FM.CO2" ] <- "Calculate Manually" ;


#### Point T45 seems to be bad, Keep the series with only three points  and Calculate manually #######





##### "2022-06-23_1_Clover_D" ####

Gas.Series.2022.CO2[Gas.Series.2022.CO2$Series == "2022-06-23_1_Clover_D" , c("Sampling.Time.min" , "CO2.mg.m3" ) ]

plot(CO2.mg.m3 ~ Sampling.Time.min , 
     
     data = Gas.Series.2022.CO2[Gas.Series.2022.CO2$Series == "2022-06-23_1_Clover_D" , 
                                
                                c("Sampling.Time.min" , "CO2.mg.m3" ) ], main = "2022-06-23_1_Clover_D" )

plot(N2O.mg.m3 ~ Sampling.Time.min ,
     
     data = Gas.Series.2022.N2O[Gas.Series.2022.N2O$Series == "2022-06-23_1_Clover_D", 
                                
                                c("Sampling.Time.min" , "N2O.mg.m3" ) ] , main = "2022-06-23_1_Clover_D")

Gas.HRM.Results.2022.CO2[Gas.HRM.Results.2022.CO2$Series == "2022-06-23_1_Clover_D" , "Coment.FM.CO2" ] <- "Data is OK. Use LR.f0" ;


#### Data is OK. Use LR.f0 #####



##### "2022-09-01_4_Clover_B" ####

Gas.Series.2022.CO2[Gas.Series.2022.CO2$Series == "2022-09-01_4_Clover_B" , c("Sampling.Time.min" , "CO2.mg.m3" ) ]

plot(CO2.mg.m3 ~ Sampling.Time.min , 
     
     data = Gas.Series.2022.CO2[Gas.Series.2022.CO2$Series == "2022-09-01_4_Clover_B" , 
                                
                                c("Sampling.Time.min" , "CO2.mg.m3" ) ], main = "2022-09-01_4_Clover_B" )

plot(N2O.mg.m3 ~ Sampling.Time.min ,
     
     data = Gas.Series.2022.N2O[Gas.Series.2022.N2O$Series == "2022-09-01_4_Clover_B", 
                                
                                c("Sampling.Time.min" , "N2O.mg.m3" ) ] , main = "2022-09-01_4_Clover_B")


Gas.HRM.Results.2022.CO2[Gas.HRM.Results.2022.CO2$Series == "2022-09-01_4_Clover_B" , "Coment.FM.CO2" ] <- "Calculate Manually" ;


#### Point T45 seems to be bad, Keep the series with only three points  and Calculate manually #######


##### Data with noise prefilter that needs to be removed for bad data ####

Noise

Gas.HRM.Results.2022.CO2[Gas.HRM.Results.2022.CO2$Series %in% Noise, c( "Series" , "Coment.FM.CO2") ]

Gas.HRM.Results.2022.CO2[Gas.HRM.Results.2022.CO2$Series %in% Noise &  
                           
                           Gas.HRM.Results.2022.CO2$Coment.FM.CO2 == "None", ]

Noise.Bad <- Gas.HRM.Results.2022.CO2[Gas.HRM.Results.2022.CO2$Series %in% Noise &  
                                        
                                        Gas.HRM.Results.2022.CO2$Coment.FM.CO2 == "None",  "Series"] ;


Gas.HRM.Results.2022.CO2[Gas.HRM.Results.2022.CO2$Series %in% Noise.Bad, "Series" ]  ;

Gas.HRM.Results.2022.CO2[Gas.HRM.Results.2022.CO2$Series %in% Noise.Bad, "Coment.FM.CO2" ]  <- "Bad Data" ;


rm(Noise , Noise.Bad)

###############################################################################################################
#                           
#                   Check CO2 HMR results with LR.Warning ""Data error"" 
#
###############################################################################################################

unique(Gas.HRM.Results.2022.CO2$LR.Warning)

#"None"       

##### No Series with bad data #####

###############################################################################################################
#                           
#                   Collect CO2 HMR comments for the statistical analysis later on
#
###############################################################################################################

str(HMR.Data.2022.Notes.2)

str(Gas.HRM.Results.2022.CO2)




HMR.Data.2022.Notes.3 <- merge(HMR.Data.2022.Notes.2 , Gas.HRM.Results.2022.CO2[ , c("Series" , "Coment.FM.CO2") ],
                               
                               by = "Series" , all.x = T) ;



str(HMR.Data.2022.Notes.3)


names(HMR.Data.2022.Notes.3)[6] <- "Coment.FM.CO2.1"

###############################################################################################################
#                           
#                                 Complete CO2 HMR Results 
#
###############################################################################################################

str(Gas.HRM.Results.2022.CO2) # 438

which(!Gas.HRM.Results.2022.CO2$Coment.FM.CO2 == "None", )

Gas.HRM.Results.2022.CO2[which(!Gas.HRM.Results.2022.CO2$Coment.FM.CO2 == "None") , "Series" ]

Gas.HRM.Results.2022.CO2[which(!Gas.HRM.Results.2022.CO2$Coment.FM.CO2 == "None") , c("Series" , "Warning" ,"Coment.FM.CO2") ]

# [1] "2022-06-09_2_Trit_A"   "2022-06-09_4_Clover_C" "2022-06-09_4_Clover_D" "2022-06-23_1_Clover_D"
# [5] "2022-09-01_4_Clover_B"

##### Remove bad data #######

Gas.HRM.Results.2022.CO2[which(!Gas.HRM.Results.2022.CO2$Coment.FM.CO2 == "Bad Data") ,]


Gas.HRM.Results.2022.CO2 <- Gas.HRM.Results.2022.CO2[which(!Gas.HRM.Results.2022.CO2$Coment.FM.CO2 == "Bad Data") ,]


str(Gas.HRM.Results.2022.CO2) # 436



#### Series that need to be calculated manually ####    



### Add Column for Manual Calculation ###

Gas.HRM.Results.2022.CO2[which(is.na(Gas.HRM.Results.2022.CO2$LR.f0)) , ]

Gas.HRM.Results.2022.CO2$Manual.LR.f0 <- NA ;


Gas.HRM.Results.2022.CO2[Gas.HRM.Results.2022.CO2$Coment.FM.CO2 == "Calculate Manually" , "Series" ] 

# [1] "2022-06-09_2_Trit_A"   "2022-09-01_4_Clover_B"


###### "2022-06-09_2_Trit_A", Point T45 seems to be bad, Keep the series with only three points  and Calculate manually #######


 
Gas.Series.2022.CO2[Gas.Series.2022.CO2$Series == "2022-06-09_2_Trit_A" , c("Series" , "Sampling.Time.min" , "CO2.mg.m3" ) ]
  
plot(CO2.mg.m3 ~ Sampling.Time.min,
       
       data = Gas.Series.2022.CO2[Gas.Series.2022.CO2$Series == "2022-06-09_2_Trit_A" , c("Sampling.Time.min" , "CO2.mg.m3" ) ],
       
       main = "2022-06-09_2_Trit_A")
  
Manual.LR <- lm(CO2.mg.m3 ~ Sampling.Time.min, 
                  
                  data = Gas.Series.2022.CO2[Gas.Series.2022.CO2$Series == "2022-06-09_2_Trit_A" , 
                                             
                                             c("Sampling.Time.min" , "CO2.mg.m3" ) ][1:3,]) ;
  
abline(coef = coefficients(Manual.LR ))
  
text.y <- mean(Gas.Series.2022.CO2[Gas.Series.2022.CO2$Series == "2022-06-09_2_Trit_A","CO2.mg.m3" ]) 
  
text( x = 15 , y = text.y,  labels = paste0(round(coefficients(Manual.LR )[1]) , " + " , 
                                              
                                              round(coefficients(Manual.LR )[2]), " => ", 
                                              
                                              signif(coefficients(Manual.LR )[2] * 
                                                       
                                                       (Chamber.Dimensions[Chamber.Dimensions$DIMENSION == "Volume" , "VALUE.m"] / 
                                                          
                                                          Chamber.Dimensions[Chamber.Dimensions$DIMENSION == "Surface.Area" , "VALUE.m"]),4)))
  
  
  
Gas.HRM.Results.2022.CO2[Gas.HRM.Results.2022.CO2$Series == "2022-06-09_2_Trit_A" , "Manual.LR.f0"] <- 
    
    coefficients(Manual.LR )[2] * (Chamber.Dimensions[Chamber.Dimensions$DIMENSION == "Volume" , "VALUE.m"] / 
                                     
                                     Chamber.Dimensions[Chamber.Dimensions$DIMENSION == "Surface.Area" , "VALUE.m"])
  
  
  
  
rm(Manual.LR , text.y )



###### "2022-09-01_4_Clover_B", Point T45 seems to be bad, Keep the series with only three points  and Calculate manually #######

  
Gas.Series.2022.CO2[Gas.Series.2022.CO2$Series == "2022-09-01_4_Clover_B" , c("Series" , "Sampling.Time.min" , "CO2.mg.m3" ) ]

plot(CO2.mg.m3 ~ Sampling.Time.min,
     
     data = Gas.Series.2022.CO2[Gas.Series.2022.CO2$Series == "2022-09-01_4_Clover_B" , c("Sampling.Time.min" , "CO2.mg.m3" ) ],
     
     main = "2022-09-01_4_Clover_B")

Manual.LR <- lm(CO2.mg.m3 ~ Sampling.Time.min, 
                
                data = Gas.Series.2022.CO2[Gas.Series.2022.CO2$Series == "2022-09-01_4_Clover_B" , 
                                           
                                           c("Sampling.Time.min" , "CO2.mg.m3" ) ][1:3,]) ;

abline(coef = coefficients(Manual.LR ))

text.y <- mean(Gas.Series.2022.CO2[Gas.Series.2022.CO2$Series == "2022-09-01_4_Clover_B","CO2.mg.m3" ]) 

text( x = 15 , y = text.y,  labels = paste0(round(coefficients(Manual.LR )[1]) , " + " , 
                                            
                                            round(coefficients(Manual.LR )[2]), " => ", 
                                            
                                            signif(coefficients(Manual.LR )[2] * 
                                                     
                                                     (Chamber.Dimensions[Chamber.Dimensions$DIMENSION == "Volume" , "VALUE.m"] / 
                                                        
                                                        Chamber.Dimensions[Chamber.Dimensions$DIMENSION == "Surface.Area" , "VALUE.m"]),4)))



Gas.HRM.Results.2022.CO2[Gas.HRM.Results.2022.CO2$Series == "2022-09-01_4_Clover_B" , "Manual.LR.f0"] <- 
  
  coefficients(Manual.LR )[2] * (Chamber.Dimensions[Chamber.Dimensions$DIMENSION == "Volume" , "VALUE.m"] / 
                                   
                                   Chamber.Dimensions[Chamber.Dimensions$DIMENSION == "Surface.Area" , "VALUE.m"])




rm(Manual.LR , text.y )


Gas.HRM.Results.2022.CO2[which(!is.na(Gas.HRM.Results.2022.CO2$Manual.LR.f0)),]


browser()



###############################################################################################################
#                          Calculate N2O flux with the HMR package
###############################################################################################################





read.table(file = "Gas_Series_2022_N2O_2026_12_18_20_04_30.csv", header = F, sep = ",")


str(read.csv(file = "Gas_Series_2022_N2O_2026_12_18_20_04_30.csv", header = T, sep = ","))


# With RStudio, HMR in interactive mode (FollowHMR=FALSE) is not supported by the standard GUI,
# but by the X11() GUI. Interactive mode is also supported by the standard R GUI.
# initilalize and open a X11() graphical device


browser()



# Gas.HRM.Results.2022.N2O <- HMR(filename = "Gas_Series_2022_N2O_2026_12_18_20_04_30.csv", dec = "." , sep = ",", SatPct = NA,
#
#                                 SatTimeMin = NA, pfvar = Pfvar$N2O, pfalpha = 0.05,  LR.always = T , FollowHMR = T,
#
#                                 IfNoValidHMR = 'LR', IfNoFlux = 'No flux',  IfNoSignal = 'No flux') ;
#
# # # # Results are written in the csv file named HRM - "Series data file name"


Gas.HRM.Results.2022.N2O <- read.table(file = "HMR - Gas_Series_2022_N2O_2026_12_18_20_04_30.csv", header = T, sep = ",") ;

Gas.HRM.Results.2022.N2O[which(is.na(Gas.HRM.Results.2022.N2O$Series)),]


str(Gas.HRM.Results.2022.N2O)


plot(Gas.HRM.Results.2022.N2O$LR.f0)


plot(Gas.HRM.Results.2022.N2O$f0)


# browser()

###############################################################################################################
#                           
#                   Collect N2O HMR comments for the statistical analysis later on
#
###############################################################################################################

str(HMR.Data.2022.Notes.3)

str(Gas.HRM.Results.2022.N2O)

names(Gas.HRM.Results.2022.N2O)


HMR.Data.2022.Notes.4 <- merge(HMR.Data.2022.Notes.3 , Gas.HRM.Results.2022.N2O[ , c("Series" ,"Warning", "Prefilter" ) ],
                               
                               by = "Series" , all.x = T) ;


str(HMR.Data.2022.Notes.4)

names(HMR.Data.2022.Notes.4)

names(HMR.Data.2022.Notes.4)[c(7,8)] <- c("Warning.N2O" ,  "Prefilter.N2O" ) ;


###############################################################################################################
#                           
#                                     Check N2O HMR results 
#
###############################################################################################################

unique(Gas.HRM.Results.2022.N2O$Warning) 

# [1] "None"                                    "Standard error could not be computed"   
# [3] "Data error"                              "No residual degrees of freedom with n=3"


###############################################################################################################
#                           
#                   Check N2O HMR results with "Data error" Warning and add comments 
#
###############################################################################################################


Gas.HRM.Results.2022.N2O$Coment.FM.N2O <- "None" ;

Gas.HRM.Results.2022.N2O[Gas.HRM.Results.2022.N2O$Warning == "Data error" , ]

Gas.HRM.Results.2022.N2O[Gas.HRM.Results.2022.N2O$Warning == "Data error" , "Series" ]

# "2022-06-23_1_Trit_C" "2022-07-07_3_Trit_C" "2022-07-19_1_3Spp_C"


### check which series has already inspected when doing CO2 HRM  

# [1] "2022-06-09_2_Trit_A"   "2022-06-09_4_Clover_C" "2022-06-09_4_Clover_D" "2022-06-23_1_Clover_D"
# [5] "2022-09-01_4_Clover_B"

c("2022-06-23_1_Trit_C" , "2022-07-07_3_Trit_C" , "2022-07-19_1_3Spp_C") %in% 
  
  c("2022-06-09_2_Trit_A" ,  "2022-06-09_4_Clover_C" , "2022-06-09_4_Clover_D" , 
    
    "2022-06-23_1_Clover_D" ,"2022-09-01_4_Clover_B" )

### None of the series was inspected when doing CO2 HRM 

######  "2022-06-23_1_Trit_C"  ######

Gas.Series.2022.N2O[Gas.Series.2022.N2O$Series == "2022-06-23_1_Trit_C" , c("Series" , "Sampling.Time.min" , "N2O.mg.m3" ) ]

plot(N2O.mg.m3 ~ Sampling.Time.min,
     
     data = Gas.Series.2022.N2O[Gas.Series.2022.N2O$Series == "2022-06-23_1_Trit_C" , c("Sampling.Time.min" , "N2O.mg.m3" ) ],
     
     main = "2022-06-23_1_Trit_C")


plot(CO2.mg.m3 ~ Sampling.Time.min,
     
     data = Gas.Series.2022.CO2[Gas.Series.2022.CO2$Series == "2022-06-23_1_Trit_C" , c("Sampling.Time.min" , "CO2.mg.m3" ) ],
     
     main = "2022-06-23_1_Trit_C")


##### The series seems ok Calculate manually  #####

Gas.Series.2022.N2O[Gas.Series.2022.N2O$Series == "2022-06-23_1_Trit_C" , c("Series" , "Sampling.Time.min" , "N2O.mg.m3" ) ]

plot(N2O.mg.m3 ~ Sampling.Time.min,
     
     data = Gas.Series.2022.N2O[Gas.Series.2022.N2O$Series == "2022-06-23_1_Trit_C" , c("Sampling.Time.min" , "N2O.mg.m3" ) ],
     
     main = "2022-06-23_1_Trit_C")

Manual.LR <- lm(N2O.mg.m3 ~ Sampling.Time.min, 
                
                data = Gas.Series.2022.N2O[Gas.Series.2022.N2O$Series == "2022-06-23_1_Trit_C" , 
                                           
                                           c("Sampling.Time.min" , "N2O.mg.m3" ) ]) ;

abline(coef = coefficients(Manual.LR ))

text.y <- mean(Gas.Series.2022.N2O[Gas.Series.2022.N2O$Series == "2022-06-23_1_Trit_C","N2O.mg.m3" ]) 

text( x = 15 , y = text.y,  labels = paste0(round(coefficients(Manual.LR )[1]) , " + " , 
                                            
                                            round(coefficients(Manual.LR )[2]), " => ", 
                                            
                                            signif(coefficients(Manual.LR )[2] * 
                                                     
                                                     (Chamber.Dimensions[Chamber.Dimensions$DIMENSION == "Volume" , "VALUE.m"] / 
                                                        
                                                        Chamber.Dimensions[Chamber.Dimensions$DIMENSION == "Surface.Area" , "VALUE.m"]),4)))



Gas.HRM.Results.2022.N2O[Gas.HRM.Results.2022.N2O$Series == "2022-06-23_1_Trit_C" , "Manual.LR.f0"] <- 
  
  coefficients(Manual.LR )[2] * (Chamber.Dimensions[Chamber.Dimensions$DIMENSION == "Volume" , "VALUE.m"] / 
                                   
                                   Chamber.Dimensions[Chamber.Dimensions$DIMENSION == "Surface.Area" , "VALUE.m"])




rm(Manual.LR , text.y )


##### The series seems ok except point T30. Calculate manually with three points for CO2 as well #####


Gas.Series.2022.CO2[Gas.Series.2022.CO2$Series == "2022-06-23_1_Trit_C" , c("Series" , "Sampling.Time.min" , "CO2.mg.m3" ) ]

plot(CO2.mg.m3 ~ Sampling.Time.min,
     
     data = Gas.Series.2022.CO2[Gas.Series.2022.CO2$Series == "2022-06-23_1_Trit_C" , c("Sampling.Time.min" , "CO2.mg.m3" ) ],
     
     main = "2022-06-23_1_Trit_C")

Manual.LR <- lm(CO2.mg.m3 ~ Sampling.Time.min, 
                
                data = Gas.Series.2022.CO2[Gas.Series.2022.CO2$Series == "2022-06-23_1_Trit_C" , 
                                           
                                           c("Sampling.Time.min" , "CO2.mg.m3" ) ]) ;

abline(coef = coefficients(Manual.LR ))

text.y <- mean(Gas.Series.2022.CO2[Gas.Series.2022.CO2$Series == "2022-06-23_1_Trit_C","CO2.mg.m3" ]) 

text( x = 15 , y = text.y,  labels = paste0(round(coefficients(Manual.LR )[1]) , " + " , 
                                            
                                            round(coefficients(Manual.LR )[2]), " => ", 
                                            
                                            signif(coefficients(Manual.LR )[2] * 
                                                     
                                                     (Chamber.Dimensions[Chamber.Dimensions$DIMENSION == "Volume" , "VALUE.m"] / 
                                                        
                                                        Chamber.Dimensions[Chamber.Dimensions$DIMENSION == "Surface.Area" , "VALUE.m"]),4)))



Gas.HRM.Results.2022.CO2[Gas.HRM.Results.2022.CO2$Series == "2022-06-23_1_Trit_C" , "Manual.LR.f0"] <- 
  
  coefficients(Manual.LR )[2] * (Chamber.Dimensions[Chamber.Dimensions$DIMENSION == "Volume" , "VALUE.m"] / 
                                   
                                   Chamber.Dimensions[Chamber.Dimensions$DIMENSION == "Surface.Area" , "VALUE.m"])




rm(Manual.LR , text.y )



######  "2022-07-07_3_Trit_C"  ######

Gas.Series.2022.N2O[Gas.Series.2022.N2O$Series == "2022-07-07_3_Trit_C" , c("Series" , "Sampling.Time.min" , "N2O.mg.m3" ) ]

plot(N2O.mg.m3 ~ Sampling.Time.min,
     
     data = Gas.Series.2022.N2O[Gas.Series.2022.N2O$Series == "2022-07-07_3_Trit_C" , c("Sampling.Time.min" , "N2O.mg.m3" ) ],
     
     main = "2022-07-07_3_Trit_C")


plot(CO2.mg.m3 ~ Sampling.Time.min,
     
     data = Gas.Series.2022.CO2[Gas.Series.2022.CO2$Series == "2022-07-07_3_Trit_C" , c("Sampling.Time.min" , "CO2.mg.m3" ) ],
     
     main = "2022-07-07_3_Trit_C")


##### The N2O series  is correctly classified as noise   #####


Gas.HRM.Results.2022.N2O[Gas.HRM.Results.2022.N2O$Series == "2022-07-07_3_Trit_C" , "Manual.LR.f0"] <- 0 ;
  
  

##### The series seems ok except point T45. Calculate manually with three points for CO2 #####


Gas.Series.2022.CO2[Gas.Series.2022.CO2$Series == "2022-07-07_3_Trit_C" , c("Series" , "Sampling.Time.min" , "CO2.mg.m3" ) ]

plot(CO2.mg.m3 ~ Sampling.Time.min,
     
     data = Gas.Series.2022.CO2[Gas.Series.2022.CO2$Series == "2022-07-07_3_Trit_C" , c("Sampling.Time.min" , "CO2.mg.m3" ) ],
     
     main = "2022-07-07_3_Trit_C")

Manual.LR <- lm(CO2.mg.m3 ~ Sampling.Time.min, 
                
                data = Gas.Series.2022.CO2[Gas.Series.2022.CO2$Series == "2022-07-07_3_Trit_C" , 
                                           
                                           c("Sampling.Time.min" , "CO2.mg.m3" ) ] [1:3,]) ;

abline(coef = coefficients(Manual.LR ))

text.y <- mean(Gas.Series.2022.CO2[Gas.Series.2022.CO2$Series == "2022-07-07_3_Trit_C","CO2.mg.m3" ]) 

text( x = 15 , y = text.y,  labels = paste0(round(coefficients(Manual.LR )[1]) , " + " , 
                                            
                                            round(coefficients(Manual.LR )[2]), " => ", 
                                            
                                            signif(coefficients(Manual.LR )[2] * 
                                                     
                                                     (Chamber.Dimensions[Chamber.Dimensions$DIMENSION == "Volume" , "VALUE.m"] / 
                                                        
                                                        Chamber.Dimensions[Chamber.Dimensions$DIMENSION == "Surface.Area" , "VALUE.m"]),4)))



Gas.HRM.Results.2022.CO2[Gas.HRM.Results.2022.CO2$Series == "2022-07-07_3_Trit_C" , "Manual.LR.f0"] <- 
  
  coefficients(Manual.LR )[2] * (Chamber.Dimensions[Chamber.Dimensions$DIMENSION == "Volume" , "VALUE.m"] / 
                                   
                                   Chamber.Dimensions[Chamber.Dimensions$DIMENSION == "Surface.Area" , "VALUE.m"])




rm(Manual.LR , text.y )




######  "2022-07-19_1_3Spp_C"  ######

Gas.Series.2022.N2O[Gas.Series.2022.N2O$Series == "2022-07-19_1_3Spp_C" , c("Series" , "Sampling.Time.min" , "N2O.mg.m3" ) ]

plot(N2O.mg.m3 ~ Sampling.Time.min,
     
     data = Gas.Series.2022.N2O[Gas.Series.2022.N2O$Series == "2022-07-19_1_3Spp_C" , c("Sampling.Time.min" , "N2O.mg.m3" ) ],
     
     main = "2022-07-19_1_3Spp_C")


plot(CO2.mg.m3 ~ Sampling.Time.min,
     
     data = Gas.Series.2022.CO2[Gas.Series.2022.CO2$Series == "2022-07-19_1_3Spp_C" , c("Sampling.Time.min" , "CO2.mg.m3" ) ],
     
     main = "2022-07-19_1_3Spp_C")

##### The N2O series  is correctly classified as noise   #####


Gas.HRM.Results.2022.N2O[Gas.HRM.Results.2022.N2O$Series == "2022-07-19_1_3Spp_C" , "Manual.LR.f0"] <- 0 ;


##### The CO2 series is ok . Do change it in the CO2 HMR  #####


###############################################################################################################
#                           
#                   Check N2O HMR results with "Standard error could not be computed" Warning and add comments 
#
###############################################################################################################

Gas.HRM.Results.2022.N2O[Gas.HRM.Results.2022.N2O$Warning == "Standard error could not be computed" , ]

Gas.HRM.Results.2022.N2O[Gas.HRM.Results.2022.N2O$Warning == "Standard error could not be computed" ,"Series"]


##### No N2O series with "Standard error could not be computed"

###############################################################################################################
#                           
#                   Check N2O HMR results with "No residual degrees of freedom with n=3" Warning and add comments 
#
###############################################################################################################

Gas.HRM.Results.2022.N2O[Gas.HRM.Results.2022.N2O$Warning == "No residual degrees of freedom with n=3" , ]

Gas.HRM.Results.2022.N2O[Gas.HRM.Results.2022.N2O$Warning == "No residual degrees of freedom with n=3" ,"Series"]

# [1] "2022-06-09_3_Clover_A" "2022-06-09_3_Clover_C" "2022-06-23_2_Trit_C"


#### Check Series ####

n3 <- Gas.HRM.Results.2022.N2O[Gas.HRM.Results.2022.N2O$Warning == "No residual degrees of freedom with n=3" , "Series"]  ;

# i = n3[1]

for (i in n3)  {
  
  Gas.Series.2022.N2O[Gas.Series.2022.N2O$Series == i , c("Sampling.Time.min" , "N2O.mg.m3" ) ]
  
  plot(N2O.mg.m3 ~ Sampling.Time.min , 
       
       data = Gas.Series.2022.N2O[Gas.Series.2022.N2O$Series == i , 
                                  
                                  c("Sampling.Time.min" , "N2O.mg.m3" ) ], main = i )
  
  plot(CO2.mg.m3 ~ Sampling.Time.min ,
       
       data = Gas.Series.2022.CO2[Gas.Series.2022.CO2$Series == i, 
                                  
                                  c("Sampling.Time.min" , "CO2.mg.m3" ) ] , main = i)
  
  
}
rm(i, n3)


##### No Series with bad data #####


###############################################################################################################
#                           
#                   Check N2O HMR results with Prefilter "Noise" 
#
###############################################################################################################

unique(Gas.HRM.Results.2022.N2O$Prefilter) 

# [1] "Signal" "Noise"  "None"

Gas.HRM.Results.2022.N2O[Gas.HRM.Results.2022.N2O$Prefilter == "Noise",]

Gas.HRM.Results.2022.N2O[Gas.HRM.Results.2022.N2O$Prefilter == "Noise", "Series"]


### check which series has already inspected when doing CO2 HRM  

which(Gas.HRM.Results.2022.N2O[Gas.HRM.Results.2022.N2O$Prefilter == "Noise", "Series"] %in%
        
        Gas.HRM.Results.2022.CO2[Gas.HRM.Results.2022.CO2$Prefilter == "Noise", "Series"]) 

Gas.HRM.Results.2022.N2O[which(Gas.HRM.Results.2022.N2O[Gas.HRM.Results.2022.N2O$Prefilter == "Noise", "Series"] %in%
                                 
                                 Gas.HRM.Results.2022.CO2[Gas.HRM.Results.2022.CO2$Prefilter == "Noise", "Series"]) ,
                         
                         "Series"] 

# "2022-06-09_1_3Spp_A"   "2022-06-09_1_Clover_C" "2022-07-07_2_3Spp_A"  


Gas.HRM.Results.2022.N2O[which(!Gas.HRM.Results.2022.N2O[Gas.HRM.Results.2022.N2O$Prefilter == "Noise", "Series"] %in%
        
        Gas.HRM.Results.2022.CO2[Gas.HRM.Results.2022.CO2$Prefilter == "Noise", "Series"]) , 
        
        "Series"]

######## Many many series ########


#k = Gas.HRM.Results.2022.N2O[Gas.HRM.Results.2022.N2O$Prefilter == "Noise", "Series"][1]

for (k in Gas.HRM.Results.2022.N2O[Gas.HRM.Results.2022.N2O$Prefilter == "Noise", "Series"]) {
  
  print(Gas.Series.2022.N2O[Gas.Series.2022.N2O$Series == k , c("Series" ,"Sampling.Time.min" , "N2O.mg.m3" ) ])
  
  
  
  plot(CO2.mg.m3 ~ Sampling.Time.min ,
       
       data = Gas.Series.2022.CO2[Gas.Series.2022.N2O$Series == k, 
                                  
                                  c("Sampling.Time.min" , "CO2.mg.m3" ) ] , main = k)
  
  
  plot(N2O.mg.m3 ~ Sampling.Time.min , 
       
       data = Gas.Series.2022.N2O[Gas.Series.2022.N2O$Series == k , 
                                  
                                  c("Sampling.Time.min" , "N2O.mg.m3" ) ], main = k )
  
   #browser()
  
}

rm(k)

#### all the series are correctly categorized as noise. Some have good data, but the concentration
#### change is very small that the effective flux is zero 

N2O.Noise <- Gas.HRM.Results.2022.N2O[Gas.HRM.Results.2022.N2O$Prefilter == "Noise", "LR.f0"] ;

plot(Gas.HRM.Results.2022.N2O[Gas.HRM.Results.2022.N2O$Prefilter == "Noise", "LR.f0"])
  
  
  
###############################################################################################################
#                           
#                   Check N2O HMR results with LR.Warning "Data error" 
#
###############################################################################################################

unique(Gas.HRM.Results.2022.N2O$LR.Warning)

Gas.HRM.Results.2022.N2O[Gas.HRM.Results.2022.N2O$LR.Warning == "C0<=0",]

Gas.HRM.Results.2022.N2O[Gas.HRM.Results.2022.N2O$LR.Warning == "C0<=0","Series"]

# "2022-06-09_1_3Spp_B"   "2022-06-09_1_Clover_C"



##### "2022-06-09_1_3Spp_B" #####


Gas.Series.2022.N2O[Gas.Series.2022.N2O$Series == "2022-06-09_1_3Spp_B" , c("Series" ,"Sampling.Time.min" , "N2O.mg.m3" ) ]


plot(CO2.mg.m3 ~ Sampling.Time.min ,
     
     data = Gas.Series.2022.CO2[Gas.Series.2022.N2O$Series == "2022-06-09_1_3Spp_B", 
                                
                                c("Sampling.Time.min" , "CO2.mg.m3" ) ] , main = "2022-06-09_1_3Spp_B")

plot(N2O.mg.m3 ~ Sampling.Time.min , 
     
     data = Gas.Series.2022.N2O[Gas.Series.2022.N2O$Series == "2022-06-09_1_3Spp_B" , 
                                
                                c("Sampling.Time.min" , "N2O.mg.m3" ) ], main = "2022-06-09_1_3Spp_B" )



##### "2022-06-09_1_3Spp_B" #####


Gas.Series.2022.N2O[Gas.Series.2022.N2O$Series == "2022-06-09_1_3Spp_B" , c("Series" ,"Sampling.Time.min" , "N2O.mg.m3" ) ]


plot(CO2.mg.m3 ~ Sampling.Time.min ,
     
     data = Gas.Series.2022.CO2[Gas.Series.2022.N2O$Series == "2022-06-09_1_3Spp_B", 
                                
                                c("Sampling.Time.min" , "CO2.mg.m3" ) ] , main = "2022-06-09_1_3Spp_B")

plot(N2O.mg.m3 ~ Sampling.Time.min , 
     
     data = Gas.Series.2022.N2O[Gas.Series.2022.N2O$Series == "2022-06-09_1_3Spp_B" , 
                                
                                c("Sampling.Time.min" , "N2O.mg.m3" ) ], main = "2022-06-09_1_3Spp_B" )

##### ""2022-06-09_1_Clover_C" #####


Gas.Series.2022.N2O[Gas.Series.2022.N2O$Series == "2022-06-09_1_Clover_C" , c("Series" ,"Sampling.Time.min" , "N2O.mg.m3" ) ]


plot(CO2.mg.m3 ~ Sampling.Time.min ,
     
     data = Gas.Series.2022.CO2[Gas.Series.2022.N2O$Series == "2022-06-09_1_Clover_C", 
                                
                                c("Sampling.Time.min" , "CO2.mg.m3" ) ] , main = "2022-06-09_1_Clover_C")

plot(N2O.mg.m3 ~ Sampling.Time.min , 
     
     data = Gas.Series.2022.N2O[Gas.Series.2022.N2O$Series == "2022-06-09_1_3Spp_B" , 
                                
                                c("Sampling.Time.min" , "N2O.mg.m3" ) ], main = "2022-06-09_1_Clover_C" )


###### Data OK ######

###############################################################################################################
#                           
#                   Collect HMR comments for the statistical analysis later on
#
###############################################################################################################

str(HMR.Data.2022.Notes.4)



str(Gas.HRM.Results.2022.N2O)

names(Gas.HRM.Results.2022.N2O)

HMR.Data.2022.Notes.5 <- merge(HMR.Data.2022.Notes.4 , Gas.HRM.Results.2022.N2O[ , c("Series" , "Coment.FM.N2O") ],
                               
                               by = "Series" , all.x = T) ;

str(HMR.Data.2022.Notes.5)

names(HMR.Data.2022.Notes.5)

names(HMR.Data.2022.Notes.5)[9] <- "Coment.FM.N2O.1" ;

str(HMR.Data.2022.Notes.5)

str(Gas.HRM.Results.2022.N2O)


HMR.Data.2022.Notes.6 <- merge(HMR.Data.2022.Notes.5 , Gas.HRM.Results.2022.CO2[ , c("Series" , "Coment.FM.CO2") ],
                               
                               by = "Series" , all.x = T) ;
                               
                               
str(HMR.Data.2022.Notes.6)

names(HMR.Data.2022.Notes.6)[10] <- "Coment.FM.CO2.2" ;


###############################################################################################################
#                           
#                   Check N2O HMR for negative fluxes 
#
###############################################################################################################


Gas.HRM.Results.2022.N2O[which(Gas.HRM.Results.2022.N2O$LR.f0 < 0 ),]

Negative.Fluxes.N2O <- Gas.HRM.Results.2022.N2O[which(Gas.HRM.Results.2022.N2O$LR.f0 < 0 ),] ;


###############################################################################################################
#                           
#                   Collect HMR comments for the statistical analysis later on
#
###############################################################################################################


str(HMR.Data.2022.Notes.6)

str(Gas.HRM.Results.2022.N2O)

HMR.Data.2022.Notes.6$Negative.Fluxes.N2O <- NA ;


HMR.Data.2022.Notes.6[HMR.Data.2022.Notes.6$Series %in% Negative.Fluxes.N2O , "Negative.Fluxes.N2O" ] <- "Negative.Fluxes.N2O" ;

str(HMR.Data.2022.Notes.6)


#### All negative values are very close to 0 ###

plot(Gas.HRM.Results.2022.N2O[which(Gas.HRM.Results.2022.N2O$LR.f0 < 0 ) , "LR.f0"])


Gas.HRM.Results.2022.N2O[which(Gas.HRM.Results.2022.N2O$LR.f0 < 0 ), "LR.f0"] <- 0 ;



###############################################################################################################
#                           
#                                 Complete N2O HMR Results 
#
###############################################################################################################

str(Gas.HRM.Results.2022.N2O)

Gas.HRM.Results.2022.N2O$Coment.FM.N2O

which(!Gas.HRM.Results.2022.N2O$Coment.FM.N2O == "None", )

Gas.HRM.Results.2022.N2O[which(!Gas.HRM.Results.2022.N2O$Coment.FM.N2O == "None") , ]

Gas.HRM.Results.2022.N2O[which(!Gas.HRM.Results.2022.N2O$Coment.FM.N2O == "None") , c("Series" , "Warning" ,"Coment.FM.N2O") ]




###############################################################################################################
#
#                                      Check CO2 Flux Data
#    
###############################################################################################################


str(Gas.HRM.Results.2022.CO2)


which(is.na(Gas.HRM.Results.2022.CO2$LR.f0))

Gas.HRM.Results.2022.CO2[which(is.na(Gas.HRM.Results.2022.CO2$LR.f0)) , ]

Gas.HRM.Results.2022.CO2[which(!is.na(Gas.HRM.Results.2022.CO2$Manual.LR.f0)) , ]


plot(Gas.HRM.Results.2022.CO2$LR.f0, col = "blue")

points(Gas.HRM.Results.2022.CO2$Manual.LR.f0, col = "red")



####### Select Flux Columns CO2 #######

names(Gas.HRM.Results.2022.CO2)

# [1] "Series"          "f0"              "f0.se"           "f0.p"            "f0.lo95"        
# [6] "f0.up95"         "Method"          "Warning"         "Prefilter"       "Prefilter.p"    
# [11] "SatCrit.Warning" "LR.f0"           "LR.f0.se"        "LR.f0.p"         "LR.f0.lo95"     
# [16] "LR.f0.up95"      "LR.Warning"      "Coment.FM.CO2"   "Manual.LR.f0"  

CO2.Flux.2022 <- Gas.HRM.Results.2022.CO2[ , c("Series" , "LR.f0" , "Manual.LR.f0" , "Prefilter" , "Coment.FM.CO2" )] ;

CO2.Flux.2022$Flux.CO2.mg.min.m2 <- CO2.Flux.2022$LR.f0 ;

#### Prefilter noise is 0 flux ####

CO2.Flux.2022[CO2.Flux.2022$Prefilter == "Noise" , "Flux.CO2.mg.min.m2" ] <- 0;


#### check data with Comment.FM.CO2 ####

CO2.Flux.2022[!CO2.Flux.2022$Coment.FM.CO2 == "None",]

CO2.Flux.2022[which(is.na(CO2.Flux.2022$LR.f0)),]

CO2.Flux.2022[which(is.na(CO2.Flux.2022$LR.f0)), "Flux.CO2.mg.min.m2" ] <- CO2.Flux.2022[which(is.na(CO2.Flux.2022$LR.f0)), "Manual.LR.f0" ] ;

#### Check for NA ####

str(CO2.Flux.2022)

anyNA(CO2.Flux.2022$Flux.CO2.mg.min.m2)

which(is.na(CO2.Flux.2022$Flux.CO2.mg.min.m2))

CO2.Flux.2022[which(is.na(CO2.Flux.2022$Flux.CO2.mg.min.m2)) , ]


#### Check for negative fluxes #####

CO2.Flux.2022[which(CO2.Flux.2022$Flux.CO2.mg.min.m2 < 0) , "Series" ]

# [1] "2022-06-23_1_Clover_B" "2022-06-23_3_Trit_A"   "2022-07-07_3_Trit_C"   "2022-09-10_4_Trit_C"  
# [5] "2022-09-27_4_Clover_C" "2022-10-05_1_Trit_A"   "2022-10-05_1_Trit_C"   "2022-10-05_3_3Spp_C"  
# [9] "2022-10-05_4_Clover_B"


plot(CO2.Flux.2022[which(CO2.Flux.2022$Flux.CO2.mg.min.m2 < 0) , "Flux.CO2.mg.min.m2" ])


Negative.CO2.Fluxes <- CO2.Flux.2022[which(CO2.Flux.2022$Flux.CO2.mg.min.m2 < 0) , "Series" ] ;

# q = Negative.CO2.Fluxes[1]

for (q in Negative.CO2.Fluxes) {
  
  print(Gas.Series.2022.CO2[Gas.Series.2022.CO2$Series == q , c("Series" , "Sampling.Time.min", "CO2.mg.m3")  ])
  
  
  plot(CO2.mg.m3 ~ Sampling.Time.min , 
       
       data = Gas.Series.2022.CO2[Gas.Series.2022.CO2$Series == q , 
                                  
                                  c("Sampling.Time.min" , "CO2.mg.m3" ) ], main = q )
  
  #  browser()
  
  
  
}

##### Only "2022-07-07_3_Trit_C" seems to have good data the rest is bad data 

CO2.Flux.2022[CO2.Flux.2022$Series == "2022-07-07_3_Trit_C" ,]

Negative.CO2.Fluxes[which(!Negative.CO2.Fluxes %in% c("2022-07-07_3_Trit_C"))]

Negative.CO2.Fluxes <- Negative.CO2.Fluxes[which(!Negative.CO2.Fluxes %in% c("2022-07-07_3_Trit_C"))];


###############################################################################################################
#                           
#                   Collect HMR comments for the statistical analysis later on
#
###############################################################################################################

str(HMR.Data.2022.Notes.6)

str(Negative.CO2.Fluxes)

HMR.Data.2022.Notes.6$Negative.CO2.Fluxes <- NA;


HMR.Data.2022.Notes.6[HMR.Data.2022.Notes.6$Series %in% Negative.CO2.Fluxes , "Negative.CO2.Fluxes" ] <- "Negative.CO2.Fluxes" ;

str(HMR.Data.2022.Notes.6)



CO2.Flux.2022[CO2.Flux.2022$Series %in% Negative.CO2.Fluxes,]


CO2.Flux.2022 <- CO2.Flux.2022[!CO2.Flux.2022$Series %in% Negative.CO2.Fluxes,] ;
 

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


CO2.Flux.2022$Flux.C.kg.day.ha <- CO2.Flux.2022$Flux.CO2.mg.min.m2 * (12.0107 / 44.0095) * 
  
  (24*60/1) * (10000/1) * (1 / 10e6) ;


plot(CO2.Flux.2022$Flux.C.kg.day.ha)




###############################################################################################################
#
#                                      Check N2O Flux Data
#    
###############################################################################################################


str(Gas.HRM.Results.2022.CO2$Series) # 436

str(Gas.HRM.Results.2022.N2O$Series) # 438


which(!Gas.HRM.Results.2022.N2O$Series %in% Gas.HRM.Results.2022.CO2$Series) # 36 37


str(which(Gas.HRM.Results.2022.N2O$Series %in% Gas.HRM.Results.2022.CO2$Series)) #436

Gas.HRM.Results.2022.N2O <- Gas.HRM.Results.2022.N2O[which(Gas.HRM.Results.2022.N2O$Series %in% 
                                                             
                                                             Gas.HRM.Results.2022.CO2$Series) ,] ;


which(is.na(Gas.HRM.Results.2022.CO2$LR.f0))

Gas.HRM.Results.2022.CO2[which(is.na(Gas.HRM.Results.2022.CO2$LR.f0)) , ]

Gas.HRM.Results.2022.CO2[which(!is.na(Gas.HRM.Results.2022.CO2$Manual.LR.f0)) , ]


plot(Gas.HRM.Results.2022.CO2$LR.f0, col = "blue")

points(Gas.HRM.Results.2022.CO2$Manual.LR.f0, col = "red")


####### Select Flux Columns N2O #######

names(Gas.HRM.Results.2022.N2O)

# [1] "Series"          "f0"              "f0.se"           "f0.p"            "f0.lo95"        
# [6] "f0.up95"         "Method"          "Warning"         "Prefilter"       "Prefilter.p"    
# [11] "SatCrit.Warning" "LR.f0"           "LR.f0.se"        "LR.f0.p"         "LR.f0.lo95"     
# [16] "LR.f0.up95"      "LR.Warning"      "Coment.FM.N2O"   "Manual.LR.f0"   


N2O.Flux.2022 <- Gas.HRM.Results.2022.N2O[ , c("Series" , "LR.f0" , "Manual.LR.f0" , "Prefilter" , "Coment.FM.N2O" )] ;

N2O.Flux.2022$Flux.N2O.mg.min.m2 <- N2O.Flux.2022$LR.f0 ;


#### Prefilter noise is 0 flux ####


N2O.Flux.2022[N2O.Flux.2022$Prefilter == "Noise" , "Flux.N2O.mg.min.m2" ] <- 0 ;

#### check data with Comment.FM.N2O ####

N2O.Flux.2022[!N2O.Flux.2022$Coment.FM.N2O == "None",]


N2O.Flux.2022[which(is.na(N2O.Flux.2022$LR.f0)), "Series"]

Gas.HRM.Results.2022.N2O[which(is.na(Gas.HRM.Results.2022.N2O$LR.f0)), "Series" ] 

Gas.HRM.Results.2022.N2O[which(is.na(Gas.HRM.Results.2022.N2O$LR.f0)), c("Series"  , "Manual.LR.f0")]



N2O.Flux.2022[which(is.na(N2O.Flux.2022$LR.f0)), "Flux.N2O.mg.min.m2" ] <- 
  
  Gas.HRM.Results.2022.N2O[which(is.na(Gas.HRM.Results.2022.N2O$LR.f0)), "Manual.LR.f0"] ;



#### Check for NA ####

anyNA(N2O.Flux.2022$Flux.N2O.mg.min.m2)

str(N2O.Flux.2022)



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



N2O.Flux.2022$Flux.N.g.day.ha <- N2O.Flux.2022$Flux.N2O.mg.min.m2 * (14.0067 / 44.0128) * 
  
  (24*60/1) * (10000/1) * (1 / 1000) ;

plot(N2O.Flux.2022$Flux.N.g.day.ha)

str(N2O.Flux.2022)







###############################################################################################################
#
#                   Put together the database for analysis 
#    
###############################################################################################################

Flux.Data.2022 <- merge(CO2.Flux.2022[ , c("Series" , "Flux.CO2.mg.min.m2" , "Flux.C.kg.day.ha" )] , 
                        
                        N2O.Flux.2022[,c("Series" , "Flux.N2O.mg.min.m2" , "Flux.N.g.day.ha" )] , by = "Series") ;

str(Flux.Data.2022)

##############################################################################################################
#                           
#                                         Write 2021 flux Data 
#
###############################################################################################################



# Working.Date <- format(Sys.time() , "%Y_%m_%d_%H_%M_%S") ;
# 
# write.csv(x = Flux.Data.2022, file = paste0("C:\\Users\\frm10\\OneDrive - The Pennsylvania State University\\",
# 
# "Current_Projects\\CCC Based Experiments\\StrategicTillage_NitrogenLosses_OrganicCoverCrops\\" ,
# 
# "DataAnalysis\\RCode\\GCResultsAnalysis\\FluxDataAnalysisResults\\Flux_Data_2022","_",
# 
# Working.Date , ".csv") , row.names = F ) ;
# 






