##############################################################################################################
# 
# 
# Program to Collect GC data from Professor Lauren McPhillips Agilent 8890 Gas Chromatograph
# 
#     This program is focused on curating measurements on year 2021
# 
# 
#  Felipe Montes 2026/06/02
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

###############################################################################################################
#                           load the libraries that are needed   
###############################################################################################################

library(openxlsx)

library(lattice)

library(pdftools)

library(stringr)

library(quantreg)

library(HMR)



###############################################################################################################
#                             Setting up working directory  Loading Packages and Setting up working directory                        
###############################################################################################################


#      set the working directory

# readClipboard() 

setwd(paste0( "C:\\Users\\frm10\\OneDrive - The Pennsylvania State University\\Current_Projects\\" , 

     "CCC Based Experiments\\StrategicTillage_NitrogenLosses_OrganicCoverCrops\\DataAnalysis\\RCode\\GCResultsAnalysis"));


#  source(file = "DataCurationGCAnalysis2021.R", verbose = T )


#### Read data  #####


PeakArea.results.2021 <- read.csv(file = paste0("FluxDataAnalysisResults\\GCcompiledResults_2021_2026_12_11_12_25_26.csv" ) , header = T) ;

###############################################################################################################
#                           
#                              Checking for duplicated records
#
###############################################################################################################

str(PeakArea.results.2021)

head(PeakArea.results.2021)

anyDuplicated(PeakArea.results.2021, MARGIN = c(1,2))



##################################  Remove duplicates  ######################################################

PeakArea.results.2021.1 <- PeakArea.results.2021[!duplicated(PeakArea.results.2021, MARGIN = c(1,2)),] ;

str(PeakArea.results.2021.1)


anyDuplicated(PeakArea.results.2021.1, MARGIN = c(1,2))

PeakArea.results.2021 <- PeakArea.results.2021.1  ;

str(PeakArea.results.2021) 

rm(PeakArea.results.2021.1)


#################################################################################################################
#                           
#                              Check for repeated measurements 
#
###############################################################################################################

names(PeakArea.results.2021)

anyDuplicated(PeakArea.results.2021[,c(4,5,6)], MARGIN = c(1,2))

# There are 174 duplicate measurements. Not duplicate records, but GC measurements 
# 
# that were repeated in two different analysis

which(duplicated(PeakArea.results.2021[,c(4,5,6)], MARGIN = c(1,2)))

duplicated(PeakArea.results.2021[,c(4,5,6)], MARGIN = 0)

which(duplicated(PeakArea.results.2021[,c(4,5,6)], MARGIN = 0))

#  Find out which measurements are repeated and why

str(PeakArea.results.2021)

PeakArea.results.2021.Repeated <- PeakArea.results.2021[duplicated(PeakArea.results.2021[,c(4,5,6)], MARGIN = c(1,2)),c(4,5,6,7,8) ] ;

str(PeakArea.results.2021.Repeated)

PeakArea.results.2021[,6] %in% PeakArea.results.2021.Repeated[,3]

PeakArea.results.2021[which(PeakArea.results.2021[,6] %in% PeakArea.results.2021.Repeated[,3]), ]

PeakArea.results.2021.Repeated.measures <- PeakArea.results.2021[which(PeakArea.results.2021[,6] %in%
                                                                         
                                                                         PeakArea.results.2021.Repeated[,3]), ] ;


PeakArea.results.2021.Repeated.measures[order(PeakArea.results.2021.Repeated.measures$N2O),]

                        

#### Some of the duplicated measurements are in 20210614B1B2summaryreport1.pdf  and in 20210614B1B2peakareasMERGED.pdf ###################################

#### The 20210614B1B2peakareasMERGED.pdf GC analysis was done on 06/30/2021 and the 20210614B1B2peakareasMERGED.pdf on 07/01/2021

### Comparing the two data sets 20210614B1B2summaryreport1.pdf and 20210614B1B2peakareasMERGED.pdf #############


D.20210614B1B2summaryreport1 <- PeakArea.results.2021[PeakArea.results.2021$File == "20210614B1B2summaryreport1.pdf" ,] ;

D.20210614B1B2peakareasMERGED <- PeakArea.results.2021[PeakArea.results.2021$File == "20210614B1B2peakareasMERGED.pdf" ,] ;


str(D.20210614B1B2summaryreport1)

str(D.20210614B1B2peakareasMERGED)


###  CH4  #### 

range(D.20210614B1B2summaryreport1$CH4)

range(D.20210614B1B2peakareasMERGED$CH4)

plot(D.20210614B1B2summaryreport1$CH4, col = "red", cex = 1.2)

points(D.20210614B1B2peakareasMERGED$CH4, pch = 19 , col = "blue" ,  cex = 0.9)

### CO2 ####

range(D.20210614B1B2summaryreport1$CO2)

range(D.20210614B1B2peakareasMERGED$CO2)

plot(D.20210614B1B2summaryreport1$CO2, col = "red", cex = 1.2)

points(D.20210614B1B2peakareasMERGED$CO2, pch = 19 , col = "blue" ,  cex = 0.9)


### N2O ####

range(D.20210614B1B2summaryreport1$N2O)

range(D.20210614B1B2peakareasMERGED$N2O)

plot(D.20210614B1B2summaryreport1$N2O, col = "red", cex = 1.2)

points(D.20210614B1B2peakareasMERGED$N2O, pch = 19 , col = "blue" ,  cex = 0.9)



### The data are identical, one of the data sets can be removed ####


PeakArea.results.2021.2 <- PeakArea.results.2021 ;

str(PeakArea.results.2021.2)

str(PeakArea.results.2021.2[PeakArea.results.2021.2$File == "20210614B1B2peakareasMERGED.pdf" ,])


PeakArea.results.2021 <- PeakArea.results.2021.2[PeakArea.results.2021.2$File != "20210614B1B2peakareasMERGED.pdf" ,] 

str(PeakArea.results.2021)

PeakArea.results.2021[PeakArea.results.2021$File == "20210614B1B2peakareasMERGED.pdf" ,]

rm(PeakArea.results.2021.2 , D.20210614B1B2summaryreport1 , D.20210614B1B2peakareasMERGED )

# #################################################################################################################
# 
# ### After removing the duplicates from 20210614B1B2, what repeated measures are still remain in the data set?
# 
# #################################################################################################################


PeakArea.results.2021.Repeated <- PeakArea.results.2021[duplicated(PeakArea.results.2021[,c(4,5,6)], MARGIN = c(1,2)),c(4,5,6,7,8) ] ;

str(PeakArea.results.2021.Repeated)

str(PeakArea.results.2021)

PeakArea.results.2021[,6] %in% PeakArea.results.2021.Repeated[,3]

PeakArea.results.2021[which(PeakArea.results.2021[,6] %in% PeakArea.results.2021.Repeated[,3]), ]

PeakArea.results.2021.Repeated.measures <- PeakArea.results.2021[which(PeakArea.results.2021[,6] %in%
                                                                         
                                                                         PeakArea.results.2021.Repeated[,3]), ] ;


PeakArea.results.2021.Repeated.measures[order(PeakArea.results.2021.Repeated.measures$N2O),]

unique(PeakArea.results.2021.Repeated.measures$File)

# The next repeated measures are the ones from 20210601. Mosty of them are repeated because 
# the original data sets20210601B1B2sample24-84summaryreport and 20210601B1B2sample1-22summaryreport.pdf
# does not have sample names. The sample names were taken from the 20210601calculations.xls file.
# 
# Check which records are duplicated and remove them.

PeakArea.results.2021[PeakArea.results.2021$File == "20210601B1B2sample24-84summaryreport.pdf" |
                        
                        PeakArea.results.2021$File == "20210601B1B2sample1-22summaryreport.pdf",] 

                      
Data.20210601B1B2sample24_84summaryreport <- PeakArea.results.2021[PeakArea.results.2021$File == "20210601B1B2sample24-84summaryreport.pdf",] ;

Data.20210601B1B2sample1_22summaryreport <- PeakArea.results.2021[PeakArea.results.2021$File == "20210601B1B2sample1-22summaryreport.pdf",] ;

Data.20210601calculations <- PeakArea.results.2021[PeakArea.results.2021$File == "20210601calculations.xlsx",] ;

str(Data.20210601B1B2sample24_84summaryreport)

str(Data.20210601B1B2sample1_22summaryreport)

str(Data.20210601calculations)

###  CH4  #### 

range(Data.20210601B1B2sample24_84summaryreport$CH4)

range(Data.20210601B1B2sample1_22summaryreport$CH4)

range(Data.20210601calculations$CH4, na.rm = T)

plot(Data.20210601calculations$CH4, Data.20210601calculations$N2O, col = "red", cex = 1.2)

points(Data.20210601B1B2sample24_84summaryreport$CH4,Data.20210601B1B2sample24_84summaryreport$N2O,
       
       pch = 19 , col = "blue" ,  cex = 0.9)



### CO2 ####

range(Data.20210601B1B2sample24_84summaryreport$CO2)

range(Data.20210601B1B2sample1_22summaryreport$CO2)

range(Data.20210601calculations$CO2, na.rm = T)

plot(Data.20210601calculations$CO2,Data.20210601calculations$N2O, col = "red", cex = 1.2) ;

points(Data.20210601B1B2sample1_22summaryreport$CO2,Data.20210601B1B2sample1_22summaryreport$N2O,
       
       pch = 19 , col = "blue" ,  cex = 0.9) ;

### The data from Data.20210601calculations contains all the data from 20210601B1B2sample1-22summaryreport.pdf
###  and 20210601B1B2sample24-84summaryreport.pdf, therefore the data from 20210601B1B2sample1-22summaryreport.pdf
###  and 20210601B1B2sample24-84summaryreport.pdf can be removed 


### removing data from 20210601B1B2sample1-22summaryreport.pdf

PeakArea.results.2021.3 <- PeakArea.results.2021 ;

str(PeakArea.results.2021.3)

str(PeakArea.results.2021.3[PeakArea.results.2021.3$File == "20210601B1B2sample1-22summaryreport.pdf",])


PeakArea.results.2021 <- PeakArea.results.2021.3[PeakArea.results.2021.3$File != "20210601B1B2sample1-22summaryreport.pdf" ,] 

str(PeakArea.results.2021)

PeakArea.results.2021[PeakArea.results.2021$File == "20210601B1B2sample1-22summaryreport.pdf" ,]

rm(PeakArea.results.2021.3,PeakArea.results.2021.Repeated , Data.20210601B1B2sample24_84summaryreport , 
   
   Data.20210601B1B2sample1_22summaryreport )


### removing data from 20210601B1B2sample24-84summaryreport.pdf


PeakArea.results.2021.4 <- PeakArea.results.2021 ;

str(PeakArea.results.2021.4)

str(PeakArea.results.2021.4[PeakArea.results.2021.4$File == "20210601B1B2sample24-84summaryreport.pdf",])


PeakArea.results.2021 <- PeakArea.results.2021.4[PeakArea.results.2021.4$File != "20210601B1B2sample24-84summaryreport.pdf" ,] 

str(PeakArea.results.2021)

PeakArea.results.2021[PeakArea.results.2021$File == "20210601B1B2sample24-84summaryreport.pdf" ,]

rm(PeakArea.results.2021.4)


# #################################################################################################################
# 
#### After removing the duplicates from 20210601B1B2sample1-22summaryreport.pdf  and 20210601B1B2sample24-84summaryreport.pdf,
# 
#### what repeated measures are still remain in the data set?
#  
# #################################################################################################################

PeakArea.results.2021.Repeated <- PeakArea.results.2021[duplicated(PeakArea.results.2021[,c(4,5,6)], MARGIN = c(1,2)),c(4,5,6,7,8) ] ;

str(PeakArea.results.2021.Repeated)

str(PeakArea.results.2021)

PeakArea.results.2021[,6] %in% PeakArea.results.2021.Repeated[,3]


PeakArea.results.2021[which(PeakArea.results.2021[,6] %in% PeakArea.results.2021.Repeated[,3]), ]

PeakArea.results.2021.Repeated.measures <- PeakArea.results.2021[which(PeakArea.results.2021[,6] %in%
                                                                         
                                                                         PeakArea.results.2021.Repeated[,3]), ] ;

PeakArea.results.2021.Repeated.measures[order(PeakArea.results.2021.Repeated.measures$N2O),]


unique(PeakArea.results.2021.Repeated.measures$File)



# The next repeated measures are the ones from 20210528. The repeated samples are in datasets 
# sets 20210528B1B4peakareasMERGED.pdf and 20210528peakareas.pdf
# 
# Check which records are duplicated and remove them.



PeakArea.results.2021[PeakArea.results.2021$File == "20210528B1B4peakareasMERGED.pdf" |
                        
                        PeakArea.results.2021$File == "20210528peakareas.pdf",] 


Data.20210528B1B4peakareasMERGED <- PeakArea.results.2021[PeakArea.results.2021$File == "20210528B1B4peakareasMERGED.pdf",] ;

Data.20210528peakareas <- PeakArea.results.2021[PeakArea.results.2021$File == "20210528peakareas.pdf",] ;


str(Data.20210528B1B4peakareasMERGED)

str(Data.20210528peakareas)


###  CH4  #### 

range(Data.20210528B1B4peakareasMERGED$CH4)

range(Data.20210528peakareas$CH4)

anyNA(Data.20210528peakareas$CH4)

range(range(Data.20210528B1B4peakareasMERGED$CH4) , range(Data.20210528peakareas$CH4))


plot(Data.20210528B1B4peakareasMERGED$CH4, Data.20210528peakareas$CH4, col = "red", cex = 1.2)




### CO2 ####

range(Data.20210528B1B4peakareasMERGED$CO2)

range(Data.20210528peakareas$CO2)


plot(Data.20210528B1B4peakareasMERGED$CO2,Data.20210528peakareas$CO2, col = "red", cex = 1.2) ;


### N2O ####

range(Data.20210528B1B4peakareasMERGED$N2O)

range(Data.20210528peakareas$N2O)


plot(x = Data.20210528B1B4peakareasMERGED$N2O, y = Data.20210528peakareas$N2O, col = "red", cex = 1.2,
     
     xlim = c( 0 , 500) , ylim = c( 0,300)) ;

text(x = Data.20210528B1B4peakareasMERGED$N2O , y = Data.20210528peakareas$N2O , 
     
     labels = Data.20210528peakareas$Sample.Name , col = "blue", pos = 1)


text(x = Data.20210528B1B4peakareasMERGED$N2O , y = Data.20210528peakareas$N2O , 
     
     labels = Data.20210528B1B4peakareasMERGED$Sample.Name , col = "red" , pos = 3)



#### There are some data points that are duplicated and some that are not. Need to figure out which are 
#### repeated and which are not. 

Data.20210528peakareas[Data.20210528peakareas$N2O <= 300 , ]

Data.20210528peakareas[Data.20210528peakareas$N2O <= 300 ,  "Sample.Name"]


##### points that are duplicated but are not the same value; are lower in Data.20210528peakareas

# > Data.20210528peakareas[Data.20210528peakareas$N2O <= 300 ,  "Sample.Name"]
# [1] "25PerSTD"     "B1TritBT15"   "50PerSTD"     "B1CloverCT0"  "B4TritBT0"    "B4CloverBT15"
# [7] "B4CloverCT0"  "B4CloverDT0"  "B1TritBT0"
# 

Low.Values.N2O <- c( "25PerSTD" , "B1TritBT15" ,  "50PerSTD" , "B1CloverCT0" , "B4TritBT0" ,  
                     
                     "B4CloverBT15" , "B4CloverCT0", "B4CloverDT0" , "B1TritBT0" ) ;


Data.20210528B1B4peakareasMERGED[Data.20210528B1B4peakareasMERGED$Sample.Name %in% Low.Values.N2O, ]

Data.20210528peakareas[Data.20210528peakareas$Sample.Name %in% Low.Values.N2O , ]

Low.Values.N2O.All <- merge(Data.20210528B1B4peakareasMERGED[Data.20210528B1B4peakareasMERGED$Sample.Name %in% Low.Values.N2O, ] ,
      
      Data.20210528peakareas[Data.20210528peakareas$Sample.Name %in% Low.Values.N2O , ], by = "Sample.Name") ;

names(Low.Values.N2O.All)[6] <- "B1B4peakareasMERGED" ;

names(Low.Values.N2O.All)[15] <- "peakareas" ;

barplot( cbind(B1B4peakareasMERGED , peakareas)  ~ Sample.Name, data = Low.Values.N2O.All, col = c("red" , "blue" ) , 
         
         beside = T, legend = T )


#### The data in 20210528peakareas is always lower that the data in 20210528B1B4peakareasMERGED #######


#### It seems that all the N2O data from Data.20210528B1B4peakareasMERGED is higher. Therefore I am going to keep
#### only the data from Data.20210528B1B4peakareasMERGED and discard the data from   Data.20210528peakareas
  
### removing the data from Data.20210528peakareas 


PeakArea.results.2021.5 <- PeakArea.results.2021 ;

str(PeakArea.results.2021.5)

str(PeakArea.results.2021.5[PeakArea.results.2021.5$File == "20210528peakareas.pdf",])


PeakArea.results.2021 <- PeakArea.results.2021.5[PeakArea.results.2021.5$File != "20210528peakareas.pdf" ,] 

str(PeakArea.results.2021)

PeakArea.results.2021[PeakArea.results.2021$File == "20210528peakareas.pdf" ,]

rm(PeakArea.results.2021.5, PeakArea.results.2021.Repeated, PeakArea.results.2021.Repeated.measures )


PeakArea.results.2021[PeakArea.results.2021$Sampling.Date == "2021-05-28" , c( "CH4" , "CO2" , "N2O")]

PeakArea.results.2021[PeakArea.results.2021$Sampling.Date == "2021-05-28" , "N2O"]

PeakArea.results.2021[PeakArea.results.2021$Sampling.Date == "2021-05-28" , "CO2"]

PeakArea.results.2021[PeakArea.results.2021$Sampling.Date == "2021-05-28" , "CH4"]



######### removing temporary dataframes   #######

rm(Data.20210528B1B4peakareasMERGED , Data.20210528peakareas , Low.Values.N2O , Low.Values.N2O.All  )



# #################################################################################################################
# 
#### After removing the duplicates from "20210528peakareas.pdf"
# 
#### what repeated measures are still remain in the data set?
#  
# #################################################################################################################

PeakArea.results.2021.Repeated <- PeakArea.results.2021[duplicated(PeakArea.results.2021[,c(4,5,6)], 
                                                                   
                                                                   MARGIN = c(1,2)),c(4,5,6,7,8) ] ;

str(PeakArea.results.2021.Repeated)

str(PeakArea.results.2021)

PeakArea.results.2021[,6] %in% PeakArea.results.2021.Repeated[,3]


PeakArea.results.2021[which(PeakArea.results.2021[,6] %in% PeakArea.results.2021.Repeated[,3]), ]

PeakArea.results.2021.Repeated.measures <- PeakArea.results.2021[which(PeakArea.results.2021[,6] %in%
                                                                         
                                                                         PeakArea.results.2021.Repeated[,3]), ] ;

PeakArea.results.2021.Repeated.measures[order(PeakArea.results.2021.Repeated.measures$N2O),]


unique(PeakArea.results.2021.Repeated.measures$File)


# It seems that there are repeated measures in the 20210601calculations.xlsx data set
# 
# Check which records are duplicated and remove them.


PeakArea.results.2021[PeakArea.results.2021$File == "20210601calculations.xlsx" , ]


Data.20210601calculations <- PeakArea.results.2021[PeakArea.results.2021$File == "20210601calculations.xlsx",] ;


str(Data.20210601calculations)

str(PeakArea.results.2021)

PeakArea.results.2021[,6] %in% PeakArea.results.2021.Repeated[,3]

which(PeakArea.results.2021[,6] %in% PeakArea.results.2021.Repeated[,3])

PeakArea.results.2021[which(PeakArea.results.2021[,6] %in% PeakArea.results.2021.Repeated[,3]) , ]

which(is.na(PeakArea.results.2021$N2O))

#### It seems that the only data left as duplicates are NA ###

### removing NA records

PeakArea.results.2021.6 <- PeakArea.results.2021 ;

str(PeakArea.results.2021.6)

str(PeakArea.results.2021.6[which(is.na(PeakArea.results.2021.6$N2O)),])

str(which(is.na(PeakArea.results.2021.6$N2O)))


PeakArea.results.2021 <- PeakArea.results.2021.6[-( which(is.na(PeakArea.results.2021.6$N2O))),] 

str(PeakArea.results.2021)

which(is.na(PeakArea.results.2021$N2O))

rm(PeakArea.results.2021.6, PeakArea.results.2021.Repeated, PeakArea.results.2021.Repeated.measures ,
   
   Data.20210601calculations)


PeakArea.results.2021[PeakArea.results.2021$Sampling.Date == "2021-10-27",]

# #################################################################################################################
# 
# ###### working on the standards, I noticed that there was a misspelling on the name of the file with the data,
# 
# ###### that result in errors in the retrieval of the sampling date "2021027B3B4peakareas.pdf"
# 
#################################################################################################################


PeakArea.results.2021[PeakArea.results.2021$File == "2021027B3B4peakareas.pdf",]


PeakArea.results.2021[PeakArea.results.2021$File == "2021027B3B4peakareas.pdf", "Sampling.Day"] <- "20211027" ;


PeakArea.results.2021[PeakArea.results.2021$File == "2021027B3B4peakareas.pdf", "Sampling.Date"] <- "2021-10-27" ;

### check ####

PeakArea.results.2021[PeakArea.results.2021$File == "2021027B3B4peakareas.pdf",]

str(PeakArea.results.2021)

###############################################################################################################
#                           
#                               Writing out curated Standards data
#
###############################################################################################################

##### Selecting standards records  #####

Standards.Dataset.2021 <- PeakArea.results.2021[grep( pattern = "B" , x = PeakArea.results.2021$Sample.Name, invert = T) ,]

str(Standards.Dataset.2021)


# Working.Date <- format(Sys.time() , "%Y_%m_%d_%H_%M_%S") ;
# 
# write.csv(x = Standards.Dataset.2021, file = paste0("C:\\Users\\frm10\\OneDrive - The Pennsylvania State University\\",
# 
# "Current_Projects\\CCC Based Experiments\\StrategicTillage_NitrogenLosses_OrganicCoverCrops\\" ,
# 
# "DataAnalysis\\RCode\\GCResultsAnalysis\\FluxDataAnalysisResults\\StandardsDataset2021_",
# 
# Working.Date , ".csv"), row.names = F ) ;

