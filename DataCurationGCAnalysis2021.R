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

     "CCC Based Experiments\\StrategicTillage_NitrogenLosses_OrganicCoverCrops\\DataAnalysis\\",
     
     "RCode\\GCResultsAnalysis\\FluxDataAnalysisResults"));


#  source(file = "DataCurationGCAnalysis2021.R", verbose = T )


#### Read data  #####


PeakArea.results.2021 <- read.csv(file = "GCcompiledResults_2021_2026_12_11_12_25_26.csv"  , header = T) ;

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

browser()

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

# browser()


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
# 






###############################################################################################################
#                           
#                              Removing standards data
#
###############################################################################################################



str(PeakArea.results.2021)


GC.Data.NoSTD.2021 <- PeakArea.results.2021[grep( pattern = "B" , x = PeakArea.results.2021$Sample.Name, invert = F) ,] ;

##### Data with no standards included

str(GC.Data.NoSTD.2021)



##############################################################################################################
#                           
#                              Converting to factors the columns that have discrete values
#                              
#                              
#
##############################################################################################################




### Add treatment information ###


unique(GC.Data.NoSTD.2021$Sample.Name)

GC.Data.NoSTD.2021$Treatment <- c("NONE");


GC.Data.NoSTD.2021[grep("AT",GC.Data.NoSTD.2021$Sample.Name , ignore.case = T), c("Treatment")] <- c("A");

GC.Data.NoSTD.2021[grep("BT",GC.Data.NoSTD.2021$Sample.Name , ignore.case = T), c("Treatment")] <- c("B");

GC.Data.NoSTD.2021[grep("CT",GC.Data.NoSTD.2021$Sample.Name , ignore.case = T) , c("Treatment")] <- c("C");

GC.Data.NoSTD.2021[grep("DT",GC.Data.NoSTD.2021$Sample.Name , ignore.case = T) , c("Treatment")] <- c("D");


str(GC.Data.NoSTD.2021)


### Check if there was any treatment left with "NONE" label

GC.Data.NoSTD.2021[which(GC.Data.NoSTD.2021$Treatment == "NONE"), ];

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$Sample.Name == "B4TritC30", "Sample.Name" ] <- "B4TritCT30" ;

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$Sample.Name == "B4TritCT30", c("Treatment")] <- c("C") ;


GC.Data.NoSTD.2021[which(GC.Data.NoSTD.2021$Treatment == "NONE"), ];

GC.Data.NoSTD.2021$Treatment <- factor(GC.Data.NoSTD.2021$Treatment) ;


levels(GC.Data.NoSTD.2021$Treatment)

str(GC.Data.NoSTD.2021)


###  Add Block information ####

grep("B1",GC.Data.NoSTD.2021$Sample.Name)

GC.Data.NoSTD.2021$BLOCK <- c(9999);

GC.Data.NoSTD.2021[grep("B1",GC.Data.NoSTD.2021$Sample.Name), c("BLOCK")] <- c(1);

GC.Data.NoSTD.2021[grep("B2",GC.Data.NoSTD.2021$Sample.Name), c("BLOCK")] <- c(2);

GC.Data.NoSTD.2021[grep("B3",GC.Data.NoSTD.2021$Sample.Name), c("BLOCK")] <- c(3);

GC.Data.NoSTD.2021[grep("B4",GC.Data.NoSTD.2021$Sample.Name), c("BLOCK")] <- c(4);

### Check if there was any BLOCK labeled 9999

GC.Data.NoSTD.2021[which(GC.Data.NoSTD.2021$BLOCK == 9999 ), ];

GC.Data.NoSTD.2021$BLOCK <- factor(GC.Data.NoSTD.2021$BLOCK) ;

levels(GC.Data.NoSTD.2021$BLOCK)

str(GC.Data.NoSTD.2021)


### Adding CoverCrop Data ####

grep("3Spp",GC.Data.NoSTD.2021$Sample.Name)

GC.Data.NoSTD.2021$CoverCrop <- c("NONE");

GC.Data.NoSTD.2021[grep("3Spp",GC.Data.NoSTD.2021$Sample.Name), c("CoverCrop")] <- c("3Spp");

GC.Data.NoSTD.2021[grep("Clover",GC.Data.NoSTD.2021$Sample.Name), c("CoverCrop")] <- c("Clover");

GC.Data.NoSTD.2021[grep("Trit",GC.Data.NoSTD.2021$Sample.Name), c("CoverCrop")] <- c("Trit");


### Check if there was any  CoverCrop labeled "NONE"

GC.Data.NoSTD.2021[which(GC.Data.NoSTD.2021$CoverCrop == "NONE" ), ];


GC.Data.NoSTD.2021$CoverCrop <- factor(GC.Data.NoSTD.2021$CoverCrop) ;

levels(GC.Data.NoSTD.2021$CoverCrop)

str(GC.Data.NoSTD.2021)




### Adding Sampling Time information  ###

grep("T0",GC.Data.NoSTD.2021$Sample.Name)

GC.Data.NoSTD.2021$Sampling.Time <- c(9999);

GC.Data.NoSTD.2021[grep("T0",GC.Data.NoSTD.2021$Sample.Name), c("Sampling.Time")] <- c(0);

GC.Data.NoSTD.2021[grep("T15",GC.Data.NoSTD.2021$Sample.Name), c("Sampling.Time")] <- c(15);

GC.Data.NoSTD.2021[grep("T30",GC.Data.NoSTD.2021$Sample.Name), c("Sampling.Time")] <- c(30);

GC.Data.NoSTD.2021[grep("T45",GC.Data.NoSTD.2021$Sample.Name), c("Sampling.Time")] <- c(45);


### Check if there was any Sampling.Time left with "NONE" label

GC.Data.NoSTD.2021[which(GC.Data.NoSTD.2021$Sampling.Time == 9999),];

str(GC.Data.NoSTD.2021)

# browser()

##################################################################################################### 
# 
#  working on the flux calculation I noticed that sampling day "2021-07-02" has repeated measures  
# 
#  all in block 2. Check and remove duplicates
# 
##################################################################################################### 


Data.2021_07_02 <- GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$Sampling.Date == "2021-07-02" , ]

Data.2021_07_02[which(duplicated(Data.2021_07_02$Sample.Name)),]

which(duplicated(GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$Sampling.Date == "2021-07-02", "Sample.Name"] ))


Data.2021_07_02.B2 <- Data.2021_07_02[Data.2021_07_02$BLOCK == 2 ,]

dim(Data.2021_07_02.B2)

Data.2021_07_02.B2 <- Data.2021_07_02.B2[order(Data.2021_07_02.B2$CoverCrop , Data.2021_07_02.B2$Treatment , 
                                               
                                               Data.2021_07_02.B2$Sampling.Time) ,]


Data.2021_07_02.B2.20210702B1B2peakareas <- Data.2021_07_02.B2[Data.2021_07_02.B2$File == "20210702B1B2peakareas.pdf" ,]

dim(Data.2021_07_02.B2.20210702B1B2peakareas)

Data.2021_07_02.B2.20210702b3b407b2peakareas <- Data.2021_07_02.B2[Data.2021_07_02.B2$File == "20210702b3b407b2peakareas.pdf" ,]

dim(Data.2021_07_02.B2.20210702b3b407b2peakareas)


plot(CO2 ~ Sampling.Time , data = Data.2021_07_02.B2.20210702B1B2peakareas , 
     
     col = "red" , pch = 16 )


points(CO2 ~ Sampling.Time , data = Data.2021_07_02.B2.20210702b3b407b2peakareas ,
       
       col = "blue" , pch = 16 )


plot(N2O ~ Sampling.Time , data = Data.2021_07_02.B2.20210702B1B2peakareas , 
     
     col = "red" , pch = 16 )


points(N2O ~ Sampling.Time , data = Data.2021_07_02.B2.20210702b3b407b2peakareas ,
       
       col = "blue" , pch = 16 )

#### Data from 20210702B1B2peakareas.pdf is higher than the data from

#### 20210702b3b407b2peakareas.pdf.Remove duplicates from 20210702b3b407b2peakareas.pdf

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$Sampling.Date == "2021-07-02" & 
                     
                     GC.Data.NoSTD.2021$File == "20210702b3b407b2peakareas.pdf" &
                     
                     GC.Data.NoSTD.2021$BLOCK == 2 ,]

str(GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$Sampling.Date == "2021-07-02" & 
                         
                         GC.Data.NoSTD.2021$File == "20210702b3b407b2peakareas.pdf" &
                         
                         GC.Data.NoSTD.2021$BLOCK == 2 ,]);

str(GC.Data.NoSTD.2021)

GC.Data.NoSTD.2021.Remove <- GC.Data.NoSTD.2021[!(GC.Data.NoSTD.2021$Sampling.Date == "2021-07-02" & 
                                                  
                                                  GC.Data.NoSTD.2021$File == "20210702b3b407b2peakareas.pdf" &
                                                  
                                                  GC.Data.NoSTD.2021$BLOCK == 2) ,]

str(GC.Data.NoSTD.2021.Remove)

######################### Check ############################

str(GC.Data.NoSTD.2021.Remove)

GC.Data.NoSTD.2021.Remove[GC.Data.NoSTD.2021.Remove$Sampling.Date == "2021-07-02" & 
                       
                            GC.Data.NoSTD.2021.Remove$File == "20210702b3b407b2peakareas.pdf" &
                       
                            GC.Data.NoSTD.2021.Remove$BLOCK == 2 ,]


GC.Data.NoSTD.2021 <- GC.Data.NoSTD.2021.Remove ;

str(GC.Data.NoSTD.2021)

rm(GC.Data.NoSTD.2021.Remove , Data.2021_07_02 , Data.2021_07_02.B2 , 
   
   Data.2021_07_02.B2.20210702B1B2peakareas , Data.2021_07_02.B2.20210702b3b407b2peakareas)

##################################################################################################### 
# 
#                Adding plot number  and location information
# 
##################################################################################################### 



### Plot 202 ###

GC.Data.NoSTD.2021$Plot <- NA ;

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Trit" , ] 
                   

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Trit" 
                   
                   , "Plot"] <- "202"  ;


GC.Data.NoSTD.2021$Location <- NA ;

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Trit" & 
                     
                     GC.Data.NoSTD.2021$Treatment == "A" &  GC.Data.NoSTD.2021$Plot == "202" , 
                   
                   "Location"] <- "Inside" ;

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Trit" & 
                     
                     GC.Data.NoSTD.2021$Treatment == "B" &  GC.Data.NoSTD.2021$Plot == "202" , 
                   
                   "Location"] <- "Middle" ;

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Trit" & 
                     
                     GC.Data.NoSTD.2021$Treatment == "C" &  GC.Data.NoSTD.2021$Plot == "202" , 
                   
                   "Location"] <- "Border" ;


GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Trit" , ] 



### Plot 210 ###

#  levels(GC.Data.NoSTD.2021$CoverCrop)

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" , ] 



GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "3Spp", "Plot"] <- "210"  ;


GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" & 
                     
                     GC.Data.NoSTD.2021$Treatment == "A" &  GC.Data.NoSTD.2021$Plot == "210" , 
                   
                   "Location"] <- "Inside" ;

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" & 
                     
                     GC.Data.NoSTD.2021$Treatment == "B" &  GC.Data.NoSTD.2021$Plot == "210" , 
                   
                   "Location"] <- "Middle" ;

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" & 
                     
                     GC.Data.NoSTD.2021$Treatment == "C" &  GC.Data.NoSTD.2021$Plot == "210" , 
                   
                   "Location"] <- "Border" ;


GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" , ] 




### Plot 212 ###

#  levels(GC.Data.NoSTD.2021$CoverCrop)

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Clover" , ] 


GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Clover", "Plot"] <- "212"  ;


GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Clover" & 
                     
                     GC.Data.NoSTD.2021$Treatment == "A" &  GC.Data.NoSTD.2021$Plot == "212" , 
                   
                   "Location"] <- "Inside" ;

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Clover" & 
                     
                     GC.Data.NoSTD.2021$Treatment == "B" &  GC.Data.NoSTD.2021$Plot == "212" , 
                   
                   "Location"] <- "Border" ;

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Clover" & 
                     
                     GC.Data.NoSTD.2021$Treatment == "C" &  GC.Data.NoSTD.2021$Plot == "212" , 
                   
                   "Location"] <- "Middle" ;

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Clover" & 
                     
                     GC.Data.NoSTD.2021$Treatment == "D" &  GC.Data.NoSTD.2021$Plot == "212" , 
                   
                   "Location"] <- "Inside" ;


GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Clover" , ] 


str(GC.Data.NoSTD.2021)


### Plot 406 ###

#  levels(GC.Data.NoSTD.2021$CoverCrop)

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "Trit" , ] 


GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "Trit", "Plot"] <- "406"  ;


GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "Trit" & 
                     
                     GC.Data.NoSTD.2021$Treatment == "A" &  GC.Data.NoSTD.2021$Plot == "406" , 
                   
                   "Location"] <- "Inside" ;

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "Trit" & 
                     
                     GC.Data.NoSTD.2021$Treatment == "B" &  GC.Data.NoSTD.2021$Plot == "406" , 
                   
                   "Location"] <- "Border" ;

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "Trit" & 
                     
                     GC.Data.NoSTD.2021$Treatment == "C" &  GC.Data.NoSTD.2021$Plot == "406" , 
                   
                   "Location"] <- "Middle" ;


GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "Trit" , ] 




### Plot 401 ###

#  levels(GC.Data.NoSTD.2021$CoverCrop)

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" , ] 


GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "3Spp", "Plot"] <- "401"  ;


GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" & 
                     
                     GC.Data.NoSTD.2021$Treatment == "A" &  GC.Data.NoSTD.2021$Plot == "401" , 
                   
                   "Location"] <- "Inside" ;

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" & 
                     
                     GC.Data.NoSTD.2021$Treatment == "B" &  GC.Data.NoSTD.2021$Plot == "401" , 
                   
                   "Location"] <- "Border" ;

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" & 
                     
                     GC.Data.NoSTD.2021$Treatment == "C" &  GC.Data.NoSTD.2021$Plot == "401" , 
                   
                   "Location"] <- "Middle" ;


GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" , ] 




### Plot 412 ###

#  levels(GC.Data.NoSTD.2021$CoverCrop)

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "Clover" , ] 


GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "Clover", "Plot"] <- "412"  ;


GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "Clover" & 
                     
                     GC.Data.NoSTD.2021$Treatment == "A" &  GC.Data.NoSTD.2021$Plot == "412" , 
                   
                   "Location"] <- "Inside" ;

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "Clover" & 
                     
                     GC.Data.NoSTD.2021$Treatment == "B" &  GC.Data.NoSTD.2021$Plot == "412" , 
                   
                   "Location"] <- "Middle" ;

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "Clover" & 
                     
                     GC.Data.NoSTD.2021$Treatment == "C" &  GC.Data.NoSTD.2021$Plot == "412" , 
                   
                   "Location"] <- "Border" ;

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "Clover" & 
                     
                     GC.Data.NoSTD.2021$Treatment == "D" &  GC.Data.NoSTD.2021$Plot == "412" , 
                   
                   "Location"] <- "Inside" ;


GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "Clover" , ] 







### Plot 910 ###

#  levels(GC.Data.NoSTD.2021$CoverCrop)

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "Trit" , ] 


GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "Trit", "Plot"] <- "910"  ;


GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "Trit" & 
                     
                     GC.Data.NoSTD.2021$Treatment == "A" &  GC.Data.NoSTD.2021$Plot == "910" , 
                   
                   "Location"] <- "Inside" ;

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "Trit" & 
                     
                     GC.Data.NoSTD.2021$Treatment == "B" &  GC.Data.NoSTD.2021$Plot == "910" , 
                   
                   "Location"] <- "Middle" ;

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "Trit" & 
                     
                     GC.Data.NoSTD.2021$Treatment == "C" &  GC.Data.NoSTD.2021$Plot == "910" , 
                   
                   "Location"] <- "Border" ;


GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "Trit" , ] 





### Plot 907 ###

#  levels(GC.Data.NoSTD.2021$CoverCrop)

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" , ] 


GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "3Spp", "Plot"] <- "907"  ;


GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" & 
                     
                     GC.Data.NoSTD.2021$Treatment == "A" &  GC.Data.NoSTD.2021$Plot == "907" , 
                   
                   "Location"] <- "Inside" ;

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" & 
                     
                     GC.Data.NoSTD.2021$Treatment == "B" &  GC.Data.NoSTD.2021$Plot == "907" , 
                   
                   "Location"] <- "Border" ;

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" & 
                     
                     GC.Data.NoSTD.2021$Treatment == "C" &  GC.Data.NoSTD.2021$Plot == "907" , 
                   
                   "Location"] <- "Middle" ;


GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" , ] 




### Plot 903 ###

#  levels(GC.Data.NoSTD.2021$CoverCrop)

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "Clover" , ] 


GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "Clover", "Plot"] <- "903"  ;


GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "Clover" & 
                     
                     GC.Data.NoSTD.2021$Treatment == "A" &  GC.Data.NoSTD.2021$Plot == "903" , 
                   
                   "Location"] <- "Inside" ;

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "Clover" & 
                     
                     GC.Data.NoSTD.2021$Treatment == "B" &  GC.Data.NoSTD.2021$Plot == "903" , 
                   
                   "Location"] <- "Border" ;

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "Clover" & 
                     
                     GC.Data.NoSTD.2021$Treatment == "C" &  GC.Data.NoSTD.2021$Plot == "903" , 
                   
                   "Location"] <- "Middle" ;

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "Clover" & 
                     
                     GC.Data.NoSTD.2021$Treatment == "D" &  GC.Data.NoSTD.2021$Plot == "903" , 
                   
                   "Location"] <- "Inside" ;


GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "Clover" , ] 



### Plot 1205 ###

#  levels(GC.Data.NoSTD.2021$CoverCrop)

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Trit" , ] 


GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Trit", "Plot"] <- "1205"  ;


GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Trit" & 
                     
                     GC.Data.NoSTD.2021$Treatment == "A" &  GC.Data.NoSTD.2021$Plot == "1205" , 
                   
                   "Location"] <- "Inside" ;

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Trit" & 
                     
                     GC.Data.NoSTD.2021$Treatment == "B" &  GC.Data.NoSTD.2021$Plot == "1205" , 
                   
                   "Location"] <- "Border" ;

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Trit" & 
                     
                     GC.Data.NoSTD.2021$Treatment == "C" &  GC.Data.NoSTD.2021$Plot == "1205" , 
                   
                   "Location"] <- "Middle" ;


GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Trit" , ]


str(GC.Data.NoSTD.2021)


### Plot 1201 ###

#  levels(GC.Data.NoSTD.2021$CoverCrop)

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" , ] 


GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "3Spp", "Plot"] <- "1201"  ;


GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" & 
                     
                     GC.Data.NoSTD.2021$Treatment == "A" &  GC.Data.NoSTD.2021$Plot == "1201" , 
                   
                   "Location"] <- "Inside" ;

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" & 
                     
                     GC.Data.NoSTD.2021$Treatment == "B" &  GC.Data.NoSTD.2021$Plot == "1201" , 
                   
                   "Location"] <- "Border" ;

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" & 
                     
                     GC.Data.NoSTD.2021$Treatment == "C" &  GC.Data.NoSTD.2021$Plot == "1201" , 
                   
                   "Location"] <- "Middle" ;


GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" , ] 






### Plot 1203 ###

#  levels(GC.Data.NoSTD.2021$CoverCrop)

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Clover" , ] 


GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Clover", "Plot"] <- "1203"  ;


GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Clover" & 
                     
                     GC.Data.NoSTD.2021$Treatment == "A" &  GC.Data.NoSTD.2021$Plot == "1203" , 
                   
                   "Location"] <- "Inside" ;

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Clover" & 
                     
                     GC.Data.NoSTD.2021$Treatment == "B" &  GC.Data.NoSTD.2021$Plot == "1203" , 
                   
                   "Location"] <- "Border" ;

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Clover" & 
                     
                     GC.Data.NoSTD.2021$Treatment == "C" &  GC.Data.NoSTD.2021$Plot == "1203" , 
                   
                   "Location"] <- "Middle" ;

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Clover" & 
                     
                     GC.Data.NoSTD.2021$Treatment == "D" &  GC.Data.NoSTD.2021$Plot == "1203" , 
                   
                   "Location"] <- "Inside" ;


GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Clover" , ]


####   Do a Check #####

GC.Data.NoSTD.2021[which(is.na(GC.Data.NoSTD.2021$Plot)), ]   ;

GC.Data.NoSTD.2021[which(is.na(GC.Data.NoSTD.2021$Location)), ]   ;


GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "Clover" , ]

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Trit" , ]

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" , ]



GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Clover" & 
                     
                     GC.Data.NoSTD.2021$Treatment == "D" &  GC.Data.NoSTD.2021$Plot == "1203" , 
                   
                   "Location"]

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Trit" & 
                     
                     GC.Data.NoSTD.2021$Treatment == "D" &  GC.Data.NoSTD.2021$Plot == "202" , 
                   
                   "Location"]

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Trit" & 
                     
                     GC.Data.NoSTD.2021$Treatment == "B" &  GC.Data.NoSTD.2021$Plot == "202" , 
                   
                   "Location"]


GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" & 
                     
                     GC.Data.NoSTD.2021$Treatment == "C" &  GC.Data.NoSTD.2021$Plot == "907" , 
                   
                   "Location"]

#####  Converting Plot and Location to factors  ####

GC.Data.NoSTD.2021$Plot <- factor(GC.Data.NoSTD.2021$Plot) ;

GC.Data.NoSTD.2021$Location <- factor(GC.Data.NoSTD.2021$Location) ;


str(GC.Data.NoSTD.2021)

##############################################################################################################
#                           
#                              Adding field sampling notes to the data
#                              
#                              Making adjustments when appropriate according to the notes
#
##############################################################################################################

GC.Data.NoSTD.2021$Field.Notes <- "NO" ;

GC.Data.NoSTD.2021$Note <- NA ;
  


str(GC.Data.NoSTD.2021)
  
#### Adding Notes #####


### Sampling.Date == 2021-06-01  ; Sample.Name == B1ClovD ;

# Selecting set with the conditions 


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-01")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "D" , ]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-01")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "D" , "Field.Notes" ] <- "YES"  ;


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-01")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "D" , "Note" ] <- "Pump hose loose, data questionable"  ;


#### Adding Notes #####


### Sampling.Date == 2021-06-01  ; Sample.Name == B2TritCT45 ;

# Selecting set with the conditions 


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-01")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "C"  &   GC.Data.NoSTD.2021$Sampling.Time == 45, ]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-01")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "C"  &   GC.Data.NoSTD.2021$Sampling.Time == 45, 
                    
                    "Field.Notes" ] <- "YES"   ;


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-01")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "C"  &   GC.Data.NoSTD.2021$Sampling.Time == 45, 
                    
                    "Note" ] <- "Needle clogged no sample pusshed in the vial" ;   




### Sampling.Date == 2021-06-01  ; Sample.Name == B23sppAT45 ;

# Selecting set with the conditions 




GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-01")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" &
                      
                      GC.Data.NoSTD.2021$Treatment == "A"  &   GC.Data.NoSTD.2021$Sampling.Time == 45, ]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-01")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" &
                      
                      GC.Data.NoSTD.2021$Treatment == "A"  &   GC.Data.NoSTD.2021$Sampling.Time == 45, 
                    
                    "Field.Notes" ] <- "YES"   ;


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-01")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" &
                      
                      GC.Data.NoSTD.2021$Treatment == "A"  &   GC.Data.NoSTD.2021$Sampling.Time == 45,
                    
                    "Note" ] <- "Pump off at T3";   




### Sampling.Date == 2021-06-01  ; Sample.Name == B3TritAT15 ;

# Selecting set with the conditions 




GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-01")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "A"  &   GC.Data.NoSTD.2021$Sampling.Time == 15, ]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-01")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "A"  &   GC.Data.NoSTD.2021$Sampling.Time == 15,
                    
                    "Field.Notes" ] <- "YES"   ;


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-01")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "A"  &   GC.Data.NoSTD.2021$Sampling.Time == 15,
                    
                    "Note" ] <- "T15 Syringe plunger Failed"; 



### Sampling.Date == 2021-06-01  ; Sample.Name == B4CloverCT30 ;

# Selecting set with the conditions 


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-01")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "C"  &   GC.Data.NoSTD.2021$Sampling.Time == 30, ]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-01")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "C"  &   GC.Data.NoSTD.2021$Sampling.Time == 30, 
                    
                    "Field.Notes" ] <- "YES"   ;


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-01")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "C"  &   GC.Data.NoSTD.2021$Sampling.Time == 30, 
                    
                    "Note" ] <- "T30 Needle clogged" ;










### Sampling.Date == 2021-06-04  ; Sample.Name == B1   all of block 1;

# Selecting set with the conditions 




GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-04")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" , ]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-04")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" ,  "Field.Notes" ] <- "YES"   ; 
                    
                   

GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-04")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" ,  "Note" ] <- 
  
  "Block 1 fell of the car and was left in the field from Fryday to Monday" ;




### Sampling.Date == 2021-06-04  ; Sample.Name == B1CloverB.. ;

# Selecting set with the conditions 




GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-04")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B", ]

# GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-04")  & 
#                       
#                       GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
#                       
#                       GC.Data.NoSTD.2021$Treatment == "B",]


# There are no samples with both  Sampling date "2021-06-04" and B1CloverB  because the glass
# Sampling vials broke

# browser()

# Add NA data to those broken vials records

Comment.06_04.B1CloverB <- GC.Data.NoSTD.2021[0,]

Comment.06_04.B1CloverB[c(1:4),] <- NA ;

Comment.06_04.B1CloverB$Sample.Name <- paste0("B1CloverB",c("T0" , "T15", "T30" , "T45"));

Comment.06_04.B1CloverB$CoverCrop <- "Clover" ;

Comment.06_04.B1CloverB$BLOCK <- 1 ;

Comment.06_04.B1CloverB$Treatment <- "B";

Comment.06_04.B1CloverB$Sampling.Time <- c(0 , 15 , 30 , 45 ) ;

Comment.06_04.B1CloverB$Sampling.Date <- "2021-06-04" ;

Comment.06_04.B1CloverB$Sampling.Day <- "20210604" ;

Comment.06_04.B1CloverB$Field.Notes <- "YES" ;

Comment.06_04.B1CloverB$Note <- "Broken glass vials no samples"  ;

Comment.06_04.B1CloverB

str(GC.Data.NoSTD.2021)

### Sampling.Date == 2021-06-04  ; Sample.Name == B1CloverD ;

# Selecting set with the conditions 

GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-04")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "D", ]


# There are no samples with both  Sampling date "2021-06-04" and B1CloverD  because the glass
# Sampling vials broke

# Add NA data to those broken vials records


Comment.06_04.B1CloverD <- GC.Data.NoSTD.2021[0,] ;

Comment.06_04.B1CloverD[c(1:4),] <- NA ;

Comment.06_04.B1CloverD$Sample.Name <- paste0("B1CloverD",c("T0" , "T15", "T30" , "T45"));

Comment.06_04.B1CloverD$CoverCrop <- "Clover" ;

Comment.06_04.B1CloverD$BLOCK <- 1 ;

Comment.06_04.B1CloverD$Treatment <- "D";

Comment.06_04.B1CloverD$Sampling.Time <- c(0 , 15 , 30 , 45 ) ;

Comment.06_04.B1CloverD$Sampling.Date <- "2021-06-04" ;

Comment.06_04.B1CloverD$Sampling.Day <- "20210604" ;

Comment.06_04.B1CloverD$Field.Notes <- "YES" ;

Comment.06_04.B1CloverD$Note <- "Broken glass vials no samples" ;

Comment.06_04.B1CloverD


#  combining the two data frames Comment.06_04.B1CloverB.B1CloverD  and Comment.06_04.B1CloverB  #


Comment.06_04.B1CloverB.B1CloverD <- rbind(Comment.06_04.B1CloverB , Comment.06_04.B1CloverD )

Comment.06_04.B1CloverB.B1CloverD


# Adding to the data  

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$Sample.Name == "B1CloverD" &  GC.Data.NoSTD.2021$Sampling.Date == "2021-06-04",]


GC.Data.NoSTD.2021.add <- rbind(GC.Data.NoSTD.2021 , Comment.06_04.B1CloverB.B1CloverD) ;

GC.Data.NoSTD.2021 <- GC.Data.NoSTD.2021.add ;

GC.Data.NoSTD.2021.add[GC.Data.NoSTD.2021.add$Sample.Name == "B1CloverDT0" &  GC.Data.NoSTD.2021.add$Sampling.Date == "2021-06-04",]

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$Sample.Name == "B1CloverDT0" &  GC.Data.NoSTD.2021$Sampling.Date == "2021-06-04",]

GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$Sample.Name == "B1CloverBT0" &  GC.Data.NoSTD.2021$Sampling.Date == "2021-06-04",]



rm(GC.Data.NoSTD.2021.add, Comment.06_04.B1CloverB.B1CloverD , Comment.06_04.B1CloverD ,
   
   Comment.06_04.B1CloverB )

str(GC.Data.NoSTD.2021)

### Sampling.Date == 2021-06-21  ; Sample.Name == B3TriCT30 ;

# Selecting set with the conditions 



GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-21")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "C"  &   GC.Data.NoSTD.2021$Sampling.Time == 30, ]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-21")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "C"  &   GC.Data.NoSTD.2021$Sampling.Time == 30, 
                    
                    "Field.Notes" ] <- "YES"   ;


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-21")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "C"  &   GC.Data.NoSTD.2021$Sampling.Time == 30,
                    
                    "Note" ] <- "Syringe stock open when taking vial" ;




### Sampling.Date == 2021-06-23  ; Sample.Name == B1ClovAT15 ;

# Selecting set with the conditions 



GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-23")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "A"  &   GC.Data.NoSTD.2021$Sampling.Time == 15, ]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-23")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "A"  &   GC.Data.NoSTD.2021$Sampling.Time == 15,
                    
                    "Field.Notes" ] <- "YES"   ;


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-23")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "A"  &   GC.Data.NoSTD.2021$Sampling.Time == 15,
                    
                    "Note" ] <- "Sample not fully drawn" ;



### Sampling.Date == 2021-06-23  ; Sample.Name == B33SppBT45 ;

# Selecting set with the conditions 


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-23")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B"  &   GC.Data.NoSTD.2021$Sampling.Time == 45, ]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-23")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B"  &   GC.Data.NoSTD.2021$Sampling.Time == 45,
                    
                    "Field.Notes" ] <- "YES"   ;


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-23")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B"  &   GC.Data.NoSTD.2021$Sampling.Time == 45,
                    
                    "Note" ] <- "* T45 ?"   ;



### Sampling.Date == 2021-06-29  ; Sample.Name == B1TritBT15 ;

# Selecting set with the conditions 


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-29")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B"  &   GC.Data.NoSTD.2021$Sampling.Time == 15, ]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-29")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B"  &   GC.Data.NoSTD.2021$Sampling.Time == 15,
                    
                    "Field.Notes" ] <- "YES"   ;


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-29")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B"  &   GC.Data.NoSTD.2021$Sampling.Time == 15,
                    
                    "Note" ] <- "T15 Broke" ;


### Sampling.Date == 2021-06-29  ; Sample.Name == B1ClovBT45 ;

# Selecting set with the conditions 


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-29")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B"  &   GC.Data.NoSTD.2021$Sampling.Time == 45, ]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-29")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B"  &   GC.Data.NoSTD.2021$Sampling.Time == 45,
                    
                    "Field.Notes" ] <- "YES"   ;


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-29")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B"  &   GC.Data.NoSTD.2021$Sampling.Time == 45,
                    
                    "Note" ] <- "Needle Broke" ;






### Sampling.Date == 2021-06-29  ; Sample.Name == B1ClovBT45 ;

# Selecting set with the conditions 


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-29")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "A"  &   GC.Data.NoSTD.2021$Sampling.Time == 45, ]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-29")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "A"  &   GC.Data.NoSTD.2021$Sampling.Time == 45,
                    
                    "Field.Notes" ] <- "YES"   ;


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-29")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "A"  &   GC.Data.NoSTD.2021$Sampling.Time == 45,
                    
                    "Note" ] <- "No T 45" ;




### Sampling.Date == 2021-06-29  ; Sample.Name == B2ClovBT15 ;

# Selecting set with the conditions 


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-29")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B"  &   GC.Data.NoSTD.2021$Sampling.Time == 15, ]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-29")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B"  &   GC.Data.NoSTD.2021$Sampling.Time == 15,
                    
                    "Field.Notes" ] <- "YES"   ;


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-29")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B"  &   GC.Data.NoSTD.2021$Sampling.Time == 15,
                    
                    "Note" ] <- "No T 15" ;


str(GC.Data.NoSTD.2021)


### Sampling.Date == 2021-06-29  ; Sample.Name == B3ClovAT45 ;

# Selecting set with the conditions 


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-29")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "A"  &   GC.Data.NoSTD.2021$Sampling.Time == 45, ]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-29")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "A"  &   GC.Data.NoSTD.2021$Sampling.Time == 45, 
                    
                    "Field.Notes" ] <- "YES"   ;


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-29")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "A"  &   GC.Data.NoSTD.2021$Sampling.Time == 45, 
                    
                    "Note" ] <- "No T3 Syringe Broke" ;



### Sampling.Date == 2021-06-29  ; Sample.Name == B3ClovCT30 ;

# Selecting set with the conditions 


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-29")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "C"  &   GC.Data.NoSTD.2021$Sampling.Time == 30, ]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-29")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "C"  &   GC.Data.NoSTD.2021$Sampling.Time == 30, 
                    
                    "Field.Notes" ] <- "YES"   ;


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-29")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "C"  &   GC.Data.NoSTD.2021$Sampling.Time == 30, 
                    
                    "Note" ] <- "T2 Needle Broke" ;




### Sampling.Date == 2021-06-29  ; Sample.Name == B4TritCT30 ;

# Selecting set with the conditions 


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-29")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "C"  &   GC.Data.NoSTD.2021$Sampling.Time == 30, ]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-29")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "C"  &   GC.Data.NoSTD.2021$Sampling.Time == 30,
                    
                    "Field.Notes" ] <- "YES"   ;


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-29")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "C"  &   GC.Data.NoSTD.2021$Sampling.Time == 30,
                    
                    "Note" ] <- "T30 Vial not fully evacuated" ;



### Sampling.Date == 2021-06-29  ; Sample.Name == B43SppCT45 ;

# Selecting set with the conditions 


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-29")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" &
                      
                      GC.Data.NoSTD.2021$Treatment == "C"  &   GC.Data.NoSTD.2021$Sampling.Time == 45, ]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-29")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "C"  &   GC.Data.NoSTD.2021$Sampling.Time == 30,
                    
                    "Field.Notes" ] <- "YES"   ;


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-06-29")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "C"  &   GC.Data.NoSTD.2021$Sampling.Time == 30,
                    
                    "Note" ] <- "T45 no sample" ;



### Sampling.Date == 2021-07-02  ; Sample.Name == B1CloverCT15 ;

# Selecting set with the conditions 


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-02")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "C"  &   GC.Data.NoSTD.2021$Sampling.Time == 15, ]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-02")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "C"  &   GC.Data.NoSTD.2021$Sampling.Time == 15,
                    
                    "Field.Notes" ] <- "YES"   ;


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-02")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "C"  &   GC.Data.NoSTD.2021$Sampling.Time == 15,
                    
                    "Note" ] <- "T15 no Sample Syringe broke" ;






### Sampling.Date == 2021-07-02  ; Sample.Name == B3TritAT45 ;

# Selecting set with the conditions 


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-02")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "A"  &   GC.Data.NoSTD.2021$Sampling.Time == 45, ]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-02")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "A"  &   GC.Data.NoSTD.2021$Sampling.Time == 45,
                    
                    "Field.Notes" ] <- "YES"   ;


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-02")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "A"  &   GC.Data.NoSTD.2021$Sampling.Time == 45,
                    
                    "Note" ] <- " T45 was leaking"  ; 



### Sampling.Date == 2021-07-02  ; Sample.Name == B3TritBT30 ;

# Selecting set with the conditions 


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-02")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B"  &   GC.Data.NoSTD.2021$Sampling.Time == 30, ]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-02")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B"  &   GC.Data.NoSTD.2021$Sampling.Time == 30,
                    
                    "Field.Notes" ] <- "YES"   ;


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-02")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B"  &   GC.Data.NoSTD.2021$Sampling.Time == 30,
                    
                    "Note" ] <- "T2 did not fully draw sample" ;




### Sampling.Date == 2021-07-02  ; Sample.Name == B33SppBT45 ;

# Selecting set with the conditions


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-02")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B"  &   GC.Data.NoSTD.2021$Sampling.Time == 45, ]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-02")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B"  &   GC.Data.NoSTD.2021$Sampling.Time == 45,
                    
                    "Field.Notes" ] <- "YES"   ;


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-02")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B"  &   GC.Data.NoSTD.2021$Sampling.Time == 45,
                    
                    "Note" ] <- "T3 valve did not open or Syringe Stuck"  ; 
   
  
  
  
  
  
### Sampling.Date == 2021-07-07  ; All of block 1 was not Sampled ;

# Selecting set with the conditions 
  
GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-07")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" , ]  

### Add rows with NA for the missing records. The records of Block 1 that was not measured

## start with a template from 2021-07-02


Data.210707.Missing <- GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-02")  & 
                                             
                                             GC.Data.NoSTD.2021$BLOCK == "1" , ] ;

names(Data.210707.Missing)


Data.210707.Missing[ , c("Position" , "Vial", "CH4" , "CO2" , "N2O" , "File", "GC.Date"  )] <- NA ;


Data.210707.Missing$Sampling.Day <- 20210707 ;


Data.210707.Missing$Sampling.Date <- "2021-07-07" ;


Data.210707.Missing$Field.Notes <- "YES"  ;


Data.210707.Missing$Note <- "Block 1 was not sampled on 2021-07-07" ;

str(Data.210707.Missing)


GC.Data.NoSTD.2021.add.2 <- rbind(GC.Data.NoSTD.2021 , Data.210707.Missing ) ;

str(GC.Data.NoSTD.2021.add.2)


GC.Data.NoSTD.2021 <-  GC.Data.NoSTD.2021.add.2 ;

str(GC.Data.NoSTD.2021)


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-07")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" , ] 


rm(GC.Data.NoSTD.2021.add.2 , Data.210707.Missing )





### Sampling.Date == 2021-07-07  ; Sample.Name == B4CloverBT45 ;

# Selecting set with the conditions


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-07")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B"  &   GC.Data.NoSTD.2021$Sampling.Time == 45, ]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-07")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B"  &   GC.Data.NoSTD.2021$Sampling.Time == 45,
                    
                    "Field.Notes" ] <- "YES"   ;


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-07")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B"  &   GC.Data.NoSTD.2021$Sampling.Time == 45,
                    
                    "Note" ] <- "T3 Syringe Stuck" ;

  
  
### Sampling.Date == 2021-07-07  ; Sample.Name == B4CloverCT45  and B4CloverC30 ; T45 is T30 and T30 is T45

# Selecting set with the conditions #


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-07")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "C" , ]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-07")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "C" & (GC.Data.NoSTD.2021$Sampling.Time == 30 | 
                      
                      GC.Data.NoSTD.2021$Sampling.Time == 45),]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-07")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "C" & (GC.Data.NoSTD.2021$Sampling.Time == 30 | 
                                                               
                                                               GC.Data.NoSTD.2021$Sampling.Time == 45),
                    
                    "Field.Notes" ] <- "YES" ;


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-07")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "C" & (GC.Data.NoSTD.2021$Sampling.Time == 30 | 
                                                               
                                                               GC.Data.NoSTD.2021$Sampling.Time == 45),
                    
                    "Note" ]  <- "T45 is T30 and T30 is T45" ;                                                          
                                                             




### Sampling.Date == 2021-07-15  ; Sample.Name == B13SppB ;

# Selecting set with the conditions


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-15")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B" , ]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-15")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B" , "Field.Notes" ] <- "YES"   ;



GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-15")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B", "Note" ] <- "T15 is bad, T30 is T15, T45 and T0 Fine" ; 




### Sampling.Date == 2021-07-15  ; Sample.Name == B4CloverB ;

# Selecting set with the conditions


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-15")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B" , ]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-15")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B", "Field.Notes" ] <- "YES"   ;



GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-15")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B", "Note" ] <- "did not run at 11:57; It was ran again at 3:00 pm" ;




### Sampling.Date == 2021-07-20  ; Sample.Name == B4TritAT15 ;

# Selecting set with the conditions



GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-20")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "A"  &   GC.Data.NoSTD.2021$Sampling.Time == 15, ]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-20")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "A"  &   GC.Data.NoSTD.2021$Sampling.Time == 15,
                    
                    "Field.Notes" ] <- "YES"   ;


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-20")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "A"  &   GC.Data.NoSTD.2021$Sampling.Time == 15,
                    
                    "Note" ] <- "T15 plunger" ;


str(GC.Data.NoSTD.2021)

### Sampling.Date == 2021-07-20  ; Sample.Name == B4TritBT45 and B4TritBT15  ;

# Selecting set with the conditions



#### B4TritBT15 ####

GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-20")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B"  &   GC.Data.NoSTD.2021$Sampling.Time == 15, ]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-20")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B"  &   GC.Data.NoSTD.2021$Sampling.Time == 15,
                    
                    "Field.Notes" ] <- "YES"   ;


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-20")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B"  &   GC.Data.NoSTD.2021$Sampling.Time == 15,
                    
                    "Note" ] <- "T15 is T45" ;


#### B4TritBT45 ####


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-20")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B"  &   GC.Data.NoSTD.2021$Sampling.Time == 45, ]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-20")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B"  &   GC.Data.NoSTD.2021$Sampling.Time == 45,
                    
                    "Field.Notes" ] <- "YES"   ;


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-20")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B"  &   GC.Data.NoSTD.2021$Sampling.Time == 45,
                    
                    "Note" ] <- "T15 is T45" ;



### Sampling.Date == 2021-07-30  ; Sample.Name == B13SppAT45 ;

# Selecting set with the conditions


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-30")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" &
                      
                      GC.Data.NoSTD.2021$Treatment == "A"  &   GC.Data.NoSTD.2021$Sampling.Time == 45, ]



str(GC.Data.NoSTD.2021)

##???????????????????????????????????????????????????????????????????????????????????????????????????????????????

##### Samples  B13SppA were measured two different times in the GC  and Blocks 3 and 4 are missing ????????#####

##???????????????????????????????????????????????????????????????????????????????????????????????????????????????



str(GC.Data.NoSTD.2021)

GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-30"),] 

tail(GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-30"),] )


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-30") & 
                      
                      GC.Data.NoSTD.2021$File == "20210730B1B2peakareas.pdf", ]

Data.20210730.B1B2 <- GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-30") & 
                      
                      GC.Data.NoSTD.2021$File == "20210730B1B2peakareas.pdf", ] ;


tail(Data.20210730.B1B2[ order(Data.20210730.B1B2$BLOCK, Data.20210730.B1B2$CoverCrop , 
                               
                               Data.20210730.B1B2$Treatment , Data.20210730.B1B2$Sampling.Time ),],25)



#### Data in the file 20210730B1B2peakareas.pdf is OK #######

#### Data from the files 20210730B3B4peakareasP1.pdf , 20210730B3B4peakareasP2.pdf and 20210730B3B4peakareasP3.pdf

### has the GC Sample Name mislabeled. Instead of being B1.... B2... ist should be B3.... and B4.... respectively.

### to solve that problem, the Block numbers in the files 20210730...P1, P2, P3 will be relabeled with B3... and B4....


Data.20210730.B3B4.P1 <- GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-30") & 
                                            
                                            GC.Data.NoSTD.2021$File == "20210730B3B4peakareasP1.pdf", ] ;


#### Data in 20210730B3B4peakareasP1.pdf is correctly labeled; it does not need to be corrected ###


### Collecting the data from  "20210730B3B4peakareasP2.pdf"  ###


Data.20210730.B3B4.P2 <- GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-30") & 
                                            
                                            GC.Data.NoSTD.2021$File == "20210730B3B4peakareasP2.pdf", ] ;



Data.20210730.B3B4.P2[Data.20210730.B3B4.P2$BLOCK == "1" , "BLOCK"] <- "3" ;

#### Check ###

Data.20210730.B3B4.P2[Data.20210730.B3B4.P2$BLOCK == "1" , "BLOCK"]

Data.20210730.B3B4.P2[Data.20210730.B3B4.P2$BLOCK == "3" , "BLOCK"]

### Correcting the Sample.Name  ###

Data.20210730.B3B4.P2[, "Sample.Name"] 

paste0( "B" ,Data.20210730.B3B4.P2$BLOCK , Data.20210730.B3B4.P2$CoverCrop , 
        
        Data.20210730.B3B4.P2$Treatment , "T" ,Data.20210730.B3B4.P2$Sampling.Time )

Data.20210730.B3B4.P2[, "Sample.Name"] <- paste0( "B" ,Data.20210730.B3B4.P2$BLOCK , Data.20210730.B3B4.P2$CoverCrop , 
                                                  
                                                  Data.20210730.B3B4.P2$Treatment , "T" ,Data.20210730.B3B4.P2$Sampling.Time );

Data.20210730.B3B4.P2



### Collecting the data from  "20210730B3B4peakareasP3.pdf"  ###

Data.20210730.B3B4.P3 <- GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-30") & 
                                               
                                               GC.Data.NoSTD.2021$File == "20210730B3B4peakareasP3.pdf", ] ;


Data.20210730.B3B4.P3[Data.20210730.B3B4.P3$BLOCK == "1" , "BLOCK"] 

Data.20210730.B3B4.P3[Data.20210730.B3B4.P3$BLOCK == "1" , "BLOCK"] <- "3" ;

#### Check ###

Data.20210730.B3B4.P3[Data.20210730.B3B4.P3$BLOCK == "3" , "BLOCK"] 

Data.20210730.B3B4.P3[Data.20210730.B3B4.P3$BLOCK == "2" , "BLOCK"] 

Data.20210730.B3B4.P3[Data.20210730.B3B4.P3$BLOCK == "2" , "BLOCK"] <- "4" ;

#### Check ###

Data.20210730.B3B4.P3[Data.20210730.B3B4.P3$BLOCK == "2" , "BLOCK"]

Data.20210730.B3B4.P3[Data.20210730.B3B4.P3$BLOCK == "4" , "BLOCK"]


### Correcting the Sample.Name  ###

Data.20210730.B3B4.P3[, "Sample.Name"] 

paste0( "B" ,Data.20210730.B3B4.P3$BLOCK , Data.20210730.B3B4.P3$CoverCrop , 
        
        Data.20210730.B3B4.P3$Treatment , "T" ,Data.20210730.B3B4.P3$Sampling.Time )

Data.20210730.B3B4.P3[, "Sample.Name"] <- paste0( "B" ,Data.20210730.B3B4.P3$BLOCK , Data.20210730.B3B4.P3$CoverCrop , 
                                                  
                                                  Data.20210730.B3B4.P3$Treatment , "T" ,Data.20210730.B3B4.P3$Sampling.Time ) ;

Data.20210730.B3B4.P3



### Adding the Corrected data from Data.20210730.B3B4.P2 to the data frame GC.Data.NoSTD.2021 ###

GC.Data.NoSTD.2021.4 <- GC.Data.NoSTD.2021 ;


GC.Data.NoSTD.2021.4[ GC.Data.NoSTD.2021.4$Sampling.Date == paste0("2021","-07-30") & 
                      
                      GC.Data.NoSTD.2021.4$File == "20210730B3B4peakareasP2.pdf", ]



str(GC.Data.NoSTD.2021.4[ GC.Data.NoSTD.2021.4$Sampling.Date == paste0("2021","-07-30") & 
                            
                            GC.Data.NoSTD.2021.4$File == "20210730B3B4peakareasP2.pdf", ])



GC.Data.NoSTD.2021.4[ GC.Data.NoSTD.2021.4$Sampling.Date == paste0("2021","-07-30") & 
                        
                        GC.Data.NoSTD.2021.4$File == "20210730B3B4peakareasP2.pdf",  c("Sample.Name" , "BLOCK")]

str(Data.20210730.B3B4.P2)


GC.Data.NoSTD.2021.4[ GC.Data.NoSTD.2021.4$Sampling.Date == paste0("2021","-07-30") & 
                        
                        GC.Data.NoSTD.2021.4$File == "20210730B3B4peakareasP2.pdf",  
                      
                      c("Sample.Name" , "BLOCK")] <- Data.20210730.B3B4.P2[,c("Sample.Name" , "BLOCK")] ;
  


### Adding the Corrected data from Data.20210730.B3B4.P3 to the data frame GC.Data.NoSTD.2021 ###

GC.Data.NoSTD.2021.4[ GC.Data.NoSTD.2021.4$Sampling.Date == paste0("2021","-07-30") & 
                        
                        GC.Data.NoSTD.2021.4$File == "20210730B3B4peakareasP3.pdf", ]

str(GC.Data.NoSTD.2021.4[ GC.Data.NoSTD.2021.4$Sampling.Date == paste0("2021","-07-30") & 
                            
                            GC.Data.NoSTD.2021.4$File == "20210730B3B4peakareasP3.pdf", ])

str(Data.20210730.B3B4.P3)


GC.Data.NoSTD.2021.4[ GC.Data.NoSTD.2021.4$Sampling.Date == paste0("2021","-07-30") & 
                        
                        GC.Data.NoSTD.2021.4$File == "20210730B3B4peakareasP3.pdf",  
                      
                      c("Sample.Name" , "BLOCK")] <- Data.20210730.B3B4.P3[,c("Sample.Name" , "BLOCK")] ;


GC.Data.NoSTD.2021 <- GC.Data.NoSTD.2021.4 ;

###### removing temporary dataframes ##### collecting trash 

rm(GC.Data.NoSTD.2021.4 , Data.20210730.B1B2 , Data.20210730.B3B4.P1 , 
   
   Data.20210730.B3B4.P2, Data.20210730.B3B4.P3)

### Check ###


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-30") & 
                       
                       GC.Data.NoSTD.2021$File == "20210730B3B4peakareasP2.pdf",  c("Sample.Name" , "BLOCK")]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-30") & 
                      
                      GC.Data.NoSTD.2021$File == "20210730B3B4peakareasP3.pdf",  c("Sample.Name" , "BLOCK")]





### Redoing Sampling.Date == 2021-07-30  ; Sample.Name == B13SppAT45 ;

# Selecting set with the conditions


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-30")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" &
                      
                      GC.Data.NoSTD.2021$Treatment == "A"  &   GC.Data.NoSTD.2021$Sampling.Time == 45, ] 




GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-30")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" &
                      
                      GC.Data.NoSTD.2021$Treatment == "A"  &   GC.Data.NoSTD.2021$Sampling.Time == 45,
                    
                    "Field.Notes" ] <- "YES"   ;


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-07-30")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" &
                      
                      GC.Data.NoSTD.2021$Treatment == "A"  &   GC.Data.NoSTD.2021$Sampling.Time == 45,
                    
                    "Note" ] <- "T45 Syringe did not open" ;








### Sampling.Date == 2021-08-05  ; Sample.Name == B1ClovCT30  and  B1ClovCT15;

# Selecting set with the conditions


#### B1ClovCT30 ###

GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-08-05")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "C"  &   GC.Data.NoSTD.2021$Sampling.Time == 30, ]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-08-05")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "C"  &   GC.Data.NoSTD.2021$Sampling.Time == 30,
                    
                    "Field.Notes" ] <- "YES"   ;


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-08-05")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "C"  &   GC.Data.NoSTD.2021$Sampling.Time == 30,
                    
                    "Note" ] <- "No T30 put T30 into T 15" ;

#### B1ClovCT15 ####



GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-08-05")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "C"  &   GC.Data.NoSTD.2021$Sampling.Time == 15, ]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-08-05")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "C"  &   GC.Data.NoSTD.2021$Sampling.Time == 15,
                    
                    "Field.Notes" ] <- "YES"   ;


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-08-05")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "C"  &   GC.Data.NoSTD.2021$Sampling.Time == 15,
                    
                    "Note" ] <- "No T30 put T30 into T 15" ;





### Sampling.Date == 2021-08-05  ; Sample.Name == B1ClovDT15

# Selecting set with the conditions



GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-08-05")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "D"  &   GC.Data.NoSTD.2021$Sampling.Time == 15, ]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-08-05")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "D"  &   GC.Data.NoSTD.2021$Sampling.Time == 15,
                    
                    "Field.Notes" ] <- "YES"   ;


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-08-05")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "D"  &   GC.Data.NoSTD.2021$Sampling.Time == 15,
                    
                    "Note" ] <- "No T 15" ;






### Sampling.Date == 2021-08-05  ; Sample.Name == B23SppA

# Selecting set with the conditions



GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-08-05")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" &
                      
                      GC.Data.NoSTD.2021$Treatment == "A", ]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-08-05")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" &
                      
                      GC.Data.NoSTD.2021$Treatment == "A",
                    
                    "Field.Notes" ] <- "YES"   ;


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-08-05")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" &
                      
                      GC.Data.NoSTD.2021$Treatment == "A",
                    
                    "Note" ] <- "Vials not well evacuated"  ;




### Sampling.Date == 2021-08-05  ; Sample.Name == B23SppBT30 and B23SppBT345

# Selecting set with the conditions

#####  B23SppBT30 #####

GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-08-05")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B"  &   GC.Data.NoSTD.2021$Sampling.Time == 30, ]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-08-05")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B"  &   GC.Data.NoSTD.2021$Sampling.Time == 30,
                    
                    "Field.Notes" ] <- "YES"   ;


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-08-05")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B"  &   GC.Data.NoSTD.2021$Sampling.Time == 30,
                    
                    "Note" ] <- "T30 and T45 are interchanged" ;


#####  B23SppBT45 #####

GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-08-05")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B"  &   GC.Data.NoSTD.2021$Sampling.Time == 45, ]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-08-05")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B"  &   GC.Data.NoSTD.2021$Sampling.Time == 45,
                    
                    "Field.Notes" ] <- "YES"   ;


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-08-05")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B"  &   GC.Data.NoSTD.2021$Sampling.Time == 45,
                    
                    "Note" ] <- "T30 and T45 are interchanged" ;






### Sampling.Date == 2021-08-12  ; Sample.Name == B3TritBT30 

# Selecting set with the conditions


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-08-12")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B"  &   GC.Data.NoSTD.2021$Sampling.Time == 30, ]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-08-12")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B"  &   GC.Data.NoSTD.2021$Sampling.Time == 30,
                    
                    "Field.Notes" ] <- "YES"   ;


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-08-12")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "3" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B"  &   GC.Data.NoSTD.2021$Sampling.Time == 30,
                    
                    "Note" ] <- "No T 30, Syringe did not work" ;




### Sampling.Date == 2021-08-12  ; Sample.Name == B4TritCT15 

# Selecting set with the conditions


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-08-12")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "C"  &   GC.Data.NoSTD.2021$Sampling.Time == 15, ]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-08-12")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "C"  &   GC.Data.NoSTD.2021$Sampling.Time == 15,
                    
                    "Field.Notes" ] <- "YES"   ;


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-08-12")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "C"  &   GC.Data.NoSTD.2021$Sampling.Time == 15,
                    
                    "Note" ] <- "T 15 no Sample, Syringe did not work" ;




### Sampling.Date == 2021-08-19  ; Sample.Name == B4ClovAT30 

# Selecting set with the conditions


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-08-19")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "A"  &   GC.Data.NoSTD.2021$Sampling.Time == 30, ]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-08-19")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "A"  &   GC.Data.NoSTD.2021$Sampling.Time == 30,
                    
                    "Field.Notes" ] <- "YES"   ;


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-08-19")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "4" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "A"  &   GC.Data.NoSTD.2021$Sampling.Time == 30,
                    
                    "Note" ] <- "Syringe 30 in did not take the full 30 ml" ;
  
  


### Sampling.Date == 2021-09-02  ; Sample.Name == B1TritCT15  

# Selecting set with the conditions


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-09-02")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "C"  &   GC.Data.NoSTD.2021$Sampling.Time == 15, ]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-09-02")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "C"  &   GC.Data.NoSTD.2021$Sampling.Time == 15, 
                    
                    "Field.Notes" ] <- "YES"   ;


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-09-02")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "C"  &   GC.Data.NoSTD.2021$Sampling.Time == 15, 
                    
                    "Note" ] <- "T15 Syringe did not go" ;
  
  
  
  



### Sampling.Date == 2021-09-02  ; Sample.Name == B2ClovAT15  

# Selecting set with the conditions


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-09-02")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "A"  &   GC.Data.NoSTD.2021$Sampling.Time == 15, ]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-09-02")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "A"  &   GC.Data.NoSTD.2021$Sampling.Time == 15,
                    
                    "Field.Notes" ] <- "YES"   ;


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-09-02")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "A"  &   GC.Data.NoSTD.2021$Sampling.Time == 15,
                    
                    "Note" ] <- "T15 only took 15 ml"  ;
  
  
  
### Sampling.Date == 2021-09-02  ; Sample.Name == B2ClovCT45  

# Selecting set with the conditions


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-09-02")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "C"  &   GC.Data.NoSTD.2021$Sampling.Time == 45, ]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-09-02")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "C"  &   GC.Data.NoSTD.2021$Sampling.Time == 45,
                    
                    "Field.Notes" ] <- "YES"   ;


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-09-02")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "C"  &   GC.Data.NoSTD.2021$Sampling.Time == 45,
                    
                    "Note" ] <- "T 45 Syringe did not go" ;  
  


### Sampling.Date == 2021-09-02  ; Sample.Name ==  B2ClovDT30  and B2ClovDT45  

# Selecting set with the conditions


###### B2ClovDT30 ######

GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-09-02")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "D"  &   GC.Data.NoSTD.2021$Sampling.Time == 30, ]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-09-02")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "D"  &   GC.Data.NoSTD.2021$Sampling.Time == 30,
                    
                    "Field.Notes" ] <- "YES"   ;


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-09-02")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "D"  &   GC.Data.NoSTD.2021$Sampling.Time == 30,
                    
                    "Note" ] <- "T30 and T45 are exchanged; T30 is T45 and T45 is T 30" ;
  
  
###### B2ClovDT45 ######

GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-09-02")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "D"  &   GC.Data.NoSTD.2021$Sampling.Time == 45, ]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-09-02")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "D"  &   GC.Data.NoSTD.2021$Sampling.Time == 45,
                    
                    "Field.Notes" ] <- "YES"   ;


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-09-02")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "2" & GC.Data.NoSTD.2021$CoverCrop == "Clover" &
                      
                      GC.Data.NoSTD.2021$Treatment == "D"  &   GC.Data.NoSTD.2021$Sampling.Time == 45,
                    
                    "Note" ] <- "T30 and T45 are exchanged; T30 is T45 and T45 is T 30" ;

  
  
  

### Sampling.Date == 2021-09-17  ; Sample.Name ==  B1TritCT45

# Selecting set with the conditions


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-09-17")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "C"  &   GC.Data.NoSTD.2021$Sampling.Time == 45, ]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-09-17")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "C"  &   GC.Data.NoSTD.2021$Sampling.Time == 45,
                    
                    "Field.Notes" ] <- "YES"   ;


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-09-17")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "Trit" &
                      
                      GC.Data.NoSTD.2021$Treatment == "C"  &   GC.Data.NoSTD.2021$Sampling.Time == 45,
                    
                    "Note" ] <- "T 45 no Sample" ;
  
  



### Sampling.Date == 2021-09-17  ; Sample.Name ==  B13SppBT45

# Selecting set with the conditions


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-09-17")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B"  &   GC.Data.NoSTD.2021$Sampling.Time == 45, ]


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-09-17")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B"  &   GC.Data.NoSTD.2021$Sampling.Time == 45,
                    
                    "Field.Notes" ] <- "YES"   ;


GC.Data.NoSTD.2021[ GC.Data.NoSTD.2021$Sampling.Date == paste0("2021","-09-17")  & 
                      
                      GC.Data.NoSTD.2021$BLOCK == "1" & GC.Data.NoSTD.2021$CoverCrop == "3Spp" &
                      
                      GC.Data.NoSTD.2021$Treatment == "B"  &   GC.Data.NoSTD.2021$Sampling.Time == 45,
                    
                    "Note" ] <- "T 45 no Sample"  ;


   
  
  

###############################################################################################################
#                          
#            Calculation of concentration based on the Standard gas concentrations
#             
#            The calibration curves were calculated with the StandardCalibration.R code
#  
#
###############################################################################################################


GC.Calibration.coef <- read.csv(file = "Calibration_coeff2026_12_11_19_35_53.csv", header = T) ;

str(GC.Calibration.coef)

names(GC.Calibration.coef)[1] <- "Parameter" ;

GC.Calibration.coef

GC.Calibration.coef[GC.Calibration.coef$Parameter == "CO2.Intercept", "coefficients"]

GC.Calibration.coef[GC.Calibration.coef$Parameter == "CO2.Slope", "coefficients"]

browser()

# ###############################################################################################################
# 
#                      Calibration equation for CO2 (check updated version on the Dataframe GC.Calibration.coef)
# 
# ###############################################################################################################
# 
# Parameter coefficients   lower.bd   upper.bd
# 1 CO2.Intercept   780.525526 728.423482 820.062038
# 2     CO2.Slope     3.391092   3.264132   3.499893
# 3 N2O.Intercept   132.557000 121.877913 140.096478
# 4     N2O.Slope   621.841160 608.128356 634.292285
# 
#
# Calibration equation
# 
# 
# CO2 = 780.525526 + (3.391092 * CO2.ppm)
#
# CO2 = 780.526 + (3.391 * CO2.ppm)
# 
# CO2.ppm =( CO2 - 780.526 ) / 3.391
# 
# 
# ###############################################################################################################



str(GC.Data.NoSTD.2021)

anyNA(GC.Data.NoSTD.2021$CO2)

GC.Data.NoSTD.2021[which(is.na(GC.Data.NoSTD.2021$CO2)), c( "Sample.Name" , "Field.Notes" , "Note")]

str(GC.Data.NoSTD.2021[which(is.na(GC.Data.NoSTD.2021$CO2)), c( "Sample.Name" , "Field.Notes" , "Note")])  

######## The NA are "2021-06-04 Broken glass vials no samples" and "2021-07-07 Block 1 was not sampled on 2021-07-07"

###############################################################################################################
#                           
#                   Collect HMR comments for the statistical analysis later on
#
###############################################################################################################

GC.Data.NoSTD.2021.Notes <- GC.Data.NoSTD.2021[, c( "Sample.Name" , "Field.Notes" , "Note")] ;


####### Remove NA from the data set #########

str(GC.Data.NoSTD.2021)

GC.Data.NoSTD.2021.NA <- GC.Data.NoSTD.2021[which(!is.na(GC.Data.NoSTD.2021$CO2)), ] ;

str(GC.Data.NoSTD.2021.NA)

GC.Data.NoSTD.2021 <- GC.Data.NoSTD.2021.NA ;

str(GC.Data.NoSTD.2021)

rm(GC.Data.NoSTD.2021.NA)

##### CO2 ######

GC.Data.NoSTD.2021$CO2.ppm <- (GC.Data.NoSTD.2021$CO2 - 
                                 
                                 GC.Calibration.coef[GC.Calibration.coef$Parameter == "CO2.Intercept", "coefficients"]) / 
            
                               GC.Calibration.coef[GC.Calibration.coef$Parameter == "CO2.Slope", "coefficients"] ;


GC.Data.NoSTD.2021[which(is.na(GC.Data.NoSTD.2021$CO2.ppm)), ]

which(is.na(GC.Data.NoSTD.2021$CO2.ppm))

plot(GC.Data.NoSTD.2021$CO2.ppm, col = "red" , pch = 16 , cex = 1.5)

points((GC.Data.NoSTD.2021$CO2 - 780.526 ) / 3.391,col = "blue")


########## check T0 > 1000 pm CO2 to calculate the variance later in HMR_Analysis_2021.R ###############

str(GC.Data.NoSTD.2021)

range(GC.Data.NoSTD.2021$CO2.ppm)

plot( x = as.numeric(row.names(GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$Sampling.Time == 0 & GC.Data.NoSTD.2021$CO2.ppm >= 500,])) ,
      
      y = GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$Sampling.Time == 0 & GC.Data.NoSTD.2021$CO2.ppm >= 500, "CO2.ppm" ],
     
     col = "red" , pch = 16 ) ;

     
     


# ###############################################################################################################
# 
#                      Best calibration equation for N2O
# 
# ###############################################################################################################
# 
# 
# Parameter coefficients   lower.bd   upper.bd
# 1 CO2.Intercept   780.525526 728.423482 820.062038
# 2     CO2.Slope     3.391092   3.264132   3.499893
# 3 N2O.Intercept   132.557000 121.877913 140.096478
# 4     N2O.Slope   621.841160 608.128356 634.292285
# 
# Calibration equation
# 
# N2O = 132.557000 + ( 621.841160 * N2O.ppm )
# 
# N2O = 132.56 + ( 621.84 * N2O.ppm )
#
# N2O.ppm = ( N20 - 132.56 ) / 621.84
# 
# 
# 
# ###############################################################################################################

str(GC.Data.NoSTD.2021)

anyNA(GC.Data.NoSTD.2021$N2O)

GC.Data.NoSTD.2021[which(is.na(GC.Data.NoSTD.2021$N2O)), ]


GC.Calibration.coef

GC.Calibration.coef[GC.Calibration.coef$Parameter == "N2O.Intercept", "coefficients"]

GC.Calibration.coef[GC.Calibration.coef$Parameter == "N2O.Slope", "coefficients"]



##### N2O ######


GC.Data.NoSTD.2021$N2O.ppm <- (GC.Data.NoSTD.2021$N2O -  
                                 
                                 GC.Calibration.coef[GC.Calibration.coef$Parameter == "N2O.Intercept", "coefficients"]) /

                                 GC.Calibration.coef[GC.Calibration.coef$Parameter == "N2O.Slope", "coefficients"] ;

GC.Data.NoSTD.2021[which(is.na(GC.Data.NoSTD.2021$N2O.ppm)), ]





plot(GC.Data.NoSTD.2021$N2O.ppm, col = "red" , pch = 16 , cex = 1.5 )

points((GC.Data.NoSTD.2021$N2O - 132.56 ) / 621.84 ,col = "blue")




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
# Pullens, Johannes Wilhelmus Maria, Diego Abalos, Søren O. Petersen, and Asger R. Pedersen.
# 
# “Identifying Criteria for Greenhouse Gas Flux Estimation with Automatic and Manual Chambers:
#   
# A Case Study for N2O.” European Journal of Soil Science 74, no. 1 (2023): e13340. https://doi.org/10.1111/ejss.13340.
# 
# and the r package : 
#
# Pedersen, Asger Roer. HMR: Flux Estimation with Static Chamber Data. V. 1.0.5. 
# 
# Released December 17, 2025. https://cran.r-project.org/web/packages/HMR/index.html.
# 
# The chosen units do, however, determine the unit of the estimated flux, which has the physical unit of 
# (VC)/(At), where  t and C denote, respectively, time and concentration. 
# 
#  V[L] , A[m2] ,t[h] , C[micro g/L] ==> fo [micro g/m2 /h ] 
#  
#  V[L] , A[m2] ,t[min] , C[micro L/L] ==> fo [micro L/m2 /min ] 
#  
#  V[L] , A[Km2] ,t[s] , C[Kg/m3] ==> fo [Kg/Km2/s ] 
#  
#
#   The results in Alli's Thesis are in N2O flux in g N2O-N ha-1 d-1, and cumulative emissions in kg N2O-N ha-1'.
# 
#   Therefore the units of concentration to be used in the HMR analysis needs to be
# 
#    V[m3] , A[m2] , t[h], C[g/m3] ==> fo [g/m2/h]
# 
# 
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
# ###############################################################################################################

###############################################################################################################
#           
#                             CONSTANTS FOR MASS CALCULATIONS
#    
#             Universal Gas Constant
#
#             https://en.wikipedia.org/wiki/Gas_constant
# 
#             R = 8.31446261815324   	m3⋅Pa⋅K−1⋅mol−1
#
#             R = 0.082057366080960   	L⋅atm⋅K−1⋅mol
#
#      
#    Atmospheric Pressure Patm = 101325 Pa  ,  1 atm
#    
#    Degrees Kelvin  K = 273.15 + T °C
#    
#    Day = 60 * 24 min = 1440 min
#    
#    Year = 1440 min * 365 days = 525600 min
#    
#    Hectare Ha = 100m * 100 m = 1000 m2 
#    
#    Fluxm kg X · ha-1 day-1 
# 
#    CO2 = 44.0095 g mol-1  https://webbook.nist.gov/cgi/cbook.cgi?ID=C124389&Units=SI
#    
#    N2O = 44.0128 g mol-1 https://webbook.nist.gov/cgi/cbook.cgi?ID=C10024972&Units=SI
#    
#    CH4 = 16.0425 g mol-1 https://webbook.nist.gov/cgi/cbook.cgi?ID=C74828&Units=SI
#    
#    C = 12.0107  g mol-1  https://webbook.nist.gov/cgi/cbook.cgi?ID=C7440440&Units=SI
#    
#    O = 15.9994 g mol-1   https://webbook.nist.gov/cgi/cbook.cgi?Formula=O&NoIon=on&Units=SI
#    
#    N = 14.0067 g mol-1 https://webbook.nist.gov/cgi/cbook.cgi?Formula=N&NoIon=on&Units=SI
#    
#    H = 1.00794 g mol-1 https://webbook.nist.gov/cgi/cbook.cgi?ID=C12385136&Units=SI
# 
# 
############################################################################################################### 


###############################################################################################################
#
#               Reference data taken from Allison Kohele's Calculations Excel Files
#
###############################################################################################################


Molar.Mass <- data.frame(GAS = c("CH4" , "CO2" , "N2O"), UNITS = c("g/mol"), VALUE = c(16.04, 44.01, 44.013));

Gas.Law <- data.frame(UNITS = c("L-atm/Mol-K", "J/K-Mol", "m3-Pa/K-Mol", "Kg-m2-s2/K-Mol", "m3-atm/K-Mol"), 
                      
                      VALUE = c(0.08205736, 8.314462,8.314462, 8.314462, 8.205736e-5 ))  ;

################################# Test conversion #############################################################
# 
# 100 ppm N2O == > g/m3
# 
# 
# 100 * 1 / (293 * 8.205736e-5) = 4159.248 Mol  ; 4159.248 * 44.013 / 1e6 = 0.183 g N2O /m3 ; 
# 
# 0.183 * 1000 = 183 mg N2O / m3
# 
#   (100  * Molar.Mass[Molar.Mass$GAS == "CO2" , "VALUE"] * 1000) /
#   
#   (Gas.Law[Gas.Law$UNITS == "m3-atm/K-Mol" , "VALUE"] * 293 * 1e6)
# 
# 
###############################################################################################################


GC.Data.NoSTD.2021$CO2.mg.m3 <- (GC.Data.NoSTD.2021$CO2.ppm  * Molar.Mass[Molar.Mass$GAS == "CO2" , "VALUE"] * 1000) /
  
                                (Gas.Law[Gas.Law$UNITS == "m3-atm/K-Mol" , "VALUE"] * 293 * 1e6) ;



GC.Data.NoSTD.2021$N2O.mg.m3 <- (GC.Data.NoSTD.2021$N2O.ppm  * Molar.Mass[Molar.Mass$GAS == "N2O" , "VALUE"] * 1000) /
  
  (Gas.Law[Gas.Law$UNITS == "m3-atm/K-Mol" , "VALUE"] * 293 * 1e6) ;


str(GC.Data.NoSTD.2021)



###############################################################################################################
#                           
#                               Writing out curated data
#
###############################################################################################################


# Working.Date <- format(Sys.time() , "%Y_%m_%d_%H_%M_%S") ;
# 
# write.csv(x = GC.Data.NoSTD.2021, file = paste0("C:\\Users\\frm10\\OneDrive - The Pennsylvania State University\\",
# 
# "Current_Projects\\CCC Based Experiments\\StrategicTillage_NitrogenLosses_OrganicCoverCrops\\" ,
# 
# "DataAnalysis\\RCode\\GCResultsAnalysis\\FluxDataAnalysisResults\\GC_data_Curated_2021",
# 
# Working.Date , ".csv") , row.names = F )
# 
# 
# read.csv(file = "GC_data_Curated_20212026_12_22_10_22_49.csv" )


###############################################################################################################
#                           
#                               Writing out Notes
#
###############################################################################################################


# write.csv(x = GC.Data.NoSTD.2021.Notes, file = paste0("C:\\Users\\frm10\\OneDrive - The Pennsylvania State University\\",
# 
# "Current_Projects\\CCC Based Experiments\\StrategicTillage_NitrogenLosses_OrganicCoverCrops\\" ,
# 
# "DataAnalysis\\RCode\\GCResultsAnalysis\\FluxDataAnalysisResults\\GC.Data_NoSTD_2021_Notes", "_",
# 
# Working.Date , ".csv") , row.names = F )


############## Checking Data ################

Data.Check <- GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$Sampling.Date == "2021-08-19" & GC.Data.NoSTD.2021$BLOCK == 2 &
                     
                     GC.Data.NoSTD.2021$CoverCrop == "Clover" & GC.Data.NoSTD.2021$Treatment == "A" ,] ;

str(Data.Check)


plot(CO2.ppm ~ Sampling.Time , data = Data.Check )

Data.Check <- GC.Data.NoSTD.2021[GC.Data.NoSTD.2021$Sampling.Date == "2021-07-02" & 
                                   
                                   GC.Data.NoSTD.2021$BLOCK == 2 ,]

plot(CO2.ppm ~ Sampling.Time , data = Data.Check )

anyNA(Data.Check$CO2.ppm)


rm(Data.Check)

ls()
