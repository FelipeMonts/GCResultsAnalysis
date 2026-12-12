##############################################################################################################
# 
# 
# Program to collect data collected from Professor Lauren McPhillips Agilent 8890 Gas Chromatograph
# 
#     This program is focused on curating measurements on year 2022
# 
# 
#  Felipe Montes 2026/10/22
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

# source( file = "DataCurationGCAnalysis2022.R" , verbose = T)

#### Read data  #####


PeakArea.results.2022 <- read.csv(file = paste0("FluxDataAnalysisResults\\GCcompiledResults_2022_2026_12_11_15_06_29.csv" ) , header = T) ;

tail(PeakArea.results.2022)

PeakArea.results.2022[PeakArea.results.2022$Sampling.Date == "2022-07-07" & 
                        
                        PeakArea.results.2022$File == "SummaryGCN2O_20220707_B2_20261022.xlsx" , ]

tail(PeakArea.results.2022[PeakArea.results.2022$Sampling.Date == "2022-07-07" , ])

###############################################################################################################
#                           
#                              Checking for duplicated records
#
###############################################################################################################

str(PeakArea.results.2022)

head(PeakArea.results.2022)

names(PeakArea.results.2022)

anyDuplicated(PeakArea.results.2022, MARGIN = c(1,2))

anyDuplicated(PeakArea.results.2022, MARGIN = 0)

anyNA(PeakArea.results.2022)

which(is.na(PeakArea.results.2022))


PeakArea.results.2022[c(12440, 12977, 13137, 13501, 13781),]

# ###############################  Remove duplicates  ######################################################
# 
# PeakArea.results.2022.1 <- PeakArea.results.2022[!duplicated(PeakArea.results.2022, MARGIN = c(1,2)),] ;
# 
# str(PeakArea.results.2022.1)
# 
# 
# anyDuplicated(PeakArea.results.2022.1, MARGIN = c(1,2))
# 
# PeakArea.results.2022 <- PeakArea.results.2022.1  ;
# 
# str(PeakArea.results.2022) 
# 
# rm(PeakArea.results.2022.1)
# 
# 
# #################################################################################################################
#                           
#                              Check for repeated measurements 
#
###############################################################################################################

names(PeakArea.results.2022)

anyDuplicated(PeakArea.results.2022[,c(4,5,6)], MARGIN = c(1,2))

anyDuplicated(PeakArea.results.2022[,c(4,5,6)], MARGIN = 0)

anyNA(PeakArea.results.2022)

###############################################################################################################
#                           
#                               Writing out curated Standards data
#
###############################################################################################################

##### Selecting standards records  #####

Standards.Dataset.2022 <- PeakArea.results.2022[grep( pattern = "B" , x = PeakArea.results.2022$Sample.Name, invert = T) ,]

str(Standards.Dataset.2022)


# Working.Date <- format(Sys.time() , "%Y_%m_%d_%H_%M_%S") ;
# 
# write.csv(x = Standards.Dataset.2022, file = paste0("C:\\Users\\frm10\\OneDrive - The Pennsylvania State University\\",
# 
# "Current_Projects\\CCC Based Experiments\\StrategicTillage_NitrogenLosses_OrganicCoverCrops\\" ,
# 
# "DataAnalysis\\RCode\\GCResultsAnalysis\\FluxDataAnalysisResults\\StandardsDataset2022_",
# 
# Working.Date , ".csv"), row.names = F ) ;
# 


