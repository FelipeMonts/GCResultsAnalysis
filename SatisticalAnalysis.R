###############################################################################################################
#
#  Statistical Analysis of Flux Data from the Strategic Tillage N2O emission experiment
# 
# Felipe Montes 12/22/2026 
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

library(lattice)
###############################################################################################################

# readClipboard() 


###############################################################################################################
#                             Setting up working directory  Loading Packages and Setting up working directory                        
###############################################################################################################


#      set the working directory

# readClipboard() 

setwd(paste0("C:\\Users\\frm10\\OneDrive - The Pennsylvania State University\\Current_Projects\\" ,

"CCC Based Experiments\\StrategicTillage_NitrogenLosses_OrganicCoverCrops\\DataAnalysis\\RCode\\" , 

"GCResultsAnalysis\\FluxDataAnalysisResults"))

getwd()


###############################################################################################################
#                           load the working data from HMR 
###############################################################################################################


read.csv(file = "Flux_Data_2021_2026_12_17_20_28_55.csv", header = T) ;

Flux.Data.2021 <- read.csv(file = "Flux_Data_2021_2026_12_17_20_28_55.csv", header = T) ;

str(Flux.Data.2021)

###############################################################################################################
#                           Adding naming and description variables
###############################################################################################################

Curated.Data.2021 <- read.csv( file = "GC_data_Curated_20212026_12_22_10_22_49.csv" , header = T) ;

str(Curated.Data.2021)

##### Create Series to match HMR data

Curated.Data.2021$Series <- paste0( Curated.Data.2021$Sampling.Date, "_", Curated.Data.2021$BLOCK , "_" , 
                                    
                                    Curated.Data.2021$CoverCrop , "_" , Curated.Data.2021$Treatment) ;


head(Curated.Data.2021$Series)
head(Flux.Data.2021$Series)

##### Select columns with attributes that are needed for the statistical analysis

names(Curated.Data.2021)

# [1] "Sample.Name"   "Position"      "Vial"          "CH4"           "CO2"           "N2O"          
# [7] "File"          "Sampling.Day"  "Sampling.Date" "GC.Date"       "Treatment"     "BLOCK"        
# [13] "CoverCrop"     "Sampling.Time" "Plot"          "Location"      "Field.Notes"   "Note"         
# [19] "CO2.ppm"       "N2O.ppm"       "CO2.mg.m3"     "N2O.mg.m3"     "Series"       


Data.Variables.2021 <- Curated.Data.2021[, c("Series" , "Sampling.Date" , "BLOCK" , "CoverCrop" ,
                                             
                                             "Treatment", "Plot" , "Location" ,"Field.Notes" , "Note" )] ;

head(Data.Variables.2021)                                             
unique(Data.Variables.2021)                                             

Data.Variables.2021.Unique <- unique(Data.Variables.2021) ; 

head(Data.Variables.2021.Unique)    


D2021 <- merge(x = Flux.Data.2021 , y = Data.Variables.2021.Unique , by = "Series" , all = T )

str(D2021)



anyNA(D2021$Series)

anyNA(D2021$Flux.CO2.mg.min.m2)
which(is.na(D2021$Flux.CO2.mg.min.m2))
which(is.na(D2021$Flux.N2O.mg.min.m2))




























read.csv(file = "Flux_Data_2022_2026_12_20_17_36_20.csv", header = T) ;

Flux.Data.2022 <- read.csv(file = "Flux_Data_2022_2026_12_20_17_36_20.csv", header = T) ;

str(Flux.Data.2022)










