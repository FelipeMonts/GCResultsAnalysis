###############################################################################################################
#
#
# Using the R native GUI console to be able to work with the interactive option of the HMR pakcage
#
# NOTE: With RStudio, HMR in interactive mode (FollowHMR=FALSE) is not supported by the standard GUI,
# but by the X11() GUI. Interactive mode is also supported by the standard R GUI.
#
#
###############################################################################################################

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


Sigma02.2022.CO2 <- as.double(strsplit( x = readLines(con = "Sigma_2022_2026_12_03_13_07_30.txt" , n = -1) , 
                                    
                                    split = "," )[[1]][1]) ;

Sigma02.n.2022.CO2 <- as.integer(strsplit( x = readLines(con = "Sigma_2022_2026_12_03_13_07_30.txt" , n = -1) , 
                                       
                                       split = "," )[[1]][2]) ;

Sigma02.2022.N2O <- as.double(strsplit( x = readLines(con = "Sigma_2022_2026_12_03_13_07_30.txt" , n = -1) , 
                                        
                                        split = "," )[[1]][3]) ;

Sigma02.n.2022.N2O <- as.integer(strsplit( x = readLines(con = "Sigma_2022_2026_12_03_13_07_30.txt" , n = -1) , 
                                           
                                           split = "," )[[1]][4]) ;



