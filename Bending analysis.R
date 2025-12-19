######################## stem bending analysis #############################

# Simple code for 3-point bending test analysis for a variable geometry sample.
# The code was created for a very specific use, 
# with the aim of speeding up a part of a process.


# Created by Alexandre Silva Lacerda
# https://orcid.org/0009-0000-2825-0288

# Code intended for bending analysis of stem samples.

#############################################################################

# install.packages("ggplot2")                                                     # Library installation required
# install.packages("signal")
# install.packages("plotly")
# install.packages("shiny")

library("signal")
library("ggplot2")
library("plotly") 
library("shiny")

getwd()                                                                         # Current reading directory
setwd("")                                            # Change to your preferred directory.

data <- read.csv("Bending.csv", header = TRUE, sep = ";", dec = ",")            # Reading the CSV file; 
# you can change the file name to your preference.
# It is also possible to change the column separator using the sep = "" command 
# and the decimal separator using the dec = "" command. 

data <- abs(data)                                                               # Absolute values.

################################################################################     

ggplot(data, aes(x = Displacement, y = Load)) +                                 # Original graphic
  geom_line(color = "navyblue") +
  theme_classic()

data$Displacement <- sgolayfilt(data$Displacement, p = 3, n = 7)                # Noise reduction filter
data$Load <- sgolayfilt(data$Load, p = 3, n = 7)                                # Noise reduction filter

################################################################################
plot(data$Displacement, data$Load, type = "l",                                  # Graph after filtering
     main = "Click on the cutting point, data smaller than the point will be removed",
     xlab = "Displacement", ylab = "Load")

pt <- locator(1)                                                                # capture the point

cut <- pt$x                                                                     # cut the column 

cat("Selected cut (Displacement):", cut, "\n")

data_filtered <- subset(data, Displacement >= cut)                              
data_filtered$Displacement <- data_filtered$Displacement - cut

plot(data_filtered$Displacement, data_filtered$Load, type = "l",                # Plot of the new data
     main = "Data after filtering values lower than the cutoff",
     xlab = "Displacement [mm]", ylab = "Load [N]")

ggplot(data_filtered, aes(x = Displacement, y = Load)) +                        # Original graphic
  geom_line(color = "navyblue", size = 1) +
  theme_bw() + labs(x = "Displacement [mm]", y = "Load [N]")

################################################################################
# Results

idx <- which.max(data_filtered$Load)

max_load <- data_filtered$Load[idx]                                             # Max load [N]
disp_max_load <- data_filtered$Displacement[idx]                                # Displacement at max load [mm]

final_load  <- data_filtered$Load[nrow(data_filtered)]                          # Final load [N]
final_disp <- data_filtered$Displacement[nrow(data_filtered)]                   # Final Displacement [mm]

##### Work calculation

f <- approxfun(data$Displacement, data$Load)
                                                                                
x_min <- min(data$Displacement)                                                 # Integration limits
x_max <- max(data$Displacement)

integral <- integrate(f, x_min, x_max)                                          # Numerical integration
integral$value                                                                  # Work in mJ (milijoule)



















