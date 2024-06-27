#Information----

#Title: "Script2-R0 Risk map"
#Author: Giulia Savioli & Lilian Goepp 
#Date: June 2024

##Goals----
# To create a risk map of Switzerland for West Nile Virus, based on R0.

##Data Sources----
#equations for R0 and temperature dependent variable from Di Pol et al. 2022

#Install packages----
#install.packages("terra")
#install.packages("sf")
#install.packages("tmap")

#1.Import climate data----
Temp = rast("C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/data/processed/climate_R0.tif")

#2.Define Temperature dependent variables----
#equations used:

#Quadratic: f(T) = -q(T-Tmin)(T-Tmax) - used for at and EIPt
#Linear: f(T) = -qT + c - used for 1/mt
#Brière: f(T) = qT(T-Tmin)*sqrt(Tmax-T) - used for bt, ct.

#in all cases T is the temperature data from climate_R0

at = -6.74*1^-5*(Temp-8.72)*(Temp-250.6)
bct = 1.03*10^-3 * Temp*(Temp-14.02)*sqrt(34.76-Temp)
mt = 1/(-5.24*Temp + 178.32)
EIPt = -0.14*(Temp-5.43)*(Temp-34.36)


#3.Import mosquito and bird data----
M = 400
B = rast("C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/data/processed/bird_R0.tif")


#4.Define bird dependant variables----
p = 0.81 #
rb = 0.19

#5.Calculate R0----

R0 = ((at^2*p*bct*exp(-mt*EIPt)*M)/(rb*B*mt))^0.5

#6.Risk Map----
levelplot(R0)
