# PROJECT MEMBANDINGKAN RANDOM METHOD SWAR, AMEMIYA, WALHUS, NERLOVE

library(readxl)
library(plm)
library(dplyr)
library(lmtest)
library(stargazer)
options(scipen = 999)

data <- read_excel('Data Panel Padi.xlsx')
pdata <- pdata.frame(data, index = c("Provinsi", "Tahun"))

# transformasi data menjadi Ln
pdata$LnProd <- log(pdata$Produksi)
pdata$LnLuasPanen <- log(pdata$Luas.Panen)
pdata$LnCurahHujan <- log(pdata$Curah.hujan)
pdata$LnKelembaban <- log(pdata$Kelembapan)

# DATA YANG AKAN DIGUNAKAN PADA ANALISIS SELANJUTNYA ADALAH PDATA
# PEMILIHAN MODEL TERBAIK

# CEM (Common Effect Model)
PLS <- plm(pdata$LnProd ~ pdata$LnLuasPanen + pdata$LnCurahHujan + pdata$LnKelembaban,
           data = pdata, model = 'pooling')
summary(PLS)

# FEM (Fixed Effect Model)
FEM <- plm(pdata$LnProd ~ pdata$LnLuasPanen + pdata$LnCurahHujan + pdata$LnKelembaban,
           data = pdata, model = 'within')
summary(FEM)

# REM (Random Effect Model)
REM <- plm(pdata$LnProd ~ pdata$LnLuasPanen + pdata$LnCurahHujan + pdata$LnKelembaban,
           data = pdata, model = 'random')
summary(REM)

# Chow Test --> CEM vs FEM
pooltest(PLS, FEM) # p-value = 0.00000007368 maka terima FEM

# Hausman Test --> FEM vs REM
phtest(FEM, REM) # p-value = 0.000004098 maka terima FEM

# LM Test --> REM vs CEM
plmtest(REM, type = 'bp') # p-value = 0.009894 maka terima REM

# Model Terpilih adalah FEM

Model1 <- plm(pdata$LnProd ~ pdata$LnLuasPanen + pdata$LnCurahHujan + pdata$LnKelembaban,
             data = pdata, model = 'within', effect = 'individual')
Model2 <- plm(pdata$LnProd ~ pdata$LnLuasPanen + pdata$LnCurahHujan + pdata$LnKelembaban,
              data = pdata, model = 'within', effect = 'time')
Model3 <- plm(pdata$LnProd ~ pdata$LnLuasPanen + pdata$LnCurahHujan + pdata$LnKelembaban,
              data = pdata, model = 'within', effect = 'twoways')

summary(Model1)
summary(Model2)
summary(Model3)

stargazer(Model1, Model2, Model3, type = 'text', out = 'FEM.doc')
