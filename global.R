# PACOTES USADOS
library(dplyr)
library(ggplot2)
library(tidyr)
library(vitaltable)
library(stringi)
library(stringr)
library(lubridate)
library(janitor)
library(data.table)
source('conectar/conectar.R')

# Conectando ao banco
con <- conectar('aws2')
rm(conectar)

