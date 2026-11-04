setwd("C:/Users/Pansi/Downloads/atividade_R_estatistica")
dados <- read.csv("country_emissions.csv")
paises <- subset(dados, iso3_country %in% c("BTN", "AFG"))
t.test(paises$emissions_quantity ~ paises$iso3_country, conf.level = 0.95)
