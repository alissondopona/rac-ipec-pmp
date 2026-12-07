####################################################################################################
#                                                                                                  #
#               Script para a Reunião de Análise Crítica do Ipec                                   #
#                                                                                                  #
####################################################################################################

# Load libraries
library(tidyverse)

# ~~~~~~~~~~~~~~~~~~~~~~~ Load data
dat_1 <- read.csv("Data/Processed/O_fauna_alvo_individual_cinco_1.csv", 
                  stringsAsFactors = TRUE,
                  h = TRUE,
                  dec = ",",
                  sep = ";")
dat_2 <- read.csv("Data/Processed/O_fauna_alvo_individual_cinco_2.csv", 
                  stringsAsFactors = TRUE,
                  h = TRUE,
                  dec = ",",
                  sep = ";")
dat_3 <- read.csv("Data/Processed/fauna_alvo_individual_2020.csv", 
                  stringsAsFactors = TRUE,
                  h = TRUE,
                  dec = ",",
                  sep = ";")

# ~~~~~~~~~~~~~~~~~~~~~~~ Check the data

glimpse(dat_1)
glimpse(dat_2)
glimpse(dat_3)

# ~~~~~~~~~~~~~~~~~~~~~~~ Join the databases
dat <- rbind(dat_1, dat_2, dat_3)
glimpse(dat)

# ~~~~~~~~~~~~~~~~~~~~~~~ Selecting the data

dat <- data.frame(dat[,c(2,6,8,16,20,21,22,36,37,38,39,42,46,69,70,71,72,74,76)])
glimpse(dat)

# ~~~~~~~~~~~~~~~~~~~~~~~ Renaming the variables

colnames(dat) <- c("fai","cidade","trecho","tipo.monitoramento", "data", "lat", "long", "condicao","cond.corporea","int.fisica","pres.oleo", "cod","cond.final", "ofai.sexo","ofai.estag.desenv","ofai.classe","ofai.ordem", "ofai.familia", "ofai.sp")

# ~~~~~~~~~~~~~~~~~~~~~~~ Re coding the variable
dat$data <- as.Date(dat$data, format = "%d/%m/%Y")

dat$mes <- lubridate::month(dat$data)
dat$ano <- lubridate::year(dat$data)

dat$tri <- ifelse(dat$mes<=3 & dat$mes>=1,1,
                   ifelse(dat$mes>=4 & dat$mes<=6,2,
                          ifelse(dat$mes>=7 & dat$mes<=9,3,4)))

dat$mes <- as.factor(dat$mes)
dat$ano <- as.factor(dat$ano)
dat$tri <- as.factor(dat$tri)
dat$cod <- as.factor(dat$cod)

# ~~~~~~~~~~~~~~~~~~~~~~~ Exploring the data

summary(dat$ofai.sp)

dat <- dat |> 
  add_count(ofai.sp) |> 
  filter(n >= 10) |> 
  select(-n) |> 
  droplevels()

dat <- dat |> 
  filter(ofai.sp != "") |> 
  droplevels()

summary(dat$cidade)

dat <- dat |> 
  filter(cidade != "") |> 
  droplevels()

levels(dat$cidade) <- c("Cananéia", 
                          "Iguape", 
                          "Ilha Comprida",
                          "Ilha Comprida", 
                          "Ilha Comprida")

# ~~~~~~~~~~~~~~~~~~~~~~~ Plot

ggplot(dat, aes(x = ano)) +
  geom_bar() +
  facet_grid(~ofai.classe) +
  labs(x = "Ano",
       y = "Frequência de encalhe") +
  theme_bw()

ggsave("Output/classe_ano.png",
       dpi = 300,
       height = 4,
       width = 9)
# --
ggplot(dat, aes(y = fct_rev(fct_infreq(ofai.sp)))) +
  geom_bar() +
  facet_grid(~ano) +
  labs(x = "Frequência de encalhe",
       y = "Espécie") +
  theme_bw() +
  theme(axis.text.y = element_text(face = "italic")) 

ggsave("Output/sp_ano.png",
       dpi = 300,
       height = 4,
       width = 10)

# --
dat$ofai.estag.desenv <- factor(dat$ofai.estag.desenv,
                                levels = c("Feto", 
                                  "Filhote", 
                                  "Juvenil",
                                  "Adulto", 
                                  "Indeterminado"))
ggplot(dat, aes(x = ofai.estag.desenv)) +
  geom_bar() +
  labs(x = "Estágio de desenvoldimento",
       y = "Frequência de encalhe") +
  theme_bw() 

ggsave("Output/cod_geral.png",
       dpi = 300,
       height = 3,
       width = 4)


ggplot(dat, aes(x = cod, colour = cod, fill = cod)) +
  geom_bar() +
  scale_color_viridis_d(option = "viridis")+
  scale_fill_viridis_d(option = "viridis")+
  facet_grid(~ano) +
  labs(x = "Condição corpórea",
       y = "Frequência de encalhe",
       color = "Cód",
       fill = "Cód") +
  theme_bw()

ggsave("Output/cod_ano.png",
       dpi = 300,
       height = 3,
       width = 11)

# ~~~~~~~~~~~~~~~~~~~~~~~ 5 espécies com maior ocorrência
  dat_sp <- dat |> 
    filter(ofai.sp %in% c(
           "Spheniscus magellanicus",
           "Chelonia mydas",
           "Pontoporia blaivillei",
           "Caretta caretta",
           "Sula leucogaster",
           "Puffinus puffinus")
           )

# Por ano
dat_sp |> 
  group_by(ano,
           ofai.sp) |> 
  summarise(count = n()) |> 
  ggplot(aes(x = ano, 
             y = count, 
             color = ofai.sp,
             group = ofai.sp)) + 
  geom_point() +
  geom_line()+
  scale_color_viridis_d(option = "viridis")+
  labs(x = "Ano", 
       y = "Frequência de ocorrência",
       color = "Espécies")+
  theme_bw() +
  theme(legend.text = element_text(face = "italic")) 


ggsave("Output/sp_por_ano.png",
       dpi = 300,
       height = 3,
       width = 5)


# Por Mês
dat_sp |> 
  group_by(mes,
           ofai.sp,
           ano) |> 
  summarise(count = n()) |> 
  ggplot(aes(x = mes, 
             y = count, 
             color = ofai.sp,
             group = ofai.sp)) + 
  geom_point() +
  geom_line()+
  scale_color_viridis_d(option = "viridis")+
  labs(title = "Encalhe mensal das cinco espécies com maior ocorrência",
       x = "Ano", 
       y = "Frequência de ocorrência",
       caption = "Fonte: SIMBA",
       color = "Espécies")+
  facet_grid(ano ~ . ,
             scales = "free") +
  theme_minimal()+
  theme(legend.text = element_text(face = "italic")) 

  
ggsave("Output/sp_por_mes.png",
       dpi = 300,
       height = 5,
       width = 6)
  
  
  
  # ~~~~~~~~~~~~~~~~~~~~~~~ Turtle

dat_tarta <- dat |> 
  filter(ofai.classe == "Reptilia")

dat_tarta |> 
  group_by(mes,
           ofai.sp,
           ano) |> 
  summarise(count = n()) |> 
  ggplot(aes(x = mes, 
             y = count, 
             color = ofai.sp,
             group = ofai.sp)) + 
  geom_point() +
  geom_line()+
  scale_color_viridis_d(option = "inferno")+
  labs(title = "Encalhe mensal de Tartarugas",
       x = "Ano", 
       y = "Frequência de ocorrência",
       caption = "Fonte: SIMBA",
       color = "Espécies")+
  facet_grid(ano ~ . ,
             scales = "free") +
  theme_minimal()+
  theme(legend.text = element_text(face = "italic")) 


ggsave("Output/sp_tarta.png",
       dpi = 300,
       height = 5,
       width = 6)
# ~~~~~~~~~~~~~~~~~~~~~~~ Procellariiformes

dat_proc <- dat |> 
  filter(ofai.ordem == "Procellariiformes")

dat_proc |> 
  group_by(mes,
           ofai.sp,
           ano) |> 
  summarise(count = n()) |> 
  ggplot(aes(x = mes, 
             y = count, 
             color = ofai.sp,
             group = ofai.sp)) + 
  geom_point() +
  geom_line()+
  scale_color_brewer(palette = "Accent")+
  labs(title = "Encalhe mensal de aves da ordem dos Procellariiformes",
       x = "Ano", 
       y = "Frequência de ocorrência",
       caption = "Fonte: SIMBA",
       color = "Espécies")+
  facet_grid(ano ~ . ,
             scales = "free") +
  theme_minimal()+
  theme(legend.text = element_text(face = "italic")) 



ggsave("Output/sp_aves.png",
       dpi = 300,
       height = 5,
       width = 6)
# ~~~~~~~~~~~~~~~~~~~~~~~ Mammalia

dat_mamma <- dat |> 
  filter(ofai.classe == "Mammalia")

dat_mamma |> 
  group_by(mes,
           ofai.sp,
           ano) |> 
  summarise(count = n()) |> 
  ggplot(aes(x = mes, 
             y = count, 
             color = ofai.sp,
             group = ofai.sp)) + 
  geom_point() +
  geom_line()+
  scale_color_brewer(palette = "Set3")+
  labs(title = "Encalhe mensal de mamíferos",
       x = "Ano", 
       y = "Frequência de ocorrência",
       caption = "Fonte: SIMBA",
       color = "Espécies")+
  facet_grid(ano ~ . ,
             scales = "free") +
  theme_minimal()+
  theme(legend.text = element_text(face = "italic")) 

  
ggsave("Output/sp_mamiferos.png",
       dpi = 300,
       height = 5,
       width = 6)
