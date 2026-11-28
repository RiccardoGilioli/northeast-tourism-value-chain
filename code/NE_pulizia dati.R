library(here)
library(dplyr)
library(ggplot2)
library(writexl)
library(tidyr)
library(readr)
library(readxl)
library(data.table)


#addetti unità locali nella filiera per comune

filiereNE <- fread(here("data/csv2 addetti comuni SLL NE.csv"))

length(unique(filiereNE$`Attività economica (ATECO 2007)`)) #21
library(dplyr)

filiereNE%>%
  distinct(`Attività economica (ATECO 2007)`, ECON_ACTIVITY_NACE_2007)

length(unique(filiereNE$Territorio)) #1055



# from chr to num
typeof(filiereNE$Osservazione)
filiereNE$Osservazione <- as.numeric(filiereNE$Osservazione)
filiereNE %>% filter(is.na(filiereNE$Osservazione)) # no NA

#selezionare solo colonne di interesse
filiereNE2 <- filiereNE%>% 
  select(Territorio, ECON_ACTIVITY_NACE_2007,
         `Attività economica (ATECO 2007)`, Osservazione)
length(unique(filiereNE2$`Attività economica (ATECO 2007)`))
length(unique(filiereNE2$ECON_ACTIVITY_NACE_2007))
unique(filiereNE2$ECON_ACTIVITY_NACE_2007)

#Dati su comuni e SLL
  SLL <- read_csv2("data/Composizione SLL2021.csv")
  
#eliminare SLL Ivrea (il comune trentino di Samone ha un omonimo in Piemonte, nel SLL di IVREA)
#eliminare comune di Livo in Lombardia perchè ha un omonimo in Trentino
  SLL <- SLL %>% 
  filter(`Sistema Locale del Lavoro 2021`!="IVREA") %>% 
  filter(!(`Regione SLL 2021`=="Lombardia" & Comune=="Livo"))

# aa <- SLL %>% 
#   filter(`Regione SLL 2021`=="Veneto") %>% 
#   select(`Sistema Locale del Lavoro 2021`, Comune)
# unique(aa$`Sistema Locale del Lavoro 2021`)


#62 SLL nordest
aa <- SLL %>% 
  filter(`Regione SLL 2021`%in% c("Veneto", "Friuli-Venezia Giulia",
                                  "Trentino-Alto Adige/Südtirol"))
length(unique(aa$`Sistema Locale del Lavoro 2021`)) #62 SLL nordest

# ci sono due SLL interregionali: 
# Verona (che si estende su comuni lomabardi: Monzambano e Ponti sul Mincio),
# Storo (in TN, che si estende su comuni lombardi: Anfo e Bagolino)

#aggiungi colonna SLL
#aggiustamento caratteri
filiereNE2$Territorio <- gsub('"', "'", filiereNE2$Territorio)
filiereNE2$Territorio <- gsub("^'", "", filiereNE2$Territorio)
filiereNE2$Territorio <- gsub("'$", "", filiereNE2$Territorio)
filiereNE2$Territorio <- gsub("''+", "'", filiereNE2$Territorio)


setdiff(filiereNE2$Territorio, SLL$Comune)
# [1] "Moso in Passiria/Moos In Passeier" "Castegnero"                       
# [3] "Nanto"  

#Nato e Castegnero si sono uniti a formare Castegnero Nanto
filiereNE2$Territorio[filiereNE2$Territorio %in% c("Castegnero", "Nanto" )] <- 
  "Castegnero Nanto"

filiereNE2 <- filiereNE2 %>% 
  group_by(Territorio,
           `Attività economica (ATECO 2007)`,
           ECON_ACTIVITY_NACE_2007) %>% 
  summarise(Osservazione=sum(Osservazione))  #group per sommare castegnaro a nato


#ortografia Moso e Montagna
filiereNE2$Territorio[filiereNE2$Territorio=="Moso in Passiria/Moos In Passeier"] <-
  "Moso in Passiria/Moos in Passeier"
filiereNE2$Territorio[filiereNE2$Territorio=="Montagna sulla Strada del Vino/Montan an der Weinstraße"] <-
  "Montagna sulla strada del vino/Montan an der Weinstraße"

#comuni duplicati in SLL

SLL %>%
  count(Comune, sort = TRUE) %>%
  filter(n > 1)
# Comune          n
# <chr>       <int>
# 1 Castro          2
# 2 Livo            2
# 3 Peglio          2
# 4 San Teodoro     2
#eliminare Livo in Lombarbia, omonimo in Trentino, vedi sopra

#colonna SLL
library(dplyr)

merged_data <- filiereNE2 %>%
  left_join(
    SLL %>%
      select(Comune, `Sistema Locale del Lavoro 2021`, `Regione SLL 2021`),
    by = c("Territorio" = "Comune")
  )

sum(is.na(merged_data$Osservazione)) #no NA
setdiff(merged_data$Territorio, filiereNE2$Territorio)



#addetti  per ATECO in SLL
g_A_SLL_merged_data <- merged_data %>% 
  group_by(`Sistema Locale del Lavoro 2021`,
           `Attività economica (ATECO 2007)`, 
           `Regione SLL 2021`) %>% 
  summarise(addetti= sum(Osservazione))


#pivot: Righe SLL; colonne ATECO
pivot_data <- g_A_SLL_merged_data %>%
  pivot_wider(
    names_from = `Attività economica (ATECO 2007)`,
    values_from = addetti,
    values_fill = 0 
  )
filiere_pivot_data <- pivot_data %>% 
  mutate(totale_filiera= 
           rowSums(
             across(`Altri trasporti terrestri di passeggeri`:`Ristoranti e attività di ristorazione mobile`
             )
           )
  )

colnames(filiere_pivot_data)


# Aggrega nei 7 settori (Accommodation, Transport_to_destination, Catering_food_beverage,
# Ground_transport, Ground_services,  Cultural_social_events,  Environmental_cultural_heritage)

filiere_aggregate <- filiere_pivot_data %>%
  mutate(
    Accommodation = 
      `Alberghi e strutture simili` +
      `Alloggi per vacanze e altre strutture per brevi soggiorni` +
      `Aree di campeggio e aree attrezzate per camper e roulotte` +
      `Altri alloggi`,
    
    Transport_to_destination =
      `Trasporto ferroviario di passeggeri (interurbano)` +
      `Altri trasporti terrestri di passeggeri` +
      `Trasporto marittimo e costiero di passeggeri` +
      `'Trasporto di passeggeri per vie d\"'acqua interne'`+
      `Trasporto aereo di passeggeri` +
      `Attività di supporto ai trasporti`,
    
    Catering_food_beverage =
      `Ristoranti e attività di ristorazione mobile` +
      `Fornitura di pasti preparati (catering) e altri servizi di ristorazione` +
      `Bar e altri esercizi simili senza cucina`,
    
    Ground_transport =
      `Noleggio di autoveicoli` +
      `Commercio al dettaglio di carburante per autotrazione in esercizi specializzati`,
    
    Ground_services =
      `Attività delle agenzie di viaggio e dei tour operator` +
      `Altri servizi di prenotazione e attività connesse`,
    
    Cultural_social_events =
      `Organizzazione di convegni e fiere` +
      `Attività ricreative e di divertimento`,
    
    Environmental_cultural_heritage =
      `Attività di biblioteche, archivi, musei ed altre attività culturali`
  )


#seleziona colonne di interesse
filiere_aggregate7 <- filiere_aggregate %>%
  select(`Sistema Locale del Lavoro 2021`,
         `Regione SLL 2021`,
         Accommodation,
         Transport_to_destination,
         Catering_food_beverage,
         Ground_transport,
         Ground_services,
         Cultural_social_events,
         Environmental_cultural_heritage,
         TOTALE)

#numero di addetti nella filiera
filiere_aggregate7 <- filiere_aggregate7 %>% 
  mutate(turismo_tot = 
           Accommodation +
           Transport_to_destination +
           Catering_food_beverage +
           Ground_transport +
           Ground_services +
           Cultural_social_events +
           Environmental_cultural_heritage
  )


DEF <- filiere_aggregate7 %>% 
  rename(TOT=TOTALE)
setdiff(DEF$TOT, data$TOT)



#eliminare SLL FERAARA perchè costituito da due comuni in provincia di Rovigo, 
# dunque il dato non corrisponde all'intero SLL
DEF <- DEF %>% 
  filter(`Sistema Locale del Lavoro 2021`!="FERRARA")
#per la stessa ragione eliminare SLL in Lombardia
DEF <- DEF %>% 
  filter(!`Regione SLL 2021`== "Lombardia")



#aggiungere colonne con percentuali 

#sul totale degli addetti

# peso settori della filiera
DEF <- DEF %>% 
  mutate(perc_tur = 100*turismo_tot/TOT) |> # peso filiera del turismo
  mutate(TOT_acc = 100*Accommodation/TOT)|> #peso accomodation
  mutate(TOT_tr_dest = 100*Transport_to_destination/TOT) |> # peso transport to destination
  mutate(TOT_food_bev = 100*Catering_food_beverage/TOT) |> #peso food and beverage
  mutate(TOT_gr_tr = 100*Ground_transport/TOT) |>  #peso ground transport
  mutate(TOT_gr_ser = 100*Ground_services/TOT) |>  
  mutate(TOT_cult_social = 100*Cultural_social_events/TOT) |>
  mutate(TOT_env_cult= 100*Environmental_cultural_heritage/TOT) |>
  mutate(TOT_acc_e_food = 100*(Accommodation + Catering_food_beverage)/TOT) |> #peso accomodation e catering
  mutate(TOT_transport = 100 * (Transport_to_destination + Ground_transport) /TOT) # Trasporti generici: "ground transport" e "transport to and from destination")


# intra-filiera: pero settori della filiera sulla filiera

DEF <- DEF %>% 
  mutate(
    TUR_acc = 100 * Accommodation / turismo_tot,  # peso accommodation
    TUR_tr_dest = 100 * Transport_to_destination / turismo_tot,
    TUR_food_bev = 100 * Catering_food_beverage / turismo_tot,
    TUR_gr_tr = 100 * Ground_transport / turismo_tot,
    TUR_gr_ser= 100 * Ground_services / turismo_tot,
    TUR__cult_social = 100 * Cultural_social_events / turismo_tot,
    TUR_env_cult = 100 * Environmental_cultural_heritage / turismo_tot,
    TUR_acc_e_food = 100 * (Accommodation + Catering_food_beverage) / turismo_tot,
    TUR_transport = 100 * (Transport_to_destination + Ground_transport) / turismo_tot # Trasporti generici: "ground transport" e "transport to and from destination"
  )



# peso ground transport sull'economia locale e sulla filiera, irrisorio
# può essere unito a trasport to destination

round(c(summary(DEF$TOT_gr_tr),
        SD = sd(DEF$TOT_gr_tr, na.rm = TRUE)), 3)
# Min. 1st Qu.  Median    Mean 3rd Qu.    Max.      SD 
# 0.035   0.144   0.207   0.250   0.278   1.707   0.225 


round(c(summary(DEF$TUR_gr_tr),
        SD = sd(DEF$TUR_gr_tr, na.rm = TRUE)), 3)
# Min. 1st Qu.  Median    Mean 3rd Qu.    Max.      SD 
# 0.059   0.803   1.434   1.739   2.465   7.102   1.311 




# aggiungere informazione su grado urbanizzaione dei SLL 
# divisione ISTAT in principali centri urbani, città medie e alti SLL

library(data.table)
gr_urb <- fread(here("data/Grad urbanizzazione SLL/clas_sll2011_2018 livello di urbanizzazione.csv"))

setdiff(DEF$`Sistema Locale del Lavoro 2021`,  gr_urb$DEN_SLL_2011_2018)
#differenze perchè censimento 2020 non 2021, ma la situazione non cambia troppo
library(dplyr)

DEF <- DEF %>% 
  left_join(
    gr_urb %>% select(DEN_SLL_2011_2018, CLASS_URBANIZ),
    by = c("Sistema Locale del Lavoro 2021" = "DEN_SLL_2011_2018")
  )

# settore dominate filiera (non calcolare perchè fuorviante)
# DEF <- DEF %>%
#   rowwise() %>%
#   mutate(
#     settore_dominante_filiera = c(
#       "Alloggio",
#       "Trasporto verso la destinazione",
#       "Ristorazione",
#       "Mobilità locale",
#       "Intermediazione e servizi di prenotazione turistica",
#       "Eventi, attività sportive e ricreative",
#       "Patrimonio culturale e ambientale"
#     )[
#       which.max(c(
#         TUR_acc,
#         TUR_tr_dest,
#         TUR_food_bev,
#         TUR_gr_tr,
#         TUR_gr_ser,
#         TUR__cult_social,
#         TUR_env_cult
#       ))
#     ]
#   ) %>%
#   ungroup()
# 
# unique(DEF$settore_dominante_filiera)


# includi turismo in senso stretto, valore assoluto
DEF <- DEF %>% 
  mutate(acc_e_food = Catering_food_beverage +Accommodation) %>% 
  relocate(acc_e_food, .after = Environmental_cultural_heritage)


# Salva dataset pulito
# write_xlsx(DEF, "data/output/NEdati_puliti_7_settori.xlsx")
# write_csv(DEF, "data/output/NEdati_puliti_7_settori.csv")


DEF %>% 
  filter(`Regione SLL 2021`=="Veneto") %>% 
  nrow() #30

DEF %>% 
  filter(`Regione SLL 2021`=="Trentino-Alto Adige/Südtirol") %>% 
  nrow() #22

DEF %>% 
  filter(`Regione SLL 2021`=="Friuli-Venezia Giulia") %>% 
  nrow() #10


