library(readr)
library(here)
library(dplyr)
library(ggplot2)
library(writexl)
library(tidyr)
library(viridis)
library(stringr)
library(classInt)


# open data
data <- read_csv(here("data/output/NEdati_puliti_7_settori.csv"))


# settori della filiera: 7
colnames(data[3:9])
# [1] "Accommodation"                   "Transport_to_destination"       
# [3] "Catering_food_beverage"          "Ground_transport"               
# [5] "Ground_services"                 "Cultural_social_events"         
# [7] "Environmental_cultural_heritage"


#EDA

#numero addetti nella filiera
round(c(summary(data$turismo_tot),
        SD = sd(data$turismo_tot, na.rm = TRUE)), 3)
# Min.   1st Qu.    Median      Mean   3rd Qu.      Max.        SD 
# 481.540  1912.043  3536.465  5898.897  5963.312 48523.660  8056.331 



#numero addetti alloggio e ristorazione
round(c(summary(data$acc_e_food),
        SD = sd(data$acc_e_food, na.rm = TRUE)), 3)
# Min.   1st Qu.    Median      Mean   3rd Qu.      Max.        SD 
# 431.410  1591.593  2819.630  4414.014  5317.018 30598.030  5116.634 

data %>% 
  ggplot(aes(x = acc_e_food)) +
  geom_histogram(bins = 60, fill = "blue")



#incidenza del turismo come filiera
round(c(summary(data$perc_tur),
        SD = sd(data$perc_tur, na.rm = TRUE)), 3)
# Min. 1st Qu.  Median    Mean 3rd Qu.    Max.      SD 
# 5.801   9.369  14.715  20.051  27.006  59.730  14.271 

data %>% 
  ggplot(aes(x = perc_tur)) +
  geom_histogram(bins = 200, color = "blue")


#top 5 e bottom 5 per incidenza del turismo come filiera

# 5 SLL con la più alta incidenza della filiera turistica
top5 <- data %>%
  select(`Sistema Locale del Lavoro 2021`, `Regione SLL 2021`, perc_tur) %>%
  arrange(desc(perc_tur)) %>%
  slice(1:5) %>%
  mutate(rank = row_number())
# 1 BADIA/ABTEI                      Trentino-Alto Adige/Südtirol     59.7     1
# 2 CASTELROTTO/KASTELRUTH           Trentino-Alto Adige/Südtirol     56.6     2
# 3 MALCESINE                        Veneto                           55.7     3
# 4 SAN GIOVANNI DI FASSA-SÈN JAN    Trentino-Alto Adige/Südtirol     55.6     4
# 5 SAN CANDIDO/INNICHEN             Trentino-Alto Adige/Südtirol     45.2     5


# 5 SLL con la più bassa incidenza della filiera turistica
bottom5 <- data %>%
  select(`Sistema Locale del Lavoro 2021`, `Regione SLL 2021`, perc_tur) %>%
  arrange(perc_tur) %>%
  slice(1:5) %>%
  mutate(rank = row_number())
# 1 ARZIGNANO                        Veneto                 5.80     1
# 2 ODERZO                           Veneto                 5.97     2
# 3 CITTADELLA                       Veneto                 5.99     3
# 4 CASTELFRANCO VENETO              Veneto                 6.33     4
# 5 LEGNAGO                          Veneto                 7.08     5
# 
# 

#incidenza di alloggi e ristorazione
round(c(summary(data$TOT_acc_e_food),
        SD = sd(data$TOT_acc_e_food, na.rm = TRUE)), 3)
# Min. 1st Qu.  Median    Mean 3rd Qu.    Max.      SD 
# 4.518   6.832  10.616  16.978  24.390  53.930  13.168 

# differenza tra la mediana dell'incidenza alloggi e ristorazione e 
# mediana dell'incidenza della filiera' = 14.715 -10.616=4.099

#incidenza di ristorazione
round(c(summary(data$TOT_food_bev),
        SD = sd(data$TOT_food_bev, na.rm = TRUE)), 3)
# Min. 1st Qu.  Median    Mean 3rd Qu.    Max.      SD 
# 4.366   6.076   7.096   8.544   9.965  20.935   3.758 

round(c(summary(data$TUR_env_cult),
        SD = sd(data$TUR_env_cult, na.rm = TRUE)), 3)

round(c(summary(data$TOT_cult_social),
        SD = sd(data$TOT_cult_social, na.rm = TRUE)), 3)



#intra-filiera

#incidenza alloggi e ristorazione sulla filiera
round(c(summary(data$TUR_acc_e_food),
        SD = sd(data$TUR_acc_e_food, na.rm = TRUE)), 3)
# Min. 1st Qu.  Median    Mean 3rd Qu.    Max.      SD 
# 52.615  75.373  85.542  81.921  88.916  96.759  10.512 

#incidenza alloggi su filiera
round(c(summary(data$TUR_acc),
        SD = sd(data$TUR_acc, na.rm = TRUE)), 3)
# Min. 1st Qu.  Median    Mean 3rd Qu.    Max.      SD 
# 2.528   6.487  19.631  28.216  47.424  70.521  23.733 

# incidenza ristorazione sulla filiera
round(c(summary(data$TUR_food_bev),
        SD = sd(data$TUR_food_bev, na.rm = TRUE)), 3)
# Min. 1st Qu.  Median    Mean 3rd Qu.    Max.      SD 
# 16.702  37.396  57.111  53.706  70.836  85.277  19.900 




summary_TUR <-data %>%
  select(TUR_acc_e_food, 
         TUR_acc, 
         TUR_tr_dest,
         TUR_food_bev,
         TUR_gr_tr, 
         TUR_gr_ser, 
         TUR__cult_social, 
         TUR_env_cult) %>% 
  summarise(
    across(
      everything(),
      list(
        mean   = ~mean(.x, na.rm = TRUE),
        median = ~median(.x, na.rm = TRUE),
        sd     = ~sd(.x, na.rm = TRUE),
        min    = ~min(.x, na.rm = TRUE),
        max    = ~max(.x, na.rm = TRUE)
      )
    )
  ) %>%
  tidyr::pivot_longer(
    cols = everything(),
    names_to = c("variabile", ".value"),
    names_sep = "_(?=[^_]+$)"
  ) %>%
  arrange(desc(median))

summary_TUR
# variabile          mean  median     sd     min   max
# <chr>             <dbl>   <dbl>  <dbl>   <dbl> <dbl>
# 1 TUR_acc_e_food   81.9   85.5    10.5   52.6    96.8 
# 2 TUR_food_bev     53.7   57.1    19.9   16.7    85.3 
# 3 TUR_acc          28.2   19.6    23.7    2.53   70.5 
# 4 TUR_tr_dest      13.2   10.9     9.78   1.45   42.8 
# 5 TUR_gr_tr         1.79   1.43    1.34   0.0676  7.10
# 6 TUR_gr_ser        1.34   1.27    0.771  0       3.80
# 7 TUR__cult_social  1.49   1.15    1.43   0       7.07
# 8 TUR_env_cult      0.204  0.0868  0.382  0       2.20




# facet incidenza settori sulla filiera


data %>%
  select(TUR_acc_e_food,
         TUR_acc,
         TUR_tr_dest,
         TUR_food_bev,
         TUR_gr_tr, 
         TUR_gr_ser, 
         TUR__cult_social, 
         TUR_env_cult) %>%
  pivot_longer(
    cols = everything(),
    names_to = "variabile",
    values_to = "valore"
  ) %>%
  mutate(variabile = str_replace(variabile, "^TUR_", "")) %>%
  ggplot(aes(x = valore)) +
  geom_density(fill= "blue") +
  facet_wrap(~ variabile, scales = "free", ncol = 2) +
  labs(
    title = "Distribuzione delle componenti della filiera turistica",
    subtitle = "Quote percentuali dei diversi settori sul totale degli addetti della filiera",
    x = "Quota (%)",
    y = "Numero di SLL"
  ) +
  theme_minimal()


# heatmap per mostrare la diversificazione/concentrazione della filiera


heat_df <- data %>%
  select(
    `Sistema Locale del Lavoro 2021`,
    perc_tur,
    TUR_food_bev,
    TUR_acc,
    TUR_tr_dest,
    TUR_gr_tr,
    TUR_gr_ser,
    TUR__cult_social,
    TUR_env_cult
  ) %>%
  arrange(desc(perc_tur)) %>%
  mutate(id_sll = row_number())

heat_long <- heat_df %>%
  pivot_longer(
    cols = c(
      TUR_food_bev,
      TUR_acc,
      TUR_tr_dest,
      TUR_gr_tr,
      TUR_gr_ser,
      TUR__cult_social,
      TUR_env_cult
    ),
    names_to = "settore",
    values_to = "quota"
  ) %>%
  mutate(
    settore = factor(
      settore,
      levels = c(
        "TUR_food_bev",
        "TUR_acc",
        "TUR_tr_dest",
        "TUR_gr_tr",
        "TUR_gr_ser",
        "TUR__cult_social",
        "TUR_env_cult"
      ),
      labels = c(
        "Ristorazione",
        "Alloggio",
        "Trasporto verso la\ndestinazione",
        "Mobilità locale",
        "Intermediazione e\nservizi di\nprenotazione turistica",
        "Eventi,\nattività sportive e\nricreative",
        "Patrimonio\nculturale e\nambientale"
      )
    )
  )

library(stringr)

heatmap <- ggplot(
  heat_long,
  aes(
    x = settore,
    y = reorder(id_sll, -id_sll),
    fill = quota
  )
) +
  geom_tile(color = "white", linewidth = 0.2) +
  scale_fill_viridis_c(
    option = "magma",
    direction = -1,
    name = "% settore nella filiera"
  ) +
  labs(
    title = NULL, #"Composizione settoriale della filiera del turismo" 
    subtitle = NULL,
    x = NULL,
    y = "SLL ordinati per incidenza\ndella filiera turistica sul totale degli addetti"
  ) +
  theme_minimal(base_size = 18) +
  theme(
    axis.title.y = element_text(size = 14),
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    panel.grid = element_blank(),
    plot.title = element_text(),
    legend.position = "bottom"
  )

heatmap

ggsave(
  filename = here("plots", "v2heatmap composizione filiera.png"),
  plot = heatmap,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)


# Relazione tra settori di alloggio e di ristorazione e filiera

# ACR=n addetti in alloggi per un addetto in ristorazione
# AC_DIFF=percentuale di addetti della fileira non impiegati in alloggio e ristorazione
data2 <- data %>% 
  mutate(ACR=Accommodation/Catering_food_beverage, 
         DIFF= (perc_tur-TOT_acc_e_food),
         AC_DIFF=(100-TUR_acc_e_food))
# write_xlsx(data2, "data/output/NEdati_puliti_7_settori.xlsx")
# write_csv(data2, "data/output/NEdati_puliti_7_settori.csv")



round(c(summary(data2$ACR),
        SD = sd(data2$ACR, na.rm = TRUE)), 3)
data2 %>% 
  ggplot(aes(x = ACR)) +
  geom_histogram(bins = 60, fill = "blue")

round(c(summary(data2$DIFF),
        SD = sd(data2$DIFF, na.rm = TRUE)), 3)
# Min. 1st Qu.  Median    Mean 3rd Qu.    Max.      SD 
# 0.572   1.510   2.550   3.073   3.963   8.430   2.034 
#mediana dellla differenza 2.550 %
data2 %>% 
  ggplot(aes(x = DIFF)) +
  geom_histogram(bins = 60, fill = "blue") +
  geom_density()

round(c(summary(data2$AC_DIFF),
        SD = sd(data2$AC_DIFF, na.rm = TRUE)), 3)
# Min. 1st Qu.  Median    Mean 
# 3.241  11.084  14.458  18.079 
# 3rd Qu.    Max.      SD 
# 24.627  47.385  10.512 
data2 %>% 
  ggplot(aes(x = AC_DIFF)) +
  # geom_histogram(bins = 60, fill = "blue") +
  geom_density()

#relazione tra dimensione filiera (assoluto) e 
# complementarietà rispetto allogio e ristorazione.
#Spearman pechè distribuzione di turismo_tot roght_skewed



cor_spearman <- cor.test((data2$AC_DIFF),
                         data2$turismo_tot, method = "spearman")
print(cor_spearman)

# Spearman's rank correlation rho
# 
# data:  (data2$AC_DIFF) and data2$turismo_tot
# S = 19646, p-value = 3.614e-05
# alternative hypothesis: true rho is not equal to 0
# sample estimates:
#       rho 
# 0.5052756 
names(data2)


data2$CLASS_URBANIZ <- as.factor(data2$CLASS_URBANIZ)
data2$`Regione SLL 2021` <- as.factor(data2$`Regione SLL 2021`)


model <- lm(AC_DIFF ~ log(turismo_tot) + log(TOT) + `Regione SLL 2021`, data = data2)
summary(model)
#in realtà è un effetto dimension, turismo_tot non più significativo


data2 %>% 
  ggplot(aes(x=log(turismo_tot), y=TUR_acc_e_food))+
  geom_point()+
  geom_smooth(method = "lm")



ACR1 <- data2 %>% 
  filter(ACR>1)
ACR0 <- data2 %>% 
  filter(ACR<1)




#Per regione: totale addetti nella regione e mediana dei valori dei SLL
regioni <- data %>% 
  group_by(`Regione SLL 2021`) %>% 
  summarise(R_perc_tur=100*sum(turismo_tot)/sum(TOT),
            R_TOT_acc_e_food=100*sum(acc_e_food)/sum(TOT),
            RM_perc_tur=median(perc_tur),
            RM_TOT_acc_e_food=median(TOT_acc_e_food))

# `Regione SLL 2021`           R_perc_tur R_TOT_acc_e_food RM_perc_tur RM_TOT_acc_e_food
# <chr>                             <dbl>            <dbl>       <dbl>             <dbl>
#   1 Friuli-Venezia Giulia              13.1             9.51       13.9               9.36
# 2 Trentino-Alto Adige/Südtirol       21.9            18.4        24.6              22.7 
# 3 Veneto                             12.1             8.65        9.52              7.06
# 

plot_regioni <- regioni %>% 
   mutate(
    `Regione SLL 2021` = forcats::fct_reorder(`Regione SLL 2021`, R_perc_tur),
    livello_colore = factor(
      rank(R_perc_tur, ties.method = "first"),
      levels = c(1, 2, 3)
    )
  ) %>%
  ggplot(aes(x = `Regione SLL 2021`, y = R_perc_tur,
             fill = livello_colore)) +
  geom_col(width = 0.8) +
  geom_text(
    aes(label = paste0(round(R_perc_tur, 1), "%")),
    vjust = 2,
    size = 8,
    colour = "white"
  ) +
  scale_fill_manual(
    values = c(
      "1" = "#529DCC",
      "2" = "#1D6CB1",
      "3" = "#08306B")
    ) +
  scale_x_discrete(labels = \(x) str_wrap(x, width = 12)) +
  scale_y_continuous(
    labels = \(x) paste0(x, "%"),
    expand = expansion(mult = c(0, 0.08))
  ) +
  labs(
    x = NULL,
    y = "% sul totale degli addetti",
    title = NULL,
    subtitle = NULL
  ) +
  theme_minimal(base_size = 16) +
  theme(
    axis.text.x = element_text(
      hjust = 0.5,
      size = 15.5,
      colour = "black",
      margin = margin(t = 10)
    ),
    axis.title.y = element_text(
      size = 16,
      margin = margin(r = 20)
    ),
    legend.position = "none",
    plot.margin = margin(t = 20, r = 5, b = 20, l = 5)
  )


ggsave(
  filename = here("plots", "bar regioni.png"),
  plot = plot_regioni,
  width = 6,
  height = 7,
  dpi = 300,
  bg = "white"
)

  

acc_food_plot_regioni <- regioni %>% 
  mutate(
    `Regione SLL 2021` = forcats::fct_reorder(`Regione SLL 2021`, R_TOT_acc_e_food),
    livello_colore = factor(
      rank(R_TOT_acc_e_food, ties.method = "first"),
      levels = c(1, 2, 3)
    )
  ) %>%
  ggplot(aes(
    x = `Regione SLL 2021`,
    y = R_TOT_acc_e_food,
    fill = livello_colore
  )) +
  geom_col(width = 0.8) +
  geom_text(
    aes(label = paste0(round(R_TOT_acc_e_food, 1), "%")),
    vjust = 2,
    size = 8,
    colour = "white"
  ) +
  scale_fill_manual(
    values = c(
      "1" = "#529DCC",
      "2" = "#1D6CB1",
      "3" = "#08306B"
    )
  ) +
  scale_x_discrete(labels = \(x) str_wrap(x, width = 12)) +
  scale_y_continuous(
    limits = c(0, 25),
    breaks = seq(0, 20, 5),
    labels = \(x) paste0(x, "%"),
    expand = expansion(mult = c(0, 0))
  ) +
  labs(
    x = NULL,
    y = "% sul totale degli addetti",
    title = NULL,
    subtitle = NULL
  ) +
  theme_minimal(base_size = 16) +
  theme(
    axis.text.x = element_text(
      hjust = 0.5,
      size = 15.5,
      colour = "black",
      margin = margin(t = 10)
    ),
    axis.title.y = element_text(
      size = 16,
      margin = margin(r = 20)
    ),
    legend.position = "none",
    plot.margin = margin(t = 20, r = 5, b = 20, l = 5)
  )


ggsave(
  filename = here("plots", "acc_food_bar regioni.png"),
  plot = acc_food_plot_regioni,
  width = 6,
  height = 7,
  dpi = 300,
  bg = "white"
)


# SLL "poli urbani"

data %>% 
  filter(CLASS_URBANIZ==1) %>% 
  select(`Sistema Locale del Lavoro 2021`, perc_tur, spec_tur)
data %>% 
  filter(CLASS_URBANIZ==2) %>% 
  select(`Sistema Locale del Lavoro 2021`, perc_tur, spec_tur)


#freq CLASS_URBANIZ in pec_tur
tabella_prop <- data %>% 
  count(spec_tur, CLASS_URBANIZ) %>% 
  group_by(spec_tur) %>% 
  mutate(prop = n / sum(n))

tabella_prop

# distribuzione 

