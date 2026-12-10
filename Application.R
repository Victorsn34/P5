library(tidyverse)
library(ggrepel)
library(broom)
library(ggcorrplot)
library(car)

load("Homedata.Rda")

data_horsens <- homedata %>% 
  filter(Bynavn == "Horsens",
         EjdType == "Villa",
         KommuneNavn == "Horsens") %>% 
  mutate(Garage = if_else(Areal_GarageCarport > 0, 1, 0),
         Areal_Kaelder = replace_na(Areal_Kaelder, 0),
         Kaelder = if_else(Areal_Kaelder > 0, 1, 0),
         Areal_Grund = case_when(
           row_id == 15417 ~ 618,
           row_id == 30332 ~ 936,
           row_id == 148570 ~ 1372,
           TRUE ~ Areal_Grund
         )) %>% 
  filter(row_id != 151188, #These are removed since they are either a commercial, a property with no house or for some reason a flat.
         row_id != 90450, 
         row_id != 98393) %>%  
  mutate(Ejd_AntalRum = replace_na(Ejd_AntalRum, 6),
         Ejd_Opfoerelsesaar = replace_na(Ejd_Opfoerelsesaar, 1974),
         AarSidenOpførsel = Salgsaar - Ejd_Opfoerelsesaar,
         NySalgsaar = Salgsaar - 2010,
         Ejd_Energimaerke = str_sub(Ejd_Energimaerke, 1, 1),
         Ejd_Energimaerke = case_when( #Added from Energistyrelsen
           row_id == 14880 ~ "G",
           row_id == 15417 ~ "G",
           row_id == 34296 ~ "E",
           row_id == 44228 ~ "D",
           row_id == 51407 ~ "E",
           row_id == 52165 ~ "E",
           row_id == 57495 ~ "A",
           row_id == 61572 ~ "D",
           row_id == 64393 ~ "G",
           row_id == 69719 ~ "C",
           row_id == 71674 ~ "A",
           row_id == 73720 ~ "G",
           row_id == 75345 ~ "F",
           row_id == 76182 ~ "A",
           row_id == 85814 ~ "D",
           row_id == 91250 ~ "G",
           row_id == 92057 ~ "A",
           row_id == 92087 ~ "A",
           row_id == 116839 ~ "B",
           row_id == 125830 ~ "A",
           row_id == 146684 ~ "G",
           row_id == 151095 ~ "D",
           row_id == 155518 ~ "E",
           row_id == 124199 ~ "F",
           row_id == 135598 ~ "F",
           TRUE ~ Ejd_Energimaerke
         )) %>%  #3 rooms had NA but we found on BBR Data that all 3 had 6 rooms.
  rename(AarSidenOmbygning = Alder) %>% 
  mutate(AarSidenOmbygning = replace_na(AarSidenOmbygning, 2020-1974)) %>% #The house with missing values from before was sold in 2020.
  select(-c("Pris_FoersteUdbud",
            "Dato_AktuelUdbudPris",
            "KVHX",
            "Adresse_Etage",
            "Areal_Bolig_Commercial",
            "Adresse_Fuld",
            "Ejd_AntalToiletter",
            "RegionNavn",
            "SagsStatus",
            "Postnr",
            "SagsType",
            "DWID_Projektsalg",
            "AntalStatusmoederSaelger",
            "Ejd_AntalSoveVaerelser",
            "NK_SagId",
            "DWID_Periode_Formid",
            "DWID_Periode_Annoncering",
            "DWID_Periode_Oprettet",
            "Beloeb_Udbetaling",
            "Beloeb_MDBrutto",
            "Beloeb_MDNetto",
            "Hoejhus",
            "StorGrund",
            "Pris_EjdVurdering",
            "AntalFremvisninger",
            "Adresse_PostNr",
            "Pris_AktuelUdbud",
            "Salgstid",
            "DWID_Periode_Salg",
            "Dato_Annoncering",
            "Sag_AnnonceretNettet",
            "corona",
            "Beloeb_EjerUdgift",
            "Ejd_Altan",
            "Salgsmaaned")) 

#colSums(is.na(data_horsens))

#Data subset
data_horsens_subdata <- data_horsens %>% 
  select(c(Areal_Bolig,
           Areal_GarageCarport,
           Areal_Grund,
           Areal_Kaelder,
           Ejd_AntalRum,
           AarSidenOpførsel,
           AarSidenOmbygning,
           Dist_skole,
           Dist_raadhus,
           Pris_Salg,
           Ejd_Energimaerke,
           NySalgsaar,
           row_id,
           Afstemningsomraade,
           GisY_Wgs84,
           GisX_Wgs84)
  )

#Data subset with log prices
data_horsens_subdata_logprices <- data_horsens_subdata %>% 
  mutate(Log_Prices = log(Pris_Salg)) %>% 
  select(-c(Pris_Salg, row_id, Afstemningsomraade, GisY_Wgs84, GisX_Wgs84)) 

#A boxplot of the log prices with different energimærker
plot_boxplot <- data_horsens_subdata_logprices %>% 
  ggplot(aes(x = Ejd_Energimaerke, y = Log_Prices)) +
  geom_boxplot(fill = "steelblue") +
  labs(x = "Energy rating of the property",
       y = "Log_Price") +
  theme_minimal() +
  theme(
    axis.title.x = element_text(size = 13),
    axis.title.y = element_text(size = 13)
  )

plot_boxplot2 <- data_horsens_subdata %>% 
  ggplot(aes(x = Ejd_Energimaerke, y = Pris_Salg)) +
  geom_boxplot(fill = "steelblue") +
  labs(x = "Energy rating of the property",
       y = "Log_Price") +
  theme_minimal() +
  theme(
    axis.title.x = element_text(size = 13),
    axis.title.y = element_text(size = 13)
  )

#An initial model
model <- lm(Pris_Salg ~ ., data = data_horsens_subdata %>% select(-c(Afstemningsomraade, row_id)))

#The same model with log prices
model_log <-lm(Log_Prices ~ ., data = data_horsens_subdata_logprices)

#Assumption checking starts now

#Assumption 1
model$rank # The rank is 17 thus full rank

#Assumption 1 model with log prices
model_log$rank # The rank is 17 thus full rank

#Comparison to decide whether to use normal sales prices og logarithmic sales prices

data_comparison_plot <- data.frame(
  residualer = c(rstandard(model), rstandard(model_log)),
  model = rep(c("Price", "Log_Price"),
              times = c(length(rstandard(model)), length(rstandard(model_log)))))
data_comparison_plot <- data_comparison_plot %>% 
  mutate(model = factor(model, levels = c("Price", "Log_Price"))) #So that the normal prices are on the left plot
data_comparison_plot %>% 
  ggplot(aes(sample = residualer, group = model)) +
  stat_qq(colour = "steelblue") +
  stat_qq_line(colour = "red", linewidth = 0.😎 +
                 facet_wrap(~model, scales = "fixed") +
                 labs(x = "Theoretical quantiles",
                      y = "Sample quantiles") +
                 theme_minimal() +
                 theme(
                   plot.title = element_text(
                     size = 16,
                     face = "bold",
                     hjust = 0.5
                   ),
                   strip.text = element_text(
                     size = 14,
                     face = "bold"
                   ),
                   axis.title = element_text(size = 12),
                   axis.text = element_text(size = 10),
                   panel.spacing = unit(1.5, "lines")
                 )
               
data_comparison_plot %>% 
 ggplot(aes(x = residualer, group = model)) +
 geom_histogram(aes(y = after_stat(density)),
                fill = "steelblue", bins = 40) +
 stat_function(
   fun = dnorm,
   args = list(mean = 0, sd = 1),
   colour = "red",
   linewidth = 0.4
 ) +
 facet_wrap(~model) +
 labs(x = "Standardized residuals",
      y = "Density") +
 theme_minimal() +
 theme(
   plot.title = element_text(
     size = 16,
     face = "bold",
     hjust = 0.5
   ),
   strip.text = element_text(
     size = 14,
     face = "bold"
   ),
   axis.title = element_text(size = 12),
   axis.text = element_text(size = 10),
   panel.spacing = unit(1.5, "lines")
 )

#Assumption plots of the model using log prices 
data_model_log_plots <- data.frame(
 fitted = fitted(model_log),
 residualer = residuals(model_log),
 standardiserede_residualer = rstandard(model_log),
 leverage = hatvalues(model_log),
 cooks = cooks.distance(model_log)
)

lowess_data <- lowess(
 fitted(model_log),
 resid(model_log)
)

plot1 = data_model_log_plots %>% 
 ggplot(aes(x = fitted,
            y = residualer)) +
 geom_point(colour = "steelblue", alpha = 0.5) +
 geom_hline(yintercept = 0, 
            linetype = "dashed") +
 geom_line(
   data = data.frame(
     x = lowess_data$x,
     y = lowess_data$y
   ),
   aes(x = x, y = y),
   colour = "red",
   linewidth = 0.5
 ) +
 labs(x = "Fitted values",
      y = "Residuals") +
 theme_minimal() + 
 theme(
   axis.title.x = element_text(size = 13),
   axis.title.y = element_text(size = 13)
 )

lowess_data2 <- lowess(
 fitted(model_log),
 sqrt(abs(rstandard(model_log)))
)

plot2 <- data_model_log_plots %>% 
 ggplot(aes(x = fitted,
            y = sqrt(abs(standardiserede_residualer)))) +
 geom_point(colour = "steelblue", alpha = 0.5) +
 geom_line(data = data.frame(
   x = lowess_data2$x,
   y = lowess_data2$y
 ),
 aes(x = x,
     y = y),
 colour = "red",
 linewidth = 0.5) +
 labs(x = "Fitted values",
      y = expression(sqrt("|Standardized residuals|"))) +
 theme_minimal() +
 theme(
   axis.title.x = element_text(size = 13),
   axis.title.y = element_text(size = 13)
 )

lowess_data3 <- lowess(
 data_model_log_plots$leverage,
 data_model_log_plots$standardiserede_residualer
)

more_data_for_cooks_plot <- expand_grid(
 leverage = seq(
   0.001,
   max(data_model_log_plots$leverage) * 1.05,
   length.out = 200
 ),
 cooks = c(0.5,1)
) %>% 
 mutate(
   upper = sqrt(cooks * model_log$rank * (1 - leverage) / leverage), #Prop 4.12 in the project
   lower = -upper
 )

label_idx <- order(cooks.distance(model_log),
                  decreasing = TRUE)[1:3]

label_data <- data_model_log_plots[label_idx, ]
label_data$label <- rownames(model.frame(model_log))[label_idx]

plot3 <- data_model_log_plots %>% 
 ggplot(aes(x = leverage,
            standardiserede_residualer)) +
 geom_point(colour = "steelblue", alpha = 0.5) +
 geom_text_repel(
   data = label_data,
   aes(label = label),
   size = 4,
   min.segment.length = 0
 ) +
 geom_hline(yintercept = 0,
            linetype = "dashed") +
 geom_vline(xintercept = 0,
            linetype = "dashed") +
 geom_line(data = more_data_for_cooks_plot,
           aes(x = leverage,
               y = upper,
               group = cooks),
           linetype = "dashed") +
 geom_line(data = more_data_for_cooks_plot,
           aes(x = leverage,
               y = lower,
               group = cooks),
           linetype = "dashed") +
 geom_line(data = data.frame(
   x = lowess_data3$x,
   y = lowess_data3$y),
   aes(x = x, y = y),
   colour = "red",
   linewidth = 0.5) +
 labs(x = "Leverage",
      y = "Standardized residuals") +
 coord_cartesian(
   ylim = c(
     -ceiling(max(abs(data_model_log_plots$standardiserede_residualer))),
     ceiling(max(abs(data_model_log_plots$standardiserede_residualer)))
   )
 ) +
 theme_minimal() +
 theme(
   axis.title.x = element_text(size = 13),
   axis.title.y = element_text(size = 13)
 ) +
 annotate("text", x = 0.33, y = 4.25, label = "0.5", size = 3) +
 annotate("text", x = 0.33, y = 5.8, label = "1", size = 3) +
 annotate("text", x = 0.33, y = -4.25, label = "0.5", size = 3) +
 annotate("text", x = 0.33, y = -5.8, label = "1", size = 3) +
 annotate("segment", x = 0.005, xend = 0.028, y = -5.8, yend = -5.8, linetype = "dashed"
 ) +
 annotate("text", x = 0.06, y = -5.8, label = "Cook's distance", size = 4
 )

plot1
plot2
plot3

#Let us find out what the 3 observations with the highest cook's distance are
top3cooks <- data_horsens_subdata_logprices %>% 
 mutate(cooks = data_model_log_plots$cooks,
        observation = row_number(),
        row_id = data_horsens_subdata$row_id) %>% 
 arrange(desc(cooks)) %>% 
 slice(1:3)

cook_threshold <- qf(0.5, length(coef(model_log)), nobs(model_log) - length(coef(model_log)))

###Model assessment done

###Test if the model is more precise when geographically restricted
data_et_afstemningsområde <- data_horsens_subdata %>% 
 mutate(Log_prices = log(Pris_Salg))  %>% 
 filter(Afstemningsomraade == "Dagnæs") %>% 
 select(-c(Pris_Salg, Afstemningsomraade, row_id))
model_dagnæs <- lm(Log_prices ~. , data = data_et_afstemningsområde)

#Test with all afstemningsomraader
data_alle_afstemningsområder <- data_horsens_subdata %>% 
 mutate(Log_Prices = log(Pris_Salg)) %>% 
 select(-c(Pris_Salg, row_id))
model_afstemning <- lm(Log_Prices ~. , data = data_alle_afstemningsområder)

### Model "Work" start here
summary(model_log)
#Confidence intervals of model_log
CI_table <- tidy(model_log, conf.int = TRUE) %>%
 select(term, estimate, conf.low, conf.high) %>%
 mutate(across(where(is.numeric), round, 4))


#Nested model with individually insignificant variables removed to test if they together are significant. Assume alpha = 0.05 for now.
model_log_nested <- lm(Log_Prices ~. , data = data_horsens_subdata_logprices %>% select(-c(Ejd_AntalRum, Dist_skole)))
anova(model_log_nested, model_log)

anova(lm(Log_Prices ~. ,data = data_horsens_subdata_logprices %>% select(-c(Ejd_AntalRum, Dist_skole, Ejd_Energimaerke))),model_log_nested)




#MODEL NESTED HVOR AARSIDENOPFØRSEL OG AREAL GRUND ER LOG.
model_log_nested_log <- lm(
 Log_Prices ~ .,
 data = data_horsens_subdata_logprices %>%
   mutate(
     LogAarSidenOpførsel = if_else(
       AarSidenOpførsel > 0,
       log(AarSidenOpførsel),
       0
     ),
     LogAreal_Grund = if_else(
       Areal_Grund > 0,
       log(Areal_Grund),
       0
     )
   ) %>%
   relocate(LogAarSidenOpførsel, LogAreal_Grund) %>%
   select(
     -c(Ejd_AntalRum, Dist_skole,
        AarSidenOpførsel, Areal_Grund)
   )
)

#MODEL LOG NESTED
model_sammenligning <- data.frame(
 Model = c(
   "model_log",
   "model_log_nested",
   "model_log_nested_log"
 ),
 AIC = c(
   AIC(model_log),
   AIC(model_log_nested),
   AIC(model_log_nested_log)
 ),
 R2 = c(
   summary(model_log)$r.squared,
   summary(model_log_nested)$r.squared,
   summary(model_log_nested_log)$r.squared
 ),
 Justeret_R2 = c(
   summary(model_log)$adj.r.squared,
   summary(model_log_nested)$adj.r.squared,
   summary(model_log_nested_log)$adj.r.squared
 )
)

model_sammenligning %>%
 mutate(
   AIC = round(AIC, 2),
   R2 = round(R2, 4),
   Justeret_R2 = round(Justeret_R2, 4)
 )



###Create correlation matrix
cor_matrix <- data_horsens_subdata_logprices %>%
 select(where(is.numeric), -Log_Prices) %>%
 cor(use = "pairwise.complete.obs")

cor_matrix %>% 
 ggcorrplot(
   type = "upper",
   lab = TRUE,
   lab_size = 3,
   hc.order = TRUE,
   outline.color = "white",
   colors = c("blue", "white", "red"),
   show.diag = TRUE) +
 scale_y_discrete(limits = rev) +
 theme(
   axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1, size = 10),
   axis.text.y = element_text(size = 10))


makro_data <- read_xlsx("indikatorer.xlsx")

makro_horsens <- left_join(data_horsens_subdata_logprices, makro_data, by = c("NySalgsaar" = "Aar"))
makro_horsens <- makro_horsens |> 
  select(-c("NySalgsaar", "FPI-0", "RENTE-0", "FTI-0", "FTI-1"))

makro_model_log <- lm(
  Log_Prices ~ .,
  data = makro_horsens %>%
    mutate(
      LogAarSidenOpførsel = if_else(
        AarSidenOpførsel > 0,
        log(AarSidenOpførsel),
        0
      ),
      LogAreal_Grund = if_else(
        Areal_Grund > 0,
        log(Areal_Grund),
        0
      )
    ) %>%
    relocate(LogAarSidenOpførsel, LogAreal_Grund) %>%
    select(
      -c(Ejd_AntalRum, Dist_skole,
         AarSidenOpførsel, Areal_Grund)
    )
)

summary(makro_model_log)
