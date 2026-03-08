source("C:/rdocs/Recodages_BNPS.R")
source("or_table_qual.R") 

library("dplyr")
library("janitor")
library("questionr")
library("rio")
library("tidyverse")
library("lmtest") 
library("tidymodels")
library("dotwhisker") 
library("ggplot2")
library("ggmosaic")
library("DescTools")
library("broom")



######## 1 distribution des variables
# variable dépendante 
str(BNPS$bin010)
BNPS$jogging <- factor(BNPS$bin010,
                      levels = c(0, 1),
                      labels = c("Non", "Oui"))
BNPS %>%
  tabyl(jogging) %>%
  adorn_pct_formatting() # jogging : oui = 699 soit 16.4%
barplot(table(BNPS$jogging),
        main = "Pratique de jogging",
        col = "red",
        ylab = "Effectifs")

# variables de contrôles
str(BNPS$SEXE)
freq(BNPS$SEXE) # + de femmes (2409 soit 56.6%)

str(BNPS$AGE5)
freq(BNPS$AGE5) # suréchantillonage des 40-59 ans 

BNPS %>%
  filter(!is.na(AGE5)) %>%
  ggplot(aes(x = AGE5)) +
  geom_bar(fill = "red") +
  labs(
    x = NULL,
    y = "Effectif",
    title = "Distribution des répondants par tranche d'âge"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

str(BNPS$DIPLOME)
freq(BNPS$DIPLOME) # le plus des bacs et des bac+2

str(BNPS$PCS3)
freq(BNPS$PCS3) # 27% des csp+ 

# variables d'intérêt 
str(BNPS$P6_Q1)
BNPS$couple <- BNPS$P6_Q1 |>
  fct_recode(
    "En couple" = "Avec un(e) conjoint(e), hors PACS",
    "Divorcé.e" = "Divorcé(e)",
    "En couple" = "En couple, Marié(e)",
    "En couple" = "En couple, titulaire d'un PACS",
    NULL = "REFUS (NE PAS CITER)",
    "Veuf.ve" = "Veuf ou veuve"
  )
freq(BNPS$couple) # presque 60% en couple

str(BNPS$P6_Q3)
BNPS$enfants <- BNPS$P6_Q3 |>
  fct_recode(
    NULL = "REFUS (NE PAS CITER)"
  )
freq(BNPS$enfants) # 35% habitent avec des enfants contre 40% sans enfants 

str(BNPS$Q4BIS)
BNPS$teletravail <- BNPS$Q4BIS |>
  fct_recode(
    NULL = "Ne sait pas",
    "Oui, partiellement ou totalement" = "Oui, partiellement",
    "Oui, partiellement ou totalement" = "Oui, totalement"
  )
freq(BNPS$teletravail) # 32% en télétravail 



######## 2 tris croisés avec la VD
tab <- table(BNPS$jogging, BNPS$SEXE)
cprop(tab, total=T) # + d'hommes font du jogging
chisq.test(BNPS$jogging, BNPS$SEXE) # significatif 
chisq.test(BNPS$jogging, BNPS$SEXE)$stdres

tab <- table(BNPS$jogging, BNPS$AGE5)
cprop(tab, total=T) # + des 25-39 ans
chisq.test(BNPS$jogging, BNPS$AGE5) # significatif 
chisq.test(BNPS$jogging, BNPS$AGE5)$stdres

tab <- table(BNPS$jogging, BNPS$DIPLOME)
cprop(tab, total=T) # + de bac+5
chisq.test(BNPS$jogging, BNPS$DIPLOME) # significatif 
chisq.test(BNPS$jogging, BNPS$DIPLOME)$stdres

tab <- table(BNPS$jogging, BNPS$PCS3)
cprop(tab, total=T) # + de csp+ 
chisq.test(BNPS$jogging, BNPS$PCS3) # significatif 
chisq.test(BNPS$jogging, BNPS$PCS3)$stdres

tab <- table(BNPS$jogging, BNPS$couple)
cprop(tab, total=T) # en couple = célibataire
chisq.test(BNPS$jogging, BNPS$couple) # significatif 
chisq.test(BNPS$jogging, BNPS$couple)$stdres

tab <- table(BNPS$jogging, BNPS$enfants)
cprop(tab, total=T) # + d'hommes font du jogging
chisq.test(BNPS$jogging, BNPS$enfants) # significatif 
chisq.test(BNPS$jogging, BNPS$enfants)$stdres

tab <- table(BNPS$jogging, BNPS$teletravail)
cprop(tab, total=T) # + de télétravailleurs
chisq.test(BNPS$jogging, BNPS$teletravail) # significatif 
chisq.test(BNPS$jogging, BNPS$teletravail)$stdres



######## 3 : modèles

mod1 <- glm(jogging ~ SEXE, data = BNPS, family = binomial)
or_table <- tidy(mod1, exponentiate = TRUE, conf.int = TRUE) %>%
  select(term, estimate, conf.low, conf.high, p.value) %>%
  rename(OR = estimate, CI_low = conf.low, CI_high = conf.high)
aic_val <- AIC(mod1)
bic_val <- BIC(mod1)
r2_val <- PseudoR2(mod1, which = "Nagelkerke")
model_summary <- or_table %>%
  mutate(
    AIC = aic_val,
    BIC = bic_val,
    Nagelkerke_R2 = r2_val)
model_summary 
    # mod1 : femme ont moins de chances
    # mod1 : AIC = 3776, BIC = 3789, R2 = 1.2% 

mod2 <- glm(jogging ~ SEXE+AGE5, data = BNPS, family = binomial)
or_table <- tidy(mod2, exponentiate = TRUE, conf.int = TRUE) %>%
  select(term, estimate, conf.low, conf.high, p.value) %>%
  rename(OR = estimate, CI_low = conf.low, CI_high = conf.high)
  aic_val <- AIC(mod2)
  bic_val <- BIC(mod2)
  r2_val <- PseudoR2(mod2, which = "Nagelkerke")
  model_summary <- or_table %>%
    mutate(
      AIC = aic_val,
      BIC = bic_val,
      Nagelkerke_R2 = r2_val)
  model_summary 
    # mod2 : les 15-24 ont le plus de chances par rapport aux 60-69 ? 
    # mod2 : AIC = 3635, BIC = 3673, R2 = 6.9% 

  mod3 <- glm(jogging ~ SEXE+AGE5+DIPLOME, data = BNPS, family = binomial)
  or_table <- tidy(mod3, exponentiate = TRUE, conf.int = TRUE) %>%
    select(term, estimate, conf.low, conf.high, p.value) %>%
    rename(OR = estimate, CI_low = conf.low, CI_high = conf.high)
  aic_val <- AIC(mod3)
  bic_val <- BIC(mod3)
  r2_val <- PseudoR2(mod3, which = "Nagelkerke")
  model_summary <- or_table %>%
    mutate(
      AIC = aic_val,
      BIC = bic_val,
      Nagelkerke_R2 = r2_val)
  model_summary 
    # mod3 : plus on est diplômé, plus on a de la chance
    # mod3 : AIC = 3586, BIC = 3662, R2 = 9.3%

mod4 <- glm(jogging ~ SEXE+AGE5+DIPLOME+PCS3, data = BNPS, family = binomial)
or_table <- tidy(mod4, exponentiate = TRUE, conf.int = TRUE) %>%
  select(term, estimate, conf.low, conf.high, p.value) %>%
  rename(OR = estimate, CI_low = conf.low, CI_high = conf.high)
  aic_val <- AIC(mod4)
  bic_val <- BIC(mod4)
  r2_val <- PseudoR2(mod4, which = "Nagelkerke")
  model_summary <- or_table %>%
    mutate(
      AIC = aic_val,
      BIC = bic_val,
      Nagelkerke_R2 = r2_val)
  model_summary 
    # mod4 : les csp+ ont plus de chances par rapport aux csp-
    # mod4 : les inactifs ont moins de chances par rapport aux csp-
    # mod4 : AIC = 3586, BIC = 3675, R2 = 9.5% 
    # mod4 : aic et bic en hausse alors que r2 a peu augmenté = csp n'améliore pas le modéle ?

mod5 <- glm(jogging ~ SEXE+AGE5+DIPLOME+PCS3+couple, data = BNPS, family = binomial)
or_table <- tidy(mod5, exponentiate = TRUE, conf.int = TRUE) %>%
  select(term, estimate, conf.low, conf.high, p.value) %>%
  rename(OR = estimate, CI_low = conf.low, CI_high = conf.high)
  aic_val <- AIC(mod5)
  bic_val <- BIC(mod5)
  r2_val <- PseudoR2(mod5, which = "Nagelkerke")
  model_summary <- or_table %>%
    mutate(
      AIC = aic_val,
      BIC = bic_val,
      Nagelkerke_R2 = r2_val)
  model_summary 
    # mod5 : tout le monde a moins de chances par rapport aux gens en couple ? 
    # mod5 : alors que les célibataires avaient le même pourcentage ? 
    # mod5 : AIC = 3577, BIC = 3685, R2 = 9.8% 

mod6 <- glm(jogging ~ SEXE+AGE5+DIPLOME+PCS3+couple+enfants, data = BNPS, family = binomial)
or_table <- tidy(mod6, exponentiate = TRUE, conf.int = TRUE) %>%
  select(term, estimate, conf.low, conf.high, p.value) %>%
  rename(OR = estimate, CI_low = conf.low, CI_high = conf.high)
  aic_val <- AIC(mod6)
  bic_val <- BIC(mod6)
  r2_val <- PseudoR2(mod6, which = "Nagelkerke")
  model_summary <- or_table %>%
    mutate(
      AIC = aic_val,
      BIC = bic_val,
      Nagelkerke_R2 = r2_val)
  model_summary 
    # mod6 : les femmes ont beaucoup moins de chances tcép si on ajoute les enfants
    # mod6 : les divorcés ont plus de chances tcép si on ajoute les enfants ?
    # mod6 : ceux qui habitent avec les enfants ont plus de chances tcép 
    # mod6 : AIC = 2848, BIC = 2948, R2 = 9.8% = aic et bic se sont beaucoup améliorés, r2 le même

mod7 <- glm(jogging ~ SEXE+AGE5+DIPLOME+PCS3+couple+enfants+teletravail, data = BNPS, family = binomial)
or_table <- tidy(mod7, exponentiate = TRUE, conf.int = TRUE) %>%
  select(term, estimate, conf.low, conf.high, p.value) %>%
    rename(OR = estimate, CI_low = conf.low, CI_high = conf.high)
  aic_val <- AIC(mod7)
  bic_val <- BIC(mod7)
  r2_val <- PseudoR2(mod7, which = "Nagelkerke")
  model_summary <- or_table %>%
    mutate(
      AIC = aic_val,
      BIC = bic_val,
      Nagelkerke_R2 = r2_val)
  model_summary
    # mod7 : télétravail pas significatif, ne donne pas de différence
    # corrélation possible avec le csp ? 
copie(model_summary) 

sig_vars <- model_summary %>%
  filter(p.value < 0.05) %>%
  mutate(
    term = case_when(
        term == "DIPLOMEBac +5 et plus (DEA, DESS, Master)" ~ "Être diplômé de Bac+5",
        term == "DIPLOMEBac +3 (Licence), Bac +4 (Maîtrise)" ~ "Être diplômé de Bac+3",
        term == "enfantsOui" ~ "Avoir des enfants",
        term == "SEXEUne femme" ~ "Être une femme",
        TRUE ~ term
      )
    )
ggplot(sig_vars, aes(x = reorder(term, OR), y = OR)) +
  geom_point(size = 3, color = "red") +
   geom_errorbar(aes(ymin = CI_low, ymax = CI_high), width = 0.2, color = "black") +
  coord_flip() +  # перевернуть оси для удобства чтения
   labs(
      title = "Odds Ratio (OR) pour les facteurs significatifs influençant la pratique du jogging",
      x = "Facteur",
      y = "OR (95% CI)"
    ) +
    geom_hline(yintercept = 1, linetype = "dashed") +
    theme_minimal()
  

  
  mod_alt <- glm(jogging ~ SEXE+AGE5+DIPLOME+couple+enfants+teletravail, data = BNPS, family = binomial)
  or_table <- tidy(mod_alt, exponentiate = TRUE, conf.int = TRUE) %>%
    select(term, estimate, conf.low, conf.high, p.value) %>%
    rename(OR = estimate, CI_low = conf.low, CI_high = conf.high)
  aic_val <- AIC(mod_alt)
  bic_val <- BIC(mod_alt)
  r2_val <- PseudoR2(mod_alt, which = "Nagelkerke")
  model_summary <- or_table %>%
    mutate(
      AIC = aic_val,
      BIC = bic_val,
      Nagelkerke_R2 = r2_val)
  model_summary
  
chisq.test(BNPS$PCS3, BNPS$teletravail) # corrélé 
    # mod_alt: tt toujours pas significatif
    # mod_alt: significatif : sexe, bac+3, bac+5, enfants oui. 


######## 4 chance de faire du jogging et pas un autre sport
str(BNPS$bin125)
  BNPS$allsports <- factor(BNPS$bin125,
                       levels = c(0, 1),
                       labels = c("Non", "Oui"))
freq(BNPS$bin125) #28.8% ne pratique aucun sport


BNPS_sportifs <- BNPS %>%
  filter(bin125 == "Non")
BNPS_sportifs %>% tabyl(jogging)

mod_sport <- glm(jogging ~ SEXE + AGE5 + DIPLOME + PCS3 + couple + enfants + teletravail,
                 data = BNPS_sportifs,
                 family = binomial)
or_table <- tidy(mod_sport, exponentiate = TRUE, conf.int = TRUE) %>%
  select(term, estimate, conf.low, conf.high, p.value) %>%
  rename(OR = estimate, CI_low = conf.low, CI_high = conf.high)
aic_val <- AIC(mod_sport)
bic_val <- BIC(mod_sport)
r2_val <- PseudoR2(mod_sport, which = "Nagelkerke")
model_summary <- or_table %>%
  mutate(AIC = aic_val,
         BIC = bic_val,
         Nagelkerke_R2 = r2_val)
model_summary
copie(model_summary)

sig_vars <- model_summary %>%
  filter(p.value < 0.05) %>%
  mutate(
    term = case_when(
      term == "DIPLOMEBac +5 et plus (DEA, DESS, Master)" ~ "Être diplômé de Bac+5",
      term == "DIPLOMEBac +3 (Licence), Bac +4 (Maîtrise)" ~ "Être diplômé de Bac+3",
      term == "enfantsOui" ~ "Avoir des enfants",
      term == "SEXEUne femme" ~ "Être une femme",
      TRUE ~ term
    )
  )
ggplot(sig_vars, aes(x = reorder(term, OR), y = OR)) +
  geom_point(size = 3, color = "red") +
  geom_errorbar(aes(ymin = CI_low, ymax = CI_high), width = 0.2, color = "black") +
  coord_flip() +  # перевернуть оси для удобства чтения
  labs(
    title = "Odds Ratio (OR) pour les facteurs significatifs influençant la pratique du jogging par rapport aux autres sports",
    x = "Facteur",
    y = "OR (95% CI)"
  ) +
  geom_hline(yintercept = 1, linetype = "dashed") +
  theme_minimal()

######## 5 effet des enfants selon le genre 
# femmes
str(BNPS_sportifs$SEXE)
BNPS_sport_femme <- BNPS_sportifs %>%
  filter(SEXE == "Une femme")
BNPS_sport_femme %>% tabyl(jogging) # 329 femmes qui font du jogging

mod_femme <- glm(jogging ~ AGE5 + DIPLOME + PCS3 + couple + enfants + teletravail,
                 data = BNPS_sport_femme,
                 family = binomial)
or_table <- tidy(mod_femme, exponentiate = TRUE, conf.int = TRUE) %>%
  select(term, estimate, conf.low, conf.high, p.value) %>%
  rename(OR = estimate, CI_low = conf.low, CI_high = conf.high)
aic_val <- AIC(mod_femme)
bic_val <- BIC(mod_femme)
r2_val <- PseudoR2(mod_homme, which = "Nagelkerke")
model_summary <- or_table %>%
  mutate(AIC = aic_val,
         BIC = bic_val,
         Nagelkerke_R2 = r2_val)
model_summary # les enfants n'ont pas d'effet significatif pour la pratique des femmes
#!! graphique avec aucun diplome et divorcée
copie(model_summary)

# hommes
BNPS_sport_homme <- BNPS_sportifs %>%
  filter(SEXE == "Un homme")
BNPS_sport_homme %>% tabyl(jogging) # 370 hommes qui font du jogging

mod_homme <- glm(jogging ~ AGE5 + DIPLOME + PCS3 + couple + enfants + teletravail,
                 data = BNPS_sport_homme,
                 family = binomial)
or_table <- tidy(mod_homme, exponentiate = TRUE, conf.int = TRUE) %>%
  select(term, estimate, conf.low, conf.high, p.value) %>%
  rename(OR = estimate, CI_low = conf.low, CI_high = conf.high)
aic_val <- AIC(mod_homme)
bic_val <- BIC(mod_homme)
r2_val <- PseudoR2(mod_homme, which = "Nagelkerke")
model_summary <- or_table %>%
  mutate(AIC = aic_val,
         BIC = bic_val,
         Nagelkerke_R2 = r2_val)
model_summary # bac+3 n'a pas d'effet significatif pour la pratique des hommes
copie(model_summary)

######## 5 annexes
tab <- cprop(table(BNPS$jogging, BNPS$teletravail))
copie(tab)

tab = freq(BNPS$P4_Q3)
copie(tab)
