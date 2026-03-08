# Jogging in France: Who Runs and Why? Logistic Regression Analysis

## Research Question
Does reducing time-consuming social responsibilities (marriage, children, telework) increase the likelihood of jogging practice? Or is jogging a stress-relief activity for those with high social responsibilities?

## Data Source
French National Sports Practices Survey (Baromètre national des pratiques sportives 2023) by INJEP. Representative sample of French adults 15+ (n≈4,300). Binary dependent variable: jogging practice (at least once last year, 16.4% Yes).

## Methods
- Binary logistic regression (7 nested models)
- Control variables: sex, age, education, occupation  
- Interest variables: marital status, children, telework
- Subgroup analyses: joggers vs other sports; by gender
- R script includes descriptive stats, chi-square tests, model diagnostics (AIC/BIC, Nagelkerke R²), OR plots with 95% CI

## Key Findings
**Contrary to time-saving hypothesis:**
- **Children increase jogging odds by 36%** (OR=1.36, p<0.05)
- **Higher education strongly predicts jogging**: Bac+5 (OR=2.40), Bac+3/4 (OR=1.65) vs Bac
- **Men 41% more likely to jog** than women (OR=0.59)
- Telework and marital status: no significant effect

**Jogging vs other sports** (among athletes): same pattern persists
**Gender differences**: Education effect weaker for women; parenthood only significant for men

**Portrait of French jogger**: Educated man with children, likely using running for stress relief from social responsibilities (not time availability).

Files: `rendu1_jogging_ZEMLIANAIA.docx` (full French report), `quanti2_rendu1_AZ.R` (complete analysis).
