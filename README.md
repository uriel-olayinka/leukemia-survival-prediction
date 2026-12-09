# Predicting Survival in Children with Acute Lymphoblastic Leukemia

DS 5110, Fall 2026, Northeastern University

Authors: Jonathan Buwembo, Priamos Koumas, Shang-Yun Hsieh, Uriel Olayinka, Vivian Onyejiaka

## Abstract 

Acute lymphoblastic leukemia (ALL) is the most common childhood cancer, and we wanted to better understand which type of information best predicts a child’s death. The goal was to compare three main sets of information: what was known at diagnosis, early treatment response (first month of treatment), and both combined. The data comes from about 1,500 children in the National Cancer Institute’s TARGET study. A variety of statistical approaches were used to create models to predict death, such as logistic regression, random forest, and survival modeling. Each model was only tested on children it had not seen during training. Ultimately, information known at diagnosis predicted death better than early treatment response, and combining the two led to slightly improved predictions. This suggests that much of a child’s risk can be estimated at diagnosis, although no model was accurate enough to be used on its own.

## Repository layout

- `data/`: how to get the raw data and the cleaned files (see `data/README.md`)
- `scripts/`: data cleaning, folds, imputation, and data dictionary scripts, plus the shared feature sets
- `eda/`, `logistic/`, `forest/`, `survival/`: each analysis in its own folder
- `report/`, `slides/`: final report and presentation

## Reproducing the data

See `data/README.md` for step-by-step instructions.
