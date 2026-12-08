Raisin dataset -- course CSV

Source: UCI Raisin, https://archive.ics.uci.edu/dataset/850/raisin
Download: https://archive.ics.uci.edu/static/public/850/raisin.zip
Dataset DOI: https://doi.org/10.24432/C5660T
Creators: Ilkay Cinar, Murat Koklu, and Sakir Tasdemir (2020).
License: CC BY 4.0.
Paper: Classification of Raisin Grains Using Machine Vision and Artificial
Intelligence Methods. DOI: https://doi.org/10.30855/gmbd.2020.03.03

Conversion: extracted Raisin_Dataset/Raisin_Dataset.arff from the nested UCI
archive, removed ARFF metadata, and added a CSV header from the attribute
names. Data strings and row order are unchanged. No IDs or row numbers added.
900 rows, seven numeric predictors, Class response; 450 Kecimen / 450 Besni.
No missing or nonfinite numeric values.
SHA256 of raisin.csv: 47d7b6ae8b3b89d2349f3794a446e0196b3f9f140917920280273ded3f44dc83

Course URL (after site publication): https://collinn.github.io/data/raisin.csv
Read directly in R:
raisin <- read.csv("https://collinn.github.io/data/raisin.csv")
raisin$Class <- factor(raisin$Class, levels = c("Kecimen", "Besni"))
