Wisconsin Diagnostic Breast Cancer -- STA 350 teaching version

SOURCE AND ATTRIBUTION
Original data: Wisconsin Diagnostic Breast Cancer (WDBC), by W. H. Wolberg,
W. N. Street, and O. L. Mangasarian.
UCI Machine Learning Repository: https://doi.org/10.24432/C5DW2B
https://archive.ics.uci.edu/dataset/17/breast+cancer+wisconsin+diagnostic
Original documentation:
https://archive.ics.uci.edu/ml/machine-learning-databases/breast-cancer-wisconsin/wdbc.names
UCI license: Creative Commons Attribution 4.0 International (CC BY 4.0).

TEACHING ADAPTATION
569 samples; no missing values in the retained columns.
21 columns: diagnosis plus 20 numerical predictors.
The ID and all ten standard-error summaries from the original are omitted.
Retained measurements are unchanged; column names have been made explicit.
This same version is intended for kNN, classification trees, and random forests.

OUTCOME
diagnosis: B = benign (357 samples), M = malignant (212 samples).
Treat malignant as the positive outcome for the classroom examples.
The measurements describe cell nuclei in a digitized fine-needle-aspirate
image of a breast mass. This is diagnosis from a collected sample.

PREDICTORS
Each of the following ten measurements has a _mean and a _worst column.
_mean summarizes the measurements within the sample image.
_worst is the average of its three largest values, not a single maximum.
The original SE summaries are not included in this teaching dataset.

radius: mean distance from the nucleus center to points on its boundary.
texture: standard deviation of grayscale values.
perimeter: boundary length.
area: size of the nucleus.
smoothness: local variation in radius lengths.
compactness: a shape measure using perimeter and area.
concavity: severity of concave portions of the boundary.
concave_points: number of concave portions of the boundary.
symmetry: symmetry of the nucleus.
fractal_dimension: complexity of the boundary (coastline approximation).

STARTING SET
radius_mean, texture_mean.

EXPANDED SET
radius_mean, texture_mean, perimeter_mean, area_mean, smoothness_mean,
compactness_mean, concavity_mean, concave_points_mean, symmetry_mean,
fractal_dimension_mean, radius_worst, texture_worst, perimeter_worst,
area_worst, smoothness_worst, compactness_worst, concavity_worst,
concave_points_worst, symmetry_worst, fractal_dimension_worst.

REPRODUCTION
The lecture R script reads the original UCI source online and skips unwanted
columns at import. Once this CSV is posted, students can read it directly.
Do not use row numbers as predictors. Training/test splits and validation
folds are made by the lecture R script rather than encoded in this dataset.
