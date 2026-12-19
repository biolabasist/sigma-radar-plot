# sigma-radar-plot
R code for the radar plot of sigma metrics
# Radar plot of sigma metrics

R code of "Sigma Metric Evaluation of Immunoassay Parameters Using Two Different
Total Allowable Error Sources and Its Impact on Quality Control Strategy" (Annals of Clinical
Biochemistry, under review).

The script draws the sigma metrics of seven immunoassays (CA-125, CEA, folate, fT4, PTH, TSH
and vitamin B12) at two control levels, calculated with three total allowable error (TEa)
sources: CLIA 2024, EFLM desirable biological variation, and the analytical performance
specification adopted by the laboratory. The orange dashed ring marks sigma = 3. The sigma
values are those reported in Tables 1 and 3 of the article.

## Requirements
R (tested with 4.6.1) and the packages ggplot2 and patchwork:

    install.packages(c("ggplot2", "patchwork"))

## Usage

    Rscript figure1_radar.R output_folder

This writes Figure1_radar_sigma_L1_L2.png and Figure1_radar_sigma_L1_L2.tiff (300 dpi).

## License
MIT
