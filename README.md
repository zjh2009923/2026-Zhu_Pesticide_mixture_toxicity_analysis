![RCSP LOGO_Wide 2 (1)](https://github.com/user-attachments/assets/ace4ab00-1409-45b0-8e6e-7c514e7bb700)


# Integrating GIS and Statistical Modelling to Investigate Contributing Factors to Pesticide Mixture Concentration in the Burnett-Mary Region
## Project Overview

**Owner/s:** Junheng Zhu, Reef Catchments Science Partnership, The University of Queensland
**Project Name:** Integrating GIS and Statistical Modelling to Investigate Contributing Factors to Pesticide Mixture Concentration in the Burnett-Mary Region
**Date Started:** 28/02/2026  
**Date Last Updated:** 09/11/2026 
### Project Description
Assessing the correlations between rainfall, land use and total pesticide mixture concentrations (53 pesticides included in PRM-53) across 13 monitoring sites in the Burnett–Mary region.

## Table of Contents

1. Data
2. Scripts
3. Credits and Acknowledgements
4. Citation
5. Contact Details

## 1. Data

**cor_matrix.csv**: Used for correlation matrix.
**stat_data.csv**: Data filtered by correlation matrix. Used for correlation analysis.

## 2. Scripts
1. **Reduce variable size with correlation matrix**:
- Use a correlation matrix to exclude variables with absolute correlation coefficients below 0.2 (|r| > 0.2).
2. **Use filtered data for further variables selection**:
- Using R to run all possible regression and stepwise selection.
3. **Produce correlation model**:
- Compare the results of Multiple Linear Regression (MLR) and Generalised Additive Models (GAMs).
4. **Produce results**
- Generate plots.
- Validation use LOOCV.

## 3. Credits and Acknowledgements 
Reef Catchment Science Partnership – Total pesticide concentration data and spatial data
Queensland Land Use Mapping Program – Land use spatial data
SILO – Rainfall data
TERN - Soil and fractional cover data

## 4. Citation
Reef Catchments Science Partnership. (2026). *Junheng Zhu*. GitHub. 

## 5. Contact Details
Please contact rcsp.info@uq.edu.au for any inquiries related to this repository.
