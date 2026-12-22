# Dataset and Code
R code and data for statistical analysis for the following paper:

"Multiple human and pet cues intensify wildlife fear responses"

We measured both alert and flight initiation distances with approaching human without voice alone as the baseline condition and with additional cues. Analyses with 266 observations showed that baseline AD was estimated at 81.8 m, and addition of human voice, dog barking, and white noise increased AD by 13.5%, 18.0%, and 18.6%, respectively. Baseline FID was also estimated at 58.6 m, and the addition of human voice had a positive but marginal effect on FID (+ 15.3%). These findings highlight the importance of considering the combined effects of human and pet cues when managing recreation in sensitive areas and mitigating human-wildlife conflicts.

We fitted all models in R version 4.4.1 using the ‘lme4’ package (Bates et al. 2014; R Core Team, 2024). We assessed multicollinearity using the ‘car’ package (Fox & Weisberg, 2019), calculated 95% CIs using the ‘MASS’ package (Venables & Ripley, 2002), evaluated residuals using the ‘DHARMa’ package (Hartig 2026), calculated the R² values using the ‘performance’ package (Lüdecke et al., 2021), and obtained estimated marginal means of AD and FID using the ‘emmeans’ package (Lenth, 2024).

Contents:

1. Analysis_Code.R: R script

2. Multimodal_human_pet_fear.Rproj: R project

3. Deer_FID_AD.csv: Dataset 1

4. AcousticAttenuation.csv: Dataset 2

Variable Name Correspondence Table
This table summarizes the correspondence between terms used in the manuscript and variable names used in the dataset or R code.

| Manuscript Term                               | Data/Code Variable Name   |
| --------------------------------------------- | ------------------------- |
| Human voice (presence)                        | `human_acoustic`          |
| Dog decoy (presence)                          | `dog_visual`              |
| Dog barking (presence)                        | `dog_acoustic`            |
| Covered dog decoy (presence)                  | `blinddog_visual`         |
| White noise (presence)                        | `noise_acoustic`          |
| Ambient light level                           | `light`                   |
| SD                                            | `SD`                      |
| Group size                                    | `flock`                   |
| Mean wind speed                               | `AvgWind`                 |
| Season (non-rutting)                          | `season`                  |

