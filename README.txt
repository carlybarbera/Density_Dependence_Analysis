README

Data and code for: [Assessing the impact of host density on midge abundance and transmission scaling of Culicoides-transmitted pathogens]
Contact: [Carly Barbera, carly.c.barbera@gmail.com]

OVERVIEW
Repository contains model code for candidate models, the data used to run the models, 
summary tables of each model, and code used to generate manuscript figures.

Analysis run using Rstudio version ‘2026.5.0.218’ and rstan version ‘2.32.7’.
============================================================
1. FILES
============================================================

MAIN FOLDER

README.txt
  This file. Describes all files and columns.

Data_For_Models.csv
  Trapping data used for analysis. Each row is a trap night. 

Model_Runs.R
  Fits all candidate models using rstan and saves model output files 
  as .rds. (.rds files are not included in the repository but can be generated here.)
  

Parameter_Tables.R
  Creates posterior summary tables for parameters for each candidate model. 
  Reads in the .rds files outputted by Model_Runs.R

Code_For_Figures.R
  Creates manuscript Figures 3 to 7. Requires Data_For_Models.csv,
  M5_Final.csv, and the .rds files made by Model_Runs.R.


FOLDER: Model_Stan_Code/

Stan code for each model. They models differ through their 
inclusion of interacting terms or habitat variables, as follows:

File                   Habitat terms        Interactions   Functional Form of β_HM effect
M1_Final_Type1.stan    None                 None           Type I
M2_Final_Type1.stan    Host v. Non-host     None           Type I
M3_Final_Type1.stan    Host, Crop, Lagoon   None           Type I
M4_Final_Type1.stan    None                 β_XE           Type I
M5_Final_Type1.stan    Host v. Non-host     β_XE           Type I
M6_Final_Type1.stan    Host, Crop, Lagoon   β_XE           Type I
M7_Final_Type1.stan    None                 β_XM           Type I
M8_Final_Type1.stan    Host v. Non-host     β_XM           Type I
M9_Final_Type1.stan    Host, Crop, Lagoon   β_XM           Type I
M10_Final_Type1.stan   None                 β_XE, β_XM     Type I
M11_Final_Type1.stan   Host v. Non-host     β_XE, β_XM     Type I
M12_Final_Type1.stan   Host, Crop, Lagoon   β_XE, β_XM     Type I
M5_Final_Type2.stan    Host v. Non-host     β_XE           Type II
M5_Final_Type3.stan    Host v. Non-host     β_XE           Type III

β_XE = distance x head count interaction on trap efficiency
β_XM = distance x head count interaction on true midge abundance



FOLDER: Model_Output_Summaries/

Posterior summaries for each model.

M1_Final.csv      
M2_Final.csv      
M3_Final.csv      
M4_Final.csv      
M5_Final.csv      
M6_Final.csv      
M7_Final.csv      
M8_Final.csv      
M9_Final.csv      
M10_Final.csv     
M11_Final.csv     
M12_Final.csv     
M5_Final_T2.csv   
M5_Final_T3.csv   

Note: files were edited after export from Model_Runs.R: parameter
descriptions and notes were added, and duplicate trap efficiency (e) rows were
removed, leaving one row per trap.


============================================================
2. COLUMNS: Data_For_Models.csv
============================================================

156 rows, one per trap per trap night.

Date         (date, M/D/YY)  Date the trap was set
Total.Midge  (integer)       Midges caught
Distance     (numeric)       Distance from trap to host aggregation, in meters
s            (categorical)   Site type: 0 = feedlot, 1 = dairy
Head         (integer)       Cattle head count at site 
h.scale      (numeric)       Head scaled 0-1: 0 = 200 head (min observed),
                             1 = 69000 head (max observed)
d.scale      (numeric)       Distance scaled 0-1: 0 = 1 m (min observed),
                             1 = 399 m (max observed)
hb_1         (Boolean)       1 = Host habitat, 0 = other
hb_2         (Boolean)       1 = Crop habitat, 0 = other
hb_3         (Boolean)       1 = Lagoon habitat, 0 = other
                             (hb_1, hb_2 and hb_3 all 0 = Road habitat)
Habitat      (categorical)   Habitat at trap: Host, Crop, Lagoon or Road
RETrap       (categorical)   Trap location ID, 1-32; used for the random effect
Time         (numeric)       Day of study scaled 0-1: 0 = July 27 2020,
                             1 = Sept 3 2020 


============================================================
3. COLUMNS: all CSV files in Model_Output_Summaries/
============================================================


Each file has rows containing a parameter value or estimated quantity
from the respective model. Rows differ between files based on parameter inclusion.

Coded parameter name
             (text)     Name used in the Stan code
Parameter named (as named in text) or descriptions of output
             (text)     Parameter name used in the manuscript, 
             or a description of an estimated quantity. Underscores denote a subscript.
mean         (numeric)  Posterior mean
se_mean      (numeric)  Standard error of the mean
sd           (numeric)  Posterior standard deviation
2.50%        (numeric)  2.5% posterior quantile
25%          (numeric)  25% posterior quantile
50%          (numeric)  50% posterior quantile (Posterior median)
75%          (numeric)  75% posterior quantile
97.50%       (numeric)  97.5% posterior quantile
n_eff        (numeric)  Effective sample size
Rhat         (numeric)  Convergence diagnostic (convergence when <1.05)
Notes        (text)     Notes on naming or processing


============================================================
4. PARAMETERS AND CALCULATED QUANTITIES
   (values in the "Coded parameter name" column)
============================================================

Included in all models unless noted. M5_T2 and M5_T3 are the Type II and
Type III versions of model 5.

b_0_l[1]-[32]  RE_1 to RE_32: random effect of trap location; number
               matches RETrap in Data_For_Models.csv
sigma_b_0_l    σ_re: standard deviation of the random effect
b_1_e          β_DE: effect of distance on trap efficiency
b_2_e          β_HE: effect of head count on trap efficiency (subtracted in
               the model, so positive values reduce efficiency)
b_3_e          β_XE: interaction of distance and head count on trap
               efficiency
b_0_m          β_TM: seasonal curve, height
t_m1           τ__1: seasonal curve, steepness
t_m2           τ__2: seasonal curve, timing of peak (same scale as Time)
b_1_m          β_FM: effect of site type on true midge abundance
b_2_m          β_DM: effect of distance on true midge abundance 
b_3_m          β_HM: effect of head count on true midge abundance.
               In M5_T2 and M5_T3 only: a, functional form parameter
b_3_m2         b: functional form parameter (M5_T2, M5_T3)
k              k: functional form parameter (M5_T3)
b_4_m          β_XM: interaction of distance and head count on true midge
               abundance
b_5_m          β_M1M: effect of Host habitat. Effect is relative to 
               the Road habitat in  models which contain all habitat types (M3, M6, M9, M12). 
               In models with only Host v. Non-host habitats (M2, M5, M8, M11, M5_T2 M5_T3), effect is 
               relative to all three other habitat types combined.
b_6_m          β_M2M: effect of Crop habitat (Road habitat as baseline) (M3, M6, M9, M12)
b_7_m          β_M3M: effect of Lagoon habitat (Road habitat as baseline) (M3, M6, M9, M12)
m_m            m_M: sets how much of the distance effect remains at the
               farthest distance
phi            φ: negative binomial dispersion
log_lik[n]     Log-likelihood of observation n
e[1]-[32]      Trap efficiency (0-1), one row per trap. Trap number is denoted in
               column 2 of model summary files, and matche RETrap. The number in column 1, e[ ] is
               an artifact of the order in which traps first appear in the data.
lambda[n]      Estimated true midge abundance for observation n
m[n]           Predicted number of midges trapped for observation n
lp__           Log of the joint posterior density

n = row number for data points in Data_For_Models.csv



