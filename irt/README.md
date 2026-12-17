# irt - item response theory 

An item response theory based workflow for creating a unified cognitive functioning scale from various tests and assessments.

These scripts and instructions are made for use on the Trillium cluster by Scinet, but can be easily adapted for other implementation methods. 

## How does this work?

dirt works by using item response theory to compute latent underlying score(s), in this case cognitive functioning, and using that to predict item responses for each subject. Each item can also be investigated via its discrimination (how well it can separate people based on latent score) and difficulty (the probability of getting a certain score on an item based on latent score). dirt implements unidimensional and bifactor irt models. The scripts can be changed to potentially include multidimensional models where an item loads on more than two latent traits. The models are evaluated using 5-fold cross validation on 80% of the dataset. Then, the final model(s) are built on this 80% and verified using the 20% held out set. 

### Overview

1. preprocess data + bin any required items 
2. compute scree plot , polychoric correlation matrix, and schmid-leiman factor loadings to check dimensionality and factor counts 
3. 5-fold cv for each model on 80% of the dataset for each model, evaluated on log-loss and rmse 
4. fit model on 80%, verify using 20% hold out set 
5. data visualization of factors using heatmaps 
6. item/category characteristic curves to inspect discrimination and difficulty 
7. score each subject using model(s) 
8. data visualization of test vs cognitive score 

## Setup

Load up an R session (make sure to alwyas use the same R version):
```
module load StdEnv/2023
module load r/4.5.0
R
```
Install some packages:
```
install.packages(c("mirt", "psych", "tidyverse", "caret", "skimr", "dplyr", "rsample", "corrplot", "remotes"), repos = "https://cloud.r-project.org")
remotes::install_github("masurp/ggmirt")
```

To run an R script without loading up a whole R session, use `Rscript <script.R>` 

It the end of every R session, remember to use `quit(save="no")` to present any leftover stuff from gunking up future sessions.

### Extra tips
It would probably be helpful to make a directory called outputs (same directory as scripts) to save console outputs to a file
- example: `Rscript <script name>  > output.txt 2>&1`

Also, make sure to make a directory called `fa` inside your working directory

Or, if submitted as a job, the run script should have a spot for you to specify the filename

## Script Overview

Please be sure to read through this! There will be bits and pieces throughout each script that will need modifying according to desired models, dataset coding, and more. They will usually be marked with a `# TODO:` comment. The part in the code will be indicated with `<>`. If this is not done, R **will** yell at you.

I apologize in advance for the tedious work :wilted_flower:.

---

### Preprocessing

The preprocessed dataframe should generally follow these guidelines:
- contain only demographic and cognitive items
- invalid codes + missing values recoded to NA
- if higher = "worse", the item should be inverted to be higher = "better"
- try to go for the most granular items possible (ex: individual MoCA items instead of the MoCA total score)
- rename items to a standardized naming convention (I recommend NACC's Uniform Data Set) 

A suggested script setup: parse, code, invert, name. \
Some very important items to include: subject id, visit number, age, education, sex.

---

### bin.py

Depending on if an item is dichotomous or polytomous, dirt will use either the 2PL or graded response model respectively. However, for an item with many response categories (ex: MMSE with 30) the models become unstable due to sparse categories. An example: the Trail Making Test A time has 150 possible response categories. For a small dataset, it is likely that some response categories have very few or no responses, which is bad.

To fix this, some items must be binned; this is at your discretion. For the SCAN dataset with over 200 000 datapoints, I binned any items with 15+ response categories.
- bincheck.txt provides a summary of bin distributions
- rbins.txt is the R code for binning that can be pasted into `01_bin_data.R`

#### To do:

- global variables for bin size
- items to be binned

---

### 00_setup.R

Usually run at the start of each file to load libraries and define functions. 

#### To do:

- subject id code
- non cognitive item columns (leave the existing stratification bins)

---

### 01_bin_data.R

Bins any continuous data.

#### To do: 
- path to preprocessed dataframe
- rbins code
- dropped items (the bin code will create new columns so you should delete the old columns)

---

### 02_split.R

Does a stratified 80/20 split of people for training/verification.

#### To do: 
- subject id
- visit number 
- age
- education
- stratification variables.

---

### 03a_explore_factors.R

This is where you can start looking at your data. It builds polychoric off a dense subsample (size can be manually set, but will be supplemented with rare test data). Any sparse items are cut off just for computing the matrix, so they must be added back in 04_check_models.R as general only items. 

Run `Rscript 03a_explore_factors.R` with stop() uncommented first to check that everything works out \
Use view_items.R to inspect \
For the actual run, use `sbatch run_03a.sh` or you could try running it with Rscript in a debugjob node


#### To do: 
- subject id
- stop condition


#### What to look at

- scree plot: dimensionality
- sl factor loadings: check for collapsed subfactors

---

### 03b_rerun_factors.R

Checks factor loadings for all desired models. 

Run `sbatch run_03b.sh`

#### To do:
- subject id
- models (refer to template below for where to change `<N FACTORS>`)

```
# 1. run omega without drawing 
om<N FACTORS> <- omega(R, nfactors = <N FACTORS>, n.obs = N_use, plot = FALSE)
sl <- as.data.frame(om<N FACTORS>$schmid$sl)

grp_cols <- grep("^F[0-9]+\\*$", names(sl), value = TRUE)
if (length(group_labels) != length(grp_cols)) group_labels <- grp_cols

L <- sl[, c("g", grp_cols)]
names(L) <- c("g", group_labels)
L$item <- rownames(sl)

# 2. assign each item to its strongest group factor (or "g only")
grp_mat <- as.matrix(sl[, grp_cols])
best    <- apply(abs(grp_mat), 1, which.max)
best_ld <- apply(abs(grp_mat), 1, max)

L$assigned <- ifelse(best_ld >= spec_cut, group_labels[best], "g only")
L$assigned <- factor(L$assigned, levels = c("g only", group_labels))

# order: g-only items first, then each group's items, strongest g first
L <- L %>% arrange(assigned, desc(g))
L$item <- factor(L$item, levels = L$item)

# split into two halves so the panels sit side by side
L$half <- ifelse(as.integer(L$item) <= ceiling(nrow(L) / 2), "Part 1", "Part 2")

# 3. long format for plotting 
long <- L %>%
  pivot_longer(cols = all_of(c("g", group_labels)),
               names_to = "factor", values_to = "loading") %>%
  mutate(factor = factor(factor, levels = c("g", group_labels)),
         label  = ifelse(abs(loading) >= show_cut,
                         sub("^(-?)0\\.", "\\1.", sprintf("%.2f", loading)),
                         ""))

# 4. heatmap 
p <- ggplot(long, aes(x = factor, y = item, fill = loading)) +
  geom_tile(color = "white", linewidth = 0.2) +
  geom_text(aes(label = label), size = tile_txt) +
  scale_fill_gradient2(low = "#2c7bb6", mid = "white", high = "#d7191c",
                       midpoint = 0, limits = c(-1, 1), name = "Loading") +
  scale_y_discrete(limits = rev) +
  facet_wrap(~ half, ncol = 2, scales = "free_y") +
  labs(x = NULL, y = NULL) +
  theme_minimal(base_size = 9) +
  theme(axis.text.y  = element_text(size = item_txt),
        axis.text.x  = element_text(angle = 45, hjust = 1, size = 7),
        panel.grid   = element_blank(),
        strip.text   = element_blank())
pdf(file.path(plot_output, "3-sl_heatmap.pdf"), width = 12, height = 10)
print(p)
dev.off()

# 5. dataframe  
out <- L %>% select(item, assigned, everything(), -half)
write.csv(out, file  = file.path(plot_output, "<N FACTORS>-sl_loadings.csv"), row.names = FALSE)

# 6. webby diagram:
pdf(file.path(plot_output, "<N FACTORS>-omega_diagram.pdf"), width = 14, height = 30)
omega.diagram(om<N FACTORS>, sl = TRUE, sort = TRUE, cut = 0.3,
              cex = 0.5, rsize = 0.1, e.size = 0.05, digits = 2, main = "")
dev.off()
```

#### What to look at

- **`polychoric_matrix`:** polychoric correlation matrix
- **`screeplot.pdf`:** screeplot to assess dimensionality. look for a very large first eigenvalue and an elbow right after
- **`<n factors>-sl_heatmap`:** visualized sl factor loadings for each model
- **`<n factors>-omega_diagram.pdf`:** webby diagram of items connected to general factors/specific factors

---

### 04_check_models.R

Loads item data and sets item types (dichotomous, polytomous), then double checks that factors are valid (set up according to `03b_rerun_factors.R` results). Any sparse categories are merged and recoded, which should only happen if using a small subset of data. Confirms fold counts and defines log-likelihood and predictive error, which are used to assess models. Runs tests on subsample of subjects to check walltime, single vs parallel core timings, and if time scales linearly. The scaling factor is currently set to 1 as the calculated scaling factor for all previous runs was much smaller than 1; Continuing to use 1 gives us a safety margin. To find walltime for `05_cross_validation.R`, use `greatest predicted time per fold * 2.5`. 

Run `sbatch run_04.sh`

#### To do:

- subject id (x2)
- dropped items to add back
- non cognitive items
- get_spec
- drop_items
- extend_spec
- update spec names
- renum spec
- print factor items
- check model factors
- put specs with specs
- update model list
- time test identical check
- time test model list
- adjust linear scaling sizes to be less than dataset total (x2) and use smallest bifactor model
- parallel run check and use smallest bifactor model
- walltime scaling coefficient

I am so sorry this is the worst one I promise it will get better. 

#### What to look at
- actually dropped items: update drop list in `03a_explore_factors.R` and `03b_rerun_factors.R`, then run from `03a_explore_factors.R`.
- collapsed factors: don't use that model
- fold counts
- time, scaling, parallel test results

---

### 05_cross_validation.R

Runs 5-fold cross-validation. To test before submitting full job, run: `sbatch --time=00:20:00 --export=ALL,SMOKE=1,CHUNK=<N MODELS>,THREADS=1 run_05.sh` where `<N MODELS>` is the number of models. If ll = NA, run `check_ll.R`. if all folds output none and character(0), it should be fine to run the real thing

#### To do:

- config
- model names
- model specs

To submit the full job, run `sbatch run_05.sh`. 
- set `CHUNKS = folds * models`
- set `NTASKS = folds * models`
- set model names

---

### 06_combine_results.R

Consolidates and finalizes results from cross-validation run. 

Run `Rscript 06_combine_results.R` after `05_cross_validation.R` is done.  


#### To do:

- fold count (per model)
- model list

#### What to look at

- per fold results for test ll per person, masked log-loss, and masked rmse 
- mean and standard deviation for test ll per person, masked log-loss, and masked rmse across all folds
- paired log-loss and test ll per person metrics for comparisons (to be honest, I don't really end up using this).

---

### 07_compute_baseline.R

Computes baselines as a comparison to see if the models are better than plain guessing off of frequent answers or person averages. 

Run `Rscript 07_compute_baseline.R`.

#### To do:

- check that setup is the same as all previous scripts

#### What to look at

- base logloss and rmse is when the model guesses the most frequently occuring score
- pbase_rmse is when the model takes into account how the person performed on all other items relative to the mean, then guesses their score relative to the mean score for that specific item

---

###  08_prep_test.R

Sets up final model fitting and makes sure it is coded the same as the cross-validation. 

Run `Rscript 08_prep_test.R`

#### To do
- subject id 
- non cognitive items (including stratification variables)

---

### 09_build_full.R

Builds final models on 80%, validates on 20%. To test before running, in a debugjob node, run `SMOKE=1 THREADS=2 Rscript 09_build_full.R <model>`for each model you have. 

#### To do
- model names (x2)
- spec

To submit the full job, run `sbatch run_09.sh`
- run `Rscript check_time_09.R` to find walltime and set it. 
- set model names
- set `THREADS = 192 / number of models`

---

### 10_compare_full.R

Summarizes results of final model build. 

Run `Rscript 10_compare_full.R` after `09_build_full.R` is done. 

#### To do

- check that setup is the same as all previous scripts

#### What to look at

- basically the same as 07_compute_baseline.R
- base logloss and rmse is when the model guesses the most frequently occuring score
- pbase_rmse is when the model takes into account how the person performed on all other items relative to the mean, then guesses their score relative to the mean score for that specific item
- usually value logloss more than rmse as we care not only about the accuracy of the prediction, but more so the confidence of the model in it, as that will provide a better representation of a subject's latent cognitive score.
- for example: model A with low logloss coupled with moderate rmse will generally get more questions "wrong" compared to model B with moderate logloss and low rmse. however, A will be less confident about its wrong answers. since at the end of the day, we don't care as much about a subject's predicted score on a singular item, but rather their overall representation in the latent cognitive space, logloss is valued higher. 

---

### 11_latent_scores.R

Scores 100% of subjects with latent cognitive score using 80% fit model to maintain some sort of check. 

#### To do

- model names
- visit columns
- subject id

Use `check_time_11.R` to get time, then run `sbatch run_11.sh` with appropriate model list and walltime

#### What to look at

- outputs into `./model_output/final/latent_scores.csv`
- **`uni_theta`:** latent cognitive factor
- **`<model>_general`:** overall cognitive score
- **`<model>_S<number>`:** subfactor scores
- **`<model>_se`:** standard error

---

### 12_loadings.R

Inspects and visualizes loadings for bifactor models by creating heatmap charts (in `model_output/final/loadings_heatmap_<model>.png`). After inspection, factors can be named if desired. 

Run `Rscript 12_loadings.R`

#### To do:
- factor names
- factor list

#### What to look at

- items loading weakly on the general factor: could consider removing from the model
- items loading strongly on the general factor but weakly or even in the opposite direction on its subfactor. if many items are like this, the subfactor is potentially badly defined and it may be worth considering lowering the factor count.  

---

### 13_icc.R

Draws item characteristic curves for each item in each model. Curves are not comparable across models as their general factors are distinct. 

Run `Rscript 13_icc.R`

#### To do

- model list

#### What to look at

- **`icc_<model>.pdf`:** colours represent icc's at specific factor of -1, 0, +1 SD from mean. if only one line, that item loads only on the general factor

- **`icc_trace_<model>.pdf`:** response category curve where each line represents probability of each possible response for that value of general factor. the specific factor is held at 0 (mean) for bifactor models. 

- **`icc_overlay.pdf`:** icc's of each model's general factor overlaid with specific factor held at 0 (mean)

- review items with "strange" curves. refer to icc guide below

---

### 14a_vs_tests.R

Visualizes how each test score relates to cognitive functioning by plotting density, by group, and irt vs equipercentile graphs (in ./model_output/final/score_vs_tests)

It could be helpful to relate a cognitive or psychiatric test that was not in the model (ex: functional activities questionaire, neuropsychiatric inventory) as a check since it is out of model. if it generally scales in the correct direction, this means our model is valid! hooray :D

Run `Rscript 14a_vs_tests`.

#### To do:
- subject id
- visit code
- path to unbinned data
- chosen scoring model (based off of logloss and rmse)
- rows to be used
- visits to be used
- demographic items
- chosen tests to inspect
- select parts of each chosen test
- equate binned and raw items
- form items from selected parts for each chosen test

#### What to look at

- **`all_tests_one_scale.png`**: mean cognitive score at each test score, all plotted together. the test scores have been rescaled to have the same mean and standard deviation. the dot size represents the amount of rows in that mean.

- **`density_<test>.png`:** density graph of test vs cognitive score with a coloured log scale to represent number or rows in each test-cognitive score pairing. the red line is the mean cognitive score of rows at each test value

- **`bygroup_<test>.png`:** by group plot graph of test vs mean cognitive score with the size of dot representing the amount of rows in that mean. the grey bar represents rows within 1 sd of the mean cognitive score at that test score point while the black bar represents the 95% confidence interval (small for large groups, big for small groups). The confidence confidence assumes each row is independent but we treat each row as one person so this is a very optimistic metric. This plot can only be read from test score -> cognitive score. For the other direction, use `reverse_<test>.png`. 

- **`irt_vs_equipercentile_<test>.png`:** equipercentile vs irt prediction of test score in relation to the cognitive score. 
    - note: cdr_global will go in opposite directions because the equipercentile scoring has not been inverted. do not panic, this is normal. 

- **`reverse_<test>.png`:** by group graph that maps cognitive score to test score since the original bygroup plot cannot be read in both directions. 
---

<br>

## How to Read Item Characteristic Curves

<img width="253" height="258" alt="image" src="https://github.com/user-attachments/assets/75901a3e-35c7-4b2e-b26e-b7a326b59fa4" />
<img width="265" height="252" alt="image" src="https://github.com/user-attachments/assets/1af130b4-3772-4d75-a172-6eaa8b94838b" />

An item with large gaps between the ICC's for the different standard deviations of specific factors indicates that the specific factor plays a large part in how a subject performs on that item. On the other hand, if the curves are close together, that means the specific factors don't matter much and the items mainly depend on the general factor.

<br>

<img width="235" height="232" alt="image" src="https://github.com/user-attachments/assets/429806cb-2d1e-431f-8679-12cea6081887" />
<img width="256" height="243" alt="image" src="https://github.com/user-attachments/assets/400152da-a24b-4501-b4fc-3e0515d0dbea" />

An item with good discrimination has a clearer separation of "correct" and "incorrect" probabilities as the latent trait changes. However, a curve that gives similar probability for answering correctly as the latent trait changes could indicate that it has more trouble differentiating different levels of cognitive functioning. In other words, the slope of the curve does not undergo an "abrupt" change which is necessary for good discrimination. 

<br>

<img width="235" height="268" alt="image" src="https://github.com/user-attachments/assets/5205b798-93e6-4783-8c04-e66b2226155b" />

For polytomous response category curves, each response category has its own curve which represents the probability of it being the response as the latent trait changes. Generally, each category's curve will peak at a different point, visualizing how likely each response is for a polytomous item. 


<img width="238" height="262" alt="image" src="https://github.com/user-attachments/assets/13150657-bbb3-4f4e-ba76-2a3c443b2dfd" />

For dichotmous response category curves, it appears as the classic 2PL curve with two curves: one representing an incorrect (0) answer, while the other represents correct (1). As the probability of answering 0 decreases and the latent score increases, so does the probability of answering 1. 

<br>

## Sources

### Big papers and textbooks

* Embretson, S. E., & Reise, S. P. (2000). *Item response theory for psychologists*. Lawrence Erlbaum Associates. https://doi.org/10.4324/9781410605269

* Hambleton, R. K., & Swaminathan, H. (1985). *Item response theory: Principles and applications*. Springer. https://doi.org/10.1007/978-94-017-1988-9

* Lord, F. M. (1980). *Applications of item response theory to practical testing problems*. Routledge. https://doi.org/10.4324/9780203056615

* Reckase, M. D. (2009). *Multidimensional item response theory*. Springer. https://doi.org/10.1007/978-0-387-89976-3

* Samejima, F. (1969). Estimation of latent ability using a response pattern of graded scores. *Psychometrika*, *34*(Suppl. 1), 1–97. https://doi.org/10.1007/BF03372160

* Samejima, F. (1972). *A general model for free-response data* (Psychometrika Monograph No. 18). Psychometric Society.

* van der Linden, W. J., & Hambleton, R. K. (Eds.). (1997). *Handbook of modern item response theory*. Springer. https://doi.org/10.1007/978-1-4757-2691-6

---

### Applications of IRT

* Crane, P. K., Narasimhalu, K., Gibbons, L. E., Mungas, D. M., Haneuse, S., Larson, E. B., Kuller, L., Hall, K., & van Belle, G. (2008). Item response theory facilitated cocalibrating cognitive tests and reduced bias in estimated rates of decline. *Journal of Clinical Epidemiology*, *61*(10), 1018–1027.e9. https://doi.org/10.1016/j.jclinepi.2007.11.011

* Dorans, N. J. (2000). Equating health status measures with item response theory. *Medical Care*, *38*(9, Suppl.), II87–II98. https://doi.org/10.1097/00005650-200009002-00008

---

### IRT tutorials

* Chalmers, R. P. (2015). *Multidimensional item response theory workshop in R: Day 1* [Workshop slides]. GitHub. https://philchalmers.github.io/mirt/extra/mirt-Workshop-2015_Day-1.pdf

* Smyth, R. (n.d.). *Item response theory for polytomous items* [Lab handout]. Faculty of Health Sciences, Western University. https://www.uwo.ca/fhs/tc/labs/12.PolytomousIRT.pdf

* Zein, R. A., & Akhtar, H. (2024). Getting started with the graded response model: An introduction and tutorial in R. *International Journal of Psychology*, *60*(1), Article e13265. https://doi.org/10.1002/ijop.13265



# AI Usage Disclosure
Parts of this repository were developed with help from Claude and Google Gemini
- drafting scripts, debugging, testing for edge cases


<br>


