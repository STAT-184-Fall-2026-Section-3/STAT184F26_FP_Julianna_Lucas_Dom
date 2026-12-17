# STAT 184 Final Project - What Makes a Candy Popular?

## Data Story
What makes a candy popular, and is it related to what is inside of it? We combined three
sources into one dataset (`data/candy_master.csv`, 83 candies):

- **FiveThirtyEight Candy Power Ranking:** each candy's win percentage in
  head-to-head votes, sugar and price percentiles, and category (chocolate, fruity, nougat, etc.)
- **USDA FoodData Central:** sugar, fat, and sodium per 100 g (29 candies matched)
- **Google Trends:** weekly U.S. search interest in 2017, collected with `gtrendsR` (49 candies)

## Key Findings
1. **The two sugar measures roughly agree.** FiveThirtyEight's sugar percentile and
   USDA's sugar grams have a moderate positive relationship (Spearman ≈ 0.38).
2. **Fruity candies are the sweetest on average, but not consistently.** By category,
   fruity candies average over 60 g of sugar per 100 g and peanut/almond candies under
   50 g, with caramel, nougat, chocolate, and crisped rice/wafer candies in between
   (about 51–55 g). By candy, though, fruity candies sit at both extremes: Skittles has
   the most sugar (about 76 g) and Twizzlers among the least (about 40 g), while most
   chocolate candies cluster in the middle.
3. **Sugar doesn't explain popularity.** Sugar shows no relationship with win percentage
   (≈ −0.05), while fat (≈ 0.29) and sodium (≈ 0.36) show weak positive ones, pointing to
   rich peanut-and-chocolate candies like Reese's and Snickers.
4. **Searches are seasonal for some candies.** Interest is steady most of the year but
   spikes around Halloween, especially for seasonal candy like candy corn, while fruity
   candy is searched steadily year-round.

## Repository Structure

### Top level
| File | Description |
|---|---|
| `README.md` | Project overview, data story, key findings, and checklist |
| `final_project_report.qmd` | Quarto source for the final report |
| `final_project_report.pdf` | Rendered final report |
| `apa7.csl`, `MLA9.csl` | Citation style files used by the report |
| `EvaluationTemplate.qmd`, `ExampleReport.pdf` | Course template and example report |

### `code/`: R scripts
| File | Description |
|---|---|
| `clean_candy_power.R` | **Step 1.** Cleans FiveThirtyEight's Candy Power Ranking data (one row per candy per category) |
| `clean_candy_nutrition.R` | **Step 2.** Builds one USDA nutrition table with one row per candy (per 100 g) |
| `candy_master.R` | **Step 3.** Joins FiveThirtyEight, USDA, and Google Trends data into `candy_master.csv` |
| `new_sugar_grams_vs_sugar_percent.R` | Research Question 1: sugar percentile vs. USDA sugar grams |
| `third_research_question.R` | Research Question 3: win percentage vs. sugar, fat, and sodium |
| `fourth_research_question.R` | Research Question 4: Google search interest by category and over 2017 |

### `data/`: datasets
| File | Description |
|---|---|
| `candy-data.csv` | Original FiveThirtyEight Candy Power Ranking data (85 candies) |
| `candy_clean.csv` | Cleaned FiveThirtyEight data, one row per candy per category |
| `food.csv`, `nutrient.csv`, `food_nutrient.csv` | Raw USDA FoodData Central (SR Legacy) tables |
| `usda_candy_nutrition_100g.csv` | Cleaned USDA nutrition for 135 candies (per 100 g) |
| `clean_candy_trends_batched.csv` | Weekly 2017 Google Trends search interest, collected in batches |
| `candy_lookup.csv` | Record of how candy names were matched across the three sources |
| `candy_master.csv` | **Final combined dataset** (83 candies), used for all analysis |

## How to Reproduce
1. Open the project in RStudio so the working directory is the repo folder.
3. Google Trends is downloaded here: https://trends.google.com/trends/ by manually inputting the search terms from candy power.
4. USDA is downloaded here: https://fdc.nal.usda.gov/download-datasets and Candy power data is here: https://github.com/fivethirtyeight/data/tree/master/candy-power-ranking
5. Run the scripts in `code/` in order: `clean_candy_power.R` → `clean_candy_nutrition.R` → `candy_master.R`.
6. Render `final_project_report.qmd` to create the PDF report.

Required packages: `tidyverse`, `janitor`, `knitr`, `kableExtra`.

## Project Purpose

The purpose of this project is to explore what makes a candy popular and whether
popularity is related to what is in it. Using FiveThirtyEight's Candy Power Ranking,
USDA nutrition data, and Google Trends search data, we conducted an exploratory data
analysis of how a candy's sugar, fat, and sodium content and its category relate to how
often it wins head-to-head votes and how often people search for it. We also looked at
whether interest in different kinds of candy stays steady throughout the year or rises
around holidays.


## Project Guidelines 

I've provided the project guidelines as a checklist in this README. This means that your team can edit the copy of this README in your repo by placing an x inside of the square brackets at the start of each item (i.e., [x]). This will help your team keep track of what you've completed and what you have left to do.

- [x] Read through README
- [x] Find 1 or 2 other individuals who you want to work with and form a team. (NOTE: unless you have specifically been given permission to do so, __you may not work alone__. If you need help finding a team, reach out to Abby.)
- [x] Create a repo using this template repo. Name your repo `STAT184F26_FP_Name1_Name2_Name3` where `Name#` is replaced with the first names of each team member.
  - [x] The owner of the repo should be `Stat184-Fall-2026-Section-3`. 
- [x] Make sure that each team member has access to the repo.
- [x] Come up with a topic and set of research questions your team will explore.
- [x] Complete and submit your group's teamwork contract (available on Nov. 30th)
- [x] Make a plan for your work. You should get your data sources and initial work plan approved by the end of class on Friday, Dec. 4.
- [x] Locate appropriate data sources for your project.
  - [ ] Your main data source may __not__ be one that we used in class, nor be found in any R package, nor posted on Kaggle.com with accompanying analysis. Check out the following sources for inspiration:
    - [x] https://data.fivethirtyeight.com/
    - [ ] https://cmustatistics.github.io/data-repository/
  - [ ] You must have at least one supplementary data source to bring either more cases or more variables to your analysis.
- [x] Read in your data and perform any necessary data wrangling and cleaning.
- [ ] Conduct Exploratory Data Analysis.
- [ ] Prepare a reproducible report.
  - [ ] Use a QMD file; the output type is PDF.
  - [ ] The report should be well organized with section headings
  - [ ] Code should __only__ be found in a Code Appendix at the end for a PDF, not in the body of your report. Your code appendix should be entirely legible (not printed off the page of the PDF).
    - __TIP!__ The following code chunk can be added to a QMD file and will automatically build a section of code.
````
      ```{r codeAppend, ref.label=knitr::all_labels(), echo=TRUE, eval=FALSE}
      ```
````
  - [ ] State your research questions and explain them.
  - [ ] Describe the provenance of your data. That is, where did you get the data, who collected the data, for what purpose, who/what make up the cases.
  - [ ] Explain how your data meet the FAIR and/or CARE Principles.
  - [ ] Describe what attributes you'll focus your analysis on (mention if they are part of your data sets or if you created them out of your data sets).
  - [ ] Create multiple data visualizations (tables and figures) that assist both the team and readers in understanding the data.
    - [ ] Data visualizations should show a variety of your skills and geometries.
    - [ ] __Optional__: If your research question/data make sense to do so, try creating an advanced visualization (e.g., maps, networks).
    - [ ] Data visualizations should be appropriately sized--not too small and not too big.
    - [ ] Figures and Tables should have appropriate captions and appropriately cross-referenced in the body of your report.
    - [ ] Your team must produce at least one table that is *not* a display of raw data (no raw data should be present in the body of the report).
    - [ ] Your team must produce at least one plot/graph.
    - [ ] There should be narrative text helping readers to better understand what the visualization helps them to learn about the data and context.
  - [ ] Your report should narrative text (beyond explaining tables and figures) that explains the context and helps the reader make sense of what is going on.
  - [ ] __Optional:__ For those who want to challenge themselves further, feel free to include a section on using other statistical methods such as hypothesis testing, regression, ANOVA, or machine learning--see Chapter 18 of the Data Computing eBook.
  - [ ]  You should properly cite any work you reference (including data) according to your choice of citation style. I've included files for APA7 and MLA9 as part of this template. If you want to use a different citation style, you will need download the CSL file from the [Zotero Style Respository](https://www.zotero.org/styles/) and include it in your team's repo.
- [ ] Use GitHub to share changes and edits; there should be multiple commits to your repo.
  - [ ] Each team member must have at least two (2) commits in the repo's history.
  - [ ] There should be at must be at least one Pull Request that resulted in a successful merging of two branches.
  - [ ] One team member should create the Pull Request while a *different* team member should review and complete the Pull Request.
  - [ ] Ensure that I have access to your repo.
  - [ ] __Optional:__ Use the repo's Issues system to track and address any problems, core tasks, etc. 
- [ ] All code should be written according to a Style Guide of your choice. List this Style Guide as a code comment in your first code chunk.
  - __Possible Style Guides:__ There are several different coding Style Guides you can follow; here are a few. [The BOAST Style Guide](https://educationshinyappteam.github.io/Style_Guide/coding.html), [The Tidyverse Style Guide](https://style.tidyverse.org/), [Google's R Style Guide](https://google.github.io/styleguide/Rguide.html)
- [ ] Sign up for your Work-in-Progress Presentation (in-class, Dec. 2nd)
- [ ] Complete your Work-in-Progress Presentation (details below)
- [ ] Finalize your work and submit your report as a __PDF__ to the appropriate submission portal in Canvas by the deadline.
  - [ ] As a comment on your submission, include a link to your team's project repo.
- [ ] Each team member must complete their own copy of the Self & Peer Evaluations QMD file and upload the rendered file (HTML, PDF, or Word) to the appropriate submission portal in Canvas by the deadline (submission portal will not open until Finals Week).
