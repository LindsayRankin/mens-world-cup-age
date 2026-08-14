# mens-world-cup-age

# Men's World Cup Player's Age

------------------------------------------------------------------------

This was a small exploratory data analysis on whether there are any trends in older players being selected to men's World Cup squads.

-   Just for fun, World Cup bandwagon fan interest, to practice/expand a few skills (web scrapping for data and doing so with Claude AI assistance), and to form the basis for getting a website with projects up and running. I also ended up learning about quantile regression and creating animated graphs (specifically histograms). 

A main source of data was <https://www.worldcups.ai/data> © 2026 Joshua C. Fjelstul, Ph.D. published under [CC-BY-SA 4.0 license](https://creativecommons.org/licenses/by-sa/4.0/legalcode). Details of minor alterations and other data sources are explained further below in this README, as well as in the wcm_01\*.R code files.

# Files structure

------------------------------------------------------------------------

## Data folders

data_prepared contains the main prepared data file for analysis: dfsquads_final_1930_2026.rds

-   Also included for record-keeping is dfsquad_2026.rds because it was web scrapped from Wikipedia, which theoretically could change (though probably unlikely).

-   In-between preparation data files (i.e., those ending with \_\*.rds letters corresponding to their code files) produced at each data preparation step are not saved here, but could be recreated with the code and raw data.

All other data\_\* folders are raw data (data_worldcupsai, data_population, data_kaggle_fifa).

## Data preparation script files 

R scripts wcm_01\* (with ordered letters) documents the process of data preparation.

## Data analysis script files 

This was an exploratory project, and as such the analysis script files are left more like open notes rather than a clean presentation. See "Data analysis - polished or final version" below.

R script file wcm_02\*.R is messy initial analyses and poking around - leaving open notes.

R script file wcm_03\*.R is a built on wcm_02\*.R, still an exploratory analysis, but in a slightly more coherent, cleaner, approachable analysis.

R script file wcm_04\*.R is a quantile regression analysis that is both code and notes of learning about quantile regression. R script file wcm_04b\*.R is the learning and development of accompanying visualizations, in particular animated histograms of location shift and shape shift.

R script file wcm_05\*.R are quantile regression analyses of alternative explanations or possible relationships (including team appearances, population, FIFA ranking, and confederation).

## Data analysis - polished or final version

The final analysis code is available with its accompanying [blog/project write up](https://github.com/LindsayRankin/LindsayRankin.github.io/blob/main/projects/2026-07-09-m-world-cup-age/index.qmd).

-   The data file in that repo should always be an exact copy of the data file here (in case of any future changes)

## To pursue your own analyses

Use data_prepared/dfsquads_final_1930_2026.rds, and (if desired) see the code in the [blog write up repo](https://github.com/LindsayRankin/LindsayRankin.github.io/blob/main/projects/2026-07-09-m-world-cup-age/index.qmd) or start your own code.

# Important Data Limitations

------------------------------------------------------------------------

Some attempts were made to match the 2026 squads by player_id to the existing squad data from 2022 and prior years. However, as it was more of an 'exercise' than truly needed for any analyses planned at that time, it was not complete and there were still small numbers missed (probably 6).

Options:

1.  See if <https://www.worldcups.ai/data> updates their files for 2026. Delete the 2026 cases from dfsquads_final_1930_2026.rds and use the updated files.

2.  See wcm_01b_datascrape_2026.R and it's accompany file wcm_01c_messymatching_datascrape_player_id.R for more information as well as ideas for finding the last few matches.

Note some inconsistencies in family_name and given_name in the 2026 files compared to prior Fjelstul files, particularly noticed for South Korean players (identifying family vs given names); I used in 2026 data what I thought was the correct names. One minor birth_date correction found and documented in the data prep script.

The FIFA ranking data was acquired from a [Kaggle comment](https://www.kaggle.com/datasets/cashncarry/fifaworldranking/discussion/715112) and not otherwise checked/confirmed/verified. Just some quick preliminary analyses did not lead to any interesting findings worth pursuing further, so no further verification attempts were made with that data. Proceed with caution for the fifa\_\* variables.

Country population values from 2024 was used for 2026 as the closest available.
