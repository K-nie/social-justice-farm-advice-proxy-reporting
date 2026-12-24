# Proxy reporting shapes gender gaps in farm advice in four sub-Saharan African countries

Code and result tables for the paper of the same title by Benjamin Narh-Madey, Eric Boateng, Benjamin Aboagye Danso, Caroline Anipah, Enoch Yeboah, Ernest Amanor Larbi, Ronke Justina Komolafe and Fatimah Von Abubakari.

The paper uses household panel surveys from Nigeria, Malawi, Uganda and Tanzania, which list the household members who received farm advice, together with Ethiopia (self-reported holder contact) and Ghana (household contact). It shows that the sex of the member who answered the plot questions changes which members are reported as advice recipients.

## Contents

```
code/R/            R scripts, run in order by run_all.R
code/build_supplementary_data.py   combines the result tables into Supplementary_Data_1.xlsx
tables/            result tables written by the scripts (CSV) and the tables for the paper (JSON)
figures/           figures written by 18_figures.R
supplementary/     Supplementary_Data_1.xlsx
```

| Script | What it does |
|---|---|
| 00_setup.R | paths, packages, estimators and shared helpers |
| 01–05 | read and link the Nigeria, Malawi, Uganda, Tanzania and Ethiopia surveys |
| 06_ghana.R | Ghana household contact by the sex of the respondent (Table S20) |
| 07_households.R | household records, lineages and consecutive-round pairs |
| 08_gaps.R | gaps within and between households (Tables S4–S6, S10, S19; Fig. 2) |
| 09_respondent.R | respondent effects and switches (Tables 2, S14, S21; Figs. 3–4) |
| 10_lists.R | recipient-list checks (Tables 1, S1–S3, S15) |
| 11_channels.R | channels and Nigeria regions (Tables S8, S13; Figs. 5–6) |
| 12_ethiopia.R | Ethiopia holders (Table S9; Fig. 7) |
| 13_poverty_assets.R | asset index against consumption poverty (Table S18) |
| 14a_rainfall_data.R, 14_rainfall.R | CHIRPS season totals and rainfall interactions (Table S11; Fig. S2) |
| 15_advice_practice.R | Nigeria advice and practice (Table S12; Fig. S3) |
| 16_inference.R | q-values, minimum detectable effects, conditional logit, balanced panels (Tables S7, S16, S17) |
| 17_tables.R | Tables 1, 2 and S1–S21 as JSON |
| 18_figures.R | Figs. 1–7 and S1–S3 |

## Data

The survey data cannot be redistributed under their terms of use. Download them from the providers and place them under `data/raw/` beside the `paper2` folder, in these subfolders:

| Folder | Survey | Source |
|---|---|---|
| nigeria/ghsp_w2 … ghsp_w5 | Nigeria General Household Survey–Panel, 2012/13, 2015/16, 2018/19, 2023/24 | World Bank Microdata Library |
| malawi/ihps | Malawi Integrated Household Panel Survey, 2010, 2013, 2016, 2019 | World Bank Microdata Library |
| uganda/unps_2010 … unps_2018 | Uganda National Panel Survey, 2010/11, 2011/12, 2013/14, 2018/19 | World Bank Microdata Library |
| tanzania | Tanzania National Panel Survey, sex-disaggregated extended panel, 2019/20 | World Bank Microdata Library |
| ethiopia/ess1_2011 … ess4_2018 | Ethiopia Socioeconomic Survey, 2011/12 to 2018/19 | World Bank Microdata Library |
| ghana/gsps | Ghana Socioeconomic Panel Survey, waves 1 and 3 | Economic Growth Center, Yale University |
| spatial/chirps | CHIRPS v2.0 monthly Africa totals, 2009–2024 (chirps-v2.0.YYYY.MM.tif.gz) | Climate Hazards Center, UC Santa Barbara |

Each script names the files it reads.

## Running

From the `paper2` folder:

```
Rscript code/R/run_all.R
python code/build_supplementary_data.py tables supplementary/Supplementary_Data_1.xlsx
```

A full run takes about six minutes on a laptop. Intermediate files go to `data_processed/`, which is not shared. Software versions are in `sessionInfo.txt`.

Estimates are linear probability models with fixed effects, survey weights and standard errors clustered by enumeration area (`fitv` in 00_setup.R).

## Licence

Code: MIT (see LICENSE). Result tables and figures: CC BY 4.0.

## Citation

See CITATION.cff.
