This is the code I used to clean our dataset of NOIs (Notice of Intent to Litigate). Those seeking to sue their property insurer must submit an NOI before filing a lawsuit, which gives the insurer the opportunity to settle the claim before it goes to court.

The dataset was downloaded from the Florida Department of Financial Services, which maintains a database of all NOIs since July 1, 2021 when NOIs became required. You can download it from this link: https://piitil.myfloridacfo.gov/SearchNotice by clicking Search at the bottom and exporting results. I saved the file as `noi_21_26_broken.csv`.

The data/raw folder contains the NOI dataset, which includes the following fields:
- date of submission
- the insurer being sent the NOI
- up to 2,000 characters explaining the problem
- an attorney’s role on the case
- the attorney’s law group
- the address of the policyholder

The csv provided by the state is broken, so I repair it in `1_repairing_noi_csv.R`. I add more information about each NOI in `2_adding_noi_columns.R`, such as whether the NOI pertained to a personal or commercial property. I then use the NOI dataset to kick out a csv of interesting cases that might be worth following up on. This code is in `3_generate_noi_leads.R`.

There is a 4th bit of code that counts NOIs per insurer and per claim submitted to each insurer, but I've excluded that.

The code requires Tidyverse, Janitor, and some propietary functions contained in `fxns.R`. It runs on R version 4.5.1.