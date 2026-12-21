# ardir
Calculate Alcohol Related Disease Impact (ARDI) in R. Pronounced "Ardy-Arr"

Using the pre-packaged data and functions in this package, we aim to bring a robust ARDI calculation down to a few dozen lines of easy to maintain code for epidemiologists with death data in hand.

# Workflow 
*current state*

Calculating ARDI is a multi-step process - one this package aims to make as painless and flexible as possible. Here are those steps:

![ARDI Calculation Flow Diagram](https://lucid.app/publicSegments/view/f0594624-f193-4705-9efc-ee0f18be9412/image.png)

## Prepare death data 
*(the small step)*

**Deaths** (1|✅): ARDI calculations require using your own death records - or aggregate tables. Required fields are (a) primary cause of death (hereafter CODs) ICD-10 codes (e.g. ACME), (b) ages, and (c) sex. As ARDI AAFs are sex- and age-specific, users must supply their own table; national data at this level of aggregation is only available through a restricted data request. (*Workgroup / author considering this for the future*).

**Alcohol-related CODs** (2|✅): Retrieve a table of ARDI CoDs from an online source using `fetch_ardi_cod_tbl()`. Use that table with `assign_ardi_cods()` to efficiently tag deaths based on their COD-, age-, and sex-specific case definitions. A few lines of code will add the ARDI CODs to each of your death records.

## Gather and calculate alcohol-attributable fractions.
*(the big step)*

**Direct AAFs** come from a table of literature sources and direct calculation using public health data.

**Literature AAFs** (3|✅) have been prepared in a machine readable table. Use `fetch_direct_aaf_tbl()` to get them. Literature AAFs can be replaced locally - e.g. some states may wish to calculate alcohol involvement in violent deaths (VDRS) or overdoses (SUDORS) using their local data; the literature AAF table is easy to modify.

**MVC AAFs** (4|✅) are pulled from NHTSA FARS, currently by using the [rfars](https://github.com/s87jackson/rfars) package. The MVC AAF table is pre-calculated and accessible to you using `get_mvc_aaf_tbl()`. If you need to refresh or modify it, use the `refresh_fars_person_tbl` or `make_mvc_aaf_tbl` functions. The `Can_cause_crash` function defines what crash positions (e.g. driver, cyclists, pedestrians) are allowed to "cause" a crash when their BAC - or imputed BAC - is above 0.08.

**Indirect AAFs** must be calculated using (a) prevalence data on low, medium, and high drinking habits and (b) risk ratios (almost always increased risk) of drinking a table of literature sources. 

**Prevalence** (5|⚠️) data on alcohol consumption habits is drawn from the Behavior Risk Factor Surveillance Survey (BRFSS). The table works, but is using currently using highly simplified alcohol consumption prevalance data from the BRFSS aggregate API. BRFSS average daily alcohol consumption should be scaled up so total reported consumption = 73% of NIAAA per capita alcohol sales- 73%, not 100%, to account for spillage, waste, non-resident purchases, unrecorded consumtion, etc.; NIAAA rescale isn't included  (❌) yet. Prevalence needs improvement next. 

**Risk Ratios** (6|✅): Risk ratios, drawn from literature, can be downloaded and pivoted using `fetch_rr_wide_tbl` and `pivot_rr_tbl_long`. (*Many citations are old; workgroup / author considering light revisions*).

## Combine and report!

Lastly, the direct (7|✅) & indirect (8|✅) AAFs are combined into a single AAF table (9|✅), flattened to a single number (most often between 0 and 1), and applied to the death records (10|✅). These death records are then yours to aggregate any number of ways - by direct or indirect causes, by groups of CODs, in total, etc.  (*Works, but a little awkward in code. MDF to revise*; *Some helper functions - or maybe just vignettes - may be helpful for most common tables*).

*Status icons: ✅ ok / ready | ⚠️ WIP | ❌ Not working*
*([more icons here](https://gist.github.com/rxaviers/7360908)]*

# Relevant URLs:
- [CDC ARDI](https://www.cdc.gov/alcohol/ardi/) - has been (temporarily we hope) removed
- [ARDI Announcements](https://www.cdc.gov/alcohol/ardi/announcement.html) - still exists, good citations
- [ARDI Methods](https://www.cdc.gov/alcohol/ardi/methods.html) - Includes links to announcements, methods, alcohol-related ICD-codes, FAQ, glossary
- [ARDI Custom Data User Manual / Sample Code](https://stacks.cdc.gov/view/cdc/251660) - ([direct link](https://stacks.cdc.gov/view/cdc/251660/cdc_251660_DS1.pdf) to PDF may work)
- [NIAAA costs](https://www.niaaa.nih.gov/sites/default/files/surveillance-report121.pdf?utm_campaign=Bundle&utm_medium=referral&utm_source=Bundle) - Per Capita Alcohol
Consumption: National, State, and Regional Trends, 1977–2022 (pub Aug 2024)

# Articles
- [Esser et al. (2022)](https://pubmed.ncbi.nlm.nih.gov/35040769/) - Central article on general method.
- More to come...

# Background
Background paragraph here about the CSTE subcommittee and the sunset (temp we hope) of the Alcohol team. SAS to R, etc.
