# ardir
Calculate Alcohol Related Disease Impact (ARDI) in R. Pronounced "Ardy-Arr"

# Notes / Current State:
Intro paragraph here about the CSTE subcommittee and the sunset (temp we hope) of the Alcohol team. SAS to R, etc.

Calculating ARDI is a multi-step process - one this package aims to make as painless and flexible as possible. Here are those steps:
![ARDI Calculation Flow Diagram](https://lucid.app/publicSegments/view/bdd46160-2c91-4e17-b8f9-5bfd4e908639/image.png){width=600 height=250}
Status: ✅ ok / ready | ⚠️ WIP | ❌ Not working | [more icons](https://gist.github.com/rxaviers/7360908)]


First, the easy step: **prepare your death data**.

1. ✅ **Deaths**: ARDI calculations require death records - or aggregate tables - that include: (a) primary cause of death (ACME) ICD-10 codes, (b) ages States need to bring their own 
2. ✅ **Alcohol-related CODs**: Retrieve a table of ARDI CoDs from an online source using fetch_ardi_cod_tbl(). Use that table with assign_ardi_cods() to efficiently tag deaths based on their COD-, age-, and sex-specific case definitions.

Next the hard step: **Gather and calculate** alcohol-attributable fractions.

**Direct AAFs** come from a table of literature sources:

3. **Direct AAFs**: Retrieve a table of direct AAFs (derived from literature) from an online source. 

**Indirect AAFs** must be calculated come from a table of literature sources

4. **Prevalence**: 
5. **Risk Ratios**:
6. **Indirect AAFs**
7. AAF Table
8. % Alcohol attributable per death

Lastly, **combine and report** as you like!

*MDF todo - could directly diagram from lucid*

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
