# Effects of Environmental Drivers Across Ecological Scales

This working group was part of the [LTER Network's](https://lternet.edu) first cohort of the [Synthesis Skills for Early Career Researchers](https://lter.github.io/ssecr/) course.

### Investigators
[Bethany L. Williams](https://orcid.org/0000-0002-0899-5132), [Jeremy A. Collings](https://orcid.org/0000-0003-0263-7171), [Allison Case](https://orcid.org/0009-0003-0413-2297), [Sierra B. Perez](https://orcid.org/0000-0002-7279-3201), [Joey Krieger Lodge](https://orcid.org/0009-0003-3296-1316), [Evald Maceno](https://orcid.org/0009-0001-2873-4466), [Zachary Feiner](https://orcid.org/0000-0001-7880-0778)

## Project Description

We synthesized long-term (≥5 year) datasets to test the effects of compound global change stressors (temperature, dissolved oxygen (DO)) in fishes at different ecological scales (individual (body size), population (abundances), and community (species richness) at sites across the continental United States. This study provides baselines expectations of how temperature and DO individually and interactively impact North American fishes across ecological scales in the era of global change. 

## Repository Structure

```
seecr-driver-scales/
|
├── 1_Data_and_Harmonization/
|   ├── intermediate_scripts/                  
|   |   ├── 00_intermediate_NETWORK_SITE.R    # Downloads/harmonizes fish and environmental dataset(s) for a site (one script per site)
|   |   |                                     # * IMPORTANT NOTE: Due to new authentication requirements, both EDI and NEON data require API keys
|   |   |                                     # ** IMPORTANT NOTE: NEON scripts will download the most recent data release
|   |   └── 01_intermediate_harmonize.R       # Combines cleaned datasets from across all sites     
|   ├── functions.R                           # Functions used in intermediate_scripts
|   ├── processing_harmonized.R               # Data harmonizing script (used for final analysis)
|   └── quick_harmonization.R                 # Quick and dirty harmonization script
|
├── 2_Models/
|   ├── Stan_Scripts/      # Stan code for Bayesian modeling
|   └── model_fitting/     # Scripts for fitting models at individual, population, and community levels
|
├── 3_Posthoc_Analyses/
|   ├── overlapspecies_comparison.R      # Comparison of a species response across sites
|   ├── site_exploration.R               # Effect of site specific factors
|   ├── species_exploration.R            # Effect of species specific traits
|   └── species_exploration_marg.R       # Effect of species specific traits on marginal effects
|
└── 4_Miscellaneous/      # Miscellaneous data viz scripts & output
```
Notes:\
\* To set up API keys in R prior to running scripts, refer to [EDI](https://docs.ropensci.org/EDIutils/articles/evaluate_and_upload.html) and [NEON](https://www.neonscience.org/resources/learning-hub/tutorials/api-token-setup) documentation.\
\** To download only the NEON data used in this analysis (through 2024), add `release = "RELEASE-2025"` to `neon_download()` function.

## Data Sources

Note that sites not listed in the table below but included in `1_Data_and_Harmonization/intermediate_scripts/` (e.g., LTER MCR, NEON CARI, etc.) were initially evaluated for their suitability for this study, but were excluded because they did not meet data requirements at the time of evaluation (e.g., insufficient dataset length, lack of environmental data). 

| Network | Site code | Site name | Data source (DOI) | 
| ------------- | ------------- | ------------- | ------------- |
|NEON| ARIK  | Arikaee River | [10.48443/ap3d-rp07](http://doi.org/10.48443/ap3d-rp07) |
|NEON| HOPB | Lower Hop Brook | [10.48443/ap3d-rp07](http://doi.org/10.48443/ap3d-rp07) |
|NEON| LEWI | Lewis Run NEON | [10.48443/ap3d-rp07](http://doi.org/10.48443/ap3d-rp07) |
|NEON| MAYF | Mayfield Creek  | [10.48443/ap3d-rp07](http://doi.org/10.48443/ap3d-rp07) |
|NEON| MCDI | McDiffett Creek |[10.48443/ap3d-rp07](http://doi.org/10.48443/ap3d-rp07) |
|NEON| POSE | Posey Creek | [10.48443/ap3d-rp07](http://doi.org/10.48443/ap3d-rp07) |
|NEON| PRIN | Pringle Creek |[10.48443/ap3d-rp07](http://doi.org/10.48443/ap3d-rp07) |
|NEON| WALK | Walker Branch |[10.48443/ap3d-rp07](http://doi.org/10.48443/ap3d-rp07) |
|NPS| HTLN | Heartland Inventory & Monitoring Network | [10.57830/2303237](https://doi.org/10.57830/2303237)| 
|LTER| NTL | Northern Temperate Lakes LTER |Fish (abundance): [10.6073/pasta/ce6129fe4a58ade1fc717d301e7ef9fb](http://doi.org/10.6073/pasta/ce6129fe4a58ade1fc717d301e7ef9fb); Fish (length): [10.6073/pasta/956986ea322fb8d9de57c66e018136e8](http://doi.org/10.6073/pasta/956986ea322fb8d9de57c66e018136e8); Environmental: [10.6073/pasta/be287e7772951024ec98d73fa94eec08](https://doi.org/10.6073/pasta/be287e7772951024ec98d73fa94eec08)|
|LTER| SBC | Santa Barbara Coastal LTER | Fish: [10.6073/pasta/ff9a71788471df002469598b432f3cae](https://doi.org/10.6073/pasta/ff9a71788471df002469598b432f3cae); Environmental: [10.6073/pasta/c43e00b14e8ad27efef598323039220a](https://doi.org/10.6073/pasta/c43e00b14e8ad27efef598323039220a) |
|UCD| SUMA | Suisun Marsh | [10.6073/pasta/8e83d00acabe9754bf87d39f7e18e476](http://doi.org/10.6073/pasta/8e83d00acabe9754bf87d39f7e18e476) |
|USGS| ERIE | Lake Erie |[10.5066/P1YPU5VN](https://doi.org/10.5066/P1YPU5VN) |
|LTER| VCR | Virginia Coastal Reserve LTER |Fish (2012-2018): [10.6073/pasta/b952f894474a3cde15a9ae8a76ef87f4](https://doi.org/10.6073/pasta/b952f894474a3cde15a9ae8a76ef87f4); Fish (2019-2024): [10.6073/pasta/a1d3b49f7f9da60e97a7c3155df45531](https://doi.org/10.6073/pasta/a1d3b49f7f9da60e97a7c3155df45531); Enviromental: [10.6073/pasta/2bd65ce4cd152eb069f510d12a19520d](https://doi.org/10.6073/pasta/2bd65ce4cd152eb069f510d12a19520d)|

## Supplementary Resources

LTER Scientific Computing Team [website](https://lter.github.io/scicomp/) & NCEAS' [Resources for Working Groups](https://www.nceas.ucsb.edu/working-group-resources)
