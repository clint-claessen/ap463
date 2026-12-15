# Original data sources (input of `main_data.R`)

| File | Source | Included |
|---|---|---|
| `poppa_integrated.rds` | POPPA, waves 2018 and 2023. Harvard Dataverse, https://doi.org/10.7910/DVN/RMQREQ (licence CC0) | yes |
| `data_ipod.RData` | IPOD, version 2. Harvard Dataverse, https://doi.org/10.7910/DVN/PE8TWP (licence CC0) | yes |
| `partyfacts-external-parties.csv` | Party Facts, downloaded on 13 April 2025 from https://partyfacts.herokuapp.com/download/external-parties-csv/ (licence CC0). The online file changes over time, so the version used is included. | yes |
| `Dataset_Personalization of Politics Expert Survey (PoPES) 1985-2016_v1-0-0.xlsx` | PoPES, version 1.0.0. GESIS, https://doi.org/10.7802/2550 (free access, no registration) | no: download it and save it here under this name |

V-Dem and V-Party are not in this folder: `main_data.R` reads them from the vdemdata R package, version 16.0 (see the main README).

`main_data.R` checks the files against these MD5 checksums and warns if a file differs:

```
f4c935535f7e39f44f6017982bff0aec  poppa_integrated.rds
160462137a4979f43d1a269c0cc7d6b0  data_ipod.RData
6b48593258cdb1d080aad8121eb55435  partyfacts-external-parties.csv
bca7ed7021518f5d5879ef6657beba1a  Dataset_Personalization of Politics Expert Survey (PoPES) 1985-2016_v1-0-0.xlsx
```
