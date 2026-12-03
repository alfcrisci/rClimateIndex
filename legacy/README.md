# Legacy code (before version 0.2.0)

Original scripts and data of rClimateIndex, kept for reference. They are not
part of the package build.

- `read_esrl_data.R`: regional monsoon indices (Webster-Yang, Australian,
  South Asian, Dynamic Indian, East Asian-Western North Pacific), IOD and
  Mediterranean SST indices computed from NCEP/DOE Reanalysis 2 and OISST via
  OPeNDAP. It relies on retired packages (`ncdf`, `rgdal`, `rts`) and on the
  old esrl.noaa.gov addresses.
- `betti_utils.r`: AMO and NAO readers and utilities.
- `data/`, `data_csv/`: indices and Tuscany series computed in the past
  (xts objects in RDS files).
- `README_old.md`: original README.
