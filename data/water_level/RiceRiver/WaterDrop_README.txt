READ ME for US-RRC Water Drop Analysis data set
Author: Lisa Haber
Data contributors: Lisa Haber, Ron Lopez, Mindy Priddy, Lauren Wick
Date: Sept 16, 2026
AmeriFlux site URL: https://ameriflux.lbl.gov/sites/siteinfo/US-RRC

Files included in Water Drop folder with brief description:

"RRC_JRP_Nile_NAVD88Transform_20260904.csv": Time series of water height from James River Pier, located on main stem James River just outside of
tidal Kimages Creek (where lateral flux monitoring station is being installed). The time series covers 2021-01-21 to 2026-07-31 but there are a 
few gaps throughout(including the big gap in 2024-2025). Last column in data set is the NAVD88 transformation - "WaterLevel_NAVD88".

The x-y coordinates for the Pier Nile sensor are: Lat: 37 19 30.69818 Lon: 77 12 15.44123
Note that these are coordinates for the NGS benchmark on the Pier, which is ~3 feet away from actual Nile sensor.

"USRRC_WAS_porewater_sampling_20240628.csv": RTK GPS coordinates for plant survey transect collected by NASA SARP students in 2024 inside the 
marsh's EC tower footprint (i.e. northern area of marsh). Reference datum/geographic coordinate system for points is WGS 1984.

"OPUS_solution_benchmark_EmlidReach3.pdf" and "OPUS_solution_benchmark_TrimbleR12.pdf": These are our OPUS solutions for Jim's reference. 
These were both 4+ hour static GPS observations using both Trimble R12 and Emlid Reach 3 receivers, spaced about 1 week apart. The observations 
were differentially corrected using NGS OPUS, and the two solutions we got back were extremely close, but rather than averaging, we used the 
Emlid solution as uncertainty was slightly lower, and Ron does not trust the R12 as well. The NAVD88 elevations of the benchmark are also in 
those files. Lauren, Ed, and Ron measured the offset between the benchmark and the Nile Base, so Lauren had the Nile elevation NAVD88 and 
was able to transform the Nile water level data.
