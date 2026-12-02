# Data in Nalley & Moore "Post-fire landscapes reshape the mating behaviors of dragonflies"

This folder contains four CSV files. The structure and variables of each dataset are described below.

- [behavior_dat.csv](#behavior_datcsv)
- [bodytemp_dat.csv](#bodytemp_datcsv)
- [habitat_dat.csv](#habitat_datcsv)
- [bodysize_dat.csv](#bodysize_datcsv)

---

## behavior_dat.csv

**Description:** Behavioral observations of dragonflies conducted during the summer of 2023 in the Southern Rocky Mountains of Colorado and Wyoming at sites burned by wildfire and at unburned sites.

**Rows:** 3850, excluding the header. Each row corresponds to a single behavioral observation.

**Columns:** 18. *date, fire, sitetype, sitename, latitude, longitude, obs_location_id, time, decimaltime, family, genus, genus_species, focal_id, m_wing_color, behavior, duration_seconds, interaction_type, opponent_species*

**Missing values:** NA indicates non-applicable values for *duration_seconds*, *interaction_type*, and *opponent_species* when *behavior* is not a defensive interaction.

### Variable descriptions

**`date`:** date of observation (YYYY-MM-DD).

**`fire`:** identifier for the wildfire associated with a given burned or unburned site. Burned and unburned sites sharing the same identifier fall within the same wildfire area.

**`sitetype`:** two-level categorical variable describing the burn status of a site:

-   “Burned” = site burned by wildfire
-   “Unburned” = site not burned by wildfire

**`sitename`:** name of the study site.

**`latitude`:** site latitude in decimal degrees (WGS84).

**`longitude`:** site longitude in decimal degrees (WGS84).

**`obs_location_id`:** composite identifier combining the observation date, site name, and observation location around the pond. Observations from the same location within a site on the same date share an identifier.

**`time`:** start time of a 10-minute observation session (24-hour clock format, Mountain Daylight Time).

**`decimaltime`:** continuous variable corresponding to the start time of a 10-minute observation session, with 24-hour clock format converted to decimal hours (e.g., 10:30 = 10.50).

**`family`:** taxonomic family of the focal individual.

**`genus`:** taxonomic genus of the focal individual.

**`genus_species`:** species-level taxonomic identity (genus and species epithet, separated by an underscore) of the focal individual.

**`focal_id`:** individual identifier assigned within a date-site-observation location. Because individuals were not marked, IDs are approximate and may not consistently distinguish unique individuals. Numeric suffixes (e.g., VM_2) indicate individuals that were confirmed in the field as distinct.

**`m_wing_color`:** binary categorical variable indicating whether males of the focal individual’s species exhibit any melanin wing color:

-   “y” = yes (present)
-   “n” = no (absent)

**`behavior`:** categorical variable describing the observed behavior of the focal individual:

-   “D” = defensive interaction (territorial fight)
-   “HP” = hovering/patrolling (in flight)
-   “PE” = perching

**`duration_seconds`:** continuous variable corresponding to the duration (seconds) of a defensive interaction.

**`interaction_type`:** two-level categorical variable indicating whether a defensive interaction was between individuals of the same species or different species:

-   “Interspecific” = individuals belong to different species
-   “Intraspecific” = individuals belong to the same species

**`opponent_species`:** species-level taxonomic identity (genus and species epithet, separated by an underscore) of the individual engaged in a defensive interaction with the focal individual.

------------------------------------------------------------------------

## bodytemp_dat.csv

**Description:** Body temperature measurements of dragonflies taken in the field using a FLIR® E54 thermal camera during the summer of 2023 in the Southern Rocky Mountains of Colorado and Wyoming at sites burned by wildfire and at unburned sites.

**Rows:** 91, excluding the header. Each row corresponds to body temperature measurements of an individual dragonfly in a thermal image.

**Columns:** 17. *date, fire, sitetype, sitename, latitude, longitude, obs_location_id, time, decimaltime, image_id, focal_id, family, genus, genus_species, m_wing_color, bodytemp_mean_c, bodytemp_max_c*

### Variable descriptions

**`date`:** date of observation (YYYY-MM-DD).

**`fire`:** identifier for the wildfire associated with a given burned or unburned site. Burned and unburned sites sharing the same identifier fall within the same wildfire area.

**`sitetype`:** two-level categorical variable describing the burn status of a site:

-   “Burned” = site burned by wildfire
-   “Unburned” = site not burned by wildfire

**`sitename`:** name of the study site.

**`latitude`:** site latitude in decimal degrees (WGS84).

**`longitude`:** site longitude in decimal degrees (WGS84).

**`obs_location_id`:** composite identifier combining the observation date, site name, and observation location around the pond. Observations from the same location within a site on the same date share an identifier.

**`time`:** time of day when the thermal image was taken (24-hour clock format, Mountain Daylight Time).

**`decimaltime`:** continuous variable corresponding to the time of day when the thermal image was taken, in decimal hours (Mountain Daylight Time; e.g., 10:30 = 10.50).

**`image_id`:** identifier for the thermal image used to measure the focal individual’s body temperature. Alphabetic suffixes (e.g., FLIR100B) distinguish individuals within the same thermal image.

**`focal_id`:** individual identifier assigned to each focal dragonfly. Measurements from different thermal images of the same individual share an identifier.

**`family`:** taxonomic family of the focal individual.

**`genus`:** taxonomic genus of the focal individual.

**`genus_species`:** species-level taxonomic identity (genus and species epithet, separated by an underscore) of the focal individual.

**`m_wing_color`:** binary categorical variable indicating whether males of the focal individual’s species exhibit any melanin wing color:

-   “y” = yes (present)
-   “n” = no (absent)

**`bodytemp_mean_c`:** continuous variable corresponding to the mean surface temperature (°C) of the focal individual’s thorax.

**`bodytemp_max_c`:** continuous variable corresponding to the maximum surface temperature (°C) of the focal individual’s thorax.

------------------------------------------------------------------------

## habitat_dat.csv

**Description:** Measurements of aquatic vegetation cover and microhabitat temperature at sites burned by wildfire and from unburned sites surveyed during the summer of 2024 in the Southern Rocky Mountains of Colorado and Wyoming. Microhabitat temperatures were recorded HOBO® pendant temperature loggers.

**Rows:** 13634, excluding the header. Each row corresponds to a microhabitat temperature measurement.

**Columns:** 12. *date, fire, sitetype, sitename, latitude, longitude, prop_area_veg, logger_id, time, decimaltime, structure, temperature*

### Variable descriptions

**`date`:** date of temperature measurement (YYYY-MM-DD).

**`fire`:** identifier for the wildfire associated with a given burned or unburned site. Burned and unburned sites sharing the same identifier fall within the same wildfire area.

**`sitetype`:** two-level categorical variable describing the burn status of a site:

-   “Burned” = site burned by wildfire
-   “Unburned” = site not burned by wildfire

**`sitename`:** name of the study site.

**`latitude`:** site latitude in decimal degrees (WGS84).

**`longitude`:** site longitude in decimal degrees (WGS84).

**`prop_area_veg`:** continuous variable corresponding to the proportion of the pond or lake area covered by aquatic vegetation (0–1). All observations from the same site share a value.

**`logger_id`:** unique identifier for a HOBO® pendant temperature logger.

**`time`:** time of day when a microhabitat temperature measurement was logged (24-hour clock format, Mountain Daylight Time).

**`decimaltime`:** continuous variable corresponding to the time of day when the microhabitat temperature measurement was logged, in decimal hours (Mountain Daylight Time; e.g., 10:30 = 10.50).

**`structure`:** categorical variable describing the type of structure within a dragonfly mating territory where the temperature logger was placed during a site visit:

-   “Branch” = live woody vegetation extending above the shoreline (e.g., tree or bush branches)
-   “Ground” = ground surface (e.g., rocks, soil)
-   “Log” = fallen woody material (e.g., dead branches or trunks)
-   “Reed” = emergent vegetation rooted in or adjacent to water and extending above the water surface (e.g., sedges, rushes, cattails)

**`temperature`:** continuous variable corresponding to the microhabitat temperature (°C) recorded by the logger.

------------------------------------------------------------------------

## bodysize_dat.csv

**Description:** Body length and mass measurements of dragonflies collected during the summer of 2024 in the Southern Rocky Mountains of Colorado and Wyoming at sites burned by wildfire and at unburned sites.

**Rows:** 297, excluding the header. Each row corresponds to an individual dragonfly.

**Columns:** 16. *date, fire, sitetype, sitename, latitude, longitude, decimaltime, image_id, family, genus, genus_species, m_wing_color, stage, sex, mass_mg, bodylength_mm*

### Variable descriptions

**`date`:** date of collection (YYYY-MM-DD).

**`fire`:** identifier for the wildfire associated with a given burned or unburned site. Burned and unburned sites sharing the same identifier fall within the same wildfire area.

**`sitetype`:** two-level categorical variable describing the burn status of a site:

-   “Burned” = site burned by wildfire
-   “Unburned” = site not burned by wildfire

**`sitename`:** name of the study site.

**`latitude`:** site latitude in decimal degrees (WGS84).

**`longitude`:** site longitude in decimal degrees (WGS84).

**`decimaltime`:** continuous variable corresponding to the time of day when the focal individual was collected in the field, in decimal hours (Mountain Daylight Time; e.g., 10:30 = 10.50).

**`image_id`:** unique identifier for the image used to measure the focal individual’s body length.

**`family`:** taxonomic family of the focal individual.

**`genus`:** taxonomic genus of the focal individual.

**`genus_species`:** species-level taxonomic identity (genus and species epithet, separated by an underscore) of the focal individual.

**`m_wing_color`:** binary categorical variable indicating whether males of the focal individual’s species exhibit any melanin wing color:

-   “y” = yes (present)
-   “n” = no (absent)

**`stage`:** life stage of the focal individual (“Adult”).

**`sex`:** sex of the focal individual (“M” = male).

**`mass_mg`:** continuous variable corresponding to the body mass (mg) of the focal individual.

**`bodylength_mm`:** continuous variable corresponding to the focal individual’s body length (mm) measured as the distance from the top of the head to the tips of the cerci.
