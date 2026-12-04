# Deportation-Data
Messy Data ICE Deportation Final Project

# Codebook: Detention Stays (Sheet 1)

Data dictionary for the **Detention Stays** dataset.

> **Note:** Summary statistics below are based on the **first 80,000 rows** only (n = 79,999), and some irrelevant rows were skipped.

## Contents

- [How to read this codebook](#how-to-read-this-codebook)
- [Demographic variables](#demographic-variables)
- [Case variables](#case-variables)
- [Facility variables](#facility-variables)
- [Outcome variables](#outcome-variables)
- [Summary stat variables](#summary-stat-variables)
- [Data cleaning variables](#data-cleaning-variables)

## How to read this codebook

| Column | Meaning |
|---|---|
| **Variable** | Column name in the dataset |
| **Description** | Plain-English description and technical notes |
| **Data type** | `numeric`, `character`, `date`, or `logical` |
| **Missing (n)** | Count of missing values out of 79,999 rows |
| **Summary** | Numeric: mean and SD. Character: number of unique values. Date: median |

"Processed data only" means the field was derived during processing and does not exist in the original source data.

---

## Demographic variables

| Variable | Description | Data type | Missing (n) | Summary |
|---|---|---|---:|---|
| `age_at_stay_book_in_approximate` | Approximate age in years at start of detention stay, calculated as the difference between birth year and year of detention stay book-in. Because birth date is not available, this value may be +/- 1 year of the individual's actual age; use caution when interpreting for individuals at the cusp of age groups, such as over/under 18 years. | numeric | 0 | mean 32.4, SD 10.6 |
| `age_at_stint_book_in_approximate` | Approximate age in years at start of detention stint, calculated as the difference between birth year and year of detention stint book-in. Same +/- 1 year caveat as above. | numeric | 0 | mean 32.5, SD 10.6 |
| `birth_year` | Birth year. | numeric | 0 | mean 1990, SD 10.6 |
| `case_threat_level` | Probably the removal case threat level based on conviction; sometimes also called "case threat level." Believed to correspond to the three levels in a [2011 ICE memorandum](https://www.ice.gov/doclib/news/releases/2011/110302washingtondc.pdf): **Level 1** = aliens convicted of "aggravated felonies" as defined in INA § 101(a)(43), or two or more crimes each punishable by more than one year (felonies); **Level 2** = aliens convicted of any felony or three or more crimes each punishable by less than one year (misdemeanors); **Level 3** = aliens convicted of crimes punishable by less than one year. When this field is missing, that is meaningful: it indicates ICE has no record of a criminal conviction. | numeric | 59,611 | mean 1.73, SD 0.84 |
| `citizenship_country` | Country of citizenship of noncitizen. | character | 0 | 172 unique |
| `ethnicity` | Essentially operates as a flag for Hispanic ethnicity. | character | 59,131 | 3 unique |
| `gender` | ICE determination of gender of individual. | character | 0 | 3 unique |
| `marital_status` | Marital status. | character | 280 | 6 unique |
| `most_serious_conviction_code` | MSC Charge Code / MSC NCIC Charge Code: the National Crime Information Center code corresponding to the "Most Serious Criminal Conviction" description. | character | 59,611 | 311 unique |
| `msc_charge` | Most Serious Conviction (MSC) Charge: the most serious criminal conviction that ICE has recorded for the individual. These appear to be standardized crime descriptions, likely drawn from the National Crime Information Center. | character | 59,611 | 311 unique |
| `religion` | ICE determination of religion. | character | 77,938 | 86 unique |

---

## Case variables

| Variable | Description | Data type | Missing (n) | Summary |
|---|---|---|---:|---|
| `apprehension_final_program_group` | Final Program Group. Always ICE in encounters and arrests; in removals and detentions we would expect it often to be CBP. | character | 1,696 | 2 unique |
| `bond_posted_amount` | Amount in USD of the bond that was posted. | numeric | 69,936 | mean 6,162, SD 8,936 |
| `bond_posted_date` | Date that bond was posted to be released from detention. | numeric | 69,936 | mean 44,628, SD 989 |
| `book_in_criminality` | Takes three values: whether an individual has at least one criminal conviction, no criminal convictions but at least one criminal charge, or no charges or convictions ("other immigration violator"). | character | 0 | 3 unique |
| `book_in_date_time_first` | Beginning of an individual's time in the **first** detention center of their stay (processed data only). | date | 0 | median 2022-10-21 |
| `book_in_date_time_last` | Beginning of an individual's time in the **last** detention center of their stay (processed data only). | date | 0 | median 2022-11-03 |
| `book_in_date_time_longest` | Beginning of an individual's time in the detention center where they spent the **longest** period during their stay (processed data only). | date | 0 | median 2022-10-24 |
| `book_out_date_time_first` | End of an individual's time in the **first** detention center of their stay (processed data only). Draws from the original field "detention book out date time." | date | 3 | median 2022-11-21 |
| `book_out_date_time_last` | End of an individual's time in the **last** detention center of their stay (processed data only). Draws from the original field "detention book out date time." | date | 37 | median 2022-12-05 |
| `book_out_date_time_longest` | End of an individual's time in the detention center where they spent the **longest** period during their stay (processed data only). Draws from the original field "detention book out date time." | date | 15 | median 2022-12-03 |
| `case_status` | Includes some information about case type and status, most likely as of the date the data was extracted. | character | 345 | 15 unique |
| `departed_date` | Date of actual departure or deportation from the United States. | date | 46,202 | median 2022-12-16 |
| `departure_country` | Country to which the individual was deported. | character | 46,253 | 170 unique |
| `entry_date` | Date of most recent entry into the United States. | date | 15,253 | median 2022-10-03 |
| `entry_status` | Unknown (no description provided in the source codebook). | character | 1,969 | 35 unique |
| `federal_court_circuit_of_confinement_first` | Federal circuit court of appeals encompassing the district in which the **first** detention facility of the stay is located. | numeric | 3,134 | mean 6.6, SD 2.48 |
| `federal_court_circuit_of_confinement_last` | Federal circuit court of appeals encompassing the district in which the **last** detention facility of the stay is located. | numeric | 1,717 | mean 6.48, SD 2.41 |
| `federal_court_district_of_confinement_first` | Federal district court encompassing the **first** detention facility of the stay. | character | 3,134 | 80 unique |
| `federal_court_district_of_confinement_last` | Federal district court encompassing the **last** detention facility of the stay. | character | 1,717 | 77 unique |
| `federal_court_district_of_confinement_longest` | Federal district court encompassing the **longest-held** detention facility of the stay. | character | 1,712 | 76 unique |
| `felon` | Flag indicating that ICE believes a person has an aggravated felony conviction; unclear whether this field is being used. | character | 53,655 | 4 unique |
| `final_charge` | ICE description of the ground of deportability or inadmissibility with which the noncitizen is charged; corresponds to the "final charge section" field, which contains the section of the Immigration and Nationality Act creating that charge. | character | 45,775 | 96 unique |
| `final_order_before_book_in` | Logical flag for whether the noncitizen had a final order of removal prior to detention, based on comparison of final order date and detention stay book-in date. | logical | 0 | mean 0.174 |
| `final_order_date` | Date of the final order of removal, meaning an order of removal that was either affirmed on appeal, not appealed, or issued without the involvement of an immigration judge (for example, in expedited removal). | date | 39,280 | median 2022-11-03 |
| `final_program` | The program associated with the arrest (not necessarily performed by ICE); the category of arrest. Key examples: the criminal alien program (arrests in prisons and jails), the 287(g) program (collaboration with a local agency), and border patrol. | character | 1,696 | 22 unique |
| `initial_bond_set_amount` | Amount in USD of the bond set by ICE or the immigration judge, more likely the immigration judge because ICE sets bond relatively rarely. | numeric | 69,947 | mean 6,251, SD 9,035 |
| `stay_book_in_date_time` | Beginning of a stay in detention: an individual's full period in detention from book-in to book-out, regardless of the number of transfers. | date | 0 | median 2022-10-21 |
| `stay_book_out_date_time` | End of a stay in detention, regardless of the number of transfers. When blank, the individual was still detained as of the date of extraction. | date | 38 | median 2022-12-06 |

---

## Facility variables

| Variable | Description | Data type | Missing (n) | Summary |
|---|---|---|---:|---|
| `city_first` | City of the **first** detention facility in a stay. | character | 3,136 | 233 unique |
| `city_last` | City of the **last** detention facility in a stay. | character | 1,718 | 187 unique |
| `city_longest` | City of the detention facility where the individual spent the **longest** period during a stay. | character | 1,713 | 192 unique |
| `county_first` | County of the **first** detention facility in a stay, identified based on latitude and longitude. | character | 3,136 | 209 unique |
| `county_last` | County of the **last** detention facility in a stay, identified based on latitude and longitude. | character | 1,718 | 169 unique |
| `county_longest` | County of the **longest-held** detention facility in a stay, identified based on latitude and longitude. | character | 1,713 | 174 unique |
| `detention_facility_codes_all` | Codes of all detention facilities an individual was booked into during a given stay, in chronological order (processed data only). | character | 0 | 5,059 unique |
| `detention_facility_first` | Name of the **first** detention facility an individual was booked into in a given stay (processed data only). | character | 0 | 357 unique |
| `detention_facility_last` | Name of the **last** detention facility an individual was booked into in a given stay (processed data only). | character | 0 | 280 unique |
| `detention_facility_longest` | Name of the detention facility in which the individual spent the **longest** period during that stay (processed data only). | character | 0 | 281 unique |
| `state_first` | State of the **first** detention facility in a stay. | character | 413 | 54 unique |
| `state_last` | State of the **last** detention facility in a stay. | character | 287 | 52 unique |
| `state_longest` | State of the **longest-held** detention facility in a stay. | character | 469 | 52 unique |

---

## Outcome variables

| Variable | Description | Data type | Missing (n) | Summary |
|---|---|---|---:|---|
| `final_order_yes_no` | Whether an individual has a final order of removal (an order that was affirmed on appeal, not appealed, or issued without an immigration judge, e.g. expedited removal). See also `final_order_date`. | character | 345 | 2 unique |
| `n_stays` | Number of stays for a given Unique ID (processed data only). | numeric | 0 | mean 1.13, SD 0.388 |
| `n_stints` | Number of stints in a given stay (processed data only). | numeric | 0 | mean 1.68, SD 1.17 |
| `release_within_60_days` | Whether the individual was released or deported within 60 days of the start of the detention stay. | character | 0 | 3 unique |
| `release_within_90_days` | Whether the individual was released or deported within 90 days of the start of the detention stay. | character | 0 | 3 unique |
| `stay_length_days` | Length of detention stay in days (`stay_book_out_date_time` minus `stay_book_in_date_time`). Fractional values represent partial days, e.g. 0.5 = 12 hours. | numeric | 38 | mean 66.5, SD 132 |
| `stay_release_reason` | Reason for release from the last detention center in an individual's stay. Should not be "transfer," since it marks the end of a stay. If missing, the individual remained detained as of the data extraction date. | character | 38 | 26 unique |
| `stay_release_reason_simple` | Simplified release categories based on `stay_release_reason`: "Deported", "Released", "Transferred", "Other", and "Not released as of [date of data extraction]". | character | 0 | 5 unique |

---

## Summary stat variables

| Variable | Description | Data type | Missing (n) | Summary |
|---|---|---|---:|---|
| `case_category` | Combined information on case type and status. See [descriptions of the values](https://journals.sagepub.com/doi/epdf/10.1177/233150241500300402) (pp. 335-36). | character | 345 | 26 unique |
| `conviction` | Recodes most serious conviction charge ("MSC Charge") values as "Violent crime", "Nonviolent crime", or "None," following the FBI's [Uniform Crime Reporting](https://www.fbi.gov/how-we-can-help-you/more-fbi-services-and-information/ucr) categories. When the "Apprehension criminality" field indicates a conviction but the nature of the charge is not available, this field reads "Conviction, type unknown". | character | 0 | 3 unique |

---

## Data cleaning variables

Core-Based Statistical Area (CBSA) fields are identified by spatial join with the US Census Bureau's metropolitan and micropolitan statistical area boundaries. Blank for facilities outside any CBSA.

| Variable | Description | Data type | Missing (n) | Summary |
|---|---|---|---:|---|
| `core_based_statistical_area_first` | CBSA containing the **first** detention facility in a stay. | character | 21,144 | 157 unique |
| `core_based_statistical_area_last` | CBSA containing the **last** detention facility in a stay. | character | 23,030 | 135 unique |
| `core_based_statistical_area_longest` | CBSA containing the **longest-held** detention facility in a stay. | character | 23,665 | 134 unique |
| `core_based_statistical_area_type_first` | CBSA type for the **first** detention facility in a stay. | character | 21,144 | 2 unique |
| `core_based_statistical_area_type_last` | CBSA type for the **last** detention facility in a stay. | character | 23,030 | 2 unique |
| `core_based_statistical_area_type_longest` | CBSA type for the **longest-held** detention facility in a stay. | character | 23,665 | 2 unique |
