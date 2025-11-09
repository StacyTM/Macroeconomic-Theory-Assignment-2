Stacy_Tanner_Project2_README

Data for part 1 obtained via Penn World Table v10.01 and OECD. OECD data was used only for interest rates. Further, in the OECD data, "REF_AREA" was renamed to "countrycode" and "TIME_PERIOD" was renamed to "year" in order to make the join in R easier for calculating and printing the relevant summary statistics. "OBS_VALUE" was also renamed to "int_rate" for clarity. The file was also sorted in Excel by countrycode and year to ensure proper calculations were done in R.

Compustat data for part 3 was obtained via North America Fundamentals Quarterly.  Variables included are as follows:
(tic) Ticker Symbol
(gind) GIC Industries
(idbflag) International, Domestic, Both Indicator
(datacqtr) Calendar Data Year and Quarter
(actq) Current Assets - Total
(atq) Assets - Total
(ceqq) Common/Ordinary Equity - Total
(dlcq) Debt in Current Liabilities
(dlttq) Long-Term Debt - Total
(ivltq) Total Long-Term Investments
(ivstq) Short-Term Investments - Total
(revtq) Revenue - Total

The Compustat output .csv file was renamed to "compustat" for ease of use. Further, for comparison purposes, the data pull was filtered to only include USD currency. Further, bank and industrial data was combined in Excel for purposes of speed. No variables were renamed.