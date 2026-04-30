# Abstract
We study heterogeneity in household inflation attention across sociodemographic groups using the ECB Consumer Expectations Survey (CES). Because many respondents remain in the survey for extended periods, we can assess how strongly they adjust inflation expectations to previous forecast errors — a measure of implicit attention to inflation. Existing approaches to estimating the Kalman gain either rely on aggregate time series or approximate attention via Google search volume; neither permits disaggregation by demographic group. We exploit the CES panel structure to estimate attention separately by gender, age, income quintile, and education level, and test for threshold effects within groups. Preliminary results suggest meaningful heterogeneity in attention across groups.

# To-dos

## Data setup
- Create the folder `input_data`
- Download monthly and background CES data from the ECB survey page and place in `input_data/`
- Download Eurostat HICP data in CSV 2.0 format and place in `input_data/`
- Open `00_setup.R` and update `base_path`

## Remaining research tasks
- Investigate whether the Bracha & Tang methodology can be applied to the CES data
- Check whether attention estimates are consistent with self-reported inflation salience in the CES
- Write up the full paper in LaTeX

cpi-data: https://doi.org/10.2908/PRC_HICP_MINR