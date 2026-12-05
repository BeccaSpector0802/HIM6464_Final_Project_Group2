/*************************************************************************/
/* HIM 6464C Final Project                                               */
/* Evidence-Based Quality Improvement Analytics Project                  */
/*************************************************************************/

/* Name(s): Rebecca Spector, Selena Niranjan, Lorshandley Atis          */
/* Group #: 2                                                          */
/* GitHub URL: https://github.com/BeccaSpector0802/HIM6464_Final_Project_Group2.git*/                                                 */
/* Research Question: Among patients eligible for breast cancer          */
/*   screening within the healthcare system, is there a significant      */
/*   difference in EHR-documented mammography completion rates between   */
/*   rural and urban patients?                                           */
/*   Population: patients eligible for breast cancer screening           */
/*   Outcome:    EHR-documented mammography completion                   */
/*               (Up_To_Date_Screening)                                  */
/*   Predictor:  geographic location (Rural_Urban)                       */

/*************************************************************************/
/* LIBNAME STATEMENT                                                     */
/*************************************************************************/

/* EDIT: set this to the folder that holds bc.sas7bdat (for example,     */
/* /home/u12345678/HIM6464C in SAS OnDemand). The HTML report and the    */
/* graph images are saved to the same folder.                            */
%let projdir = /home/u64550237/Final project 6464;

libname final "&projdir";

/* The data file is named bc.sas7bdat, so SAS reads it as FINAL.BC.      */
/* If you rename the file to bc_data.sas7bdat, change this to final.bc_data. */
%let dsn = final.bc;

/*************************************************************************/
/* ODS HTML SETUP                                                        */
/*************************************************************************/

options nodate nonumber;
ods escapechar = '^';          /* needed for the ^{style ...} headings  */
ods noproctitle;
ods graphics on / reset width=7in height=4.5in imagefmt=png;

ods html path="&projdir" (url=none)
         gpath="&projdir" (url=none)
         file="Final_Project.html"
         style=htmlblue;title "HIM6464 Final Project - Group 2";
ods text="GitHub Repository: ^{style [url='https://github.com/BeccaSpector0802/HIM6464_Final_Project_Group2.git']https://github.com/BeccaSpector0802/HIM6464_Final_Project_Group2.git}";
title;
footnote;

/*************************************************************************/
/* PART 1: RESEARCH QUESTION                                             */
/*************************************************************************/

ods text = "^{style [fontweight=bold fontsize=14pt] Research Question}";

ods text = "Among patients eligible for breast cancer screening within the
healthcare system, is there a significant difference in EHR-documented
mammography completion rates between rural and urban patients?";

ods text = "Population: patients eligible for breast cancer screening (ages 40 to 74).
Outcome: EHR-documented mammography completion (up to date on screening, yes or no).
Predictor: geographic location (rural versus urban).";

ods text = "^{style [fontweight=bold] Hypothesis}";

ods text = "Null hypothesis (H0): EHR-documented mammography completion rates do not
differ between rural and urban patients. Alternative hypothesis (H1): rural patients
have lower EHR-documented mammography completion rates than urban patients, and the
difference remains after adjusting for age, race and ethnicity, insurance, annual
wellness visits, missed appointment history, reminders, and PCP assignment.";

/*************************************************************************/
/* PART 2: ANALYSIS                                                      */
/*************************************************************************/

ods text = "^{style [fontweight=bold fontsize=14pt] Methods}";

ods text = "^{style [fontweight=bold] Data Preparation and Formats}";

ods text = "The analytic dataset contains 500 patients aged 40 to 74, the age range
eligible for breast cancer screening. Yes/No character variables were recoded to
numeric 1/0 indicators, age was grouped into 40-49, 50-64, and 65-74, and formats
and labels were applied. Up_To_Date_Screening was used as the outcome.
Missed_Screening_Opportunity was not modeled because it is the exact inverse of the
outcome. Group differences were tested with chi-square tests, and crude and adjusted
odds ratios were estimated with logistic regression (alpha = 0.05). Urban patients
are the reference group.";

/*----------------------------------------------------------------------*/
/* Formats                                                              */
/*----------------------------------------------------------------------*/

proc format;
    value utdf    1 = 'Up to date'      0 = 'Not up to date';
    value ruralf  1 = 'Rural'           0 = 'Urban';
    value ynf     1 = 'Yes'             0 = 'No';
    value agegrpf 1 = '40-49'           2 = '50-64'      3 = '65-74';
    value noshowf 0 = 'None'            1 = 'One'        2 = 'Two or more';
run;

/*----------------------------------------------------------------------*/
/* Data preparation and recoding                                        */
/*----------------------------------------------------------------------*/

data work.bc;
    set &dsn;

    /* Screening-eligible population: ages 40-74 */
    if 40 <= Age <= 74;

    /* Outcome: EHR-documented mammography completion */
    if      upcase(strip(Up_To_Date_Screening)) = 'YES' then screen_utd = 1;
    else if upcase(strip(Up_To_Date_Screening)) = 'NO'  then screen_utd = 0;

    /* Predictor: rural (1) vs. urban (0) */
    if      upcase(strip(Rural_Urban)) = 'RURAL' then rural = 1;
    else if upcase(strip(Rural_Urban)) = 'URBAN' then rural = 0;

    /* Covariates and data-infrastructure indicators: Yes/No -> 1/0 */
    array yn_c{7} $ Annual_Wellness_Visit Reminder_Sent PCP_Assigned
                    HIE_Connected Prior_Imaging_Outside_System
                    Callback_Required Potential_Data_Quality_Issue;
    array yn_n{7}   awv reminder pcp hie outside_img callback dq_issue;
    do i = 1 to dim(yn_c);
        if      upcase(strip(yn_c{i})) = 'YES' then yn_n{i} = 1;
        else if upcase(strip(yn_c{i})) = 'NO'  then yn_n{i} = 0;
        else yn_n{i} = .;
    end;
    drop i;

    /* Age group */
    if      40 <= Age <= 49 then agegrp = 1;
    else if 50 <= Age <= 64 then agegrp = 2;
    else if 65 <= Age <= 74 then agegrp = 3;

    /* Missed appointment history (0, 1, 2+) */
    if not missing(No_Show_History) then noshow = min(No_Show_History, 2);

    format screen_utd utdf.  rural ruralf.  agegrp agegrpf.  noshow noshowf.
           awv reminder pcp hie outside_img callback dq_issue ynf.;

    label screen_utd     = 'Up to Date on Mammography (EHR)'
          rural          = 'Geographic Location'
          Age            = 'Age, years'
          agegrp         = 'Age Group'
          Race_Ethnicity = 'Race/Ethnicity'
          Insurance      = 'Insurance Type'
          awv            = 'Annual Wellness Visit'
          noshow         = 'Prior No-Shows'
          reminder       = 'Screening Reminder Sent'
          pcp            = 'PCP Assigned'
          hie            = 'HIE Connected'
          outside_img    = 'Prior Imaging Outside System'
          callback       = 'Callback Required'
          dq_issue       = 'Prior Imaging Missing from EHR';
run;

/*----------------------------------------------------------------------*/
/* Recode check: originals vs. new variables (unformatted 0/1)          */
/*----------------------------------------------------------------------*/

title1 "Data Check: Recoded Variables vs. Original Values";
proc freq data=work.bc;
    tables Up_To_Date_Screening*screen_utd
           Rural_Urban*rural
           No_Show_History*noshow / list missing nocum;
    format screen_utd rural noshow;
run;
title;

/*************************************************************************/
/* TABLE 1: DESCRIPTIVE ANALYSIS                                         */
/*************************************************************************/

title1 "Table 1. Study Population Characteristics, Overall and by Geographic Location";
footnote1 j=l "Values are n (column percent) unless otherwise noted.";

proc tabulate data=work.bc order=formatted;
    class rural agegrp Race_Ethnicity Insurance awv noshow reminder pcp;
    var Age;
    table all='Total patients'*n=' '*f=8.
          Age*(mean='Mean'*f=8.1 std='SD'*f=8.1)
          (agegrp Race_Ethnicity Insurance awv noshow reminder pcp)
              *(n='n'*f=8. colpctn='%'*f=8.1),
          rural=' ' all='Overall'
          / box='Characteristic' misstext='0';
run;

title;
footnote;

/* Are rural and urban patients similar on the covariates? */
title1 "Table 1a. Covariate Balance by Geographic Location (Chi-Square Tests)";
proc freq data=work.bc order=formatted;
    tables (agegrp Race_Ethnicity Insurance awv noshow reminder pcp)*rural
           / chisq nopercent norow;
    ods select ChiSq;
run;
title;

ods text = "Table 1 summarizes the study population (n = 500): 170 rural patients
(34.0 percent) and 330 urban patients (66.0 percent). Rural and urban patients were
broadly similar in age, insurance mix, and the share who received a screening
reminder, so differences in screening are not simply explained by these factors.";

/*************************************************************************/
/* TABLE 2: RESEARCH QUESTION -- SCREENING COMPLETION BY LOCATION        */
/*************************************************************************/

title1 "Table 2. EHR-Documented Mammography Completion by Geographic Location";

proc freq data=work.bc order=formatted;
    tables rural*screen_utd / chisq riskdiff(column=2) nocol nopercent;
    ods select CrossTabFreqs ChiSq RiskDiffCol2;
run;

title;

ods text = "Rural patients had a lower EHR-documented mammography completion rate than
urban patients (120 of 170, 70.6 percent, versus 262 of 330, 79.4 percent), an absolute
difference of about 8.8 percentage points. The difference was statistically significant
(chi-square = 4.83, df = 1, p = 0.028).";

/*************************************************************************/
/* GRAPH 1                                                               */
/*************************************************************************/

title1 "Figure 1. EHR-Documented Mammography Completion Rate by Geographic Location";
footnote1 j=l "Error bars show 95% confidence limits.";

proc sgplot data=work.bc noautolegend;
    styleattrs datacolors=(cxD95F02 cx1B9E77);
    vbar rural / response=screen_utd stat=mean group=rural groupdisplay=cluster
                 limitstat=clm limits=upper
                 datalabel datalabelattrs=(size=10pt weight=bold);
    format screen_utd percent8.1;
    xaxis display=(nolabel) valueattrs=(size=11pt);
    yaxis label="Patients Up to Date on Mammography"
          values=(0 to 1 by 0.2) tickvalueformat=percent8.0 grid;
run;

title;
footnote;

/*************************************************************************/
/* GRAPH 2                                                               */
/*************************************************************************/

title1 "Figure 2. Mammography Completion Rate by Insurance Type and Geographic Location";
footnote1 j=l "Small group: only 6 rural patients were uninsured; interpret that bar with caution.";

proc sgplot data=work.bc;
    styleattrs datacolors=(cxD95F02 cx1B9E77);
    vbar Insurance / response=screen_utd stat=mean group=rural
                     groupdisplay=cluster datalabel datalabelattrs=(size=8pt);
    format screen_utd percent8.1;
    xaxis display=(nolabel);
    yaxis label="Patients Up to Date on Mammography"
          values=(0 to 1 by 0.2) tickvalueformat=percent8.0 grid;
    keylegend / title="" position=bottom;
run;

title;
footnote;

ods text = "Figure 2 shows that rural patients had lower completion rates than urban
patients within commercial and Medicaid coverage, the two largest payer groups. The
rural gap is therefore not limited to a single insurance group.";

/*************************************************************************/
/* GRAPH 3 (supporting): EHR DATA INFRASTRUCTURE BY LOCATION             */
/*************************************************************************/

data work.infra_long;
    set work.bc;
    length indicator $40;
    indicator = 'HIE connected';                  value = hie;         output;
    indicator = 'Prior imaging outside system';   value = outside_img; output;
    indicator = 'Prior imaging missing from EHR'; value = dq_issue;    output;
    indicator = 'Callback required';              value = callback;    output;
    keep rural indicator value;
    format rural ruralf.;
run;

title1 "Figure 3. EHR Data Infrastructure and Imaging Indicators by Geographic Location";

proc sgplot data=work.infra_long;
    styleattrs datacolors=(cxD95F02 cx1B9E77);
    hbar indicator / response=value stat=mean group=rural
                     groupdisplay=cluster datalabel datalabelattrs=(size=8pt);
    format value percent8.1;
    yaxis display=(nolabel) discreteorder=data;
    xaxis label="Percent of Patients" values=(0 to 1 by 0.2)
          tickvalueformat=percent8.0 grid;
    keylegend / title="" position=bottom;
run;

title;

ods text = "Figure 3 suggests that part of the rural gap may come from documentation
rather than care. Rural patients were less often connected to the health information
exchange (56.5 versus 82.4 percent), more often had prior imaging done outside the
system (29.4 versus 22.4 percent), more often had that imaging missing from the EHR
(17.1 versus 7.9 percent), and more often needed a callback (14.1 versus 9.7 percent).
Some rural mammograms may have been completed but never recorded in the EHR.";

/*************************************************************************/
/* CRUDE LOGISTIC REGRESSION                                             */
/*************************************************************************/

title1 "Table 3. Crude Logistic Regression: Odds of Being Up to Date on Mammography";
title2 "Rural vs. Urban (Reference = Urban)";

proc logistic data=work.bc;
    class rural(ref='Urban') / param=ref;
    model screen_utd(event='Up to date') = rural ;
    ods select ResponseProfile ParameterEstimates OddsRatios;
run;

title;

ods text = "In the crude model, rural patients had 38 percent lower odds of being up to
date on mammography than urban patients (OR = 0.62, 95 percent CI 0.41 to 0.95,
p = 0.029).";

/*************************************************************************/
/* ADJUSTED LOGISTIC REGRESSION                                          */
/*************************************************************************/

title1 "Table 4. Adjusted Logistic Regression: Odds of Being Up to Date on Mammography";
title2 "Adjusted for Age, Race/Ethnicity, Insurance, Wellness Visit, No-Shows, Reminder, and PCP";

proc logistic data=work.bc;
    class rural(ref='Urban')
          Race_Ethnicity(ref='White')
          Insurance(ref='Commercial')
          awv(ref='No')
          noshow(ref='None')
          reminder(ref='No')
          pcp(ref='No') / param=ref;
    model screen_utd(event='Up to date') = rural Age Race_Ethnicity Insurance
                                           awv noshow reminder pcp
                                           / lackfit;
    ods select ResponseProfile ModelANOVA ParameterEstimates OddsRatios
               Association LackFitChiSq;
run;

title;

ods text = "After adjustment, rural location was still significantly associated with
lower odds of being up to date (adjusted OR = 0.59, 95 percent CI 0.38 to 0.92,
p = 0.018). The effect barely changed from the crude estimate, so the measured
covariates do not explain the rural gap. Among the covariates, two or more prior
no-shows were associated with lower odds of screening (OR = 0.48, 95 percent CI 0.27
to 0.86). Having an annual wellness visit was associated with higher odds, but this
was not statistically significant (OR = 1.53, 95 percent CI 0.97 to 2.41).";

ods text = "^{style [fontweight=bold] Answer to the Research Question}";

ods text = "Yes. EHR-documented mammography completion was significantly lower among
rural patients than urban patients, both before and after adjustment. Because rural
patients were also less often HIE-connected and more often had outside imaging
missing from the EHR, part of this gap may be a documentation gap rather than a true
care gap. Leadership should address both possibilities.";

/********************************************************************/
/* PART 3: EHR DATA VALIDITY                                        */
/********************************************************************/

ods text = "^{style [fontweight=bold fontsize=14pt] EHR Data Validity Assessment}";

ods text = "EHR-documented mammography completion relies on accurate capture of internal and external imaging records, creating potential validity threats when comparing rural and urban populations. In this cohort, rural patients had substantially lower Health Information Exchange (HIE) connectivity (56.5% vs. 82.4%), higher rates of prior mammograms completed at outside facilities (29.4% vs. 22.4%), and more than double the rate of outside imaging missing from the EHR (17.1% vs. 7.9%). Consequently, incomplete interoperability and unrecorded external screenings likely introduce differential misclassification bias, meaning EHR-documented rates underestimate true clinical screening completion among rural patients.";

/********************************************************************/
/* PART 4: EXECUTIVE RECOMMENDATION                                   */
/********************************************************************/

ods text = "^{style [fontweight=bold fontsize=14pt] Executive Recommendation}";

ods text = "^{style [fontweight=bold] Summary of Findings:} Among 500 screening-eligible patients (ages 40-74), rural patients had significantly lower EHR-documented mammography completion than urban patients (70.6% vs. 79.4%, p = 0.028). This disparity persisted after adjusting for demographics, insurance, wellness visits, reminders, PCP assignment, and no-show history (adjusted OR = 0.59, 95% CI 0.38-0.92, p = 0.018). Having two or more prior no-shows also independently reduced screening odds (adjusted OR = 0.48, 95% CI 0.27-0.86).";

ods text = "^{style [fontweight=bold] Recommended Interventions:} Deploy targeted rural patient outreach—including mobile mammography partnerships, extended clinic hours, and transportation vouchers—while implementing automated multi-channel reminders and patient navigation for individuals with two or more prior no-shows.";

ods text = "^{style [fontweight=bold] Data Infrastructure Recommendations:} Expand regional HIE onboarding for rural imaging centers and establish standardized EHR reconciliation workflows so outside mammography results are electronically ingested and verified prior to quality measure reporting.";

ods text = "^{style [fontweight=bold] Metrics to Monitor:} Track quarterly rural vs. urban mammography completion rates, percentage of rural imaging facilities connected to the HIE, external mammogram reconciliation rates within 30 days, and appointment no-show rates.";

ods text = "^{style [fontweight=bold] Final Recommendation:} Leadership should execute a dual strategy that pairs rural access and patient navigation interventions with targeted HIE and EHR data-capture improvements to close both true clinical screening gaps and documentation gaps.";

/********************************************************************/
/* PART 5: AI EVALUATION                                            */
/********************************************************************/

ods text = "^{style [fontweight=bold fontsize=14pt] AI Evaluation}";

ods text = "Our group selected Claude as our AI assistant because of its strength in writing and debugging structured SAS code, interpreting epidemiological and biostatistical outputs, and translating complex regression findings into clear executive communication. Claude was particularly effective at structuring our SAS ODS report layout, refining narrative interpretations for our chi-square and logistic regression models, and helping synthesize clinical and data-infrastructure recommendations.";

ods text = "However, Claude did not have direct access to our live SAS Studio environment or raw dataset, meaning initial code snippets required manual adjustments for our specific folder paths, variable names, and ODS formatting syntax. Every statistical value, confidence interval, p-value, and SAS log message required human verification against our actual SAS output to ensure zero syntax errors or misinterpretations. With human review and verification, the resulting report was accurate, objective, and well-suited for a healthcare executive audience.";
