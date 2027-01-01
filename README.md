# MTH6134 Statistical Modelling II Group Project

### Project Group M

### TODO: [see write up for all 3 questions here](https://github.com/OliverC1232/MTH6134-Group-Project/blob/main/oliver/0.%20questions_report.pdf)
- shorten question responses to around 3 pages
- Intro/Executive Summary
- Conclusion
- EDA
- R Code Appendix
- Contributions
- (Think about adding a couple of charts to the appendix, this is permitted)


### Introduction
This Github repository contains the code and data files for our project. We analysed data from the fictional Midland Premier League and applied various statistical methods from the MTH6134 module, interpreted results and made inferences based on our models.

### Contents for this repository
1. [Data Files](https://github.com/OliverC1232/MTH6134-Group-Project/tree/main/data)
2. Code Files (R/RMarkdown):
    1. [Oliver](https://github.com/OliverC1232/MTH6134-Group-Project/tree/main/oliver)
    2. [Kimran](https://github.com/OliverC1232/MTH6134-Group-Project/tree/main/kimran)
    3. [Chamath](https://github.com/OliverC1232/MTH6134-Group-Project/tree/main/chamath)
    4. [Kevin](https://github.com/OliverC1232/MTH6134-Group-Project/tree/main/kevin)
    5. [Maiwand](https://github.com/OliverC1232/MTH6134-Group-Project/tree/main/maiwand)
3. [Final Report]()

### Main Questions
1. How does home/away conditions and the strength of opponent affect the number of goals Ashford United score/concede

- Mixed Model,
- GLM,
- Logistic

2. What are the key factors affecting the player's risk of injury? Could this be explained by a link between position and training load?

- Contingency Tables,
- Poisson,
- GLM,
- Logistic,
- (skip: Mixed Model)

3. How does a player's age and position affect the number of minutes they play during the season?

- Poisson,
- Contingency Tables,
- Mixed Models

### Project Write-ups - example template

Complete a report-style write up for the assigned questions (should be 2 questions each).

Non-exhaustive, please do add to this, ensuring we follow the brief. Examples may not be accurate and just for representation of ideas.

- Model Type: we picked the models we worked with beforehand, so explain why the particular model ended up being suitable for an aspect of the question.
- Model Selection: how did you choose which covariates to include/exclude? (e.g. forward/backward selection). Include the metrics you used, such as AIC, deviance. Ensure you <ins>clearly state the form of your final model (in equation form where relevant), ideally on a separate line so it's super clear what the model used was</ins>
- Goodness of fit: explain the test(s) you used to ensure the selected model was the best fit you could do.
- Result: Explain the inferences you can make in your model in your own words. Include confidence intervals where needed. The main point here is to <ins>state a meaningful, clear message that can be passed on to an executive board/head coach (i.e. someone without technical knowledge in stats modelling)</ins>. e.g. instead of just 'the parameter for age was x', may be better to say 'the parameter for age is x (with confidence interval ...), this shows that older players are at much higher risk of injury, and thus we recommend their playing time should be managed more carefully'. [don't know if this conclusion is correct, just an example]


### Contributions:
Oliver:

Kimran:

Chamath: Fitted the linear mixed model for minutes played (Q3), including model selection, fit checks and interpetation, and wrote that part of the report. Tested mixed models for goals (Q1) and injury (Q2), which showed that opponent and club effects were not needed and supported use of simpler models used in the report. Drafted the conclusion and limitations and wrote R code for the analyses mentioned above.

Kevin: Explored the player injury dataset and conducted exploratory data analysis. Fitted logistic regression models to investigate injury risk and used contingency tables to examine relationships between injuries, previous injury history and playing position. Proposed Research Question 3 on playing time and contributed to its investigation through exploratory analysis, multiple linear regression, model comparison, diagnostic testing, sensitivity analysis and contingency table analysis, examining the effects of age and playing position on minutes played. Prepared initial drafts of the write up for Research Questions 2 and 3. Also contributed to consolidating the group’s relevant R code into the project appendix and maintaining the project documentation.

Maiwand:Fitted the Poisson GLMs for goals scored and conceded (Q1), including model selection, diagnostics and the refit without the 8-0 win; this code is used in the R appendix. Fitted Poisson models for injury (Q2) and quasi-Poisson models for minutes played (Q3), which supported the logistic and mixed model results. Wrote the executive summary and the R code for all of the above in my folder

