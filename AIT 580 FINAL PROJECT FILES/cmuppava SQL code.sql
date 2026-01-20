# This query fetches all the data from the table covid-19_outcomes_by_vaccination_status_-_historical (1)
# The table is already created and it is situated in the schema
SELECT * FROM chetan.`covid-19_outcomes_by_vaccination_status_-_historical (1)`;

# This query shows to select the first 5 Rows

SELECT * 
FROM chetan.`covid-19_outcomes_by_vaccination_status_-_historical (1)`
LIMIT 5;

# This query shows that the group data by outcome and count rows for each

SELECT Outcome, COUNT(*) AS Total_Count
FROM chetan.`covid-19_outcomes_by_vaccination_status_-_historical (1)`
GROUP BY Outcome
ORDER BY Total_Count DESC;

# This query shows to calculate the average unvaccinated rate by age group

SELECT `Age Group`, 
       AVG(`Unvaccinated Rate`) AS Avg_Unvaccinated_Rate
FROM chetan.`covid-19_outcomes_by_vaccination_status_-_historical (1)`
GROUP BY `Age Group`
ORDER BY Avg_Unvaccinated_Rate DESC;

# This query shows to retrieve weekly trends for vaccinated and unvaccinated rates

SELECT `Week End` AS Week_End, 
       AVG(`Unvaccinated Rate`) AS Avg_Unvaccinated_Rate, 
       AVG(`Vaccinated Rate`) AS Avg_Vaccinated_Rate
FROM chetan.`covid-19_outcomes_by_vaccination_status_-_historical (1)`
GROUP BY `Week End`
ORDER BY `Week End`;


