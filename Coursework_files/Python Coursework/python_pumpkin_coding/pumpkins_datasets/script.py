#!/usr/bin/env python3
"""
Script analysing pumpkin_10 dataset.
Part of LIFE4138 Python coursework. 
Reads pumpkins_10.csv, cleans it, modifies it by adding new columns, prints summaries, makes plots
and saves the newly created plots into a folder called pumpkin_output.

"""

import os #to make the output folder
import pandas as pd #to read and work with the data table
import matplotlib.pyplot as plt #to make plots
import seaborn as sns #to make scatter & boxplots
os.makedirs("pumpkin_output", exist_ok=True) #making a folder to save the outputs


# Reading in the data 
df = pd.read_csv("pumpkins_10.csv") #reading in the data into a dataframe


#cleaning the data
#Turning weight_lbs and est_weight into numbers
#If it isn't a number, making it NaN
df["weight_lbs"] = pd.to_numeric(df["weight_lbs"], errors="coerce")
df["est_weight"] = pd.to_numeric(df["est_weight"], errors="coerce")

#Only using first 4 characters of id to get the year
df["year"] = df["id"].astype(str).str[:4]

#checking for the heaviest weight
heaviest = df.loc[df["weight_lbs"].idxmax()]  #finding the row with heaviest weight
print("Heaviest pumpkin weight is:")
print(heaviest[["weight_lbs", "variety", "city", "state_prov", "country", "year"]])


#Pounds to kilograms
def lbs_to_kg(weight_lbs):
    """
    Defining a function
    Takes weight in pound to convert into kilograms.
    Given, 1lb = 0.4536 kg

    """
    return weight_lbs * 0.4536

#converting into kg and storing it in a new column (to be used for plot)
df["weight_kg"] = lbs_to_kg(df["weight_lbs"])
df["est_weight_kg"] = lbs_to_kg(df["est_weight"])

#Weight class
def classify_weight(weight_kg):
    """
    Defining a function to create weight class
    Takes weight in kilograms.
    And returns string: "light", "medium" or "heavy"

    """
    if pd.isna(weight_kg):
        return None #NaN if weight is missing
    elif weight_kg < 250:
        return "light"
    elif weight_kg <= 500:
        return "medium"
    else:
        return "heavy"


#For loop that goes through each pumpkin's weight and add it to new weight_class column
classes = []
for weight in df["weight_kg"]:
    classes.append(classify_weight(weight))
df["weight_class"] = classes

#Turning weight_class into a category we defined earlier
df["weight_class"] = pd.Categorical(df["weight_class"],
                                    categories=["light", "medium", "heavy"],
                                    ordered=True)

#saving the modified dataset
df.to_csv("pumpkin_output/pumpkins_modified.csv", index=False)


#Estimated vs actual weight plot
plt.figure(figsize=(10, 6))
sns.scatterplot(x="weight_kg", y="est_weight_kg", data=df,
                hue="weight_class", palette="colorblind", alpha=0.5,
                s=15) 
plt.title("Estimated vs Actual Pumpkin Weight", fontsize=16)
plt.xlabel("Actual weight (kg)")
plt.ylabel("Estimated weight (kg)")
plt.legend(title="Weight class")
plt.tight_layout()
plt.savefig("pumpkin_output/estimated_vs_actual.png")

#filtering to three countries
top_countries = df["country"].value_counts().head(3).index #Countries with the most pumpkins
print("\nCountries chosen:", list(top_countries))
filtered = df[df["country"].isin(top_countries)]
filtered.to_csv("pumpkin_output/pumpkins_filtered.csv", index=False)


#summarising the filtered data
#Mean weight for each country
country_means = filtered.groupby("country")["weight_kg"].mean()
print("\nQ7a: Mean weight (kg) by country")
print(country_means)
print("Highest mean weight:", country_means.idxmax())

#Mean weight for each variety in each country
variety_means = filtered.groupby(["country", "variety"])["weight_kg"].mean()
print("\nQ7b: Mean weight (kg) by country and variety")
print(variety_means)
print("Lowest mean weight (country, variety):", variety_means.idxmin())

#Boxplot of weight for each country
plt.figure(figsize=(10, 6))
sns.boxplot(x="country", y="weight_kg", data=filtered,
            hue="country", palette="colorblind", legend=False)
plt.title("Pumpkin Weight by Country", fontsize=16)
plt.xlabel("Country")
plt.ylabel("Weight (kg)")
plt.tight_layout()
plt.savefig("pumpkin_output/weight_by_country.png")

#sub-plots for each variety
grid = sns.catplot(x="country", y="weight_kg", data=filtered, kind="box",
                   col="variety", col_wrap=4, #one sub-plot per variety, 4 per row
                   hue="country", palette="colorblind", legend=False)
grid.set_axis_labels("Country", "Weight (kg)")
grid.set_titles("{col_name}") #giving title to each sub-plot with the variety
grid.savefig("pumpkin_output/weight_by_variety.png")

print("\n Script complete. Outputs saved.")
