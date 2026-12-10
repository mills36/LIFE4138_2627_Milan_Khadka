#!/usr/bin/env python3

"""
Python translation of Q11_R_script_reviewed.R

This script looks at how the body mass (mg) of insects changes under three
treatments (Low, Moderate, High). It reads insect body mass data (days 0, 7,
14, 21), checks and cleans it, then calculates the mean, SD, n and SEM of mass
per treatment per day, and of percentage growth (day 0 to 21) per treatment.
It prints summaries and saves results into CSV files.

"""

#importing required libraries
import os
import numpy as np
import pandas as pd

#measurement days we expect in the data
MEASUREMENT_DAYS = [0, 7, 14, 21]

def load_data(filename):
    """
    Read the data and check it is usable.

    Parameters:
    filename (str): name of the csv file

    Returns:
    DataFrame: the checked data
    """
    df = pd.read_csv(filename)

    #columns the data must contain
    required_columns = {"individual", "treatment", "mass_day0",
                        "mass_day7", "mass_day14", "mass_day21"}

    #checking if any required columns that are not in the data
    missing = required_columns - set(df.columns)
    if missing:
        raise ValueError(f"Missing required columns: {missing}")

    #stop for duplicates
    if df["individual"].duplicated().any():
        raise ValueError("Duplicate individual identifiers found")

    return df


def calculate_summary(df):
    """
    Calculate mean, SD, n and SEM of mass for each treatment on each day.

    Takes checked data from load_data()

    Returns:
    DataFrame: one row per treatment per day
    DataFrame: mean mass table, one row per treatment, one column per day
    """
    summaries = []  #list to hold each day's summary
    mean_table = pd.DataFrame()  #empty table to fill with mean mass per day

    for day in MEASUREMENT_DAYS: #to loop through each measurement day
        column = f"mass_day{day}"

        #removing missing masses and anything <=0
        day_data = df.dropna(subset=[column])
        day_data = day_data[day_data[column] > 0]

        #mean, SD and n per treatment for the given day
        day_summary = (
            day_data.groupby("treatment")[column]
            .agg(mean_mass="mean", sd_mass="std", n="count")
            .reset_index())

        #calculating SEM 
        day_summary["sem"] = day_summary["sd_mass"] / np.sqrt(day_summary["n"])
        day_summary["day"] = day 

        summaries.append(day_summary)
        mean_table[f"day{day}"] = day_data.groupby("treatment")[column].mean()  #adding column of means

    #combining the four daily summaries into one table, sorted by treatment then day
    summary = pd.concat(summaries)
    summary = summary.sort_values(["treatment", "day"])
    summary = summary[["treatment", "day", "mean_mass", "sd_mass", "n", "sem"]]  

    mean_table = mean_table.reset_index()  #treatment names become a column
    return summary, mean_table


def calculate_growth(df):
    """
    Calculating each insect's percentage growth from day 0 to day 21.

    takes checked data from load_data()

    Returns:
    DataFrame: one row per insect with percentage_growth
    """
    growth_data = df[["individual", "treatment", "mass_day0", "mass_day21"]]

    #calculating percentage growth = (final - start) / start * 100
    growth_data["percentage_growth"] = (
        (growth_data["mass_day21"] - growth_data["mass_day0"]) / growth_data["mass_day0"] * 100 )

    # sort by treatment, then individual
    growth_data = growth_data.sort_values(["treatment", "individual"])

    return growth_data


def summarise_growth(df):
    """
    Calculating mean, SD, n and SEM of percentage growth for each treatment.

    Takes growth data from calculate_growth()

    Returns:
    DataFrame: one row per treatment
    """
    growth_summary = (
        df.groupby("treatment")["percentage_growth"]
        .agg(mean_growth="mean", sd_growth="std", n="count")
        .reset_index())

    #calculating SEM
    growth_summary["sem"] = growth_summary["sd_growth"] / np.sqrt(growth_summary["n"])

    return growth_summary


def main(): #defining main function to run each step in order.

    os.makedirs("Q11_Python_outputs", exist_ok=True) #creating output folder

    df = load_data("insect_growth.csv")

    #mass stats per treatment per day
    summary, mean_table = calculate_summary(df)
    summary.to_csv("Q11_Python_outputs/growth_summary.csv", index=True)
    mean_table.to_csv("Q11_Python_outputs/growth_summary_transposed.csv", index=False)

    #percentage growth per insect
    growth_data = calculate_growth(df)
    growth_data.to_csv("Q11_Python_outputs/percentage_growth.csv", index=False)

    #growth stats per treatment
    growth_summary = summarise_growth(growth_data)
    growth_summary.to_csv("Q11_Python_outputs/percentage_growth_summary.csv", index=False)

    #printing the two summaries
    print("\nBody mass summary:")
    print(summary)

    print("\nPercentage growth summary:")
    print(growth_summary)

    print("All results sabed!")


if __name__ == "__main__":
    main()
