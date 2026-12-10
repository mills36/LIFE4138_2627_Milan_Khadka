#!/usr/bin/env python3

"""
Description of code function:
This script tries to analyse and visualise the growth of plants measured
over time in two experimental groups, a control group and a pesticide group. 

First, the program reads and sorts the data, converting time and length into numbers. 
Then stats calculation is done. For example: mean, SD and SEM of length for each group on each day. 
Then the program tries to plot each plants growth as well as mean. 
Output is expected to printed as well as growth_plot.png

Suggested Improvements: Two errors identified:
Error 1: the column "growth" does not exist in the data, as a correction, it was changed to "length". 
Also, "median" was being calculated but the label stated "mean". It was corrected to calculate mean
Error 2:  main() was defined but never called, so the script ran without doing anything.
To correct it, added entry point to run it

Furthermore,
1. During my review I have added docstrings to the functions.
This has helped explain what each one does.
2. Lack of comments make it difficult to follow the program

"""
#imports libraries (no errors)
import numpy as np
import pandas as pd
import matplotlib.pyplot as plt


#file names to read and save as (no errors)
INPUT_CSV = "growth_data.csv" 
OUTPUT_PNG = "growth_plot.png" 

GROUP_ORDER = ["Control", "Pesticide"] #groups to plot and the order to plot them in

#this creates a dictionary with each group assigned a colour (no errors)
COLOURS = {
    "Control": "tab:blue",
    "Pesticide": "tab:orange"
}

#defining plot size and it's resolution (no errors)
FIGURE_SIZE = (11, 7) 
DPI = 300

#more visual settings (no errors)
SHOW_INDIVIDUALS = True
INDIVIDUAL_ALPHA = 0.15

ERROR_BAR_CAPSIZE = 5

#reading the data
def load_data(filename): #defining a function called load_data that expects file name
    df = pd.read_csv(filename) #reading the csv into the dataframe

    required_columns = {
        "group",
        "individual",
        "time",
        "length"
    } #set of columns the data must contain

    missing = required_columns - set(df.columns) #??

    if missing:
        raise ValueError(
            f"Missing required columns: {missing}" #exception handling
        )

    df["time"] = pd.to_numeric(df["time"], errors="raise") #storing time as numbers. 
    df["length"] = pd.to_numeric(df["length"], errors="raise") #storing length as numbers

    df = df.sort_values(
        ["group", "individual", "time"]
    ) #sorting the rows by group, then individual, and then time

    return df #return the cleaned DataFrame


def calculate_summary(df):
    """
    this section looks to calculate statistics of length for each group on each day

    looks for cleaned growth data from load_data().

    Returns one row per group with the columns: group, time, mean, sd, n and sem.

    1 error identified in this section.
    i.e mean=("growth", "median"). "growth" column does not exist and median is being calculated instead of mean.
    """
    summary = (
        df.groupby(["group", "time"]) #grouping by group and time (day)
        .agg(
            #removing the error mean=("growth", "median"),
            mean=("length", "mean"),
            sd=("length", "std"),
            n=("length", "count")
        ) #calculating the multiple summaries at once. 
        .reset_index()
    )

    summary["sem"] = (
        summary["sd"] / summary["n"]
    )

    return summary #returns the summary, one row per group per day


def plot_growth(df, summary):
    """
    plots growth over time for each group and save the plot as OUTPUT_PNG

    takes cleaned growth data from load_data() and summary statistics from calculate_summary()

    and looks to return a plot as OUTPUT_PNG.
    """

    fig, ax = plt.subplots(figsize=FIGURE_SIZE)

    for group in GROUP_ORDER: #for loop that runs for each group

        group_df = df[df["group"] == group] #boolean filtering

        group_summary = summary[
            summary["group"] == group
        ].sort_values("time")

        if group_df.empty:
            print(f"Warning: No data for group '{group}'") #skips a group with no data
            continue

        colour = COLOURS.get(group, "grey")


        if SHOW_INDIVIDUALS:

            for individual, individual_df in group_df.groupby(
                "individual"
            ):

                ax.plot(
                    individual_df["time"],
                    individual_df["length"],
                    color=colour,
                    alpha=INDIVIDUAL_ALPHA,
                    linewidth=1
                )


        ax.errorbar(
            group_summary["time"],
            group_summary["mean"],
            error=group_summary["sem"], 
            fmt="o-",
            color=colour,
            linewidth=2.5,
            markersize=5,
            capsize=ERROR_BAR_CAPSIZE,
            capthick=1.5,
            elinewidth=1.5,
            label=f"{group} (mean ± SEM)",
            zorder=10
        )


    ax.set_title(
        "Growth: Control vs Pesticide",
        fontsize=16
    )

    ax.set_xlabel("Time (days)", fontsize=13)
    ax.set_ylabel("Length (mm)", fontsize=13)

    ax.grid(True, alpha=0.25)

    ax.legend(fontsize=12)

    plt.tight_layout()

    plt.savefig(
        OUTPUT_PNG,
        dpi=DPI,
        bbox_inches="tight"
    )

    plt.show()


def main():
    """
    running everything in order. Error 2: No code that calls main()
    """
    df = load_data(INPUT_CSV) #loading the data

    print(f"Loaded {len(df)} measurements")

    print("\nGroups:")
    print(df["group"].value_counts()) #measurements of each group

    summary = calculate_summary(df)

    print("\nSummary statistics:")
    print(summary) #calculating and printing the summary table

    plot_growth(df, summary)

    print(f"\nFigure saved to: {OUTPUT_PNG}") #drawing and saving a plot, printing the information about where it was saved

if __name__ == "__main__":             
    main() #error 2 corrected: main() was defined but never called. Added entry point to run it