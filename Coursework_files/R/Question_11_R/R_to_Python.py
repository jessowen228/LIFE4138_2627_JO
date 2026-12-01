import pandas as pd

INPUT_CSV = "insect_growth.csv"

OUTPUT_LONG = "insect_growth_long.csv"
OUTPUT_SUMMARY = "growth_summary.csv"
OUTPUT_GROWTH = "percentage_growth.csv"
OUTPUT_GROWTH_SUMMARY = "percentage_growth_summary.csv"
OUTPUT_WIDE = "growth_summary_wide.csv"
OUTPUT_TRANSPOSED = "growth_summary_transposed.csv"

TREATMENTS = ["Low", "Moderate", "High"]
MEASUREMENT_DAYS = [0, 7, 14, 21]


def load_data(filename):
    df = pd.read_csv(filename)

    required_columns = [
        "individual",
        "treatment",
        "mass_day0",
        "mass_day7",
        "mass_day14",
        "mass_day21",
    ]

    missing = [col for col in required_columns if col not in df.columns]
    if len(missing) > 0:
        raise ValueError("Missing required columns: " + ", ".join(missing))

    if df["individual"].duplicated().any():
        raise ValueError("Duplicate individual identifiers found")

    mass_columns = ["mass_day0", "mass_day7", "mass_day14", "mass_day21"]

    return df

def reshape_data(df):
    long_data = df.melt(
        id_vars=["individual", "treatment"],
        var_name="day",
        value_name="mass_mg",
    )

    long_data["day"] = long_data["day"].str.replace("mass_day", "").astype(int)

    return long_data


def clean_data(df):
    df = df[df["treatment"].isin(TREATMENTS)]
    df = df[df["day"].isin(MEASUREMENT_DAYS)]
    df = df[df["mass_mg"] > 0]
    df = df.sort_values(["treatment", "individual", "day"])
    return df


def calculate_summary(df):
    summary = df.groupby(["treatment", "day"]).agg(
        mean_mass=("mass_mg", "mean"),
        sd_mass=("mass_mg", "std"),
        n=("mass_mg", "size"),
    ).reset_index()

    summary["sem"] = summary["sd_mass"] / (summary["n"] ** 0.5)

    summary = summary.sort_values(["treatment", "day"])
    return summary
    

def calculate_growth(df):
    
    growth_data = df[df["day"].isin([0, 21])].pivot(
        index=["individual", "treatment"],
        columns="day",
        values="mass_mg",
    ).reset_index()

    growth_data = growth_data.rename(columns={0: "day0", 21: "day21"})
    growth_data = growth_data.dropna(subset=["day0", "day21"])

    growth_data["percentage_growth"] = (
        (growth_data["day21"] - growth_data["day0"]) / growth_data["day0"] * 100
    )

    return growth_data


def summarise_growth(df):
    growth_summary = df.groupby("treatment").agg(
        mean_growth=("percentage_growth", "mean"),
        sd_growth=("percentage_growth", "std"),
        n=("percentage_growth", "size"),
    ).reset_index()

    growth_summary["sem"] = growth_summary["sd_growth"] / (growth_summary["n"] ** 0.5)

    return growth_summary


def reshape_summary(summary):
    mean_data = summary[["treatment", "day", "mean_mass"]]

    wide_summary = mean_data.pivot(
        index="day",
        columns="treatment",
        values="mean_mass",
    ).reset_index()
    wide_summary.columns.name = None

    wide_summary = wide_summary.sort_values("day")

    transposed = wide_summary[TREATMENTS].T
    transposed.columns = ["day" + str(d) for d in wide_summary["day"]]

    transposed["treatment"] = transposed.index
    transposed = transposed[["treatment"] + [c for c in transposed.columns if c != "treatment"]]
    transposed = transposed.reset_index(drop=True)

    return {"wide": wide_summary, "transposed": transposed}


def export_results(long_data, summary, growth_data, growth_summary, reshaped):
    long_data.to_csv(OUTPUT_LONG, index=False)
    summary.to_csv(OUTPUT_SUMMARY, index=False)
    growth_data.to_csv(OUTPUT_GROWTH, index=False)
    growth_summary.to_csv(OUTPUT_GROWTH_SUMMARY, index=False)
    reshaped["wide"].to_csv(OUTPUT_WIDE, index=False)
    reshaped["transposed"].to_csv(OUTPUT_TRANSPOSED, index=False)

    print("All results exported successfully.")


df = load_data(INPUT_CSV)

long_data = reshape_data(df)
long_data = clean_data(long_data)

summary = calculate_summary(long_data)
growth_data = calculate_growth(long_data)
growth_summary = summarise_growth(growth_data)
reshaped = reshape_summary(summary)

print("\nBody mass summary:")
print(summary)

print("\nPercentage growth summary:")
print(growth_summary)

export_results(long_data, summary, growth_data, growth_summary, reshaped)