import pandas as pd
import numpy as np
import matplotlib.pyplot as plt
import seaborn as sns

# default loads in the data and if not found prints a message
def load_data(filename, sep="\t"):
    try:
        return pd.read_csv(filename, sep=sep)
    except FileNotFoundError:
        print('File not found. Please check the file path.')
        
df_1 = load_data('A_vs_C.deseq2.results.tsv')
df_2 = load_data('A_vs_F.deseq2.results.tsv')

# AC = load_data('A_vs_C.desq2.results.tsv', sep='\t')
# AF = load_data('A_vs_F.desq2.results.tsv', sep='\t')
# missed the e in deseq (error handling worked)
# sep='\t' not needed as in the default function

datasets = [df_1, df_2]
titles = ["A_vs_C", "A_vs_F"]
suffixes=("_A_vs_C", "_A_vs_F")

p_value = 0.05
poslogfold = 1
neglogfold = -1

# log fold change more than 1 and a p-value less than 0.05 = significantly upregulated
# log fold change less than -1 and a p-value less than 0.05 = significantly downregulated

# checks data for missing values that might impact results:
def quality_check(data, title):
    print(title)
    print("Missing values per column:")
    print("padj equal to 0:", (data["padj"] == 0).sum())
    print("pvalue outside 0 to 1:", ((data["pvalue"] < 0) | (data["pvalue"] > 1)).sum())
    print("Largest absolute log2FC:", data["log2FoldChange"].abs().max())
    print()

for data, title in zip(datasets, titles):
    quality_check(data, title)

# zip pairs up items of 2 lists
# loop runs to check both datasets

# uses the data to find genes that are upregulated, downregulated or not significant:
def add_regulation(data):
    data["regulation"] = np.select(
        [
            (data["padj"] < p_value) & (data["log2FoldChange"] > poslogfold),
            (data["padj"] < p_value) & (data["log2FoldChange"] < neglogfold),
        ],
        ["Up", "Down"],
        default="NS", # NS = not significant
    )
    return data

df_1 = add_regulation(df_1)
df_2 = add_regulation(df_2)

# counts how many genes are Up, Down and NS in each comparison
print(titles[0])
print(df_1["regulation"].value_counts())

print(titles[1])
print(df_2["regulation"].value_counts())

df_merged = pd.merge(df_1, df_2, on="gene_id", suffixes=suffixes)

# print(df_merged["regulation"].value_counts())
# print(df_merged["regulation_A_vs_C"], df_merged["regulation_A_vs_F"])
# help(pd.crosstab)
# pd.merge joins the two tables

print(pd.crosstab(df_merged["regulation" + suffixes[0]], df_merged["regulation" + suffixes[1]]))

# volcano plot: log2 fold change (x) against significance (y), coloured by regulation:
def volcano_plot(data, title, ax):
    sns.scatterplot(
        x=data["log2FoldChange"],
        y=-np.log10(data["padj"]), # -log10 so the most significant genes are highest
        hue=data["regulation"],
        palette={"Up": "red", "Down": "blue", "NS": "grey"},
        s=10, # small point size
        ax=ax,
    )

# dashed lines show the fold change and p-value cut-offs
    ax.axvline(poslogfold, linestyle="--", color="black")
    ax.axvline(neglogfold, linestyle="--", color="black")
    ax.axhline(-np.log10(p_value), linestyle="--", color="black")

    ax.set_title(title)
    ax.set_xlabel("log2 fold change")
    ax.set_ylabel("-log10(adjusted p-value)")

# creates a figure with 2 plots side by side, one for each comparison
fig, axes = plt.subplots(1, 2, figsize=(12, 5))

for data, title, ax in zip(datasets, titles, axes):
    volcano_plot(data, title, ax)

plt.tight_layout() # stops overlapping
plt.show()

# MA plot: mean expression (x) against log fold change (y), shows if fold change depends on expression level:
def ma_plot(data, title, ax):
    ns = data[data["regulation"] == "NS"]
    up = data[data["regulation"] == "Up"]
    down = data[data["regulation"] == "Down"]

# log2 of baseMean puts expression on the same log scale as the fold change
    ax.scatter(np.log2(ns["baseMean"]), ns["log2FoldChange"],
               s=4, color="lightgrey", alpha=0.5, label="NS")
    ax.scatter(np.log2(up["baseMean"]), up["log2FoldChange"],
               s=4, color="red", alpha=0.8, label="Up")
    ax.scatter(np.log2(down["baseMean"]), down["log2FoldChange"],
               s=4, color="blue", alpha=0.8, label="Down")

# solid line at 0 = no change, dashed lines at the fold change cut-offs
    ax.axhline(0, color="0.4", linewidth=0.9)
    for fc in (poslogfold, neglogfold):
        ax.axhline(fc, color="0.6", linewidth=0.8, linestyle="--")

    ax.set_title(title)
    ax.set_xlabel("A: mean expression")
    ax.set_ylabel("M: log fold change")
    ax.legend(frameon=False, markerscale=3, loc="upper left")


fig, axes = plt.subplots(1, 2, figsize=(12, 4.4), sharey=True)

# sharey=True gives both plots the same y-axis

for data, title, ax in zip(datasets, titles, axes):
    ma_plot(data, title, ax)

plt.tight_layout()
plt.show()

# histogram of raw p-values:
def pvalue_histogram(data, title, ax):
    sns.histplot(data["pvalue"].dropna(), bins=50, ax=ax) # .dropna() removes NaN vaules
    ax.set_title(title)
    ax.set_xlabel("p-value")
    ax.set_ylabel("Number of genes")


fig, axes = plt.subplots(1, 2, figsize=(12, 4.4), sharey=True)

for data, title, ax in zip(datasets, titles, axes):
    pvalue_histogram(data, title, ax)

plt.tight_layout()
plt.show()

# number of genes to show in the heatmap
top_n = 20

# for each gene takes the smaller (more significant) padj of the two comparisons
df_merged["min_padj"] = np.minimum(df_merged["padj_" + titles[0]], df_merged["padj_" + titles[1]])
top_genes = df_merged.sort_values("min_padj").head(top_n)

lfc_columns = []
for name in titles:
    lfc_columns.append("log2FoldChange_" + name) # adds item to the end of a list

heat_data = top_genes.set_index("gene_id")[lfc_columns]

# heatmap of log fold change for the top genes in both comparisons
plt.figure(figsize=(5, 9))
sns.heatmap(heat_data, cmap="coolwarm", center=0, yticklabels=True,
            cbar_kws={"label": "log2 fold change"}) 

# center=0 makes white = no change, red = up, blue = down

plt.title("Top " + str(top_n) + " genes by adjusted p-value")
plt.xlabel("Comparison")
plt.ylabel("Gene")
plt.tight_layout()
plt.show()

# colums to show in the gene lists
cols = ["gene_id", "log2FoldChange", "pvalue", "padj"]

for data, title in zip(datasets, titles):
    up = data[data["regulation"] == "Up"][cols].sort_values("log2FoldChange", ascending=False)
    down = data[data["regulation"] == "Down"][cols].sort_values("log2FoldChange")

    print(title)
    print("Upregulated genes:", len(up))
    print(up.head(10))
    print("Downregulated genes:", len(down))
    print(down.head(10))
