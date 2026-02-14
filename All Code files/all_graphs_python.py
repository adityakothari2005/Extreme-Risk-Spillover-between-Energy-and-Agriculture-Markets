# Combined Python script for generating all graphs

import pandas as pd
import matplotlib.pyplot as plt
import re
import os
import glob
import shutil

# =====================================
# Part 1 — Bulk CoVaR–VaR Plot Generator
# =====================================
#CODE

output_folder = "./CoVaR_Plots"
os.makedirs(output_folder, exist_ok=True)
summary = []

def plot_covar_var(filepath):
    filename = os.path.basename(filepath)

    # Extract asset names from filename
    match = re.search(r'CoVaR_Ln\.Returns\._(.*?)_given_Ln\.Returns\._(.*?)\.csv', filename)
    if match:
        target_raw = match.group(1).replace('.', ' ').title()
        condition_raw = match.group(2).replace('.', ' ').title()
        graph_title = f"CoVaR({target_raw} | {condition_raw}) and VaR({target_raw})"
        graph_name  = f"CoVaR_{target_raw}_given_{condition_raw}_plot.png".replace(' ', '')
    else:
        graph_title = "CoVaR and VaR Plot"
        graph_name  = filename.replace('.csv', '_plot.png')

    df = pd.read_csv(filepath)

    covar_down_col = df.columns[1]
    covar_up_col   = df.columns[5]
    var_down_col   = df.columns[8]
    var_up_col     = df.columns[9]

    plt.figure(figsize=(12, 6), dpi=120)
    plt.plot(df.index, df[var_down_col], color='#2E8B57', label='VaR downside', linewidth=1.1)
    plt.plot(df.index, df[var_up_col], color='black', label='VaR upside', linewidth=1.1)
    plt.plot(df.index, df[covar_down_col], color='#B22222', label='CoVaR downside', linewidth=1.0)
    plt.plot(df.index, df[covar_up_col], color='#1E90FF', label='CoVaR upside', linewidth=1.0)

    plt.title(graph_title, fontsize=16, fontweight='bold', pad=20)
    plt.xlabel("Index", fontsize=12)
    plt.ylabel("Value", fontsize=12)
    plt.grid(True, linestyle='-', color='lightgray', alpha=0.5)
    plt.gca().spines['top'].set_visible(False)
    plt.gca().spines['right'].set_visible(False)
    plt.legend(frameon=True, fancybox=True, framealpha=0.8, loc='upper right', fontsize=10)
    plt.tight_layout()

    save_path = os.path.join(output_folder, graph_name)
    plt.savefig(save_path, dpi=300, bbox_inches='tight')
    plt.close()

    summary.append((filename, graph_title, save_path))
    print(f"Saved: {graph_name} — Title: {graph_title}")

for file in glob.glob("./CoVaR_Ln.Returns._*_given_Ln.Returns._*.csv"):
    plot_covar_var(file)

summary_df = pd.DataFrame(summary, columns=["Source File", "Graph Title", "Saved Path"])
summary_csv_path = os.path.join(output_folder, "CoVaR_Plot_Summary.csv")
summary_df.to_csv(summary_csv_path, index=False)

print("\nAll CoVaR plots saved inside:", output_folder)
print("Summary CSV created at:", summary_csv_path)


# =====================================
# Part 2 — Date vs Value Plots
# =====================================

file_path = "./Returns_Data.xlsx"  # update if needed

try:
    df2 = pd.read_excel(file_path)
except:
    df2 = pd.read_excel(file_path.replace(".xlsx", ".xltx"))


# Parse date column

date_col = df2.columns[0]
df2[date_col] = pd.to_datetime(df2[date_col], errors='coerce', dayfirst=True)
df2 = df2.dropna(subset=[date_col])


output_folder_2 = "./Date_Value_Plots"
os.makedirs(output_folder_2, exist_ok=True)

for col in df2.columns[1:]:
    plt.figure(figsize=(10, 5))
    plt.plot(df2[date_col], df2[col], color="steelblue", linewidth=1.5)
    plt.title(f"{date_col} vs {col}", fontsize=14, fontweight="bold", pad=10)
    plt.xlabel("Date", fontsize=12)
    plt.ylabel(col, fontsize=12)
    plt.grid(True, linestyle='--', alpha=0.6)
    plt.tight_layout()

    filename = f"{date_col}_vs_{col}.png".replace(" ", "_")
    save_path = os.path.join(output_folder_2, filename)
    plt.savefig(save_path, dpi=300, bbox_inches='tight')
    plt.close()

    print(f"Saved plot: {filename}")

zip_path = "./Date_Value_Plots.zip"
shutil.make_archive(zip_path.replace(".zip", ""), 'zip', output_folder_2)

print("\nAll Date-Value plots saved and zipped at:", zip_path)