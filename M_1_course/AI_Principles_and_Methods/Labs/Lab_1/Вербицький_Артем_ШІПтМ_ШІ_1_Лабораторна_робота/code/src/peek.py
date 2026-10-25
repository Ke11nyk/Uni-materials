import pandas as pd

df = pd.read_parquet("data/welfake_prepared.parquet")
s = df.loc[df.split == "train", "text_clean"]
for w in ["pic", "https", "or email"]:
    m = s[s.str.contains(rf"\b{w}\b", case=False, regex=True)]
    print(f"\n=== '{w}': {len(m)} текстів ===")
    for t in m.head(4):
        i = t.lower().find(w)
        print("   ...", t[max(0, i - 70): i + 90].replace("\n", " "), "...")