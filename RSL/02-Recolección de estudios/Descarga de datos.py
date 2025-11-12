import time
import pandas as pd
from serpapi import GoogleSearch

num_results = 300
query = '"windowing" AND ("inductive" OR "induction") AND ("sampling" OR "subset") AND ("quinlan" OR "furnkranz") AND ("decision tree" OR "rule") -sound -"signal" -"concept drifts" -"evolutionary algorithms" -"clustering algorithm"',
api_key = ""

results = []
for start in range(0, num_results, 10):
    print(start)
    params = {"engine": "google_scholar", "q": query,
              "start": start, "api_key":api_key, "as_ylo":1983,
              "as_yhi":2020, "lr":"lang_en", "as_vis":1}
    time.sleep(5)
    search = GoogleSearch(params)
    results += search.get_dict().get('organic_results', [])
    if len(results) >= num_results:
        break    

df = pd.DataFrame(results)
df.to_csv("Estudios recolectados.csv", index = False)
