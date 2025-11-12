import pandas as pd

df = pd.read_csv("C:/Users/David/resultados-83-20.csv")

df['publication_info'] = df['publication_info'].apply(eval)

df['authors'] = df['publication_info'].apply(
    lambda x: (
        x['summary'].split(" - ")[0]
    )
)

df['venue-year'] = df['publication_info'].apply(
    lambda x: (
        x['summary'].split(" - ")[1]
    )
)

df['venue'] = df['venue-year'].apply(
    lambda x: (
        x.split(", ")[0]
        if len(x.split(", ")) == 2
        else x if isinstance(x, str) and x.isalnum() and not x.isdigit()
        else None
    )
)

df['year'] = df['venue-year'].apply(
    lambda x: (
        x.split(", ")[1]
        if len(x.split(", ")) == 2
        else x if isinstance(x, str) and x.strip().isdigit()
        else None
    )
)

df['source'] = df['publication_info'].apply(
    lambda x: (
        x['summary'].split(" - ")[2]
        if len(x['summary'].split(" - ")) >= 3
        else None
    )
)


df[['title', 'link', 'authors', 'venue', 'source', 'year']].to_csv('Estudios recolectados parsing.csv',  index = False)
