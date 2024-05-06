# Data provenance

The corpus is [Health News in Twitter](https://archive.ics.uci.edu/dataset/438/health+news+in+twitter), collected in 2015 using the Twitter API and distributed through the UCI Machine Learning Repository. The project reads the 16 individual feeds at [this commit in Amir Karami’s mirror](https://github.com/amir-karami/Health-News-Tweets-Data/tree/6147b6ab17fb3783e29a7d8ea4537e0c4b6ee837). These files span June 2011 to April 2015. The collection date is not the date of the tweets.

`sources.csv` records the account labels, SHA-256 digests, and expected record counts. The combined mirror file is not used. Raw tweet text downloads locally and is not included in this repository. The public outputs contain aggregated counts, terms, and model metrics.
