# When Food Giants Misbehave: Corporate Crime in the News

How do newspapers frame misconduct by multinational food companies, as **crime** or as
**bad luck**? A computational framing analysis of 30,894 English-language newspaper articles
on 230 food corporations from 2008 to 2025, built in R.

![R](https://img.shields.io/badge/R-quanteda%20%7C%20seededlda-276DC3?logo=r&logoColor=white)
![License: MIT](https://img.shields.io/badge/license-MIT-green)

Media can act as social control by exposing corporate wrongdoing, but they also depend on
the same companies for news and advertising. This project measures which story wins: the
*scandal* frame (the company acted) or the *disaster* frame (something happened to it).

## Findings

| | |
|---|---:|
| Companies (45 countries, 80 % listed) | 230 |
| Articles, Jan 2008 – Sep 2025 | 30,894 |
| Articles about a crisis | 9,177 (30 %) |

- **Crime is the exception, even in crisis coverage.** Sustainability (18 %) and geopolitics (17 %)
  are the largest frames. Explicit organisational deviance, such as fraud or corruption, makes up
  only 14 %.
- **The outlet decides the story.** The financial press frames misconduct as legal or operational
  risk, while tabloids such as MailOnline lean towards scandal. In a hand-picked comparison, outlets
  from the Global South use the deviance frame four times as often as Western financial papers
  (21 % vs. 5 %).
- **Each company has its own profile.** Nestlé is framed as a repeat offender and leads on
  sustainability at the same time. Tyson Foods is framed through labour relations, PepsiCo and
  Coca-Cola through lawsuits.
- **Scandals fade, disasters stay.** Deviance coverage comes in short spikes. COVID-19 (2020) and the
  war in Ukraine (2022) dominate for months and crowd out critical frames.
- **Sustainability works as a shield.** It grows steadily from 2018, and during the financial crisis
  it rose right after deviance coverage peaked.
- **Tone marks crime.** The more negative an article, the more likely it is framed as deviance
  (odds ratio 0.16 per sentiment unit, p < 0.001).

<p align="center">
  <img src="figures/frame_distribution.png" width="44%" alt="Donut chart of crisis frames: sustainability 18 %, geopolitics 16.7 %, operational crisis 14.8 %, legal proceedings 14.5 %, organisational deviance 13.6 %, labour relations 12.2 %, social institutional 10.2 %">
  <img src="figures/corporate_fingerprint.png" width="54%" alt="Heatmap of frame shares for eight major food companies">
</p>
<p align="center"><sub><b>Left:</b> share of crisis frames (residual topics excluded).
<b>Right:</b> frame profile of eight major companies. Labels in German.</sub></p>

## How it works

```mermaid
flowchart LR
    A[NexisUni RTF exports] --> B[01–04 patch, convert,<br/>parse articles]
    B --> C[05 lemmatise]
    C --> D[06–11 crisis dictionary,<br/>keyness, gold standard]
    D --> E[12 Naive Bayes<br/>benchmark]
    D --> F[13–14 seeded LDA<br/>7 frames]
    F --> G[15–17 trends, sources,<br/>regression, network]
```

1. **Corpus.** All newspaper articles that name one of the companies in the headline or lead
   paragraph, so routine business news forms the baseline. A custom parser separates article text
   from database metadata.
2. **Crisis filter.** A dictionary built from the criminological literature and keyness analysis.
   Validated against 400 hand-coded articles, it reaches F1 = 0.77, ahead of a Naive Bayes
   classifier (F1 = 0.71).
3. **Frames.** A seeded LDA, refined in two rounds, assigns each crisis article to one of seven
   frames, from organisational deviance and legal proceedings to geopolitics and operational crisis.
4. **Tone.** Lexicoder Sentiment Dictionary scores feed a logistic regression of frame type on
   sentiment, controlling for outlet and year.

`script/00-main.R` runs the pipeline. Early drafts are kept in [`archive/`](archive/).

## Run it

The news articles are licensed through LexisNexis and are not included. The reference corpus comes
from the [Leipzig Corpora Collection](https://wortschatz.uni-leipzig.de/en/download).

```r
install.packages(c("tidyverse", "furrr", "data.table", "quanteda", "quanteda.textstats",
                   "quanteda.textplots", "quanteda.textmodels", "lexicon", "yardstick",
                   "seededlda", "caret", "jtools", "broom", "ggstance", "igraph"))
```

Set `RUN_PARSING <- TRUE` in `00-main.R` to rebuild the corpus from raw exports (needs
[pandoc](https://pandoc.org/)), otherwise the pipeline starts from the cached CSVs in `data/`.

## Known issues

- The code was corrected in October 2026: the dictionary now matches lemmas and multi-word terms,
  unpatched files are no longer dropped, and the sentiment score counts negated phrases. Numbers can
  differ slightly from the original write-up.
- The comparison of Global North and South uses a small, hand-picked list of outlets
  (`15b-advanced_deep_dives.R`).
- English-language papers only, so non-Anglo companies mostly appear when something goes wrong.

## License

Code under [MIT](LICENSE). News articles are not part of this repository.
