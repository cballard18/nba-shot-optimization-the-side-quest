# You Don't Need a Three Here

When does a 2 beat a 3 late in NBA games? This repo builds a win probability model from 2016–2026 play-by-play, then compares the expected win probability (eWP) of a 2 and a 3 for every second and score in the last three minutes of regulation.

## Method

- **Win probability:** 20 small neural nets, each trained on a bootstrap resample of games, averaged. Inputs: home margin, time remaining, possession, pregame spread. On 2,125 held-out games: 0.147 Brier, 0.442 log loss.
- **eWP:** [nbasim](https://github.com/cballard18/nba-pbp-sim-general/tree/package) forces a 2 or a 3 and plays out the rest of the possession (free throws, rebounds, what follows an offensive rebound) with league-average odds. Each of the 20 nets scores the end state.
- **Recommendation:** a shot is the call when it adds more than 1% to win probability and 18 of the 20 nets agree.

## Layout

```
01_data.R            raw hoopR play-by-play -> data/clean_pbp.parquet
02_wp_model.R        trains the 20-net ensemble -> models/
03_ewp.R             eWP grid -> data/eWP3_results.parquet (~10 min)
article_analysis.R   every figure and number in the article -> figures/
interactive_sims.R   data for the two interactives -> interactive/ (~1 hour)
functions.R          shared functions
```

Run the scripts in that order. `data/*.parquet` is not committed; `01_data.R` rebuilds it from hoopR. Install nbasim with `remotes::install_github("cballard18/nba-pbp-sim-general@package")`.

## Interactives

Both live in `interactive/` and run entirely in the browser.

- `index.html`, **Make the Call:** a random late-game spot, you pick a 2 or a 3, and the game plays out to the buzzer. Reads `spots/`.
- `win-probability.html`, **win probability calculator:** sliders (or typed values) for the clock, score, spread and possession. Reads `wp_model.json`, the same ensemble as the article.

Preview locally (a plain file:// open won't load the data):

```
cd interactive && python3 -m http.server
```

then open `localhost:8000/index.html` or `localhost:8000/win-probability.html`.

To publish, upload the whole `interactive/` folder to any static host and embed each page with an iframe. Each page posts its height to the parent so the iframe fits its content:

```html
<iframe id="make-the-call" src="https://YOURSITE/interactive/index.html"
  style="width:100%;max-width:720px;height:640px;border:0" loading="lazy"></iframe>
<script>
  addEventListener('message', e => {
    if (e.data?.type === 'make-the-call:height')
      document.getElementById('make-the-call').style.height = e.data.height + 'px';
  });
</script>
```

For the calculator, use `win-probability.html` and the message type `wp-calculator:height`.

## Caveats

- Not causal: real shot choice also reflects the defense, personnel and the shot clock.
- Shooting and rebounding are league averages, not team or player specific.
- Recommendations assume a pick'em spread, no home court, and a possession that starts after a defensive rebound.
