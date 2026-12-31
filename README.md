# ggplot-musings

**Explanatory data visualisations in R, built with `ggplot2` and the `tidyverse`.** Each folder holds the code and the finished graphic, so you can see the result and then learn how it was made.

![R](https://img.shields.io/badge/R-276DC3?logo=r&logoColor=white)
![ggplot2](https://img.shields.io/badge/ggplot2-1A162D)
![tidyverse](https://img.shields.io/badge/tidyverse-1A162D?logo=tidyverse&logoColor=white)
[![Follow on X](https://img.shields.io/badge/X-@RProDigest-000000?logo=x&logoColor=white)](https://x.com/RProDigest)

---

## Featured: visual notes on deep learning and AI

<table>
<tr>
<td width="50%" valign="top">
<a href="Why%20go%20Deep"><img src="Why%20go%20Deep/Plots/why_go_deep_lecun.png" alt="Why go deep? Because the world is compositional"></a>
<br><b><a href="Why%20go%20Deep">Why go deep?</a></b><br>
Yann LeCun's case for deep learning: images, text and speech are built in layers of increasing abstraction.
</td>
<td width="50%" valign="top">
<a href="Linear%20Algebra%20and%20DataViz"><img src="Linear%20Algebra%20and%20DataViz/Plots/space_stretching.png" alt="Classification is geometry: stretch the space"></a>
<br><b><a href="Linear%20Algebra%20and%20DataViz">Classification is geometry</a></b><br>
Alfredo Canziani's notes on how networks stretch space, with every transformation computed in R.
</td>
</tr>
<tr>
<td width="50%" valign="top">
<a href="Attention%20and%20the%20Transformer"><img src="Attention%20and%20the%20Transformer/Plots/attention_transformer.png" alt="Attention is a soft lookup: ask every key"></a>
<br><b><a href="Attention%20and%20the%20Transformer">Attention and the Transformer</a></b><br>
Hard and soft attention maps, the encoder module and positional encoding, from Canziani's NYU notes.
</td>
<td width="50%" valign="top">
<a href="AI%20RAN"><img src="AI%20RAN/ai_ran_crossing_the_chasm_v2.png" alt="AI-RAN is crossing the chasm"></a>
<br><b><a href="AI%20RAN">AI-RAN is crossing the chasm</a></b><br>
AI-RAN on the diffusion-of-innovations curve, with the three pillars that bridge Moore's chasm.
</td>
</tr>
<tr>
<td width="50%" valign="top">
<a href="Custom%20Chips"><img src="Custom%20Chips/Plots/custom_chips.png" alt="NVIDIA's customers are becoming its competitors"></a>
<br><b><a href="Custom%20Chips">Custom chips: is it working?</a></b><br>
Broadcom against NVIDIA in three numbers: growth, quarterly revenue and a forecast that custom chips could out-ship GPUs by 2028.
</td>
<td width="50%" valign="top">
<a href="ggsql"><img src="ggsql/Plots/ggsql_grammar.png" alt="SQL, meet the grammar of graphics"></a>
<br><b><a href="ggsql">SQL, meet the grammar of graphics</a></b><br>
Posit's ggsql, clause by clause: a SQL query that draws a chart, with the ggplot2 twin of every layer.
</td>
</tr>
</table>

---

## Gallery

<table>
<tr>
<td width="50%" valign="top">
<a href="AI%20History"><img src="AI%20History/ai_history.png" alt="From threshold logic to deep learning"></a>
<br><b><a href="AI%20History">From threshold logic to deep learning</a></b><br>
Ten milestones in the history of AI: two waves of enthusiasm, two retreats, then breakthroughs.
</td>
<td width="50%" valign="top">
<a href="Compute"><img src="Compute/Plot/scaling_laws_twitter.png" alt="More compute, lower error"></a>
<br><b><a href="Compute">More compute, lower error</a></b><br>
Illustrative scaling laws on a log-log scale, after Kaplan et al. (2020) and Hoffmann et al. (2022).
</td>
</tr>
<tr>
<td width="50%" valign="top">
<a href="DataCentreSimulation"><img src="DataCentreSimulation/simpsons_paradox_water_usage.png" alt="Simpson's paradox in water usage"></a>
<br><b><a href="DataCentreSimulation">Simpson's paradox: water usage</a></b><br>
Why an "average" misleads: data centres versus golf courses, globally and locally.
</td>
<td width="50%" valign="top">
<a href="Let%20The%20Data%20Speak"><img src="Let%20The%20Data%20Speak/let-the-data-speak.png" alt="Let the data speak"></a>
<br><b><a href="Let%20The%20Data%20Speak">Let the data speak</a></b><br>
The same numbers on two axes: how a truncated scale turns a 4% change into a dramatic story.
</td>
</tr>
<tr>
<td width="50%" valign="top">
<a href="Globe_Plot_Europe"><img src="Globe_Plot_Europe/Plots/europe_marriage.png" alt="Marriage age in Europe"></a>
<br><b><a href="Globe_Plot_Europe">Marriage age in Europe</a></b><br>
A globe-style map of the average age women marry across Europe, from Eurostat data.
</td>
<td width="50%" valign="top">
<a href="TidyPlots"><img src="TidyPlots/GreenHouseEmissions/GHG_Emissions.png" alt="Greenhouse gas emissions"></a>
<br><b><a href="TidyPlots">Greenhouse gas emissions</a></b><br>
Emissions by country income group, in megatonnes of CO₂ equivalent per year.
</td>
</tr>
<tr>
<td width="50%" valign="top">
<a href="TidyPlots"><img src="TidyPlots/heat_map.png" alt="Life expectancy by continent"></a>
<br><b><a href="TidyPlots">Life expectancy by continent</a></b><br>
A Gapminder heat map of mean life expectancy from 1952 to 2007.
</td>
<td width="50%" valign="top">
<a href="penguins"><img src="penguins/penguins.png" alt="Palmer penguins: body mass versus flipper length"></a>
<br><b><a href="penguins">Palmer penguins</a></b><br>
Gentoo penguins' size advantage: body mass against flipper length by species and sex.
</td>
</tr>
<tr>
<td width="50%" valign="top">
<a href="ggforce"><img src="ggforce/example_ggfotify.png" alt="Penguins annotated with ggforce"></a>
<br><b><a href="ggforce">ggforce annotations</a></b><br>
Shorter flippers versus longer reach, with outliers called out using <code>ggforce</code> and <code>tidyclust</code>.
</td>
<td width="50%" valign="top">
<a href="MyXBanner"><img src="MyXBanner/RProDigest_Banner_.png" alt="RProDigest X banner"></a>
<br><b><a href="MyXBanner">X banner</a></b><br>
The workflow behind the RProDigest banner on X, made with the tidyverse.
</td>
</tr>
<tr>
<td width="50%" valign="top">
<a href="Toyota%20Diesel"><img src="Toyota%20Diesel/Plots/toyota_v6_vs_v8.png" alt="The smaller 3.3L V6 diesel out-muscles Toyota's 4.5L V8"></a>
<br><b><a href="Toyota%20Diesel">Toyota diesel: V6 versus V8</a></b><br>
Toyota's 3.3L V6 diesel against the 4.5L V8 it replaces: 13.5% more power and 7.7% more torque.
</td>
<td width="50%" valign="top">
<a href="Internet%20Use%20Africa"><img src="Internet%20Use%20Africa/Plots/internet_use_by_region.png" alt="Africa is coming online, but most people are still offline"></a>
<br><b><a href="Internet%20Use%20Africa">Internet use by region</a></b><br>
ITU internet use, 2020 against 2026: Africa rose from 27% to 42%, the only region still below half online.
</td>
</tr>
<tr>
<td width="50%" valign="top">
<a href="Prime%202027"><img src="Prime%202027/Plots/Prime2027.png" alt="2027 ends a 1,848-year wait"></a>
<br><b><a href="Prime%202027">2027 ends a 1,848-year wait</a></b><br>
Only five years from 1 to 2027 are a safe prime, a super-prime and a lower twin prime at once.
</td>
<td width="50%" valign="top">
<a href="Chess%20Quote"><img src="Chess%20Quote/Plots/chess_quote.png" alt="In chess, the game ends when the king falls"></a>
<br><b><a href="Chess%20Quote">In chess, the game ends when the king falls</a></b><br>
A quote poster rebuilt from a photograph: board, pieces and crumpled note all drawn in ggplot2, with no image files.
</td>
</tr>
<tr>
<td width="50%" valign="top">
<a href="Shannon%20and%20CQI"><img src="Shannon%20and%20CQI/Plots/shannon_cqi.png" alt="Even a perfect receiver needs 22 dB for 5G's top CQI"></a>
<br><b><a href="Shannon%20and%20CQI">Even a perfect receiver needs 22 dB for 5G's top CQI</a></b><br>
5G NR's CQI table 2 as a staircase under Shannon's limit: CQI 15 needs at least 22.3 dB.
</td>
<td width="50%" valign="top">
<a href="Data%20Centre%20Electricity"><img src="Data%20Centre%20Electricity/Plots/data_centre_electricity.png" alt="Data centres are on course to use 2.3 times the electricity by 2030"></a>
<br><b><a href="Data%20Centre%20Electricity">Data centres: 2.3× the electricity by 2030</a></b><br>
The IEA's Base Case goes from 415 TWh in 2024 to about 945 TWh in 2030, with 78% of the growth in the US and China.
</td>
</tr>
<tr>
<td width="50%" valign="top">
<a href="Mobile%20Money%20Africa"><img src="Mobile%20Money%20Africa/Plots/mobile_money_africa.png" alt="67% of the world's mobile money moves in Sub-Saharan Africa"></a>
<br><b><a href="Mobile%20Money%20Africa">Mobile money in Sub-Saharan Africa</a></b><br>
GSMA data for 2025: $1.4 trillion of the $2.1 trillion moved in Sub-Saharan Africa, with South Asia next at $304 billion.
</td>
<td width="50%" valign="top">
<a href="Usage%20Gap"><img src="Usage%20Gap/Plots/usage_gap.png" alt="790 million people in Sub-Saharan Africa have a signal and still don't use mobile internet"></a>
<br><b><a href="Usage%20Gap">Covered but not connected</a></b><br>
GSMA data for 2024: 65% of Sub-Saharan Africa has a mobile broadband signal and doesn't use it, the widest gap of any region.
</td>
</tr>
<tr>
<td width="50%" valign="top">
<a href="Inference%20Cost"><img src="Inference%20Cost/Plots/inference_cost.png" alt="GPT-3.5-level AI got 286 times cheaper in 23 months"></a>
<br><b><a href="Inference%20Cost">GPT-3.5-level AI got 286 times cheaper</a></b><br>
Stanford's AI Index: from $20 to $0.07 per million tokens between November 2022 and October 2024.
</td>
<td width="50%" valign="top">
<a href="Ants%20Never%20Quit"><img src="Ants%20Never%20Quit/Plots/ants_never_quit.png" alt="Ants never quit: a line of ants climbs a wall, swims a pool and digs under a boulder"></a>
<br><b><a href="Ants%20Never%20Quit">Ants never quit</a></b><br>
One trail, three obstacles: over the wall, across the pool, under the boulder. Every ant is drawn with ggplot2.
</td>
</tr>
<tr>
<td width="50%" valign="top">
<a href="Innovation%20Rankings"><img src="Innovation%20Rankings/Plots/innovation_rankings.png" alt="South Korea, China, Japan and Singapore climbed the innovation rankings while most of Europe slipped"></a>
<br><b><a href="Innovation%20Rankings">The innovation rankings, untwisted</a></b><br>
The Economist's Global Innovation Index bump chart, retold as a before and after chart with ggforce, with the original alongside: South Korea rose from 10th to 4th from 2020 to 2026, while most of Europe slipped.
</td>
<td width="50%" valign="top">
</td>
</tr>
</table>

---

## More code

| Folder | What it covers |
|---|---|
| [ggalluvial](ggalluvial) | Flow diagrams with `ggalluvial` and interactive `parcats`, using Gapminder data for Asia |
| [ggplot_vs_lattice](ggplot_vs_lattice) | "A tale of two libraries": monthly CRAN downloads of `ggplot2` versus `lattice`, via `cranlogs` |
| [ggplot use title instead of legend](ggplot%20use%20title%20instead%20of%20legend) | Replacing a legend with a coloured title |
| [USA_BivariatePlot](USA_BivariatePlot) | A bivariate choropleth of the USA |
| [Top Topics on Twitter](Top%20Topics%20on%20Twitter) | Charting the top topics on Twitter |
| [Trends](Trends) | A US trend atlas and trending topics on X |

---

## Author

**[@RProDigest](https://github.com/RProDigest)** · [X](https://x.com/RProDigest) · [LinkedIn](https://www.linkedin.com/in/mubanga-nsofu/)
