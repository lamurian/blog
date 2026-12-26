# References for the data visualization course

For whoever writes a chapter of `content/lectures/dataviz/`. The outline is in
[lectures.md](lectures.md).

**How far these were checked, in December 2026.** Each record comes from CrossRef or
OpenAlex, and OpenAlex marks none as retracted. The notes rest on the **abstracts,
not the full papers**, unless they say *Read*: then the parts that a chapter cites were
read in the paper. Three have no abstract there (Newman & Scholl, Ho et al.,
Pocock et al.), so their notes rest on the title and general knowledge. Read a paper
before a chapter cites a finding from it.

CHI papers are full conference papers, which are peer reviewed. *Guidance* means advice
by experts, not evidence that the advice works.

## Where the evidence is mixed

- **Cutting the axis.** It makes differences look larger (Yang et al.), and still it can
  be the right choice (Correll et al. 2020). The course teaches zero for bars, and
  elsewhere a scale chosen by what difference matters, with the choice stated.
- **Confidence intervals.** They are the standard, and `lectures.md` asks for them. Alone,
  they make effects look larger than they are for a patient (Hofman et al.). Show
  the patients as well.
- **The best uncertainty plot.** It depends on the task. Few of these studies used
  clinicians or health data.
- **Icon arrays.** They help understanding (Zipkin et al.), but can make a risk seem
  smaller (Galesic et al.).

## The whole course

- Franconeri, S. L., Padilla, L. M., Shah, P., Zacks, J. M., & Hullman, J. (2021). The
  Science of Visual Data Communication: What Works. *Psychological Science in the Public
  Interest*, 22(3), 110–161. <https://doi.org/10.1177/15291006211051956>
  *Review.* Start here. The visual system takes in overall statistics fast but compares
  subsets slowly; good graphics spare working memory, guide attention and keep to
  conventions. Has a published correction, 10.1177/15291006221099494: read it too.
- Weissgerber, T. L., Milic, N. M., Winham, S. J., & Garovic, V. D. (2015). Beyond Bar
  and Line Graphs: Time for a New Data Presentation Paradigm. *PLOS Biology*, 13(4),
  e1002128. <https://doi.org/10.1371/journal.pbio.1002128>
  *Systematic review, 703 physiology papers.* Small samples were mostly shown as bar and
  line graphs, though many distributions give the same bar. Chapter 3.
- Weissgerber, T. L., Winham, S. J., Heinzen, E. P., et al. (2019). Reveal, Don’t
  Conceal: Transforming Data Visualization to Improve Transparency. *Circulation*,
  140(18), 1506–1518. <https://doi.org/10.1161/circulationaha.118.037777>
  *Systematic review and primer.* 47.7% of papers with data figures used bars for
  continuous data. Practical advice on dot, box and violin plots, and on matching the
  figure to the design. Chapters 3 and 8.

## 1. `purpose`

- Xiong, C., Van Weelden, L., & Franconeri, S. (2020). The Curse of Knowledge in Visual
  Data Communication. *IEEE Transactions on Visualization and Computer Graphics*,
  26(10), 3051–3062. <https://doi.org/10.1109/tvcg.2019.2917689>
  *Experiments.* People told a backstory expect others to see the same pattern in the
  chart, even when asked to ignore what they know. *Read.* Four experiments. **Limit:**
  students who had not made the graphs; the authors only predict a stronger effect in
  those who had, and call their remedies, such as asking others, untested.
- Rougier, N. P., Droettboom, M., & Bourne, P. E. (2014). Ten Simple Rules for Better
  Figures. *PLoS Computational Biology*, 10(9), e1003833.
  <https://doi.org/10.1371/journal.pcbi.1003833>
  *Guidance, no new data.* Ten rules, starting from the audience and the message.
  *Read* (rules 1, 2, 4 and 9).
- Gelman, A., Pasarica, C., & Dodhia, R. (2002). Let's Practice What We Preach: Turning
  Tables into Graphs. *The American Statistician*, 56(2), 121–130.
  <https://doi.org/10.1198/000313002317572790>
  *Worked redesigns.* Tables from one journal issue redrawn as graphs, often in less
  space. For graph or table. *Read.* They redraw seven of the 60 tables of numbers in one
  issue. Tables suit exact values and graphs suit comparisons; a graph costs more effort,
  also for the reader. **Limit:** their opinion as experts, and some studies they review
  found tables better.

## 2. `perception`

- Cleveland, W. S., & McGill, R. (1984). Graphical Perception: Theory, Experimentation,
  and Application to the Development of Graphical Methods. *Journal of the American
  Statistical Association*, 79(387), 531–554.
  <https://doi.org/10.1080/01621459.1984.10478080>
  *Theory and experiments.* The ordering of visual tasks by accuracy. The AI course
  cites the authors' shorter 1985 paper in *Science*.
- Heer, J., & Bostock, M. (2010). Crowdsourcing graphical perception: Using mechanical
  turk to assess visualization design. *Proceedings of CHI 2010*, 203–212.
  <https://doi.org/10.1145/1753326.1753357>
  *Experiments, crowdsourced.* Replicates the earlier work on spatial encoding, and adds
  area, chart size and gridlines.
- Ajani, K., Lee, E., Xiong, C., Knaflic, C. N., Kemper, W., & Franconeri, S. (2022).
  Declutter and Focus: Empirically Evaluating Design Guidelines for Effective Data
  Communication. *IEEE Transactions on Visualization and Computer Graphics*, 28(10),
  3351–3364. <https://doi.org/10.1109/tvcg.2021.3068337>
  *Experiment, students.* Removing clutter raised ratings of professionalism; adding
  focus raised clarity and memory for the highlighted pattern. **Limit:** memory tasks
  only, as the authors say.

## 3. `distribution`

- Newman, G. E., & Scholl, B. J. (2012). Bar graphs depicting averages are perceptually
  misinterpreted: The within-the-bar bias. *Psychonomic Bulletin & Review*, 19(4),
  601–607. <https://doi.org/10.3758/s13423-012-0247-5>
  *Experiments.* The within-the-bar bias: values inside a bar are judged likelier than
  values just above it.
- Riedel, N., Schulz, R., Kazezian, V., & Weissgerber, T. (2022). Replacing bar graphs
  of continuous data with more informative graphics: are we making progress? *Clinical
  Science*, 136(15), 1139–1156. <https://doi.org/10.1042/cs20220287>
  *Meta-research, 227,998 papers.* Automated screening of 23 fields, 2010 to 2020. In
  2020, 4% to 58% of papers, depending on the field, used bars for continuous data. Some
  fields improved.
- Allen, M., Poggiali, D., Whitaker, K., Marshall, T. R., van Langen, J., & Kievit, R.
  A. (2021). Raincloud plots: a multi-platform tool for robust data visualization.
  *Wellcome Open Research*, 4, 63. <https://doi.org/10.12688/wellcomeopenres.15191.2>
  *Tutorial.* Raincloud plots: raw data, density and summary in one. We draw ours in
  plain `ggplot2`. Cite version 2; the journal reviews in the open, after publication.
- Matejka, J., & Fitzmaurice, G. (2017). Same Stats, Different Graphs: Generating
  Datasets with Varied Appearance and Identical Statistics through Simulated Annealing.
  *Proceedings of CHI 2017*, 1290–1294. <https://doi.org/10.1145/3025453.3025912>
  *Method.* Data sets with the same statistics and very different pictures. One sentence
  only: Anscombe is already in the statistics course.

## 4. `uncertainty`

- Cumming, G., Fidler, F., & Vaux, D. L. (2007). Error bars in experimental biology.
  *The Journal of Cell Biology*, 177(1), 7–11. <https://doi.org/10.1083/jcb.200611141>
  *Guidance.* Error bars may be SD, SE or CI, so the legend must say which. Eight rules.
- Belia, S., Fidler, F., Williams, J., & Cumming, G. (2005). Researchers Misunderstand
  Confidence Intervals and Standard Error Bars. *Psychological Methods*, 10(4), 389–396.
  <https://doi.org/10.1037/1082-989x.10.4.389>
  *Survey, 473 authors of papers.* Many researchers misread how error bars relate to
  significance, and confuse CI with SE.
- Correll, M., & Gleicher, M. (2014). Error Bars Considered Harmful: Exploring Alternate
  Encodings for Mean and Error. *IEEE Transactions on Visualization and Computer
  Graphics*, 20(12), 2142–2151. <https://doi.org/10.1109/tvcg.2014.2346298>
  *Experiments, crowdsourced.* Gradient and violin plots served inference better than
  bars with error bars.
- Hofman, J. M., Goldstein, D. G., & Hullman, J. (2020). How Visualizing Inferential
  Uncertainty Can Mislead Readers About Treatment Effects in Scientific Results.
  *Proceedings of CHI 2020*, 1–12. <https://doi.org/10.1145/3313831.3376454>
  *Two experiments.* Readers overestimated a treatment more when shown confidence
  intervals than prediction intervals. The case for drawing both the mean's uncertainty
  and the patients' spread.
- Hullman, J., Resnick, P., & Adar, E. (2015). Hypothetical Outcome Plots Outperform
  Error Bars and Violin Plots for Inferences about Reliability of Variable Ordering.
  *PLOS ONE*, 10(11), e0142444. <https://doi.org/10.1371/journal.pone.0142444>
  *Experiment.* Animated draws beat error bars and violins for comparing two or three
  quantities, not for a single one. Our pages are static: small multiples of draws are
  our adaptation, not what was tested.
- Kay, M., Kola, T., Hullman, J. R., & Munson, S. A. (2016). When (ish) is My Bus?
  User-centered Visualizations of Uncertainty in Everyday, Mobile Predictive Systems.
  *Proceedings of CHI 2016*, 5092–5103. <https://doi.org/10.1145/2858036.2858558>
  *Design study and experiment.* Introduces quantile dotplots, which made probability
  estimates less variable than density plots. **Limit:** bus arrivals, not patients.

## 5. `change`

- Ho, J., Tumkaya, T., Aryal, S., Choi, H., & Claridge-Chang, A. (2019). Moving beyond P
  values: data analysis with estimation graphics. *Nature Methods*, 16(7), 565–566.
  <https://doi.org/10.1038/s41592-019-0470-3>
  *Correspondence.* Estimation graphics: show the difference with its interval beside
  the data. Two pages; check whether it was peer reviewed before leaning on it.
- Isenberg, P., Bezerianos, A., Dragicevic, P., & Fekete, J.-D. (2011). A Study on
  Dual-Scale Data Charts. *IEEE Transactions on Visualization and Computer Graphics*,
  17(12), 2469–2478. <https://doi.org/10.1109/tvcg.2011.160>
  *Experiment.* Charts with two scales; superimposed ones should be avoided. **Limit:**
  this is *one* variable at two scales. It does not test two variables on two axes, so
  it cannot carry that claim alone. A better source is still needed.
- Pocock, S. J., Clayton, T. C., & Altman, D. G. (2002). Survival plots of time-to-event
  outcomes in clinical trials: good practice and pitfalls. *The Lancet*, 359(9318),
  1686–1689. <https://doi.org/10.1016/s0140-6736(02)08594-x>
  *Guidance.* Survival plots. Pointer only: we have no time-to-event data.
- Morris, T. P., Jarvis, C. I., Cragg, W., Phillips, P. P. J., Choodari-Oskooei, B., &
  Sydes, M. R. (2019). Proposals on Kaplan–Meier plots in medical research and a survey
  of stakeholder views: KMunicate. *BMJ Open*, 9(9), e030215.
  <https://doi.org/10.1136/bmjopen-2019-030215>
  *Survey, 1,174 people.* Preferred additions to Kaplan-Meier plots: an extended risk
  table and confidence intervals. Pointer only. **Limit:** opinions, not comprehension.

## 6. `distortion`

- Yang, B. W., Vargas Restrepo, C., Stanley, M. L., & Marsh, E. J. (2021). Truncating
  bar graphs persistently misleads viewers. *Journal of Applied Research in Memory and
  Cognition*, 10(2), 298–311. <https://doi.org/10.1016/j.jarmac.2020.10.002>
  *Five studies.* A cut axis makes differences look larger, in 83.5% of participants,
  and also after being taught about it.
- Correll, M., Bertini, E., & Franconeri, S. (2020). Truncating the Y-Axis: Threat or
  Menace? *Proceedings of CHI 2020*, 1–12. <https://doi.org/10.1145/3313831.3376222>
  *Experiments, crowdsourced.* The effect holds across chart types and despite warning
  marks. Cutting can also help: choose the scale by what size of effect matters.
- Pandey, A. V., Rall, K., Satterthwaite, M. L., Nov, O., & Bertini, E. (2015). How
  Deceptive are Deceptive Visualizations? An Empirical Analysis of Common Distortion
  Techniques. *Proceedings of CHI 2015*, 1469–1478.
  <https://doi.org/10.1145/2702123.2702608>
  *Experiment, crowdsourced.* Measures how far common distortion techniques mislead, and
  on which questions.
- Lo, L. Y.-H., Gupta, A., Shigyo, K., Wu, A., Bertini, E., & Qu, H. (2022). Misinformed
  by Visualization: What Do We Learn From Misinformative Visualizations? *Computer
  Graphics Forum*, 41(3), 515–525. <https://doi.org/10.1111/cgf.14559>
  *Content analysis, over 1,000 charts.* 74 kinds of fault in real charts reported as
  misleading. **Limit:** a collection of complaints, not a measure of how common they
  are.
- McNutt, A., Kindlmann, G., & Correll, M. (2020). Surfacing Visualization Mirages.
  *Proceedings of CHI 2020*, 1–16. <https://doi.org/10.1145/3313831.3376420>
  *Conceptual model and method.* "Mirages": charts that look plausible but fail
  silently, from data to reader. Fits our reversed label.
- Zgraggen, E., Zhao, Z., Zeleznik, R., & Kraska, T. (2018). Investigating the Effect of
  the Multiple Comparisons Problem in Visual Analysis. *Proceedings of CHI 2018*, 1–12.
  <https://doi.org/10.1145/3173574.3174053>
  *Experiment, synthetic data.* Over 60% of the insights that users reported were false.
  The more charts you look at, the more you find.
- Wickham, H., Cook, D., Hofmann, H., & Buja, A. (2010). Graphical inference for
  infovis. *IEEE Transactions on Visualization and Computer Graphics*, 16(6), 973–979.
  <https://doi.org/10.1109/tvcg.2010.161>
  *Method.* The line-up: hide the real plot among plots of noise, and see whether
  anybody can find it.

## 7. `audience`

- Zipkin, D. A., Umscheid, C. A., Keating, N. L., et al. (2014). Evidence-Based Risk
  Communication: A Systematic Review. *Annals of Internal Medicine*, 161(4), 270–280.
  <https://doi.org/10.7326/m14-0295>
  *Systematic review, 91 studies.* Icon arrays and bar graphs improved understanding;
  absolute risk reductions beat relative ones; numbers needed to treat did worse.
  **Limit:** frequencies against percentages was inconclusive, so do not claim that "1
  in 5" beats "20%".
- Galesic, M., Garcia-Retamero, R., & Gigerenzer, G. (2009). Using icon arrays to
  communicate medical risks: Overcoming low numeracy. *Health Psychology*, 28(2),
  210–216. <https://doi.org/10.1037/a0014474>
  *Two experiments, n = 59 and 112.* Icon arrays raised accuracy at low and high
  numeracy. They also made risks seem less serious, and the number of icons mattered.
- Galesic, M., & Garcia-Retamero, R. (2011). Graph Literacy: A Cross-Cultural
  Comparison. *Medical Decision Making*, 31(3), 444–457.
  <https://doi.org/10.1177/0272989x10373805>
  *Scale and national surveys.* About a third of adults in Germany and the United States
  had both low graph literacy and low numeracy.
- Spiegelhalter, D., Pearson, M., & Short, I. (2011). Visualizing Uncertainty About the
  Future. *Science*, 333(6048), 1393–1400. <https://doi.org/10.1126/science.1191181>
  *Review.* Showing probabilities to the public. Finds little experimental evidence on
  what works.
- Crameri, F., Shephard, G. E., & Heron, P. J. (2020). The misuse of colour in science
  communication. *Nature Communications*, 11(1), 5444.
  <https://doi.org/10.1038/s41467-020-19160-7>
  *Guidance.* Colour maps with even steps that colour-blind readers can use, instead of
  rainbows.
- Lundgard, A., & Satyanarayan, A. (2022). Accessible Visualization via Natural Language
  Descriptions: A Four-Level Model of Semantic Content. *IEEE Transactions on
  Visualization and Computer Graphics*, 28(1), 1073–1083.
  <https://doi.org/10.1109/tvcg.2021.3114770>
  *Text analysis; 30 blind and 90 sighted readers.* Four levels of what a description
  can say. The two groups ranked them differently, so do not write alt text by a sighted
  author's taste.
- Kong, H., Liu, Z., & Karahalios, K. (2019). Trust and Recall of Information across
  Varying Degrees of Title-Visualization Misalignment. *Proceedings of CHI 2019*, 1–13.
  <https://doi.org/10.1145/3290605.3300576>
  *Experiments.* Readers remember the title's message more than the chart's, and still
  find the chart impartial.

## 8. `reporting`

- Phillips, R., Cro, S., Wheeler, G., et al. (2022). Visualising harms in publications
  of randomised controlled trials: consensus and recommendations. *BMJ*, 377, e068983.
  <https://doi.org/10.1136/bmj-2021-068983>
  *Consensus study.* 10 of 28 plots recommended for harms in trials, with a decision
  tree.
- Hullman, J. (2020). Why Authors Don't Visualize Uncertainty. *IEEE Transactions on
  Visualization and Computer Graphics*, 26(1), 130–139.
  <https://doi.org/10.1109/tvcg.2019.2934287>
  *Survey of 90 authors, 13 interviews.* Authors value uncertainty, and still leave it
  out. Also fits chapter 4.
- Sandve, G. K., Nekrutenko, A., Taylor, J., & Hovig, E. (2013). Ten Simple Rules for
  Reproducible Computational Research. *PLoS Computational Biology*, 9(10), e1003285.
  <https://doi.org/10.1371/journal.pcbi.1003285>
  *Guidance.* Ten rules for computations that others can repeat.
- Weissgerber, T. L., Garovic, V. D., Savic, M., Winham, S. J., & Milic, N. M. (2016).
  From Static to Interactive: Transforming Data Visualization to Improve Transparency.
  *PLOS Biology*, 14(6), e1002484. <https://doi.org/10.1371/journal.pbio.1002484>
  *Tool and argument.* Interactive figures for small samples. Has a published
  correction, 10.1371/journal.pbio.1002545.

## Still missing

- Two variables on two vertical axes: an experiment that tests this directly (chapter 5).
- Individual lines against group means in repeated measurements (chapter 5).
- Studies with readers in low- and middle-income countries. No abstract here names any.
