# Writing the lectures

For whoever writes or changes a chapter. Read it through before you start; of the
course outlines and data further down, you need your own course's and the shared
`heart.csv`. The commands are in the README.
`content/lectures/biostatistics/intro/` is the model: read its `index.qmd` and
`slides.yaml`, and look at its page, before writing.

## The reader

Write for a curious adult who knows no R and no statistics, reads on a phone and
opens nothing: every "R code" line and every "Going deeper" box stays closed. The
page has to tell them the whole story by itself.

The second reader is a student who opens everything. The student loses nothing:
whatever a chapter teaches is still there, on the page or folded.

## Two layers

The **main path** is what shows while everything is folded. It has 1,500 to 2,000
words. Walkthroughs (the numbers in their steps too), key numbers, takeaways,
captions and tables count; code, the formulas inside walkthroughs, "Going
deeper" boxes and footnotes do not.
Count on the rendered file:

```sh
awk '/^---$/ && ++m <= 2 { next }  m < 2 { next }
  /^```/ { code = !code; next }
  /^\{\{% \/lectures\/(code|deeper|formula) / { fold--; next }
  /^\{\{% lectures\/(code|deeper|formula) / { fold++; next }
  /^\[\^/ { note = 1; next }  note && /^(    |$)/ { next }  { note = 0 }
  !code && !fold && !/^\{\{/ { gsub(/<[^>]*>|\]\([^)]*\)/, " "); print }
  ' content/lectures/<course>/<chapter>/index.md |
  grep -o '[^ ]*[[:alnum:]][^ ]*' | wc -l
```

The main path keeps:

- the question, the idea, and the answer with its uncertainty;
- what the reader may and may not conclude from data that are simulated or
  invented (see "Real, simulated, invented" under "The data");
- the cautions about care and ethics (what may not be said or concluded about
  patients, money or a screening score);
- the misreading that the reader is most likely to fall into.

"Going deeper" takes what a reader can follow the story without: formulas,
derivations, assumption checks, remarks on R and its packages, variants of the
method, comparisons of software output, the sentence for a paper, tables of
symbols. No formula stands on the main path, and no symbol such as x̄ or μ: a
formula that belongs to a calculation goes into the walkthrough's `.formula`, any
other into "Going deeper".

## The story

You are new at a heart clinic. A senior doctor ("the doctor": no name, no gender)
keeps asking questions about a folder of 303 patients. The reader is "you"; writer
and reader together are "we".

### A course is a book

Each course is a pocket book that can be read alone, and the fourteen are a series.

- **Page one stands alone.** The first chapter says where we are, who is in the
  room and what the folder is, in its own words. It never opens on what happened in
  another course. The page `/lectures/` says how all courses are presented, so the
  first chapter tells only its own story.
- **Something is at stake.** By the end of the first chapter the reader knows what
  somebody wants from the numbers and what stands in the way: a paper the doctor
  wants to publish, a programme the director has to pay for or refuse. This is the
  conflict, and the outline of the course states it.
- **It turns once.** One chapter is the climax. Something believed until then
  proves wrong, or a decision is forced. The chapters before it plant what it
  needs. The chapters after it are changed by it, and so are the people: a doctor
  who was caught by a reversed label asks other questions afterwards.
- **It ends on its own answer.** The last chapter answers the first and says what
  became of the thing at stake. It does not sum up other courses or advertise the
  next one, which the page shows by itself.
- **What is planted is paid.** A patient who ought to be measured again, a study to
  be planned, a pile that looks sorted: whatever a chapter raises, a later chapter
  of the same course settles, or the chapter does not raise it. The outline lists
  these threads.
- **Nobody is wrong on cue.** The doctor knows the medicine and is sometimes right
  about the numbers. A guess that fails is a guess a sensible person would make.
- **The folder stays in the room.** When a chapter needs other people's data, it
  says why the folder cannot answer and what the clinic will do with the result.
- **A fact has one value.** A number that several chapters use (302 different
  patients in 303 rows, a gap of 19 beats) is the same wherever it appears.
- **Other courses are other books.** Point to one where it helps, and still say in
  a sentence what the reader needs here.

### The cast

A person who appears in a course is introduced there in one sentence, with what
they do and what they want, and keeps one trait through every course.

| Who | Does | Wants | Trait |
|---|---|---|---|
| you | look after the clinic's numbers, and are new | to say what the numbers carry and no more | says "we cannot tell" when that is the answer |
| the doctor | sees the patients; senior | a clear finding | quick with a theory, and honest enough to drop it |
| the director | holds the budget | to pay only for what helps, so that nobody is harmed unseen | short dry questions about money and about who is left out |
| the statistician | has an office upstairs and checks what an answer rests on | nothing believed further than the data and the test carry | short questions, seldom a speech |
| the health officer | answers for everybody in the district | to do something for everybody, soon | practical, counts people and asks who is missed |
| a nurse | runs a desk, a ward or a health centre; a different nurse from course to course | to get through the day's work | few words, about the work |
| the psychologist | asks patients how they feel | to measure it, and to know how badly it is measured | answers with a question or an everyday thing |
| the records officer | looks after the clinic's files | that a record means the same tomorrow | dry, tries it on the desk first |
| the engineer | keeps the programs and machines running | that it still works when something breaks | dry, counts on fingers |
| the adviser | puts an answer on a desk upstairs | one line that can be acted on | quick, knows who will be angry, and is not cynical |

Each course's subsection lists its own cast, with how each person changes there.

### A chapter

A chapter answers one question, the line under `params.parts` in the course's
`_index.md`, which the course page shows. It also moves the story one step: at its
end somebody knows, wants or has decided something that they had not at its start.

There is no fixed order of moves. Earlier every chapter went the same way (the
doctor's wrong guess, an analogy, a term in bold, the steps, a note headed "What we
tell the doctor", a question, the title of the next chapter), and a reader could
predict each move. Choose the shape that the material has, and another one than the
chapter before:

- a claim is tested and comes out smaller;
- a job has to be done by a time: a note by noon, a plan for a study, a draft to
  review;
- something odd in the data has to be explained;
- a result has to be told to somebody, who asks what it leaves out;
- a fault is found, proved and repaired.

What every chapter owes the reader:

- **Its opening is its own moment.** It does not repeat the last line of the
  chapter before. A reader who starts here learns within the first paragraphs who
  is speaking and what the folder is.
- **A section has one new idea.** Show it on a picture or an everyday case before
  it gets its name, then work it on real numbers from our data. Sections follow
  from each other because the argument does. A section does not end on a question
  whose only job is to introduce the next heading.
- **The scene is used or left out.** The doctor speaks when the doctor wants
  something or objects to something. Cut a line of dialogue that only hands over
  to the next topic.
- **It ends on its answer.** The chapter stops where its question is answered: on
  what we can now say, on what that means for the clinic, or on what stays open. It
  does not name the next chapter or ask its question. The page adds the card of the
  next chapter, with its question.
- **A message to the doctor belongs to the story.** Write one where the story
  needs it: the note for noon, the page for the drawer, the draft of the paper. It
  is not a section that every chapter has, and no heading returns from chapter to
  chapter.

### Biostatistics

**The book.** Your first two weeks at the clinic. On the first morning the doctor
puts a folder of 303 patients on your desk and wants a finding from it that the
clinic can publish. The folder is not the clinic's own. Its patients were examined
at the Cleveland Clinic in the 1980s, the records were published for research, and
this is a copy that has passed through many hands. The clinic starts recording its
own patients next year, and until then the folder is what it has.

- **Conflict.** The doctor wants a clear finding, and in chapter after chapter you
  have to say less than the doctor hoped. Cholesterol does not explain the pain
  (`hypothesis`), "220 minus age" does not describe these patients (`cor`), a faster
  heart does not protect (`glm`).
- **Climax**, `independence`. Read as told, the folder says that chest pain on
  exercise goes with *less* disease and that the women are the sick ones, and the
  doctor takes that for the paper. Then the diagnosis proves reversed in all 303
  rows of the copy. After this chapter the doctor asks your questions before you do.
- **Resolution**, `appraisal`. The doctor's draft is read as a stranger would read
  it. The doctor signs the duller title, the plan for the clinic's own study comes
  out of the drawer, and the first question, what a typical patient looks like,
  gets a second answer.

Threads. Each is planted without a signal to the reader (no "remember that") and
paid in the chapter named.

| Thread | Planted | Paid |
|---|---|---|
| The folder is a copy of a copy | `intro` | `independence`: matched with the original, row by row |
| The woman of 67 with a cholesterol of 564 | `intro`; `data`: she was examined forty years ago and cannot be measured again, but the original records can be asked | `independence`: she is in the original too, and has no heart disease; `appraisal`: she is in the last answer |
| The doctor wants a paper | `intro` | `hypothesis`, `independence`, `glm` (the draft is begun), `appraisal` |
| The clinic's own study, next year | `hypothesis`: "design me a study" | `power`: one page, 168 women and 168 men chosen by lot, into the drawer; `appraisal`: out of the drawer |
| The pile is not in a chance order | `power`: 16% with the pain among the first 100, 33% in all | `independence`: the copy is sorted by the diagnosis column, all 165 ones on top |
| The exercise programme and **the rehearsal** | `independence` | `par-meandiff`, `nonpar-meandiff`, `glm`; `appraisal`: the plan for the programme gets a comparison group chosen by lot |

**The rehearsal** is `followup.csv`. The clinic starts an exercise programme next
year and has nobody to follow yet. So a program makes up a year of such a
programme for 60 of the folder's patients with high cholesterol: one, two or three
sessions a week, visits at the start and after three and six months, and the
unplanned visits of the year. On these we practise how the real programme will be
judged. `independence` tells this once. The later chapters call it "the rehearsal",
link to that section (`/lectures/biostatistics/independence/#a-rehearsal`) and do
not explain it again. A caption says "Rehearsal (simulated)", and a conclusion
from it is always about the method and never about exercise. The doctor never says
that the clinic "had" a programme.

| Weight | Directory | Title | Shape | What happens | Ends on |
|---|---|---|---|---|---|
| 10 | `intro` | Meet the Patients | A job by noon | The doctor is presenting the folder at noon and wants a typical patient. You learn what the folder is and that the doctor hopes for a paper from it | The note of four sentences, and the doctor stopping at its last line, the woman at 564 |
| 20 | `data` | What Counts as Unusual? | Something odd to explain | After the talk somebody asked whether 564 is a typing error. How surprised should we be? | She is rare, of the kind of rare that happens. She cannot be measured again, but the original records can be asked. Averages can be predicted where patients cannot |
| 30 | `hypothesis` | Asking a Fair Question | A claim comes out smaller | The doctor's theory, and the hoped-for paper: high cholesterol is why these patients get chest pain in exercise | A gap of 7 mg/dL that luck makes one time in four. "Then we do it properly, with our own patients. Design me a study" |
| 40 | `power` | How Sure, How Many? | A job: plan a study | The plan for the clinic's own study has to fit on one page. Here the doctor is right twice: the court, and the share of men | The page goes into the doctor's drawer for next year |
| 50 | `independence` | The Label That Lied | A fault found, proved, repaired | The doctor has read the diagnosis column as told and arrives with a title: heart disease is commoner in women. The test confirms that it is not luck. Then everything points the wrong way, the pile turns out to be sorted by that column, and the original settles it. The title goes into the bin, and the doctor asks what else in the copy nobody checked | The repaired sentence in place of the title, and the doctor asking for every column to be matched with the original before anybody writes another |
| 60 | `par-meandiff` | Do the Sick Differ? | A result, and what it leaves out | The doctor now asks first whether luck could have made the gap in heart rate | 19 beats, and the older age of the sick. Then a column in which a third of the patients sit at zero |
| 70 | `nonpar-meandiff` | When the Bell Curve Breaks | Something odd to handle | ST depression, which the doctor explains: here the doctor is the one who knows | A sick patient has more of it than a well one in 74 pairs of 100, and that is no diagnosis |
| 80 | `cor` | Drawing the Line | A claim comes out smaller | A patient of 70 on the treadmill reaches 130. The doctor's rule, 220 minus age, meets the folder, and it is the doctor who says why these patients fall short | The 130 is common among patients sent here, which does not make the heart healthy |
| 90 | `glm` | Predicting Yes or No | A result told to somebody | The doctor wants a yes or no for the patient in the chair. "So a faster heart protects" is begun by the doctor and stopped by the doctor | A risk, a threshold that somebody has to choose, and the doctor starting to write |
| 100 | `appraisal` | Would You Believe This Study? | A draft to review | "Read it as if a stranger had sent it." The draft has the finding on its first page and, on its second, the plan to judge next year's programme by before and after, which the rehearsal shows to be flawed | The duller title is signed. The plan comes out of the drawer and gets a comparison group. The first question is answered again, and the woman at 564 is in the answer |

### Statistics

**The book.** You look after the numbers at the heart clinic. The clinic's report on a
folder of 303 patients has come back from upstairs with four words in the margin, "How do
you know?". They are by the statistician, who likes the doctor. The report says, among
other things, that disease is found more often in patients who get chest pain in an
exercise test, and it goes no further until the margin is answered. The doctor wants it
passed and hopes to start a walking programme afterwards. You carry the questions up and
down the stairs.

Biostatistics says which test and what it says. This course says why it works, when it
breaks and what to do then. It is the place that other courses link to when a method needs
an explanation. Simulation comes before formula. The reader sees the thing happen, then its
name, then, folded, the derivation. Derivations are welcome in "Going deeper" boxes, short
and complete, in steps that a student can follow. The papers are in
[statistics-references.md](statistics-references.md).

- **Conflict.** The doctor wants to use the numbers, and the statistician wants to know
  what each one rests on. Sensible first answers keep claiming more than they can, or
  throwing something away.
- **Turn**, `selection`. The doctor posts a formula for predicting disease to three other
  hospitals without waiting to correct it. It travels well to Budapest, ranks worse and
  sounds too sure in Long Beach, and in Switzerland gives an average risk far below the
  share who have the disease. It is the first number to leave the building under the
  clinic's name.
- **After the turn** the doctor asks, before the statistician does, what is not in the
  file, how good the ruler was and how many people stand behind the readings. The doctor is
  still sometimes hasty, and in `bayes` nearly moves patients on one centre's figure.
- **End**, `practice`. The doctor writes one page answering the margin for the chest pain
  finding. The statistician holds the red pen over it and puts the cap back. "It is a page
  I can argue with." Later the first report turns up with four new words under the old
  ones, "Come up for coffee", and the doctor goes upstairs.

The parts are "The ground rules" (`variation` to `likelihood`), "Inference without recipes"
(`bootstrap` to `multiplicity`), "One model, many shapes" (`linear-model` to `selection`,
ending in the turn), "When data misbehave" (`missing` to `dependence`), "Doors to other
rooms" (`time` to `bayes`) and "The whole road" (`practice`).

**Cast.**

| Who | Does and wants | Trait | How they change |
|---|---|---|---|
| you | carry the questions, and want to say what the numbers carry and no more | says "we cannot tell" when that is so | by `practice` your part of the page is written without prompting |
| the doctor | sees the patients; wants a finding that stands, then a programme | quick and practical, often with a pencilled answer | asks about luck in the first part, about what the file lacks after `selection`, and writes the last page |
| the statistician | has an office upstairs; wants to know what an answer rests on | short dry questions and a red pen | from answering with questions to accepting a page that can be argued with |
| the psychologist down the corridor | wants the reaction times read properly | works from the habits of the old laboratory | appears in `estimation` and `dependence` only |

The manager in `bootstrap` and the hospital's form in `time` are passing voices. Nobody
else gets a role.

**Threads.**

| Thread | Planted | Paid |
|---|---|---|
| The four words in the margin, and the statistician's coffee | `variation`; coffee in `probability`, `likelihood` | `practice`: the page, and "Come up for coffee" |
| The patients were sent to one clinic, so they speak for patients like these | `variation` (the waiting room), `likelihood` | `selection`: the formula does worse elsewhere; `practice`: it has not been tried elsewhere |
| Look everywhere, then ask how rare the thing found is | `probability` (the doctor named no day) | `multiplicity` (looks and star signs), `bayes` (one centre of 32), `practice` (one comparison of many) |
| The walking programme | `power`: with 9 centres the trial would rarely find the gap, 24 are needed and the clinic knows nowhere near that many | `linear-model` (the 16 beats show no cause), `dependence` (eight centres found, too few), `practice` (nobody chose how many patients) |
| Every Swiss cholesterol is 0 | `selection`: cholesterol stays out of the formula | `missing`: a code for "not measured" |

**Fixed wording and shared facts.**

- "The report" and "the margin". The four words are quoted in `variation` and `practice`.
  Elsewhere nobody says "How do you know?" except once, in `missing`, where the doctor says
  it first.
- The folder is 303 patients examined at the Cleveland Clinic in the 1980s. Where a chapter
  counts each person once, it says 302 different patients, one row appearing twice. Each
  chapter says which it uses.
- The diagnosis is stored back to front in this copy, in all 303 rows. A chapter that needs
  it says so in one sentence and uses it repaired. No chapter retells how it was found.
- The pretend town in `variation` is 9,218 real US adults. Elsewhere they are US adults
  aged 40 to 79, examined from 2005 to 2010 and followed to the end of 2019, of whom 1,712
  died. They are not all US adults.
- High blood pressure is 140/90 mm Hg or more, or treatment for it.
- The register is from Hagelloch, a German village, 1861. It lists 188 children in 69
  families, 12 of whom died. Sources of infection are "probably".
- The reaction times are a real experiment by Freeman and colleagues (25 people, 7,358
  answers, 7,096 correct), brought by the psychologist from the old laboratory. Nobody in
  the story ran it. `dependence` uses the geometric mean of correct answers, the others use
  all answers.
- The Ghana trial is 757 patients at 32 health centres in Kumasi, insurance against
  insurance with trained nurses. Its gaps differ by analysis, and each chapter says which
  one it computes.
- The walking trial (invented, `power`) and the doctor's two-drug trial (`design`) are
  different plans. Neither has results.
- "Rehearsal" is not used as a name in this course.
- A written note appears only in `power`, `selection`, `time`, `missing` and `practice`.

**The chapters.**

| Weight | Directory | Title | Shape | What happens | Ends on |
|---|---|---|---|---|---|
| 10 | `variation` | Two Honest Teams | A complaint to be settled | The folder, the report and both people. Two teams, 125 and 129, the pretend town and the waiting room | The one line of the report that can be answered now, an average cholesterol with its range, for patients like these |
| 20 | `probability` | The Same Day | A claim comes out smaller | The doctor's finger on two lines of the register, and the question which day was meant | A shared day is no surprise in a village full of measles, while the family does show over a fortnight. The deaths are said plainly |
| 30 | `distributions` | The Shape of Chance | A job, to draw it | "Draw me chance," with the pen held out. PMF, PDF, CDF, quantiles and the Q-Q plot | The doctor gets the pen back with the drawings on one sheet and pins it up |
| 40 | `estimation` | The Best Guess | A quarrel over three numbers | Three typical times, a vote refused, recipes judged over many samples | The room is booked by the mean and the volunteer is told the median |
| 50 | `likelihood` | Which World Fits? | Something said too quickly | Ten records, six with pain. Worlds, the likelihood curve, three intervals | The doctor writes the share into the report with its range, for patients sent to that clinic |
| 60 | `bootstrap` | One Sample, a Thousand Times | A number sent back | The manager's figure comes back with "How sure are you?". Redraws, coverage, Ghana by centre, the largest bill | A range for the median goes up, with a warning not to lean on one for the average |
| 70 | `power` | Before the First Patient | A job, to plan a study | The doctor arrives with the walking programme and a calculator's answer. Power by simulation, small studies that exaggerate, interaction | The sheet with 24 centres, read twice. The doctor keeps it and starts counting walking groups |
| 80 | `design` | Two Questions, One Trial | A doubt answered by experiment | Two drugs and money for one trial. Lots redrawn, ISIS-2, pairs, crossover, concealment | The doctor agrees to the whole plan and asks to see the results monthly |
| 90 | `multiplicity` | Looking Too Often | A rule to be made before a date | The first monthly meeting is in the calendar. Looks, boundaries, false discovery, star signs | The meeting may stay without the results, and the doctor signs the half page before anyone opens them |
| 100 | `linear-model` | One Model Underneath | A list struck through | The sheet of tests on the doctor's door and the red pen. Switches, ANCOVA, interaction | The sheet comes off the door. The 16 beats are a gap between patients and say nothing about what walking would do |
| 110 | `diagnostics` | The Country That Bends the Line | A suspect on trial | The doctor, thumb on one dot, likes the line better without the United States. Line-up, influence, robust lines | Both slopes are reported, with what a line across countries cannot say |
| 120 | `curves` | The Line That Saw Nothing | Something odd to explain | "Age has nothing to do with it." Cuts, splines, body mass index | Keep a measurement as a number and let the line bend; the shape of a curve depends on who is in the sample |
| 130 | `counts` | One Child, Thirty Others | A sentence corrected | "Each sick child infected about one other." Poisson, negative binomial, hurdle | The sentence rewritten, with the many who infected nobody and the one with 30, and no blame on a child |
| 140 | `selection` | Does It Work in Budapest? | A thing sent out comes back (the turn) | The doctor offers our formula to three hospitals. Stepwise on noise, optimism, external validation | The doctor asks what was in the Swiss file, where every cholesterol reads 0 |
| 150 | `missing` | What the Blanks Know | A fault found | The Swiss average of zero. Three repairs, multiple imputation, the tipping point | A paragraph for the report. No gain can be shown, nor none, and the estimate would vanish if the absent patients of the nurse centres were much worse |
| 160 | `error` | The Ruler That Wobbles | A question with no answer of the kind asked | The doctor reads 133 and 123 and wants to know which is the pressure | Neither. Their average is the better guess if nothing changed |
| 170 | `dependence` | Seven Thousand Answers, Twenty-Five People | A boast tested | "We must be sure." Effective sample size, blocks, few blocks, GEE | The doctor writes "eight" at the top of the walking plan, and after it "centres" |
| 180 | `time` | Same as Last Year? | A form to return by a date | The hospital's form with two pencilled answers. Autocorrelation, ARIMA, a race with the future hidden | The forecasts go in with their ranges, and the line for beds is left blank |
| 190 | `survival` | Most Are Still Alive | A question that cannot be taken as asked | A patient has asked how long people live. Kaplan-Meier, hazards, competing risks | No curve says how long one person has, and the doctor names no age |
| 200 | `causal` | If They Had Not Quit | A patient's question carried upstairs | "Will I put on weight?" Potential outcomes, target trial, propensity, weighting | A few kilos on average, if the nine things cover who stopped, and no reason to keep smoking |
| 210 | `bayes` | What We Believed Before | A decision about to be made | The doctor wants to send everybody to centre 23. Priors (invented memories), a walker, centres together | Nobody is moved. The doctor will arrange a visit and count the next patients |
| 220 | `practice` | Ten Analysts, Ten Answers | One job, then the page | Which tool decides? Ten answers to one question, the plan, then the clean page for the heart patients | The cap back on the pen, the four new words, the doctor gone upstairs |

**Anchors to keep.**

- `/lectures/statistics/bayes/#a-walker-in-the-fog` (heading "A walker in the fog").

**Notes on each chapter.** What each one teaches, and with which data. The numbers are
ours, to notice when yours differ.

- `variation` (`cohort`, 9,218 people as if they were everybody in a town: a pretence, say
  so): population, parameter, sample, statistic, sampling variation, bias against variance
  as two ways to miss, the **sampling distribution** seen by drawing 5,000 samples; its
  spread for 25, 100 and 400 people (3.9, 1.9, 0.94 mm Hg around 127.3), so four times the
  people for half the scatter; the cycle question, plan, data, analysis, answer.
- `probability` (`measles`): what a probability is (long run, and degree of belief, in a
  sentence each), sample space, the addition and multiplication rules, conditional
  probability from a table, independence, expectation and variance of a random variable,
  variances that add, so why averages calm down. The answer: 17,578 pairs of children, and
  about 5 in 100 fell ill on the same day, **in a family (4.7%) as among strangers
  (4.9%)**. With many children, some coincidence is certain. The epidemic peaked, so days
  are not equally likely. Families do fall ill in the same fortnight (98% of pairs against
  83%). Twelve children died: be plain and kind. Bayes' rule in a sentence, with a link.
- `distributions` (`heart`, `measles`, `words`): the random variable as a rule that gives
  chances; **probability mass function (PMF)** for counts, **probability density function
  (PDF)** for measurements, **cumulative distribution function (CDF)** for both, and the
  **quantile function** that runs it backwards. The height of a density is not a
  probability and can pass 1; areas are. A PDF is the slope of the CDF, the CDF the area so
  far. The empirical CDF of our patients. Four questions, four tools: how likely exactly,
  how likely up to, how likely between, which value has 95% below. Which story makes which
  family (binomial, Poisson, exponential, normal, log-normal); quantile plots to compare;
  drawing random values by running the CDF backwards.
- `estimation` (`words`: 7,358 reaction times, mean 1.14 s, median 0.95 s): estimator
  and estimate, what one aims at (mean and median are different targets, and saying which
  comes first), bias, variance, mean squared error, consistency, efficiency; the mean, the
  median and the trimmed mean under a clean bell and under one with a few wild values
  (simulation: with 20 values the median needs about 1.5 times the variance on a clean
  bell, and the mean pays most with 10% wild ones); why a little bias can be worth it;
  dividing by n - 1, proven here (link to `intro`).
- `likelihood` (`heart`: 99 of 302 patients with chest pain in exercise; `cohort`: deaths
  and years): probability of the data against likelihood of the world, the likelihood curve
  for 6 of 10, its peak and its width, the logarithm, information as curvature; three
  intervals from one curve: Wald (0.30 to 0.90), score (0.31 to 0.83), likelihood ratio
  (0.30 to 0.85); why Wald fails near 0 and 1; a death rate with censoring (1,712 deaths in
  99,161 years: 17.3 per 1,000); models compared by their likelihood; the delta method. A
  likelihood is not the probability of the world.
- `bootstrap` (`meps`, `heart`, `ghana`): the plug-in idea, the bootstrap distribution, what
  it copies (the scatter, not the centre), percentile, basic, BCa and bootstrap t, for a
  median, a ratio, a correlation; **coverage by simulation**: the mean of spending from 30
  people, where a "95%" interval catches the truth about 81 times in 100, and 90 with 400;
  what it cannot do (the maximum, small samples, blocks): in `ghana` redrawing patients
  gives a standard error of 1.5 and redrawing health centres 1.9 mm Hg.
- `power`: a test as a decision rule, power as a curve over possible truths, the
  Neyman-Pearson idea and the noncentral t (folded); the smallest difference that matters,
  chosen by people and not by the pilot; **power by simulation** for a plan without a
  formula (skewed outcome, unequal groups, dropout, clusters); planning for precision; an
  interaction needs about four times the patients of a main effect of the same size, and
  sixteen if it is half the size; what a small study does to those who win: with 20 a group
  and a true gap of 5 beats (SD 23) it finds something 10 times in 100, then shows it about
  3.5 times too large, and in 4 of 100 such finds in the wrong direction.
- `design` (`isis2`, `ghana`): why the lottery makes the test valid, **randomisation test**
  worked from the lottery itself; blocking and stratifying, comparing like with like within
  a block; the **factorial** trial: 13.2, 10.4, 10.7 and 8.0 deaths in 100, two questions
  for one price, no sign that they get in each other's way (ratio of odds ratios 0.95,
  0.78 to 1.15; the deaths prevented add up too: 2.8 and 2.5 against 5.2); the
  crossover and its carry-over; allocation concealment. Whatever is simulated: say so.
- `multiplicity` (simulation, `mind`): looking 1, 2, 5, 10 and 20 times at a treatment that
  does nothing gives a false alarm about 5, 8, 14, 19 and 25 times in 100; Pocock,
  O'Brien-Fleming and spending alpha; one error in a family against the share of false
  finds (**false discovery rate**, Benjamini-Hochberg by hand); subgroups; when not to
  adjust. Holm and Bonferroni are in `nonpar-meandiff` and `appraisal`, Tukey in
  `par-meandiff`.
- `linear-model` (`heart`, `bp`): a column of 0 and 1 turns the t-test into a line (gap
  -19.3 beats, t = 8.0 both ways), three such columns are ANOVA (F = 17.6), a measured
  column is regression, together ANCOVA (gap -16.0 for equal age); the design matrix as a
  table of switches; contrasts and coding; comparing nested models; an interaction (gap
  between men and women in systolic pressure 8.5 mm Hg under 40, and -3.9 from 60 on);
  least squares as a shadow (folded).
- `diagnostics` (`spending`, 2019, 64 high-income countries): four promises of the line and
  a picture for each; leverage (how unusual), residual (how far off), influence (what
  changes without it); the United States: Cook's distance 0.86, years of life per extra
  1,000 Int$ (PPP) 1.33 with it, 1.59 without; when to leave a point out (nearly never) and
  what to say; errors that do not assume equal scatter (HC3), Huber and Tukey regression;
  the logarithm. Countries, not people: no causes from it.
- `curves` (`bp`, 5,236 people; `cohort`): diastolic pressure by age: a line explains 0.1%,
  a smooth curve 14%, highest about age 51 (78 mm Hg); two groups at 60 explain 1%; what a
  cut-off throws away; polynomials and their wild ends; **splines** as bent rulers with
  knots; additive models and the price of wiggles; risk of death by body mass index, lowest
  near 28 here, with the usual reasons not to read it as advice (illness, smoking): among
  never smokers without heart disease the left arm is gone. Read a
  curve by its picture and its interval, not by its coefficients.
- `counts` (`measles`, `meps`): Poisson as a promise that variance equals mean; 0.98 infected
  by a child on average, variance 6.9, 126 of 188 infected nobody (Poisson expects 71), and
  one infected 30; **negative binomial** (k = 0.25); generalised linear models as one
  recipe: a distribution, a link, a line; visits of 17,264 adults: scatter 22 times what
  Poisson allows, so its errors are nearly five times too small; offsets; the negative
  binomial gets the total of zeros right (25 against 24 in 100) but not who they are, so a
  hurdle; zero-inflated in a sentence.
- `selection` (`heart`, `cleveland`, `hospitals`): explaining against predicting, and what
  each lets you do with a column; stepwise on 20 columns of noise and 100 patients keeps
  about 4 and "sees" (area 0.69); on resampled patients it seldom picks the same set twice;
  shrinkage; optimism by bootstrap; **external validation**: age, sex, no pain,
  heart rate, exercise pain and ST depression give 0.89 at home, 0.89 in Budapest, 0.75 in
  Switzerland, 0.73 in Long Beach, with a calibration slope of 0.93, 0.63, 0.56; patients
  with missing values are left out, say how many.
- `missing` (`hospitals`, `ghana`): zeros that mean "not measured" (all 123 in Switzerland,
  49 in Long Beach); missing completely at random, at random, not at random, in plain words;
  the simple repairs and what each breaks (one mean for all, last value carried forward);
  complete cases and when they do well; weighting; **multiple imputation** by hand with the
  rules for pooling; what if the missing are worse off (tipping point). In `ghana` 70 of 389
  and 45 of 368 have no reading at 12 months; those who stayed: -2.2 (-6.2 to 1.8, by centre) mm Hg.
- `error` (`cohort`; **the noise is added by us, say so**; `ghana` for repeat readings):
  noise in the outcome widens, noise in the cause weakens; the reliability ratio; the odds
  ratio of death for pressure, age and sex held equal, with noise of 10 mm Hg added:
  the coefficient falls by about a fifth over 200 draws (one draw varies as much as that,
  so average many); a noisy confounder leaves confounding behind; noise is not always
  towards zero; repeat readings, regression calibration, SIMEX in base R.
- `dependence` (`words`: 7,096 correct answers of 25 people; `ghana`): effective sample
  size: an intraclass correlation of 0.29 makes 7,096 answers worth about 86 for a mean; for
  a difference within people the usual error is too small by half (0.010 against 0.021);
  cluster-robust errors by hand, few clusters as a trap, estimating equations against mixed
  models: the average of people against one person, link to `glmer`. Ghana: -2.2 with 1.4
  or 2.0.
- `time` (`dengue`, 120 months, two of them missing everywhere): autocorrelation (0.87 after
  a month, 0.29 after four), trend, season and the rest; an honest forecast hides the
  future, from many starting points: a month ahead the ARIMA model is off by a factor of
  1.20, "same as last month" 1.23 (within luck), "same as last year" 1.82; a year ahead all are off by a
  factor near 1.9; one test year alone would have crowned the wrong one (2023); intervals
  that widen. **Overview.** Leaves out: state-space models, several series, interventions
  (link to `evaluation`), spatial models.
- `survival` (`cohort`): **censoring**, why neither dropping nor counting them as alive or
  dead works, **Kaplan-Meier** by hand on a few people, median survival that does not
  exist, the log-rank test in a sentence, hazard, **hazard ratio** and Cox (2.45; 1.40 for
  equal age and sex); then **competing risks**: 369 heart deaths, 1,343 others; from 70 on
  by 13 years 12.0% dead of the heart, while one minus Kaplan-Meier says 15.4%; and for both
  causes it adds up to more than all deaths; hazard for one cause, cumulative incidence.
  **Overview.** Leaves out: extrapolation, time-varying effects, multi-state models. Links
  to `cohort` of epidemiology and `survival` of health economics for the rest.
- `causal` (`nhefs`: 1,566 smokers with both weights): two futures of one person, only one
  seen; exchangeability, positivity, consistency in plain words; the target trial; the
  **propensity score**; weighting: 2.5 kg becomes 3.4 kg (2.5 to 4.4 by bootstrap);
  the same from standardising an outcome model (3.5); balance before and after; the
  E-value; what no method repairs. **Overview.** Leaves out: instruments, longitudinal
  treatments, mediation (link to `path`). Diagrams are in `confounding`.
- `bayes` (`heart`, `ghana`): a belief as a curve, data that reshape it: prior, likelihood,
  **posterior**; beta and binomial by hand; the sentence that everybody wants to say about a
  95% interval, now allowed, given the prior; two priors, one answer or two; drawing from a
  posterior by a walker in the fog (Metropolis in 15 lines of R, R-hat); 32 health centres
  that borrow from each other; what to report. **Overview.** Leaves out: Stan and other
  engines, model comparison, Bayes factors. Bayes' theorem for a test is in `mathematics`.
- `practice` (`cohort`): one question ("does high blood pressure shorten life?") and the
  choices on the way: the **estimand**, the plan written first, looking at the data without
  looking at the answer, the main analysis, a small set of reasonable others and how far the
  answer moves, the report. The studies with many analysts.

**Overviews.** `time`, `survival`, `causal` and `bayes` open a door. Each says once that it
is a short introduction and what it leaves out, and points to a textbook. Each links
to the course that goes on from there: `time-series`, `survival`, `causal`, `bayes`.

**Do not repeat, link to it**: mean, median, spread in `intro`; the named distributions and
their table in `data`; the standard errors, p-values, `power.t.test()` and sample size
formulas in `power`; confounding and types of study in `hypothesis`; the tests one by one in
`independence`, `par-meandiff` and `nonpar-meandiff`; a first line in `cor`; logistic
regression in `glm` (all of `/lectures/biostatistics/`). Cross-validation in `workflow`, the
lasso in `algorithms`, calibration in `evaluation` of the AI course. Mixed models in `mixed`
and `glmer`, mediation in `path`, meta-analysis in `meta`, many roads through one trial in
`replication`, reliability in `reliability` of the psychology course. Imputing the costs of a
trial in `trial`, extrapolation in `survival` of the health economics course. Sampling in
`survey`, causal diagrams and strata in `confounding`, person-years in `cohort`, before and
after in `evaluation` of the epidemiology course. **Two chapters share the name `power`, two
`survival`**: always link with the course.

**The other way round.** When a chapter of another course uses a method that is explained
here, it says in a sentence what the method does and links here.

### Artificial Intelligence

**The book.** You look after the numbers at a heart clinic. The doctor, who sees every new
patient, asks whether a machine could do what the doctor does, which is to think of all the
earlier patients and know whether to worry. On the desk are a folder of 303 records, which
stores the diagnosis backwards, and a card with the doctor's own three signs. The doctor
wants something that will answer for the next patient who walks in. A wrong answer would
send a sick person home under the doctor's name and yours.

- **Conflict.** The doctor wants a machine to trust, and each time one does well the trust
  has to be smaller than the score. The card gains one patient from being tuned
  (`introduction`), a chart made the sick look far fatter than they are (`visualization`),
  the machine's idea of a similar patient changes with the unit (`mathematics`), a
  memorised patient is always right (`algorithms`) and a picture reader learns a mark in
  the corner (`neural-networks`).
- **Turn**, `evaluation`. The salesperson offers 95 right in 100, and the doctor expects a
  score to settle whether to buy. A model which finds nobody scores 95. Then the drawer is
  opened, once. Our own model does respectably, but the drawer holds only 3 ill women, and
  with the diagnosis left upside down the same scores come out. A good score cannot say
  whether the answers it was marked against are right, or for whom the model works.
- **After the turn** the doctor stops asking how often a machine is right. In
  `neural-networks` the doctor asks which hospital the pictures came from before anybody
  has praised the machine. In `practice` the doctor asks whom ours misses, and writes down
  who answers for it.
- **End**, `practice`. A machine can compare, fit and repeat. It cannot choose what a
  missed case is worth or answer for it. The model decides nothing on Monday. It finds 74%
  of the ill men and 50% of the ill women, and the clinic's own records, which start next
  year, must hold more women. The folder is still on your desk, and the next patient is not
  in it.

**Cast.**

| Who | Does and wants | Trait | How they change |
|---|---|---|---|
| you | to say what a score carries and no more | says "we cannot tell" when that is the answer, and builds the thing before arguing about it | from building rules to being the one who will answer for a model |
| the doctor | wants a second memory that knows whether to worry | short and practical, quick to be impressed by a number and honest enough to drop it | after the drawer asks "of whom?" and "where did it learn?" before "how often is it right?" |
| the salesperson (`evaluation`, `neural-networks`, a mention in `practice`) | wants to sell a model | quotes one large number from a glossy brochure; polite, never a fool | promises numbers and leaves; they have not arrived |

The statistician of other courses does not appear.

**Threads.**

| Thread | Planted | Paid |
|---|---|---|
| The card (man, 55 or older, pain on exercise, two ticks). A woman without exercise pain can never reach two | `introduction` | `neural-networks`: numbers chosen by hand, as 55 was. `practice`: the ill woman with the lowest risk would have been missed by the card too, and the card is the simple rule the model is compared with |
| The diagnosis written backwards | `introduction` | `evaluation`: trained and tested upside down, same scores. `practice`: the fault that sits between two chairs |
| The drawer of 90 patients and the signed page | `workflow`: the doctor signs the page and keeps it, with the key | `algorithms` leaves it shut; `evaluation` opens it once; `practice`: too few ill women in it, so everybody is cross-validated |
| Few ill women (24 against 114 men) | `introduction` (the card's miss), `visualization` | `evaluation`: 3 ill women in the drawer. `practice`: 12 of 24 found, and the end of the book |
| The unit on the lab report (cholesterol divided by 38.67 names another nearest patient) | `mathematics` | `practice`: in the simulated weeks the laboratory changes the unit and alarms fall |
| "Find me the patient most like this one" | `introduction`, `mathematics` (patient 216) | `algorithms` (one neighbour, then many); `practice`: the machine can do this, and somebody still has to say what to tell the patient |

**Fixed wording and shared facts.**

- The folder is 303 records of patients examined at the Cleveland Clinic in the 1980s. They
  are not the clinic's own, and no chapter calls them "our own patients" or says they came
  to our clinic. One patient is entered twice, so there are 302 patients. Each chapter says
  this in its own words.
- The diagnosis is "stored backwards" or "back to front". `introduction` tells it once,
  with a link to `/lectures/biostatistics/independence/`. Later chapters give it a few
  words.
- "The card" is the name for the doctor's three-tick rule. It gets 229 of 302 right. The
  lazy rule gets 54%. The best rule of this shape asks two points and age 57, one patient
  better.
- "The drawer" holds the 90 test patients (36 ill, 3 of them women). There are 212 training
  patients. "The signed page" is the plan from `workflow`. After `evaluation` the drawer
  has been opened, so later chapters say the 90 are left out and never that they are still
  unseen.
- The seven measurements, in this order, are age, sex, resting blood pressure, cholesterol,
  highest heart rate, chest pain on exercise and the dip in the heart tracing (ECG).
- "Our model" is the logistic regression on the seven measurements, alarm at 50%.
- In the whole folder 138 of 302 are ill, 114 men and 24 women.
- Made-up data are the town of 1,000 people (`evaluation`), the columns of random numbers
  (`workflow`), the scattered points (`algorithms`), the artificial pictures, the made-up
  hospital and the four notes (`neural-networks`) and the simulated forty weeks
  (`practice`). Each is said in the text, in every caption and on the slide.

**The chapters.**

| Weight | Directory | Title | Shape | What happens | Ends on |
|---|---|---|---|---|---|
| 10 | `introduction` | Could a Machine Do That? | A thing built in one morning | The doctor's question. The doctor's three signs become the card, the folder is asked for a better age, and the data's holes and false values show | "Partly." People chose the signs and what counts as right. The doctor crosses out 55 on the card and writes 57 |
| 20 | `visualization` | Draw It Honestly | A draft to review | A slide from a meeting on which cholesterol towers in the sick. The bar is measured, then redrawn | A chart holds few columns. Three questions to put to any chart, and the new slide passes them |
| 30 | `mathematics` | How a Machine Sees a Patient | An instruction to be made exact | "Find me the one most like this one." Rulers, walking downhill, updating a belief | Measure, improve and update are three things a machine can do. Which columns to measure, and what counts as a miss, we had to tell it |
| 40 | `workflow` | Before the Machine Starts | A plan to sign before anything runs | Leaks, the drawer, the lazy score, noise learnt by heart, cross-validation | The doctor signs the page and pockets it with the key to the drawer |
| 50 | `algorithms` | Letting the Machine Try | A contest whose first winner is a fraud | A model right about every patient it has seen. Neighbours, trees, forest, lasso, clusters, PCA | The doctor cannot yet be told which to use. The 90 are still unseen, and nothing is ready to tell a patient anything |
| 60 | `evaluation` | The Model That Was 95% Right | A decision, to buy or not (the turn) | The salesperson's brochure, the model that says "healthy", the drawer, ROC, calibration and the upside-down run | No score would have told that our labels were backwards. The doctor keeps the brochure without signing it |
| 70 | `neural-networks` | Can It Read a Picture? | A fault made, found and proved | The second brochure reads X-rays. A small network of our own, and the mark in the corner | Two more questions for the salesperson (which other hospitals, and where does it look), with no answer yet |
| 80 | `practice` | Who Answers for It? | A page to write before Monday | A blank page headed "Monday" and the doctor's proposal to switch our own model on. Whom it misses, privacy, duty, a checklist, simulated weeks and drift | It decides nothing this Monday. The next records must hold more women, and the next patient is not in the folder |

**Anchors to keep.**

- `visualization`: `#a-picture-finds-what-no-table-showed`, `#colour-has-to-mean-something`,
  `#draw-for-yourself-then-for-others`, `#show-the-patients`, `#the-bar-that-towers`,
  `#the-eye-is-better-at-some-things`
- `mathematics`: `#believing-means-updating`, `#walking-downhill`
- `algorithms`: `#seven-dimensions-on-a-flat-page`

**Drawer and pictures.** The first three chapters show the whole folder. `workflow` puts 90 patients in a drawer,
`evaluation` opens it, and `algorithms` and `neural-networks` leave it alone. `practice`
cross-validates on everybody.
Pictures are drawn by the chapter's own code. **Say that they are artificial**, in
the text, on the slide and in the caption.

### Data Visualization

**The book.** The doctor has written an article about the heart patients in the folder, and
you drew its figures. The journal's editor accepts the statistics, writes "We could not
tell what your figures say" and asks for new ones. The doctor wants the article in print and
thinks the figures only need to make the point harder to miss.

The course is for health students and researchers, about reporting data so that a reader
gets it at once and can check it. By the end you can choose a figure for a question and a
reader, show data and uncertainty without distortion, spot a misleading figure, and hand in
one that others can rebuild. The papers behind each chapter are in
[data-visualization-references.md](data-visualization-references.md).

- **Conflict.** The doctor wants figures that make people sit up, and the editor wants to
  understand and check them. Each repair also makes the doctor's version of the point
  smaller.
- **Turn**, `distortion`. The editor marked every figure except one, two bars from zero
  with the answer in the title, saying that heart disease was more common with high
  cholesterol. It keeps every rule taught so far, and you made it, after trying one cut-off
  after another until one showed a gap. Until now a reader could not see our point. Here
  the reader sees it at once and the point is hardly there. The repaired figure has no
  cut-off. "Less exciting," says the doctor, and then "I believe it."
- **After the turn** both ask what was chosen in a figure, and by whom. The size of the
  crowd of icons (`audience`) is chosen and said, and in `reporting` the article says what
  else was tried.
- **End**, `reporting`. The figures, data and script go to the editor with a plain letter.
  The message is that of chapter one (77% against 31%), now with every patient on it, an
  interval for the gap and a subtitle saying who these people were. Nobody knows what the
  editor will say. The doctor pins the first figure to the wall beside the slip.

**Cast.** There is no statistician and no director in this book.

| Who | Does and wants | Trait | How they change |
|---|---|---|---|
| you | draw the figures, and want a stranger to read them correctly | say "we cannot tell" when that is the answer | learn that your own nodding proves nothing (`purpose`) and that your own searching made a finding (`distortion`) |
| the doctor | sees the patients; wants the article in print, with a clear finding | short, confident, quick with a shortcut, dry | from "people sit up" to "I believe it" and to asking which number was counted |
| the editor, seen only in writing | wants to understand the figures and then check them | brief notes in the margin | the second letter starts kindly |
| the nurse at the front desk | wants to get on with the morning | one plain sentence after ten seconds | stays the fresh reader |
| the patient at the desk (`audience`) | wants to know their own risk | asks which dot they are | leaves knowing that the number is not about them |

**Threads.**

| Thread | Planted | Paid |
|---|---|---|
| The one figure that came back with no remark | `purpose` | `distortion`: it is the cut-off at 280 |
| 303 rows and 302 patients | `purpose` (the doctor says "303 patients", you drop the repeated row) | `reporting`: the editor finds both numbers; flow chart |
| The diagnosis was the wrong way round in this copy | `purpose` | `distortion`, `reporting` (declared, and checked against the original) |
| Ten seconds with somebody who has not been told | `purpose` (the nurse) | `perception`, `distortion` (the line-up needs a fresh witness), `audience` (the patient) |
| What we left out of the picture | `purpose`, `distortion` (say how many charts were not shown) | `reporting`: the list of what was looked at |
| Patients on the page, and the gap with its own line | `distribution`, `uncertainty` | `reporting`: the final figure has a dot a patient and a row for the gap |

**Fixed wording and shared facts.**

- "The slip" is the list of five questions written at the end of `purpose` and pinned to
  the wall. `distortion` writes its seven questions on the back of the slip. Other chapters
  give advice in prose and add no numbered list. `reporting` has a one-page table that
  replaces both.
- The figure without a remark is never given a name of its own. `purpose` gives none of its
  numbers.
- "The rehearsal" is the made-up follow-up (`followup.csv`): 60 patients with a cholesterol
  of 240 mg/dL or more, visits at month 0, 3 and 6, nobody without the programme. `change`
  tells it once. `reporting` calls it the rehearsal and links to
  `/lectures/data-visualization/change/`. Captions keep "Simulated data", and nobody says
  the clinic has had a programme.
- The setting, once per chapter, is 302 patients examined for a suspected heart problem at
  the Cleveland Clinic in the 1980s. 303 is always rows, except where the doctor or the
  article gets it wrong.
- 138 with heart disease, 164 without. Chest pain in the exercise test is 76 of 99 (77%)
  with it, 62 of 203 (31%) without. Highest heart rate is 158 and 139, a gap of 19 beats
  (14 to 24). Mean ST depression is 0.59 and 1.59 mm. The gap of 46 points has the interval
  35 to 57.
- Names are "chest pain in exercise", "kind of chest pain", "no symptoms", "highest heart
  rate", "heart disease", "the editor", "the journal", "the article".

**The chapters.**

| Weight | Directory | Title | Shape | What happens | Ends on |
|---|---|---|---|---|---|
| 10 | `purpose` | What Is This Figure For? | A job comes back | The editor's letter. One question for a figure, the sentence first, graph or table | The nurse's sentence, and the slip of five questions on the wall |
| 20 | `perception` | What the Eye Does First | Something odd to explain | The stacked bars need two subtractions and two divisions. Position, length, area, grouping, sorting, labels | The nurse's sentence, and why the figure is no reason to tell anybody in the street that feeling nothing is a bad sign |
| 30 | `distribution` | Nobody Lives in the Bar | A result, and what it leaves out | "Where are the patients?" Dots, bins, box, violin, raincloud | The trace typically sank further with disease, but one value does not say who is sick |
| 40 | `uncertainty` | Which Error Bar? | A query in the margin to answer | The editor's "What are these?". Four whiskers, what 95% promises, the touching-whiskers rule tested | The answer under the editor's words. The doctor reads the new caption twice |
| 50 | `change` | The Average Went Down | A claim comes out smaller | The doctor's headline on the rehearsal, spaghetti plots, two vertical axes | The headline goes; 8 of 60 were higher and nothing says what lowered the average. The doctor signs |
| 60 | `distortion` | True Numbers, False Picture | A fault found and repaired (the turn) | "Who says 280 is high?" All the cut-offs, shuffled folders, axes, bins, the line-up | Seven questions on the back of the slip, which goes back up, new side out |
| 70 | `audience` | A Figure for the Patient | A result told to somebody | The patient asks "So what is my risk?". Icon arrays, absolute before relative, colour, alt text | The patient says it is not about them, folds the sheet and takes it along |
| 80 | `reporting` | Show Your Work | A job by a time | The editor's second letter. Flow chart, repaired label, captions, what was looked at, data and script | The letter signed without a change, and the old first figure pinned beside the slip |

**Anchors to keep.** None. No page links to a heading in this course. Other courses link to
the whole pages `purpose`, `uncertainty`, `change`, `distortion`, `audience` and
`reporting`, and to the course page, some with the chapter title as the link text.

**Notes on each chapter.**

- `purpose`: exploring or explaining, one question for a figure, what the author knows
  and the reader does not, graph or table.
- `perception`: how well we judge position, length and area; grouping, sorting and
  labels on the data; clear away, then point.
- `distribution`: dots, histograms, box, violin and raincloud plots, when each of them
  misleads, and what sample size changes.
- `uncertainty`: SD, SE, confidence and prediction interval; saying which one it is;
  drawing the difference itself; dots for possible outcomes.
- `change`: a line for every patient, paired differences, two vertical axes. The
  follow-up is simulated and has no comparison group, so no figure may suggest that
  the programme works.
- `distortion`: axis limits beyond bars, the shape of the plot, bins and cut-offs, the
  best of twenty charts, and the line-up: can you find the real plot among noise?
- `audience`: frequencies and icon arrays, readers who do not read graphs, colour
  maps, alt text, titles that say what the data say. These patients were sent for
  a heart examination, so their share with disease is nobody's risk in the street.
- `reporting`: captions that stand alone; how many, who is left out and why (the row
  that appears twice, the missing `ca` and `thal`, the repaired label); harms; data and
  code; a checklist on one page.

The numbers leave out the row that appears twice, so they count 302 patients. Write them
as inline R all the same.

**Do not repeat, link to it**: the bar cut off at 240, the rounded blood pressures, the
pie chart and the panels for women and men are in `visualization` of the AI course;
Anscombe's four data sets in `cor`; the forest plot in `glm`. Survival curves get a
sentence and a reference, because we have no data on time to an event.

### Health Economics

**The book.** You look after the numbers at a heart clinic. The doctor has written one page
that asks for supervised exercise classes for every heart patient, and has put it on the
desk of the director, who holds the budget. The director reads to the end and asks, "And
whom do I send home?" The folder of 303 rows stands in for the clinic's patient list, so
that 302 people can be counted. In chapter one the classes would take every dollar, stop all
the clinic's other services and still leave some patients out.

By the end you can say why health care is not an ordinary market, measure costs and QALYs,
run a within-trial and a model-based evaluation, show their uncertainty, work out the effect
on a budget, and appraise a published study. The papers are in
[health-economics-references.md](health-economics-references.md).

- **Conflict.** The doctor wants the programme for everybody. The director will not sign
  until somebody can say what it buys, who goes without and what it costs next year. In
  chapter after chapter the answer is narrower than the doctor hoped. The director is
  sometimes wrong too, about the median as a budget (`expenditure`).
- **Turn**, `budget`. By now the doctor has good news, a QALY for less than one GDP a head
  over a whole life and "probably worth it". The director takes out the doctor's page and
  asks about January. For 100 patients the district gives up less health than it gains. For
  all 2,800 the money reaches into better services and more health is given up than gained.
  "Everybody" fails on size alone.
- **After the turn** the doctor stops saying "everybody" and starts to ask who, how many and
  for how long. The director stops asking what it costs and asks why any of the numbers
  should be believed.
- **End**, `appraisal`. The published statin report cannot be rebuilt and ours misses our
  own trial, so neither is enough on its own. The doctor and the director agree on one year,
  100 places drawn by lot and counted from the first day. The year is bought to find out the
  numbers. The director signs and puts the date of the next meeting on the page.

A smaller swing comes in `model`, where the price of a QALY in the first year falls to less
than half over a life.

**Cast.**

| Who | Does and wants | Trait | How they change |
|---|---|---|---|
| you | want to say what the numbers carry and no more | plain; say "we cannot tell" when that is the answer | from counting things for others to reading your own report as a stranger would |
| the doctor | sees the patients; wants the programme for everybody who could benefit | quick and warm, argues from the patient in the chair, sometimes right | drops "everybody" at `budget`, and signs up to a first group and to measuring it |
| the director | holds the budget; wants to spend it so that nobody is harmed unseen | short dry questions about somebody or something left out; never the villain | from "whom do I send home?" to signing a small yes with a date to look again |
| a nurse (`scarcity`, recalled in `budget`) | wants to reach more patients with the same hours | one practical idea, groups of eight | does not change; the idea returns as an untested assumption behind a cheaper price |

**Threads.**

| Thread | Planted | Paid |
|---|---|---|
| The doctor's one page, "everybody on the programme" | `scarcity` | `budget`: the director costs it; `appraisal`: what gets signed is one year and 100 places |
| What is given up, starting with the clinic's three services | `scarcity` | `comparison`: a threshold is health lost elsewhere; `budget`: services at the margin; `appraisal`: 100 places against what they take elsewhere |
| A price of US$ 4 a session that nobody has measured | `demand`, `costs` | `uncertainty`: it is 4 because we said so; `appraisal`: real costs are recorded |
| Who will come, and who stays away | `demand` | `equity`: a household that never reaches the counter pays nothing; `appraisal`: counting who comes and stops |
| Does the programme prevent heart attacks | `model` (the range includes no effect) | `survival`, `uncertainty` (worth finding out), `appraisal` (100 patients cannot settle it) |
| The model lets too few patients die | `model` | `survival`: said again as a failed check; `appraisal`: a reason to mistrust our own report |

**Fixed wording and shared facts.**

- The setting is 303 rows and 302 patients, heart patients examined at the Cleveland Clinic
  in the 1980s. `scarcity` says that we count them as if they were our own list.
- The programme is "the exercise programme", made of supervised "sessions". "Classes" are
  only the groups in `scarcity` and `demand`.
- "The doctor's page" is never called "the proposal" or "the plan" as a name.
- Made-up data are called the invented clinic (`scarcity`, `demand`), the invented patient
  (`insurance`), two invented households (`equity`), the invented district (`budget`),
  invented prices for unit costs, and the simulated trial. `costs` tells once that the
  clinic has no trial and so we rehearse one on the computer with our patients' ages.
- A QALY is "one year lived in full health".
- "One GDP a head" is US$ 4,731 (2022), and three times that is US$ 14,192. "The range of
  Woods" is US$ 662 to 2,413, an estimate of what is given up.
- The first patient in the folder, a man of 63, is the one scored in `outcomes` and is card
  A in `trial`.

**The chapters.**

| Weight | Directory | Title | Shape | What happens | Ends on |
|---|---|---|---|---|---|
| 10 | `scarcity` | Nothing Is Free | A claim is costed | "Whom do I send home?" Places priced, a nurse's groups of eight, efficiency and equity, Arrow, other countries | Every yes is paid for by a no. "Now we can choose on purpose" |
| 20 | `demand` | What a Price Does to a Patient | A scheme put to the test | The director's small fee. Demand, elasticity, MEPS, RAND, who gives up needed care | If the clinic tries a fee, somebody counts who stops coming and finds out who they are |
| 30 | `insurance` | Paying for Bad Luck | A case to explain | An invented patient's bill. Pooling, adverse selection, moral hazard, ways of paying | What cannot be said about how real people or markets would behave, or about waste |
| 40 | `equity` | Who Pays? | Something odd to clean, then an answer that turns round | Two households, the Kenyan file, catastrophic payments, two ladders | A flat fee takes a larger share from the poorer household, and one kept away would be counted as protected |
| 50 | `costs` | What Does It Cost? | A sum that is too quick | "Four dollars a session." The rehearsal trial, perspective, fixed and marginal cost, currencies, discounting | A note to the director with what was not counted. The budget needs the average, although the middle patient cost far less |
| 60 | `expenditure` | Most Patients Cost Nothing | A wrong shortcut and its repair | The director proposes to budget on the median. The two-part model, a held-out check | What goes with a diagnosis is no measure of what preventing a case would save |
| 70 | `outcomes` | How Much Is a Better Year? | A word that has to become a number | "They feel better." "How much better?" Utility, EQ-5D-5L, QALYs, DALYs | About 18 days more in full health, and a QALY that counts them the same whoever gains them |
| 80 | `comparison` | Is It Worth It? | Two readers of one napkin | The doctor writes two average ratios and the director reads them the other way. ICER, frontier, thresholds | The ratio passes the guideline's rule and fails the estimates of what is given up. The director keeps the napkin |
| 90 | `trial` | The Trial with a Price Tag | A job, to say how sure | "What happens if you run it again?" Bootstrap, missing answers, imputation | At one GDP a head 39% of redrawn trials find it worth it, so from one year we cannot tell |
| 100 | `model` | A Thousand Patients Who Do Not Exist | A report sent back | "And in year twenty?" States, inputs, trace, the horizon, a check against the trial | One check failed and the reply says so. The model lets too few patients die |
| 110 | `survival` | After the Trial Ends | Two sheets that do not meet | The curve laid beside the model. Censoring, hazard ratio, five curves, the life table, waning | The other forty years came from a formula, a floor and a view about waning, and none was measured |
| 120 | `uncertainty` | How Wrong Could We Be? | A question of one word | "Exactly?" Tornado, 2,000 draws, acceptability, value of research | Probably worth it, and the doctor is delighted |
| 130 | `budget` | Worth It, but Can We Pay? | A bill (the turn) | "And next January?" An invented district, uptake, five years, the margin, the waiting list | The doctor reads the sum for all 2,800 and draws a line through "everybody" |
| 140 | `appraisal` | Would You Fund It? | Two reports to review, then a decision | A statin report and ours, the same questions put to both, what a first group could look like | One year, 100 places by lot. The director signs and dates the next meeting, and notes that a reader of the lower threshold could reasonably have said no |

**Anchors to keep.**

- `/lectures/health-economics/insurance/#a-group-can-carry-what-one-person-cannot`
- `/lectures/health-economics/trial/#the-budget-is-paid-in-means`

**Whose money.** The base case takes the view of who pays for the care (sessions, visits,
nights in hospital). Paid work lost is added only in the societal view. Say which one.

**Money is US dollars, with its year.** The trial, the unit costs and the model are in
US$ of 2022, MEPS in US$ of 2022, Kenya in US$ of 2013. Rupiah are turned into dollars
at the market rate of the year (2022: Rp 14,850 for a dollar), with the amount in rupiah
once. An amount adjusted for purchasing power is **always written Int$ (PPP)**, never a
plain $, in text, axes, captions and slides, with the year and the factor (2022: Rp 4,919
for an international dollar).

**The answers that all chapters share.** Compute them, never type them; these are here so
that you notice when yours differ.

| What | Value | Chapters |
|---|---|---|
| Trial, first year: extra cost, patients with known costs | US$ 252.50 (253 rounded; the model takes 252) | `costs`, `comparison`, `trial` |
| Trial, first year: extra QALYs, adjusted for the start, complete answers | 0.050 (unadjusted 0.037) | `outcomes`, `comparison`, `trial` |
| Their ratio | about US$ 5,050 per QALY | `comparison`, `trial` |
| Trial: hazard ratio, attack or death; death alone | 0.72 (0.45 to 1.14); 0.74 (0.38 to 1.44) | `survival`, `model` |
| Model, three years of programme, whole life | US$ 602, 0.283 QALYs, US$ 2,128 per QALY | `model`, `uncertainty`, `budget`, `appraisal` |
| Thresholds for Indonesia, per QALY | 1 GDP a head: US$ 4,731 (2022). 14% to 51% of it, by Woods and others: US$ 662 to 2,413 | `comparison` and later |

So the first year alone is poor value and the whole life may be good value, near the top
of one range and well under the other threshold. The Indonesian guideline of 2022 calls up
to 1 GDP a head very cost-effective, and 1 to 3 cost-effective. That tension carries the
course. The mean of 2,000 probabilistic draws is US$ 2,259 per QALY. The model lets fewer
patients die in three years (6.7%) than the trial (13.5%): `model`, `survival` and
`appraisal` say so, as an example of a failed check. Never
write that the programme "is cost-effective" without the threshold.

### Psychological Statistics

**The book.** You look after the numbers at a heart clinic, where a psychologist has just
joined. In the folder, 125 of the 164 patients without heart disease reported chest pain,
and nothing records how any of them felt. The clinic sees people today who hurt although
their examinations find no heart disease. The psychologist wants to ask them and perhaps to
offer counselling, the doctor wants a clear finding, and the director will pay only if it
helps by enough. By the end of chapter one you can put a number on a feeling, but may say
nothing yet about a patient.

**Practical, not theoretical.** Theory and derivations belong to the statistics course. A chapter goes: question, picture, the result read line by line in
plain words, the common misreading. The sentence for a paper goes into a "Going
deeper" box. A formula appears only where it helps to read a result, and folded.
**No section with derivations at the end.** The analogy or the picture comes
before the name of the method.

By the end you can score and clean a questionnaire, judge its reliability and structure,
compare groups fairly, model repeated and nested data, follow an effect through a step in
between, pool studies, and report all of it. The papers are in
[psychological-statistics-references.md](psychological-statistics-references.md).

- **Conflict.** The doctor, and later the psychologist, want sentences to act on ("three
  points better", "stress makes people depressed", "it works through avoidance"). You can
  give only smaller ones with conditions, because the ruler is noisy, the order of analysis
  is a choice and an arrow can be turned round.
- **Turn**, `path`. The psychologist's idea is that counselling works because patients stop
  avoiding stairs and people out of fear for the heart. The practice trial seems to bear it
  out, and the psychologist drafts a page proposing a cheaper programme on avoidance alone.
  Then you open the program that made the trial, and 100,000 made patients show that two
  mistakes nearly cancel. In a real trial nobody can open the program. The psychologist
  takes the page back. This is a finding about the method, never about avoidance in real
  people.
- **After the turn** nobody asks only what the number is. In `sem` the psychologist is the
  one who draws an arrow backwards, in `meta` the director wants other people's evidence
  before spending, and in `replication` the doctor lets the draft be attacked and leaves it
  unsent.
- **End**, `replication`. All 36 analyses of the practice trial favour counselling, most
  cannot rule out less than 2 points, and they are still one invented study. The doctor
  does not send the draft. A registered trial is to be costed, and the team writes what it
  may say to a patient with pain and no heart disease found. A blank PHQ-9 is clipped to the
  note, with who will read question nine that same day.

`regression` explains a collider, `reliability` shows that noise weakens a relation, and
`anova` and `mixed` say that the lot chose the groups and nothing else. These prepare the
turn without signalling it.

**Cast.**

| Who | Does and wants | Trait | How they change |
|---|---|---|---|
| you | want to say what the numbers carry and no more | plain; say "we cannot tell" when that is so | from being asked for one number to setting the conditions before anybody looks |
| the doctor | wants a clear finding, and something to offer patients with pain | quick theories, thinks in arteries | from "yes" at a tiny p-value to asking what would have to be true, and holding back the draft |
| the psychologist | wants to ask people how they feel, and to know how badly we measure it | answers with a question or an everyday thing | strict with others from the start, is caught by their own idea in `path`, then writes the plan |
| the director | pays only for what helps by enough | short, pencil out, "Is that a lot?" | from asking for one figure to funding the costing of a trial |
| the planner (`glmer` only) | wants chairs filled | books rooms | gets an average over patients and no names |

**Threads.**

| Thread | Planted | Paid |
|---|---|---|
| The 125 patients, and "Ask them" | `constructs` | `replication`: the folder's patients cannot be asked, the clinic's present ones can |
| Question nine and who reads it | `constructs` | `replication`: a person follows up the same day; the last image |
| Two points, the smallest gap worth having | `effect`: written down first | `replication`: most intervals include less than 2, and the next trial is planned for 2 |
| Being tired | `ordinal`: commoner with a heart condition | `invariance`, `irt`: a small part is extra tiredness, keep the question |
| The sleep question and the sealed half | `efa`: 1,594 students shut away | `cfa`: the one change allowed in advance |
| The 70 who left the practice trial | `anova` | `mixed`: how much worse they would have to be; `replication`: then every analysis is wrong together |

**Fixed wording and shared facts.**

- The folder is 303 patients examined at the Cleveland Clinic in the 1980s. It is not the
  clinic's own and its patients cannot be asked anything. 302 are different people. Of the
  164 without heart disease, 125 reported chest pain and 16 typical angina. They reported it
  to their examiners and did not tell our clinic.
- Never say that any patient had or has anxiety, panic or depression. The folder has no
  psychological measure.
- "The practice trial" is `therapy.csv`, 302 patients, counselling or friendly phone calls,
  16 therapists, weeks 0 to 12. `constructs` introduces it once, inside the story (the
  clinic has no trial, so a program made one up). Later chapters call it "the practice
  trial" with a few words and a link to `constructs` (`#is-three-points-a-lot`). Captions
  say "Practice trial (simulated)". Conclusions are about the method, and nobody says the
  clinic ran a trial.
- The students are at a medical university in China and answered online in 2021 (3,188 after
  cleaning, halves of 1,594). The survey is of US adults, those with a heart condition
  matched on sex and age to as many without, so it gives no population shares.
- "Depression score (PHQ-9, 0 to 27)" is screening and no diagnosis. Higher means more
  symptoms.
- Each gap in the practice trial is named by how it was worked out. `replication` gives the
  change since week 0 (2.9 points) as the planned result and puts the adjusted 2.75
  (ANCOVA) beside it. 2.5 is week 12 alone and 2.77 is the path model on 232. "About three points" is
  the headline.
- 232 patients have all three visits and 70 left.
- "Poor sleep" never "amplifies" stress.

**The chapters.**

| Weight | Directory | Title | Shape | What happens | Ends on |
|---|---|---|---|---|---|
| 10 | `constructs` | You Cannot Weigh Sadness | An odd count and a new colleague | 125 of 164, "Ask them", items and sums, reversed stress items, cleaning, question nine, the practice trial | A number for a feeling, and what the sum forgets. "About three points" is on the director's desk |
| 20 | `effect` | How Big Is a Point? | A question from whoever pays | Size against p-value, overlap, the 2-point bound, four verdicts | "2.5, could be under 2," writes the director |
| 30 | `anova` | Two Groups, Many Visits | A habit tried where the answer is known | A test in each arm breaks on the split phone arm. ANCOVA, leavers | The lot decided who was counselled, so the gap can be put down to counselling if the leavers did not spoil it |
| 40 | `regression` | It Depends on Whom You Ask | A theory comes out smaller | "All people equally?" Moderation, scale, a collider | Steeper in points and flatter in ratios for poor sleepers, and no cause either way |
| 50 | `ordinal` | How Far Is "Often" from "Always"? | A dispute settled by experiment | Adding up words. Fences, proportional odds, unequal spreads | A sum serves to compare groups whose spreads are about alike |
| 60 | `reliability` | Ask Again Tomorrow | One patient's two sheets | 8 and then 12. ICC, alpha, omega, kappa, reliable change | The sheets cannot tell either way, so somebody should ask the patient how the week went |
| 70 | `efa` | How Many Things Are We Asking? | A search with half sealed | Students cut in two before anybody looks. Factors, rotation | What we expect in the other half is written down before the drawer is opened |
| 80 | `cfa` | Now Commit to It | Predictions, then the drawer opens | The note written first, fit, the rival, patching | Both drawings go into the report, and they are about students |
| 90 | `invariance` | The Same Question, Another Person | A comparison challenged, and it survives | The doctor's two totals, "or another ruler" | "So I was nearly right," says the doctor, on a screening form that has diagnosed nobody |
| 100 | `irt` | Is a Tired Heart a Sad Heart? | One question taken apart | "Of course they are tired." Curves, information, DIF | Keep the question, and talk about mood and body with whoever ticks it |
| 110 | `mixed` | Patients Belong to Therapists | A rival explanation tested | Own lines, shrinkage, therapists, leavers | The therapists did not make the gap, and they are too few to rank |
| 120 | `glmer` | Who Comes Back Next Week? | A practical request | An empty chair at three o'clock, the planner, words as a sample | No promise that counselling fills chairs |
| 130 | `path` | What Carries the Effect? | A page drafted, then taken back (the turn) | "It works." "Through what?" Paths, bootstrap, the script | The cheaper programme is an idea to test and nothing anyone should pay for yet |
| 140 | `sem` | Arrows Between Things Unseen | Rival drawings on a napkin | Three people draw different arrows. Measurement error, equivalent models, growth curve | One sitting cannot say whether poor sleep or low mood comes first |
| 150 | `meta` | One Study Is an Anecdote | By this evening, 167 trials | The director asks about a therapy for insomnia. Weights, prediction interval, funnel | A gain on the sleep scale that could be about nothing in one more setting, mostly from people without heart disease |
| 160 | `replication` | Would It Happen Again? | A draft attacked | Forking paths, 36 analyses with the planned one marked, winner's curse, planning the next trial | The note, and the blank PHQ-9 with who will read question nine |

**Anchors to keep.**

- `glmer`: "Words are a sample too"
- `mixed`: "Two reviews do not make a ranking"
- `ordinal`: "Does one number serve all three fences?"
- `constructs`: "Is three points a lot?"

**Notes on each chapter.**

What each one teaches, and with which data:

- `constructs` (`heart`, `mind`): a construct, an item, a Likert answer, a sum score, its
  bands and what they are not (a diagnosis); reversed items; careless answers. **It finds
  and proves that the stress items are already reversed** (see the data below), and builds
  the shared cleaning step. Who answered: students, not our patients.
- `effect` (`therapy`, `nhanes`): points against standard deviations, d and g, r, overlap,
  the smallest change that matters, equivalence test with two one-sided tests, by hand in
  base R; "not significant" against "equivalent".
- `anova` (`therapy`, weeks 0, 6, 12): mixed factorial ANOVA (between by within), the
  interaction as the answer, planned contrasts, simple effects, ANCOVA on the last score
  against change scores, partial and generalised eta squared, what `aov` does with people
  who left.
- `regression` (`mind`): hierarchical regression and the change in R squared, standardised
  coefficients, centring, moderation with stress by insomnia, simple slopes and their
  picture, collinearity, a control that creates bias (collider), drawn with a small
  simulation. A cross-section cannot say what causes what.
- `ordinal` (`nhanes` or `mind`): one item as an outcome; proportional odds with
  `MASS::polr`, reading the odds ratio and turning it into probabilities, checking the
  proportional odds, when a t-test on the same answers misleads and when it does not.
- `reliability` (`mind`, `therapy`, `diagnoses`): alpha and what it is not, omega, ICC of
  `phq_screen` and `phq` at week 0, kappa of the raters (two raters, then Fleiss; the
  `irr` package is not here, compute it), standard error of measurement, reliable change
  and clinically significant change for each patient, validity in words and correlations.
- `efa` (`mind`, the half `explore`): EFA against PCA (link to the AI course), scree,
  parallel analysis and why its answer is advice, oblique rotation, reading loadings and
  cross-loadings, polychoric correlations in a sentence and a check.
- `cfa` (`mind`, the half `confirm`): one factor against three, loadings, fit indices and
  why cut-offs are not laws, residuals and modification indices as temptation, ordinal
  items with WLSMV, a second-order or bifactor model shortly.
- `invariance` (`nhanes`): configural, metric, scalar; the change in CFI; partial
  invariance; comparing latent means; what may be compared at which step.
- `irt` (`nhanes`): from a yes or no item (score 0 against more; say what that loses) with
  Rasch and 2PL to the graded response model with `mirt`; item curves, information, where
  the PHQ-9 measures well; differential item functioning of `phq4`.
- `mixed` (`therapy`, then `beatblues`): why ordinary regression is too sure; random
  intercepts and slopes, ICC, shrinkage in a picture, arm by week, therapists, checking a
  model, a singular or non-converging fit; dropout and what the model assumes about it.
- `glmer` (`therapy`, then `words`): attendance as a logistic mixed model, odds for one
  person against the average over people, therapist and patient effects; then crossed
  effects: persons and words are both samples; maximal against parsimonious models.
- `path` (`therapy`): drawing the diagram, path analysis with `lavaan`, direct, indirect
  and total effect, bootstrap interval, why a product; the hidden cause of both steps
  (`hope` in `therapy.R`), a sensitivity check, and why a cross-section is worse.
- `sem` (`mind`, then `therapy`): measurement model first, then the structure; what
  measurement error does to a path model of the same sums; equivalent models with arrows
  turned round and the same fit; a latent growth curve and its likeness to `mixed`.
- `meta` (`insomnia`): random effects, forest plot (link to `glm` for the plot itself),
  tau, I squared, prediction interval, moderator (the control group), several rows from
  one study, funnel plot, small-study effects, what a low-quality pile adds up to.
- `replication` (`therapy`, and earlier results): forking paths and a small multiverse of
  our own trial, exploratory against confirmatory, preregistration, power by simulation
  for the mixed model, a checklist for reporting (JARS). Pointers in a sentence each to
  Bayesian models, network models and latent class analysis. It closes the course.

**Do not repeat, link to it** (in `/lectures/biostatistics/` unless named): t-tests, Welch,
one-way ANOVA, Tukey, a first two-way ANOVA, sphericity and Cohen's d in `par-meandiff`;
rank tests in `nonpar-meandiff`; correlation and simple regression in `cor`; logistic and
Poisson regression, odds ratios and AIC in `glm`; p-values, intervals and power in `power`;
confounding, design and multiplicity in `hypothesis` and `appraisal`; the odds ratio and
McNemar in `independence`; PCA in `algorithms` of the AI course; multiple imputation in
`trial` of the health economics course; plots of paired data in `change` of the
visualization course. A sentence and a link, then go on.

**The numbers that chapters share.** Compute them, never type them; these are here so that
you notice when yours differ.

| What | Value | Chapters |
|---|---|---|
| `mind` after the shared cleaning | 3,188 of 4,000 | all with `mind` |
| Mean (SD): PHQ-9, GAD-7, ISI, stress | 3.4 (3.6), 2.0 (2.9), 2.9 (3.4), 18.4 (8.2) | same |
| Alpha: PHQ-9, GAD-7, ISI, stress | 0.86, 0.89, 0.86, 0.85 | `reliability` |
| Correlation of PHQ-9 with GAD-7, ISI, stress | 0.76, 0.64, 0.65 | `regression`, `efa` |
| Parallel analysis of the 23 items in `explore` | suggests 5; three can be named | `efa`, `cfa` |
| Three factors in `confirm`, MLR, robust | CFI 0.912, RMSEA 0.065, SRMR 0.048; one factor: CFI 0.787 | `cfa`, `sem` |
| The same, with `phq3` (sleep) on insomnia too | CFI 0.931, RMSEA 0.058 | `cfa`, `sem` |
| The rival from `explore` (PHQ-9 items 6 to 9 on anxiety, `phq3` on insomnia) | CFI 0.930: as good. `sem` says so | `cfa`, `sem` |
| PHQ-9 in `nhanes`, one factor, two groups: configural, metric, scalar | CFI 0.943, 0.942, 0.938 | `invariance` |
| DIF in `nhanes`: `phq4`, tired | clear (chi-squared 31 on 4); no other item | `irt`, `invariance` |
| Trial, week 12: counselling against calls, given the score at week 0 | -2.75 points (-3.61 to -1.89), 232 of 302 patients | `anova`, `path`, `replication` |
| Trial, mixed model: extra change a week | -0.24 points | `mixed`, `sem` |
| Trial, through avoidance / directly | -1.47 / -1.30 | `path` |
| CBT for insomnia, one row a study, REML, Knapp-Hartung | g 0.87 (0.79 to 0.96), prediction -0.03 to 1.78, 167 studies | `meta` |

The size of `phq4`'s odd behaviour matters more than its p-value: show what it does to the
total score. In `invariance` it adds 0.15 of the 1.67 points between the groups, in `irt` 0.11 (0.06 to
0.16), or about a third of the gap on the tired question itself. It is much
weaker with two factors or with ordered answers. It depends on the model: say so.

**Stress by insomnia depends on the scale.** In points the slope of stress on the PHQ-9 is
steeper with more insomnia; on a logarithm or a ratio it is flatter, and with curved terms
the interaction mostly goes. No chapter may say that poor sleep "amplifies" stress.

**The change in the trial is not straight.** Counselled patients improve faster in the first
six weeks. The gap at week 12 is -2.87 with straight lines and everybody, -2.61 with a mean
for each week, -2.75 with ANCOVA. In `beatblues` the answer hangs on the covariates: p is
0.17 with `drug` and `episode`, 0.048 without. Never give one without the other.

**The good match of the mediation is luck.** The indirect effect of -1.47 is close to the true
1.5 because two mistakes nearly cancel: the hidden cause makes it too large, the error in
`avoid` too small. The floor of the PHQ-9 at 0 also trims the true 1.5 and 1.2 to about 1.43
and 1.13. Do not use -1.47 as proof that the method works.

**Small trials with big effects are only a hint.** In `insomnia` the usual Egger test gives p =
0.004, but the standard error of g contains g. With one from the group sizes p is 0.53.

**Exploration did not find the three questionnaires.** With three factors in `explore`,
PHQ-9 items 6 to 9 lean on anxiety, low mood rests on items 1, 2 and 4, and `phq3` sits with
insomnia (0.60). Three was a judgement. So the model of three questionnaires in `cfa` and
`sem` is a theory from how the sheets were made, not a finding of `efa`. In `psych`,
`fa.parallel` gives the same answer twice only after `options(mc.cores = 1)`.

**Adding up items does not cure ordered answers.** `ordinal` shows by simulation that sums
of nine still differ when only the spreads differ and the answers crowd at the floor. Say
that a sum serves for groups with similar spreads, not that nine items settle the matter.

**Care.** Item 9 of the PHQ-9 asks about thoughts of being better off dead or of hurting
oneself. Name it plainly, never use it for a joke or a surprise, and say once, where a
chapter shows single answers, that in a real clinic an answer above 0 is followed up by a
person the same day. No jokes about the people who answered. "Depression score", not "the
depressed". A score is a screening result, not a diagnosis.

### Community Epidemiology

**The book.** You look after the numbers at a heart clinic and are lent to the health office
of a district. The health officer answers for everybody who lives there. The district meets
to decide what to do first, and the officer will have ten minutes and one page. The doctor,
who sends you with the clinic's folder of 303 patients, expects the answer to start from the
sick who come. By the end of chapter one the reader knows that the folder cannot speak for
the district, that nobody has counted those who stayed away, and that whoever is left off the
page is likely to get nothing this year.

**The place** is a small Indonesian district: 96 villages around 8 health centres
(**puskesmas**, explained at first use as the public health centre that serves a
subdistrict). It is invented and has no name; never place it on a real island. Village
health volunteers are **kader**. The text is in English. Do not state Indonesian
regulations, budgets or programme rules unless the source was read.

By the end you can define a case and a denominator, compute and compare the measures of
frequency and association, standardise, plan and clean a survey, judge a test and a
surveillance system, investigate an outbreak, follow a chain of infection, read cohort and
case-control studies, look for confounding, count what is preventable, find who is left
behind, evaluate a programme, carry a result to another place, and put it all on one page.
The papers are in [community-epidemiology-references.md](community-epidemiology-references.md).

- **Conflict.** The officer wants one firm figure and one action for the page. The figure
  keeps turning out to describe somebody else or to leave somebody out. The doctor pulls
  towards the patient and the officer towards everybody. Each is sometimes right.
- **Turn**, `inequality`. You have written the top line of the page, "63 in 100 children have
  their vaccines". The officer asks "Which children?" It is far fewer in the poorest fifth
  than in the richest, and most of the children who lack vaccines live outside the poorest
  fifth. Then the villages read the wrong way round as a fact about people. Both of you were
  wrong on the same morning, and the line is struck out.
- **After the turn** nobody sends an average out alone. The officer asks who is missing
  before asking how many, and asks what would help before ordering it. You write every figure
  with the group it leaves behind.
- **End**, `report`. The page puts the missed children first, follows up the adults told and
  still high, and looks for those never told no faster than care allows. It says that this
  order is a choice. The officer takes the page, the folder is still on the doctor's desk,
  and on Monday eight numbers will arrive.

**Cast.**

| Who | Does and wants | Trait | How they change |
|---|---|---|---|
| you | put on one page what the numbers carry | plain; "we cannot tell" when that is so | pleased once with an average; afterwards asks who is inside it |
| the health officer | answers for the district; wants to do something for everybody, soon | practical, counts people, days and staff | from "count everybody" and "we do the same" to asking who is missed and why |
| the doctor | wants a clear finding, and care for the patient in the chair | short confident theories, dropped when shown | starts from the folder's 46 in 100 and ends arguing for those already found and still ill |

The village health volunteers (*kader*) appear as helpers.

**Threads.**

| Thread | Planted | Paid |
|---|---|---|
| The page for the district meeting | `population`, `frequency` | `inequality` (the top line struck out), `generalizability` (no American figure on it), `report` |
| The folder of those who arrived | `population` (46 in 100, Berkson's trap) | `case-control` (with heart patients as controls the link vanishes), `report` (no figure for heart disease in the district) |
| The far villages | `population`, `description` | `inequality` |
| "Who sits beside it?" (care for those found) | `screening` | `trial` (the nurse), `generalizability` (who may prescribe), `report` |
| The adult of 42 with 170 over 96 whom nobody had told | `measurement` | `screening`, `report` |
| Age hiding in a comparison | `standardisation` | `association`, `case-control` (matching), `confounding`, `generalizability` |

**Fixed wording and shared facts.**

- "The health officer", then "the officer". "The doctor".
- On each chapter's first mention, "a district in Indonesia that does not exist, with 96
  villages around 8 health centres". `population` tells once that it was made up by computer.
  Captions say "Simulated district", and no conclusion from it is about Indonesia.
- The folder is 303 patients examined at the Cleveland Clinic in the 1980s; in the story they
  are the clinic's. 302 are different people.
- `generalizability` first names the day of the meeting, Thursday, and `report` keeps it.
- "The cohort" is 9,218 US adults of 40 to 79, examined from 2005 to 2010 and followed to the
  end of 2019. They show how to count and never the risk in our villages.
- High blood pressure in the district is 140/90 mm Hg or more, ever told, or treated.
  `measurement` alone leaves "told" out of its yardstick and says so.
- The district has no present year. Its records are spoken of by their own dates, never as
  "this year" or "last month".
- "The church supper drill", "the invented machine" and "the capital and its neighbour"
  (simulated) keep these names. The Ghana trial is real.

**The chapters.**

| Weight | Directory | Title | Shape | What happens | Ends on |
|---|---|---|---|---|---|
| 10 | `population` | The People Who Never Came | A figure that does not travel | The officer comes with a meeting ahead and a page to fill; the doctor offers 46 in 100 | "Every one of them was sent," says the doctor. "Leave it off the page" |
| 20 | `frequency` | Count, Then Divide | A slip to answer | Which of two health centres is worse, then prevalence for the page | The slip goes back with what a visit leaves out, and the officer keeps it |
| 30 | `standardisation` | Old Is Not Sick | A claim turns round | "So we are healthier?" | At equal ages the comparison turns; the officer writes the name of the standard beside the figure |
| 40 | `description` | Who, Where, When | A heap made readable | When to be ready for dengue and where to send a team | "Do the far villages have less illness, or do they only come less?" "We cannot tell" |
| 50 | `association` | Twice the Risk of What? | A sentence repaired | A sentence for a village talk, "of what and from what" | A sentence about US adults, older on one side, and no number for our villages |
| 60 | `survey` | Thirty Villages | A plan by a deadline | Six people and thirty days | The plan in three sentences with its margins; the survey cannot rank villages |
| 70 | `fieldwork` | Between the Doorstep and the Table | Faults found and repaired | The box of forms and the man of 1.66 cm | A clean table, and the faults that typing twice could never have shown |
| 80 | `measurement` | Nobody Told Me | One visit, then a count | The adult of 42 says no and the cuff says 170 | Asking misses most of those with high pressure, so the page takes no figure from answers alone |
| 90 | `screening` | Test Everybody? | A proposal cut down | A machine on every market square, and who sits beside it | An offered check with treatment places counted first; the officer writes down the unanswered questions |
| 100 | `surveillance` | The Monday Report | A morning replayed | Eight numbers, one of them missing | Ask before you announce, and ring centre 5 |
| 110 | `outbreak` | Something at the Supper | A drill against the clock | A phone call before light, on a real supper | The letter to the guests, which blames nobody |
| 120 | `transmission` | Who Gave It to Whom? | A record rebuilt | Hagelloch, one child after another. Twelve deaths, told plainly | The chain ran out of children; the district would want enough children immune first |
| 130 | `cohort` | Eleven Years Later | Lives of different length | Who is still alive | What the two hazard ratios mean, and that neither is one person's chance of dying |
| 140 | `case-control` | Start with the Sick | A shortcut tried against the answer | "I have the sick here already." Compared with whom | A link found from fewer people, and no cause yet |
| 150 | `confounding` | The Smokers Looked Fine | An odd result explained | "Is smoking not so bad?" | Both treated as causes; how large the harm is in our villages is unknown |
| 160 | `burden` | Small Risks, Many People | A choice for the page | "Treat the worst hundred." Rose | The page takes the way of counting from the US adults and none of their numbers |
| 170 | `inequality` | The Average Village | A top line struck out (the turn) | "Which children?", the villages that read the wrong way round, who has been told | We know who is left behind and nothing about what would help |
| 180 | `trial` | Randomise the Village | A test designed, and too big | Changed by the turn, the officer wants to know if a visit helps. The Ghana trial of nurses | A trial of our own would need about 40 centres and we have 8; the order for visits stays unsigned |
| 190 | `evaluation` | Before and After the Rule | A claim in a newspaper | The capital's smoking rule and fewer heart attacks | The officer can quote it with its condition attached |
| 200 | `generalizability` | Will It Work Here? | A borrowed figure inspected | A US figure for the page, due Thursday | Quote, measure, try and check; no American figure goes on the page |
| 210 | `report` | The District on One Page | A draft written and argued | The doctor's four pages become one | The officer takes the page; eight numbers will arrive on Monday |

**Anchors to keep.** None inside chapters. Other courses link to chapter addresses, so the
directories stay.

**Notes on each chapter.**

What each one teaches, and with which data:

- `population` (`heart`, `meps`, `district`): clinic against community, the iceberg (with
  icon or tile pictures), target, source and study population, selection and Berkson's
  bias (a small simulation), sick individuals and sick populations, diagnosis of a patient
  against diagnosis of a community, levels of prevention in a sentence.
- `frequency` (`villages`, `district`, `cases`, `cohort`): case definition, numerator and
  denominator, point and period prevalence, risk (cumulative incidence), rate and
  person-time, odds, how prevalence follows from incidence and duration.
- `standardisation` (`deaths`): crude and age-specific rates, direct standardisation by
  hand, the choice of the standard, indirect standardisation and the SMR, what a
  standardised rate is not (a real rate), when not to standardise.
- `description` (`dengue`): person, place, time; counts against rates; the season and the
  epidemic year; the two missing months; a map made of tiles; small places and chance (a
  funnel plot); old denominators. The data hold no age or sex: say so for "who", and use
  `cases`.
- `association` (`cohort`): the 2 by 2 table by hand; risk ratio, odds ratio, prevalence
  ratio, risk difference, number needed to harm or treat, their intervals; chi-squared and
  Fisher; why the odds ratio is further from 1 when the outcome is common; which design
  allows which measure; relative against absolute.
- `survey` (`villages`, `district`, `children`, `bp`): sampling frame, simple against
  cluster sampling, proportional to size, weights, intracluster correlation and design
  effect, sample size; repeat the survey many times against the known truth; strata and
  sampling units of `bp` by linearisation in base R.
- `fieldwork` (`forms`): questionnaire, consent, codes and a data dictionary, line list,
  double entry, range and logic checks, digit preference, looking at each worker (kindly:
  a rushed worker needs help, not blame), a cleaning log, confidentiality. Its answer key
  is in `district.R`.
- `measurement` (`bp`, `district`): what is asked against what is measured, sensitivity
  and specificity of a question, misclassification alike or not in two groups, the
  Rogan-Gladen correction, validity and reliability, one reading against the mean of
  three, who did not answer.
- `screening` (`bp`, `district`): predictive values and prevalence (natural frequencies),
  the criteria for a programme, lead-time, length and overdiagnosis (small simulations),
  the care cascade with the Indonesian figures.
- `surveillance` (`reports`, `cases`): passive, active, sentinel and community-based;
  completeness and timeliness; silence is not zero; an expected range and three rules for
  an alarm, with the two planted outbreaks as the truth; nowcasting in a sentence and a
  picture; judging a system by its attributes.
- `outbreak` (`oswego`): the ten steps, case definition, line list, epidemic curve,
  incubation, attack rates and ratios of every dish, a stratified look at two dishes that
  went together, control before proof, the letter to the public. **One guest fell ill at
  15:00, before the supper**: find that, do not hide it.
- `transmission` (`measles`): chain and tree, serial interval, generation by generation,
  how many each child infected, the reproduction number and its decline, one child who is
  given 30 others, herd immunity and its simple threshold, contact tracing, isolation and
  quarantine. Twelve children died: be plain and kind.
- `cohort` (`cohort`): unequal follow-up, person-years, rate and rate ratio,
  Kaplan-Meier, log-rank in a sentence, Cox and the **hazard ratio** read in words, what a
  hazard ratio is not, proportional hazards checked, prospective and retrospective.
- `case-control` (`cohort`, `oswego`): a case-control sample drawn from the cohort, the
  odds ratio beside the true ratio, choice of controls (survivors, everybody at the start,
  matched on time), recall bias, matching and McNemar, vaccine effectiveness and the
  test-negative design with invented numbers.
- `confounding` (`cohort`): age hides smoking and inflates blood pressure; causal
  diagram, confounder, mediator, collider; strata and Mantel-Haenszel by hand; adjusted
  models; a prevalence ratio from a Poisson model with robust errors in base R; effect
  modification; Hill's viewpoints; what adjusting cannot do.
- `burden` (`cohort`, `district`, `lifetable`): attributable fraction in the exposed and
  in the population, why fractions add up to more than 100%, the prevention paradox,
  years of life lost from the life table, years with disability and the DALY with one
  invented example.
- `inequality` (`children`, `villages`, `district`, `kenya`): gap and ratio, slope and
  concentration, the inverse care law, equity stratifiers, and the ecological fallacy with
  the planted reversal of wealth and blood pressure.
- `trial` (`ghana`): cluster randomisation, contamination, ICC, too-certain intervals when
  the centre is ignored, a summary per centre and a mixed model, sample size with a design
  effect, stepped wedge (a drawing), people lost, consent in a community. **Real trial**:
  report what the paper found beside our simpler result, and why they differ.
- `evaluation` (`smokefree`): before and after, level and slope, seasons, the pandemic as
  another cause, a comparison city, autocorrelation, regression to the mean, process and
  outcome, logic model.
- `generalizability` (`bp`, `population`, `ghana`): target and study population, internal
  and external validity, reweighting by age and sex, what travels and what does not, the
  role of the definition, effect modifiers, RE-AIM, when to run a pilot.
- `report` (`district`, `children`, earlier results): the community health assessment,
  priorities scored in the open and how the scores change them, engaging the community,
  ethics and confidentiality, a one-page brief with a figure, STROBE, RECORD and GATHER,
  the calendar of weekly, monthly and yearly work, and what this course left out
  (laboratory methods, genomic epidemiology, transmission models, spatial regression,
  qualitative methods in depth).

**Where each measure is taught.** Explain it there; elsewhere a sentence and a link.

| Measure | First taught |
|---|---|
| Prevalence, risk, rate, odds | `frequency` |
| Standardised rate, SMR | `standardisation` |
| Risk ratio, odds ratio, prevalence ratio, risk difference, number needed | `association` |
| Design effect | `survey` |
| Sensitivity, specificity | `measurement` |
| Predictive values | `screening` |
| Attack rate | `outbreak` |
| Reproduction number, serial interval | `transmission` |
| Rate ratio, hazard ratio | `cohort` |
| Vaccine effectiveness | `case-control` |
| Mantel-Haenszel and adjusted ratios | `confounding` |
| Attributable fractions, YLL, DALY | `burden` |

A hazard ratio never comes from a 2 by 2 table: it needs the time to each event.

**Do not repeat, link to it** (in `/lectures/biostatistics/` unless named): the proof of the
odds ratio, chi-squared, Fisher and McNemar in `independence`; logistic and Poisson models
in `glm`; p-values, intervals and power in `power`; design in `hypothesis`; precision and
prevalence in `evaluation` of the AI course; survival curves in `survival`, QALYs in
`outcomes` and the concentration index in `equity` of the health economics course; kappa
and the ICC in `reliability`, mixed models in `mixed` and therapists as clusters there too,
in the psychology course; cut-offs, icon arrays and honest axes in `distortion` and
`audience` of the visualization course. A sentence and a link, then go on.

**The numbers that chapters share.** Compute them, never type them; these are here so that
you notice when yours differ.

| What | Value | Chapters |
|---|---|---|
| Heart disease among our patients (303 rows); told of coronary heart disease among US adults, weighted (`meps`) | 46%; 4.7% | `population` |
| Deaths per 1,000 in 2019: crude, Indonesia and Japan; WHO standard | 6.7 and 12.4; 8.0 and 3.2 | `standardisation` |
| `cohort`, complete blood pressure and treatment | 9,218 people | `association`, `cohort`, `confounding` |
| Dead within 9 years, high blood pressure against not | 846 of 4,484 (18.9%), 375 of 4,734 (7.9%); risk ratio 2.38 (2.12 to 2.67), odds ratio 2.70 (2.38 to 3.08), difference 10.9 points | `association`, `case-control` |
| The same people, whole follow-up: deaths per 1,000 person-years; hazard ratio, crude; adjusted for age and sex | 25.1 and 10.4; 2.45 (2.22 to 2.72); 1.40 (1.26 to 1.56) | `cohort`, `confounding`, `burden` |
| Current smokers against never, hazard ratio, crude; adjusted for age and sex | 2.00 (1.77 to 2.26); 2.69 (2.37 to 3.05) | `confounding`, `burden` |
| Current smokers against everybody else, dead within 9 years: risk ratio; over four age groups (40 to 49, ..., 70 to 79) | 1.47; 2.15 | `confounding` |
| Hypertension in the district (everybody, the truth) | 32.8% of 20,399 adults | `population`, `survey`, `measurement`, `report` |
| Children with all basic vaccines in the district (the truth) | 62.7% of 1,304 | `survey`, `inequality`, `report` |
| Hypertension, US adults of 18 and over, weighted; of 20 and over; those reweighted to Indonesia | 39.4%; 40.6%; 33.6% | `survey`, `measurement`, `screening`, `generalizability` |
| Indonesia 2023, from the paper: hypertension; of those, diagnosed, treated, controlled | 31.6%; 26.9%, 22.4%, 4.2% | `screening`, `generalizability`, `report` |
| Oswego: ill among those who ate vanilla ice cream and those who did not | 43 of 54, 3 of 21; risk ratio 5.6, odds ratio 23.5 | `outbreak`, `case-control` |
| Measles: mean days from a child to the next it infected | 10.4 | `transmission` |
| Smoke-free rule, with the comparison city | 14% fewer (truth in the script: 12%) | `evaluation`, `generalizability` |

Differences between two of these figures are often a matter of definition or of who is
counted (18 or 20 and over; with or without missing diastolic readings). Say which.

### Time Series

**The book.** You have just started looking after the numbers in the district health
officer's office. The officer keeps a sheet with ten years of dengue reports, in the order
in which they came. The hospital has sent a form that asks how many beds to keep free next
year, and the doctor wants to write one number on it. The statistician, who works with the
office, trusts no forecast that has not been tried on months it had not seen. By the end of
chapter one the form has to be answered from that sheet, and the answer rests on the order of
its rows.

[Same as Last Year?](/lectures/statistics/time/) in the statistics course is the short
version, with one series, one ARIMA model and one fair race. This course says how such models
work, what else moves a series, and what happens when somebody or something changes it. A
reader may start here, so autocorrelation, ARIMA and the race get a sentence of explanation
and a link, never a second full treatment.

By the end you can draw and take apart a series, tell a trend from a walk, choose and check a
model, score a forecast with its range, use a predictor with a delay, estimate the effect of
a law or of a disaster, follow a hidden level, and forecast many series that must add up.

- **Conflict.** The hospital and the doctor want one firm number. The sheet holds reported
  cases and no beds, it has two blank months, and each way of reading it claims more than has
  been tested.
- **Turn**, `scoring`. You have pencilled a range for December 2025 on the form. The doctor
  calls it a shrug and wants it narrower. So the ranges are checked. One month ahead the
  seven-in-ten ranges held about as often as promised, and a year ahead they held less often.
  The range that sounded useless was, if anything, too small.
- **After the turn** nobody asks for a narrower range for its own sake. The doctor asks how
  often a range like this has held before asking for the number, and you give no forecast
  without its record.
- **End**, `practice`. On 31 December 2024 one page goes to the hospital, with the cases
  expected in 2025, a range, a record, what it leans on and the date it runs out. It does not
  say how many beds, which only the hospital can work out. The officer puts the sheet back,
  in date order, and writes on it the date of the next page.

**Cast.**

| Who | Does and wants | Trait | How they change |
|---|---|---|---|
| you | want to say what the numbers carry and no more | plain; "we cannot tell" when that is so | from handing over ranges to handing over ranges with their record |
| the doctor | wants one clear number for the hospital | quick theories, dry jokes | from asking for something narrower to asking what it was tested on |
| the district health officer | wants something to act on | short and practical, from the desk | turns pale over a sorted sheet; ends by dating the next page |
| the statistician | believes nothing that was not tried on unseen data | sets traps, asks "was it coming anyway?" | changes little; admits that a test can be too weak to decide |
| the ward nurse (`smoothing`, returns in `state-space`) | wants a simple rule for next week's beds | "mostly last week, a little of the week before" | the rule is nearly borne out |
| the nurse at health centre 5 (`counts`, `exposure`) | wants enough rehydration salts and staff where the patients are | counts in packets and people | does not change |

The hospital is never a person. It is a form, then a page.

**Threads.**

| Thread | Planted | Paid |
|---|---|---|
| The form asks for beds, and the sheet holds cases | `order` | `scoring`: the range beside December 2025; `practice`: the page gives cases and names the two numbers the hospital must supply |
| Two blank months, February 2016 and September 2020 | `order` | `arima` (given to the model as blanks), `state-space` (filled, with ranges, in another colour), `practice` |
| The doctor's sorted sheet | `order` | `practice`: a typical month survives a shuffle and the forecast does not |
| The pencilled range | `arima` | `scoring`: checked, the turn; `practice` |
| The ward nurse's rule of thumb | `smoothing` | `state-space`: the Kalman filter works out the same weight |
| Deaths brought forward | `exposure` (harvesting) | `excess`: why the later years are hard to judge |

**Fixed wording and shared facts.**

- "The sheet" (or "the officer's sheet") is dengue cases reported in Indonesia each month
  from 2015 to 2024, all provinces added together. Say "reported cases", never patients or
  beds. "The form" is the hospital's form. "The page" is what `practice` sends.
- The blank months are blank and are not zeros.
- The story has one date, 31 December 2024, given in `practice` only. No earlier chapter says
  "today" or gives a date of its own. A forecast from a past day is told as standing on that
  day.
- "Ranges" are "seven chances in ten" or "seven-in-ten range". The score is the weighted
  interval score, "a miss in cases with a charge for width", lower is better.
- Weekly deaths are US deaths by week, final to 2019 and provisional after, files as of 27
  September 2023. Chicago is daily deaths from 1987 to 2000. The seat belt law covers front
  seats in Great Britain from 31 January 1983.
- Made-up data are "the invented district" with "health centre 5" (`counts`), "simulated
  districts" (`many`), and elsewhere "simulated" and the thing.
- One value everywhere: autocorrelation one month apart 0.77 on the counts (0.87 only for the
  logarithms with blanks filled, in `arima`); January 2025 about 27,700, range 22,800 to
  33,500; December 2025 "about 5,000 to 18,000"; ARIMA score one month ahead 1,052; the
  nurse's weight 38%; excess 2020 about 481,000, certificates 358,000; typical year 122,000;
  2024 brought 257,000; 2016 about 199,000.

**The chapters.**

| Weight | Directory | Title | Shape | What happens | Ends on |
|---|---|---|---|---|---|
| 10 | `order` | Shuffle the Months | A job that goes wrong at the first step | The doctor sorts the sheet. Shuffles, lag plot, season, trend, calendar, blanks | The order can tell when dengue comes, so the form is answered from the sheet as it stands |
| 20 | `decomposition` | Three Things in One Line | A claim comes out smaller | "Going up, or only winter?" Moving average, STL, SSA | What is left over is not yet noise; it wanders |
| 30 | `stationarity` | The Drunkard's Walk | A trap set and sprung | Two climbing lines made by coins. Differencing, tests, the leash | Look at the steps and ask whether a push fades; a short series rarely says |
| 40 | `arima` | Two Kinds of Memory | A question from the desk, then a commitment | "For how long?" Echo and ripple, forecasts that come home or not | One model chosen, and said to be a choice; a December 2025 range pencilled on the form |
| 50 | `smoothing` | Forgetting Slowly | A rule of thumb put on trial | The ward nurse's rule. Holt, Holt-Winters, the hidden year | A ward should let its own past choose its weight |
| 60 | `scoring` | Seventy Per Cent Sure | A range attacked from one side fails on the other (the turn) | The doctor reads the pencilled range. Coverage, pinball and interval score, the race | The doctor writes how often it held beside December 2025 and leaves it as wide as it was |
| 70 | `regression` | Rain Before Fever | A promising witness cross-examined | "It rained for weeks." Anomalies, regression with ARIMA errors, unseen months | Watch warmth and El Niño months out, give a range, and order no beds on rain alone |
| 80 | `counts` | Small Numbers Every Week | A wrong answer repaired | The nurse ordering salts, and a forecast below zero | A message to the nurse with a range, and "tell the district" if far more come |
| 90 | `exposure` | The Heat and the Day After | Something odd to explain | 15 July 1995, told plainly. Lags, cross-basis, harvesting, case-crossover | Chicago's curve and numbers belong to Chicago |
| 100 | `intervention` | The Seat Belt Law | A verdict on a claim of success | "Was it coming anyway?" The forecast as stand-in, false dates, rear seat | It worked for drivers, with a worry about the passengers in the back |
| 110 | `excess` | Deaths Nobody Expected | Two numbers reconciled, soberly | Certificates against excess deaths, five baselines | The officer's line keeps the words about the trend, so the number travels with its baseline |
| 120 | `state-space` | The Level Nobody Sees | A hole that has to be filled | "Put something in." Kalman by hand, smoother, filling | The filled months go into a total, part of which is our estimate and nobody's report |
| 130 | `many` | Thirty-Three Provinces | A clash to settle before sending | Provinces that do not add up to the country. Granger, borrowing, reconciliation | One set that adds up, not much sharper, and two departments plan for one country |
| 140 | `practice` | The Forecast on One Page | A job by four o'clock | One page for the hospital; which chapter for which trouble | The sheet back in date order, and "Next page, end of March 2025" |

**Anchors to keep.** None inside chapters. Pages in other courses link to chapters, so
directories and titles stay.

**Notes on each chapter.**

What each one teaches, and with which data. The numbers are ours, to notice when yours
differ:

- `order` (`dengue`, summed over provinces; `weekly-deaths`): a series against a pile of
  numbers: what shuffling destroys (show the shuffled one); time plot, seasonal plot, lag plot;
  trend, season, cycle; calendar effects (months of 28 and 31 days, weeks 53, a holiday week);
  counts against rates; regular and irregular spacing; blanks are not zeros. Autocorrelation
  as the correlation of a series with itself moved along.
- `decomposition` (`weekly-deaths` to 2019, `dengue`): the moving average by hand on a few
  weeks; adding against multiplying; STL in a paragraph with a link; a season that changes;
  what "seasonally adjusted" means and hides. Then the heart of the chapter, **singular
  spectrum analysis (SSA)** of Golyandina and others, which assumes neither a period nor a
  model: cut the series into overlapping windows, lay them side by side, find the few shapes
  that build them (singular value decomposition), group shapes into trend, season and rest,
  average back along the diagonals. In base R (`embed`, `svd`), a small window worked by hand;
  the choice of window (about half the length, a multiple of the period); pairs of shapes with
  near equal weight are waves; w-correlation as the check that parts are separable. It is not
  free of choices: window and grouping are ours. SSA beside STL on the same weeks.
- `stationarity` (simulation, **say so**; `co2` in base R): white noise, random walk, drift;
  stationary in plain words (the rules do not change with time); differencing, seasonal
  differencing, the logarithm; the nonsense correlation of Yule, by simulating 1,000 pairs of
  walks and counting the "significant" ones; the Dickey-Fuller idea and the KPSS idea, both by
  hand in base R with simulated critical values (no package has them here), and why a test that
  does not reject proves nothing; cointegration in a sentence.
- `arima` (`dengue`, logarithm): autoregressive against moving average memory as an echo and a
  ripple; ACF and PACF as fingerprints, on simulated series first; the letters p, d, q and the
  seasonal ones; choosing by AICc and by looking; residuals should be noise (Ljung-Box);
  forecasts return to the mean, or do not. The race against naive forecasts is in
  `statistics/time`: link. State the two blank months and what `arima()` does with them.
- `smoothing` (`weekly-deaths` to 2019): simple exponential smoothing by hand for five weeks;
  how fast it forgets; Holt's trend, damped trend, Holt-Winters season; error, trend, season
  as a family; the same forecast as ARIMA(0,1,1); starting values; when to prefer which. Test
  on weeks that were hidden.
- `scoring` (`dengue`): a forecast as a distribution; coverage and width; the pinball loss by
  hand; the interval and the weighted interval score; CRPS in a picture; the logarithmic
  score; a proper score cannot be cheated (show the cheat); calibration histogram; averaging
  several models. Rolling origins are in `statistics/time`: link and reuse the idea.
- `regression` (`dengue` with `climate`): the trap first: month by month, rain and dengue go
  together because both have a season. After taking out the usual season, more rain does **not**
  go with more dengue (correlation of the national anomalies at lags 0 to 2 near 0, at 4 to 6
  months -0.22 to -0.40), while warmth (0.64 after 3 months) and El Niño
  (0.57 after 4) do. Few independent years, so be modest. Regression with ARIMA
  errors, Fourier terms for the season, lags, prewhitening; the future rain is not known, so
  a forecast needs a forecast of the predictor (or only lags long enough). The climate file is
  a reanalysis at one city per province, not a gauge. Association, not cause: link to `causal`.
- `counts` (`reports`, **simulated**, one health centre): why a bell curve fails at seven a
  week; Poisson and negative binomial regression with season and trend; memory in counts
  (last week's cases as a predictor; the idea of an epidemic and an endemic part); forecasts
  that stay whole and above zero by simulation; blank weeks. Alarms are in `surveillance`.
- `exposure` (`chicago`, daily deaths 1987 to 2000, mean 115; 411 on 15 July 1995): the day,
  slow time taken out by a smooth curve, temperature as a U; **distributed lags**: the effect
  spread over days; the cross-basis in a picture, built with `splines` and `glm`; harvesting
  (deaths brought forward) in cumulative effects; the time-stratified **case-crossover** as
  the same question asked with matched days; overdispersion. Who died is not in the file. Be
  plain and kind about 1995.
- `intervention` (`Seatbelts` in base R: drivers killed or seriously hurt in Great Britain,
  1969 to 1984; law of 31 January 1983): the forecast from before the law as the
  **counterfactual** (explain in a sentence, link to `causal-inference/question`); step, pulse, ramp; an
  ARIMA model with the law in it; rear passengers as a control series; petrol price and
  kilometres; what must be true: nothing else changed that month. Segmented regression with a
  comparison city is in `community-epidemiology/evaluation`: link, do not repeat.
- `excess` (`weekly-deaths`): expected deaths from the years before; five baselines side by
  side; for 2020 a trend and season from 2015 to 2019 gives about 481,000 more than expected
  (95% interval 393,000 to 569,000), without a trend about 601,000, against 358,000 with COVID-19 as underlying cause; the error
  of the baseline, not only of the week; the years after, when many had already died; week 53;
  provisional counts at the end of the file are incomplete (drop the last weeks, say so).
  Death certificates and excess deaths answer different questions. Plain and kind.
- `state-space` (`dengue`): signal and noise; the local level model; the **Kalman filter** by
  hand for four months, as a weighted compromise; filter against smoother; `StructTS`; a blank
  month is no problem: the interval widens, then closes; SSA fills the same blanks another
  way (iterate until it settles), link to `decomposition`; the bridge to exponential smoothing;
  a changing effect in a sentence.
- `many` (`dengue`): maps of when each province peaks; cross-correlation, after prewhitening;
  **Granger causality** and why the name promises too much; a small vector autoregression by
  `lm`; borrowing between provinces; forecasts for provinces, islands and country that add up
  (bottom-up, top-down, reconciliation with a small matrix by hand). Small places, many zeros.
- `practice` (`dengue`, the earlier results): the whole way for one question on one page:
  purpose, horizon, data as they stood, baseline, model, score, range, words; EPIFORGE; when
  not to forecast; how forecasts change what they forecast; how to update; which chapter for
  which trouble.

**Do not repeat, link to it**: the fair race, MASE and the ARIMA box in `statistics/time`;
alarms, reporting delay and nowcasting in `community-epidemiology/surveillance`; before and after with a
comparison city in `community-epidemiology/evaluation`; dengue by person, place and time in
`community-epidemiology/description`; Poisson and negative binomial models in `statistics/counts`; splines
and additive models in `statistics/curves`; clustered errors in `statistics/dependence`.

### Survival Analysis

**The book.** You are new at a heart clinic and look after its numbers. The doctor is keen on
a new drug and wants the clinic to be able to say that its patients live longer. The doctor's
plan is to prescribe it, write down who gets it and compare them in two years with those who
do not. The statistician asks from when, and who is no longer in the room. The clinic has 303
patients examined once and followed by nobody, so the two of you learn on other people's
studies what the doctor's comparison would be worth. By the end of chapter one the doctor has
crossed out a boast of two years and kept the plan, with one line of it still blank. The drug
has no name and no numbers, the clinic has not started it, and no chapter says whether it
works.

[Most Are Still Alive](/lectures/statistics/survival/) in the statistics course is the short
version. Kaplan-Meier is worked by hand in chapters of other courses, so it is not worked by
hand here again. A sentence, a picture and a link are enough.

By the end you can start the clock in the right place, read a curve to its last honest step,
test and model a difference, check the model, treat what changes on the way, handle several
and repeated events, judge a prognosis, and plan and report a study.

- **Conflict.** The doctor wants to say "longer", soon and from records. The word keeps
  turning out to depend on where the clock starts, on who is still watched, or on who chose
  the treatment.
- **Turn**, `time-dependent`. The doctor brings the records plan as finished, since the same
  comparison has worked at Stanford, where patients who got a new heart had a hazard ratio of
  0.27. To get a heart they had to live until one came. With each day labelled as it was
  lived, the ratio is 1.14, and in simulated programmes where a heart does nothing the
  doctor's design usually gives 0.27 or lower. The plan is withdrawn.
- **After the turn** the doctor stops asking who did better and asks from which day each
  person carried their label. The statistician begins to offer what can be done, and lots come
  into the talk.
- **End**, `planning`. A trial drawn by lot needs 380 deaths, about 1,000 patients and about
  six years. The doctor writes the plan on one page. The statistician reads to where the clock
  starts at the draw and has nothing to ask. The sheet with the blank goes in the bin.

**Cast.** The invented patient is "the patient" throughout.

| Who | Does and wants | Trait | How they change |
|---|---|---|---|
| you | want to say what the numbers carry and no more | "we cannot tell" where that is the answer | from asking what a curve shows to writing what a study must do |
| the doctor | wants to say that the clinic's patients, and then the new drug, give longer lives | quick theories and plain wishes | drops the comparison from records and pays for the answer with years and patients |
| the statistician | wants to know from when, until what, and who has left the room | short dry questions | from objecting to proposing |
| the patient (`prediction` only, invented) | wants to know how long | "And I?" | hears a share of 100 people |

**Threads.**

| Thread | Planted | Paid |
|---|---|---|
| The sentence for the drug, with the origin blank for those who never get it | `time-zero` | `time-dependent`: the blank is immortal time; `planning`: filled in with the draw |
| Those who chose are unlike those who did not | `logrank`: chance decided in the colon trial | `non-proportional`, `aft`, `time-dependent`, `planning` |
| Patients who left the liver trial with a new liver | `cox`: we stop watching them | `multi-state` |
| The clotting time behind 1.33 | `cox`, with no remark | `checks`: one wrong entry, 17.1 seconds for 10.7 |
| "How long have they got?" | `curves`, `aft` | `prediction`: about 49 of 100 people like you |
| The lung trial that looks like nothing | `logrank`: early and late cancel | `hazard`: the score at the start; `non-proportional`: months within a horizon |

**Fixed wording and shared facts.**

- "The room" is those still watched who could have the event just then, also called the risk
  set. `time-zero` introduces both.
- "The new drug" is ours and untried. What the doctor wants is "the doctor's comparison" or
  "the comparison from our records", never "the records trial".
- "Our patients" means the clinic's own. Patients of a borrowed study are never "ours", and a
  borrowed trial is never "our trial".
- The folder is 303 heart patients, each described on the day of one examination, with
  nothing about what came after.
- The studies. US cohort: 9,218 US adults of 40 to 79, examined 2005 to 2010, followed to the
  end of 2019. Colon: 929 patients of a trial after surgery for colon cancer, 1980s. Lung:
  137 men in a US Veterans' Administration trial. Liver: 312 patients in a Mayo Clinic trial,
  1974 to 1984. German: 686 patients of a breast cancer trial, 1984 to 1989. Rotterdam: 2,982
  patients operated on from 1978 to 1993. Stanford: 103 people accepted for a new heart, 1967
  to 1974. Protein: 1,384 people in Minnesota, 1960 to 1994. Infections: 128 patients in a
  trial of 1989.
- Made-up data are "the two hospitals" (simulated), "the invented patient" (`prediction`) and
  "the rehearsals" or "simulated trials" (`planning`).
- No chapter says that old figures apply to patients today. Each says it once, in words of
  that place.

**The chapters.**

| Weight | Directory | Title | Shape | What happens | Ends on |
|---|---|---|---|---|---|
| 10 | `time-zero` | When Does the Clock Start? | A boast is tested and vanishes | "Our patients live two years longer." The two hospitals, lead time, two clocks, the room, censoring | The doctor's sentence for the drug, with a blank left "for later" |
| 20 | `curves` | The Last Step of the Curve | Something odd to explain | A cliff at the end of a borrowed curve. Bands, median, follow-up, where to stop | Nothing lies beyond the last step, and one death among few cannot make a dangerous year |
| 30 | `logrank` | Two Curves, One Question | A claim tested twice | Shuffled labels. Colon and lung, weights, strata | Colon differs and chance allocation says why. The lung treatments cannot be called the same |
| 40 | `hazard` | The Shape of Danger | A sentence said to patients is checked | "The worst is behind you." Shapes of hazard, frail and sturdy, the lung score | The doctor changes the sentence to speak of a group |
| 50 | `cox` | The Baseline Nobody Needs | A puzzle solved by hand | Thirteen slips in a hat. Partial likelihood, five measurements, curves | These patients were seen long ago, and none of the numbers forecasts anybody who has the disease now |
| 60 | `checks` | What the Residuals Say | A fault found, traced and repaired | One patient moves the answer. Residuals, drift, influence | A calm plot says only that nothing was found where we looked |
| 70 | `non-proportional` | When the Ratio Changes | A result told to somebody who asks what it leaves out | "In which year?" Fading ratios, restricted mean survival time | Shares and months at chosen times, and no claim that the drug set the groups apart |
| 80 | `aft` | Time That Stretches | A wish met as far as it can be | "How much longer?" Time ratios and shapes | The doctor writes "These are groups" under the two sentences |
| 90 | `time-dependent` | He Had to Live to Get the Heart | A finished plan is broken (the turn) | Stanford as proof. Immortal time, start and stop rows, landmarks | The doctor rules through the plan and writes that a label must be known on the day it is used |
| 100 | `truncation` | The People We Never Met | A faulty file is repaired | "Nobody died before 40." Late entry, interval censoring | Count people from when they could be seen, and keep both visits |
| 110 | `multi-state` | From Well to Ill to Dead | A blood report on the desk | "Will it turn into cancer?" Boxes and arrows | A share in each box, for people like these |
| 120 | `recurrent` | It Came Back | A report to be filled in | One box for "number of patients", and four infections | "4 infections, 1 patient", with the question named |
| 130 | `prediction` | What Do We Tell This Patient? | A conversation prepared and then held | "And I?" A score tried in another country, calibration | A sentence about 100 people like you, and no date |
| 140 | `planning` | Counting Events, Not Patients | A plan for a study | "Five hundred patients are enough, surely." 380 deaths, stopping, reporting | The page, and the old sheet in the bin |

**Anchors to keep.** None. Other courses link to whole pages, and directories stay.

**Notes on each chapter.**

What each one teaches, and with which data. All but `cohort` come from the R package
`survival`. The numbers are ours, to notice when yours differ:

- `time-zero` (`cohort`; a small simulation, **say so**): origin, event, scale; diagnosis,
  randomisation, birth, first visit; what earlier detection does to "survival" (link to
  `screening`); right, left and interval censoring; the assumption that those who leave are
  like those who stay, and a simulation in which the sick leave; writing the definition of an
  outcome in one sentence (event, origin, scale, competing events, end of watching).
- `curves` (`colon`, death, 929 patients, trial of the 1980s): the curve read, not computed:
  bands (plain, log, log-log, and why the plain one passes 1), at one time against along the
  whole curve; the median and its interval; "median follow-up" with the roles of event and
  censoring turned round (observation and 5-FU arms: 6.4 years); numbers at risk; when to stop
  drawing; a drop at the end made by one patient; how to draw it for a paper.
- `logrank` (`colon`, `veteran`): observed against expected at each death, by hand for a few
  days; the test for levamisole and fluorouracil against observation (chi-squared about 10;
  hazard ratio of death 0.69, 0.55 to 0.87); weighted versions that look early or late;
  crossing curves, where a flat test hides a difference: `veteran` by treatment, hazard ratio
  1.02 (0.71 to 1.45); stratified; three groups; a test is not a size.
- `hazard` (`cohort`, `survexp.us`, `veteran`): from a curve to its steepness; cumulative
  hazard and Nelson-Aalen; smoothing a hazard; shapes: falling, flat, rising, bathtub (the US
  life table); deaths over person-time in pieces, and the same fit from a Poisson regression;
  exponential and Weibull as shapes. Link to `community-epidemiology/cohort` for person-years.
- `cox` (`pbc`, 312 randomised patients with a liver disease, Mayo Clinic, 1974 to 1984):
  at each death, who was it likely to be, among those at risk: the **partial likelihood** by
  hand for a few patients; why the baseline drops out; ties; reading several hazard ratios
  (bilirubin on a log scale); strata; from ratios back to a curve for a person, and the
  adjusted curve for everybody (average the curves, not the patients). Treatment made no
  visible difference (drug against dummy pill 1.06, 0.75 to 1.50): say so. A first Cox model is elsewhere: link.
- `checks` (`pbc`): expected against observed for each patient: martingale residuals and the
  shape of bilirubin; Schoenfeld residuals; influence of one patient (dfbeta); what to do for
  each finding; how many events a model can carry; overall fit in a sentence.
- `non-proportional` (`veteran`, `gbsg`): the Karnofsky score, whose ratio fades (test p <
  0.001; hazard ratio early and late); what one ratio then averages, and that it depends on
  the length of follow-up; interaction with time, split time; difference at a milestone;
  **restricted mean survival time** (months alive within a horizon) as an answer in time;
  the built-in selection of hazard ratios over time (Hernan). Choose before looking.
  In `gbsg` only 473 of the 720 patients recruited (686 are in the file) had their hormone
  treatment drawn by chance, and the file does not say who: its comparison is not causal.
- `aft` (`rotterdam`, 2,982 breast cancer patients): stretching time: log time as an outcome
  with censoring; the time ratio; Weibull is both; log-normal and log-logistic; choosing by
  AIC and by the picture; a flexible cumulative hazard with a spline (Royston and Parmar) by
  `optim` or `survreg`, folded; cure models in a sentence. Extrapolation and the five curves
  are in `health-economics/survival`: link, do not repeat.
- `time-dependent` (`jasa`, `heart`: Stanford heart transplants, 1967 to 1974, 103 patients,
  69 transplanted): "ever transplanted" gives a hazard ratio of 0.27; counting the waiting
  time as waiting gives about 1.1 (0.6 to 2.0). **Immortal time** drawn as lines; rows of
  start and stop; landmark analysis; things measured on the way (inside or outside the
  patient), and joint models in a sentence. What this may not say about transplants today.
- `truncation` (`cohort`, `pbcseq`): late entry: those who died before are not in the file;
  age as the scale, entry at examination; what ignoring it does; **interval censoring**: a
  change found at a visit happened before it; `survfit` and `survreg` with intervals against
  taking the visit as the date; the midpoint shortcut and when it is harmless.
- `multi-state` (`mgus2`, 1,384 people with a harmless-looking blood protein, 115 turned
  malignant, 963 died): boxes and arrows; probability of being in each state (Aalen-Johansen),
  6% malignant after ten years, 10% after twenty, while 53% and 72% had died without it; a
  hazard for each arrow; Cox for each arrow with `survival`; years spent in a state; the clock
  that restarts. Competing risks as the smallest case: link to `statistics/survival`.
- `recurrent` (`cgd`, gamma interferon against placebo, 128 patients, 76 infections: 56 and
  20; `bladder1`): first event only throws away most of the story; all events with robust
  errors (rate ratio about 0.33, 0.18 to 0.62); total time against gap time; the mean number
  of events by a day; frailty as a patient's own tendency; death stops the counting.
- `prediction` (`rotterdam` to `gbsg`): a score from one country tried in another; **C-index**
  by hand on a few pairs (0.69 at home, 0.68 in Germany); calibration at a fixed year; the Brier score
  with censoring; recalibration; decision curve in a sentence; how to say five-year risk to a
  person ("of 100 people like you"); link to `statistics/selection` and AI `evaluation`.
- `planning` (simulation, **say so**; design numbers in the spirit of `colon`): events, not
  patients, carry the information; Schoenfeld's formula by hand; accrual and follow-up to reach
  the events; power by simulation when the effect comes late; interim looks (link to
  `multiplicity`); a reporting checklist.

**Do not repeat, link to it**: Kaplan-Meier by hand, the first Cox model and competing risks
in `statistics/survival`; person-years and rates in `community-epidemiology/cohort`; extrapolation, life
tables and partitioned survival in `health-economics/survival`; optimism and external validation in
`statistics/selection`; censored likelihood in `statistics/likelihood`; interim looks in
`statistics/multiplicity`. **Two chapters and one course share the name `survival`**: always
link with the course.

### Causal Inference

**The book.** You look after the numbers at a heart clinic. The director has read in the
clinic's file that heart attacks and strokes follow visits with a blood pressure medicine
about as often as visits without it, and next year's budget line for it is on the desk. The
doctor has watched it work. The clinic writes its question down in six lines. A program made
the patients and knows the answer, but the director wants it from the file, and holds the
line open until somebody can give it.

[If They Had Not Quit](/lectures/statistics/causal/) in the statistics
course is the short version (two futures, propensity score, weighting, standardising,
E-value), and [The Smokers Looked Fine](/lectures/community-epidemiology/confounding/)
has the first diagrams. **This course asks where a believable comparison can come from when
nobody tossed a coin.** The words *potential outcome*, *counterfactual*, *exchangeability*,
*positivity* and *consistency* are explained again in a sentence each at first use.

By the end you can put a causal question into words that data can answer, read a diagram, see
who is missing, match and weight, use a lottery that nature or a law provides, copy a trial
from records, handle treatment that reacts, and say what would overturn the answer.

- **Conflict.** Nobody drew lots. Each chapter finds another way to a fair comparison, and
  each asks you to take something on trust. The director wants one number to act on, and you
  keep having to say what it rests on.
- **Turn**, `time-varying`. The six lines are answered at last. The medicine spares 5.5 in 100
  over three years by weighting (95% interval 1.9 to 9.0), where the truth is 8.4. The
  director's sum was right and answered another question. The doctor was right that the
  medicine works. The director asks to see the program, and its rules and the meaning of
  the dashed lines, held back until then, are shown. The director signs the medicine's line.
- **After the turn** nobody asks only for the number. The doctor, shown a gain in women, asks
  whether anybody named women before looking. The director asks how an answer could be wrong
  before signing.
- **End**, `sensitivity`. The director signs a weight visit for the stop-smoking course on one
  page that says what would change our mind, then asks for the same page for the medicine. The
  doctor writes beside a prescription why it was given, because what the doctor sees and
  nobody records is the doubt the file can never test.

Chapters 4 to 6 test methods on known answers, 7 to 10 take the director's decisions to a
draw, a birthday or a law, and 11 and 12 return to the six lines.

**Cast.** All five appear in `question`, each introduced in a sentence.

| Who | Does and wants | Trait | How they change |
|---|---|---|---|
| you | want to say what a comparison can carry and no more | say "we cannot tell" when that is the answer; write things down | stop treating a carefully adjusted figure as a safe one |
| the doctor | wants the medicine and the patient in the chair to be judged fairly | has a theory ready from the consulting room | tests the theory before saying it; starts recording why a prescription was given |
| the director | wants to act, and to know what an action would do | short, about money and signatures | from "why do we pay for it" to "tell me how this could be wrong" |
| the statistician | wants to know what an answer rests on | asks a question where others give an opinion | from asking about the method to putting a size on each doubt |
| the health officer | answers for the people who never come to the clinic | brings other places' trials, laws and surveys | from "I adjusted for everything, to be safe" to asking what each column is |

**Threads.**

| Thread | Planted | Paid |
|---|---|---|
| The director's sum, 9.6 against 10.3 in 1,000 visits | `question` | `time-varying`: explained by who was given the medicine |
| The six lines (who, action, against, outcome, by when, measure) | `question` | `target-trial` (a protocol), `time-varying` (answered), `sensitivity` (out again) |
| What people notice and nobody writes down | `diagrams` | `target-trial`, `time-varying`, `sensitivity`: the doctor writing |
| Who stops coming | `selection` | `target-trial`, `time-varying`, `sensitivity` |
| A kind of patient with nobody on one road | `overlap` | `time-varying`: a strict doctor, and weights that scatter |
| The smokers' extra kilos | `question` | `robust` (by machine), `sensitivity` (the director's line and signature) |

**Fixed wording and shared facts.**

- The clinic's file is 2,500 patients with high blood pressure, seen every three months for up
  to three years, all untreated at first. The medicine, once started, is never stopped and has
  no name.
- `question` says once, in the story, that a program made these patients. Captions say
  "Simulated patients". `target-trial` and `time-varying` each say that this shows a method and
  is no reason to start or stop a medicine.
- "The director's sum" is 9.6 and 10.3 per 1,000 visits.
- The two worlds are everybody taking the medicine from the first visit and nobody ever taking
  it, with 89 and 173 in 1,000 within three years (8.9, 17.3 and a difference of 8.4 in 100).
  "Start by the second visit" gives 95.
- "The six lines" are the question sheet.
- The smokers are US smokers aged 25 to 74 examined 1971 to 1975 and again in 1982; 1,566 were
  weighed both times, 403 had stopped, and gained 3.4 kg more.
- The health records are US adults examined 2005 to 2010, deaths followed to the end of 2019.
- That stopping smoking is worth far more than any kilos is said once each in `question`,
  `robust` and `sensitivity`.
- "The practice world" (`diagrams`) and "the invented town" (`selection`).

**The chapters.**

| Weight | Directory | Title | Shape | What happens | Ends on |
|---|---|---|---|---|---|
| 10 | `question` | What If We Did? | A budget line to defend | The director reads the sum from the file. Two worlds, ISIS-2, a real action, the six lines | The director keeps the sheet, asks for the figure from the file and leaves the budget line blank |
| 20 | `diagrams` | Reading the Arrows | A method proved faulty where the answer is known | Holding every column says a walking group does nothing. Paths, the back door, the M trap | The health officer keeps the drawing to argue over |
| 30 | `selection` | The Missing Rows | Something odd to explain | Heavier heart patients die less. Who is in the table | The advice to patients stays, and the follow-up records who stops coming and why |
| 40 | `matching` | Twins on Paper | A test with a hidden answer | Job training, where a lot once gave the answer. Matching, balance, many recipes | Write the recipe down before anybody looks at an outcome, and report who found nobody |
| 50 | `overlap` | Nobody to Compare With | A number that needs explaining | One record counts for 44. Positivity, trimming, overlap weights | For some kinds of patient there are a few who count for many, and for some nobody |
| 60 | `robust` | A Machine for the Boring Part | A challenger sits an exam | Forests tried first where the truth is known, cross-fitting, then the smokers | A machine may choose the shapes; the columns are still ours to argue for |
| 70 | `instruments` | Offered Is Not Taken | Three answers to one question | The Aceh trial. Compliers, the Wald estimate, genes | A programme is judged by what offering does, and a patient asks what taking does |
| 80 | `threshold` | The Sixty-Fifth Birthday | A question about money | What coverage changes at 65. Lines at the cut-off, windows, placebo ages | No change in money or visits can be seen or ruled out, so there is no saving to count on |
| 90 | `differences` | The State That Asked Again | A letter waiting for a signature | A change at the licence office. Subtract twice, placebo states | The director does not sign on this evidence |
| 100 | `synthetic` | The California That Never Was | A thing to be built | A tax on tobacco. A California mixed from other states | Sales probably fell because of the law, and no promise that a tax here would do the same |
| 110 | `target-trial` | The Trial We Could Not Run | A quick count taken apart | The director's quick sum, the six lines as a protocol, late clocks, clones and weights | The right way to count, and a file too small to say whether starting by the second visit helps |
| 120 | `time-varying` | The Doctor Reacts | A riddle solved, with the program shown last (the turn) | Pressure before and after the first prescription. Weights, the g-formula, the director's sum | The director writes what the file found under the six lines and signs the medicine's line |
| 130 | `heterogeneity` | Better for Whom? | A claim comes out smaller | A patient waiting. The Ghana trial, subgroups, forests | No difference between kinds of patient can be trusted, and nurses are not given to women and kept from men |
| 140 | `sensitivity` | What Would Change Our Mind? | A page reviewed before signing | Negative controls, hidden causes, misreports, other studies, which design for which question | The signed page, and the doctor writing why beside a prescription |

**Anchors to keep.** None inside chapters. Other courses link to whole chapters, so titles,
directories and what each chapter covers stay.

**Notes on each chapter.**

What each one teaches, and with which data. The numbers are ours, to notice when yours
differ:

- `question` (`clinic`, **simulated**; `isis2`; `nhefs`): describing, predicting and
  explaining are three jobs; **the counterfactual** as the idea under all the rest: compare a
  world with a world, not a group with a group; which people (all, those treated, those who
  could go either way), which contrast (difference or ratio), by when; an action defined well
  enough to be carried out ("losing weight" is not one); interference. The crude look at
  `clinic` finds no benefit (events after 9.6 and 10.3 in 1,000 visits with and without the
  medicine), though the program's own answer to the six lines, told at the end, is 84 fewer in
  1,000: how to get that from the file is for `time-varying`, **do not solve it here**.
- `diagrams` (simulation, **say so**; `cohort`): paths, chains, forks and colliders; which
  paths are open; the **back door**; d-separation by hand on a small diagram; adjusting for a
  consequence, an M-shaped trap; good, bad and useless controls; why the other rows of a
  regression table are not effects (the table 2 fallacy); a diagram comes from knowledge, and
  its missing arrows are the claims. First diagrams are in `confounding`: link.
- `selection` (`cohort`; simulation, **say so**): being in the table as a collider; among the
  752 with heart disease at the start the overweight and the obese died somewhat less (hazard
  ratios 0.78, 0.57 to 1.06, and 0.83, 0.62 to 1.11, against normal weight, for equal age and
  sex): a faint and uncertain paradox, told as such; illness that lowers weight,
  smoking, survivors; what can and cannot be concluded (never health advice); loss to
  follow-up and weights for it; a simulated example with a known truth. Berkson is in
  `population`: link.
- `matching` (`jobs`: a **real** trial of job training, USA, 1970s, and a survey): the trial
  says 1,794 dollars more pay in 1978; the same trained people against the survey say 8,498
  **less**; exact matching, the propensity score as a distance, calipers, with and without
  replacement, balance (standardised differences) and not p-values; the effect in those
  treated; how close matching comes to the trial, and how much that depends on choices; the
  error after matching. Not a clinic file: say why the statistician brings it (the answer is
  known). No jokes about poor people; `black` and `hispanic` only as the source's columns.
- `overlap` (`nhefs`, `cohort`): some kinds of people always or never get the treatment;
  weights that explode; trimming and what it does to the question; **overlap weights** by
  hand; entropy balancing (weights chosen to balance) with `optim`; which people the answer
  is then about. Basic weighting is in `statistics/causal`: link.
- `robust` (`nhefs`): two models, two chances (link); why a flexible learner breaks the usual
  error; **cross-fitting** with folds in a picture; double machine learning and the targeted
  step (TMLE) by hand with `glmnet` and `randomForest`; beside the 3.4 kg of the simple road;
  the machine does not choose what to adjust for.
- `instruments` (`vitamin-a`: a **real** trial in Aceh, Indonesia, published counts; then a
  simulation, **say so**): offered against received: 3.8 and 6.4 deaths per 1,000; 2.6 fewer
  for the offer, 3.2 fewer for those who take it (divide by the 80% who did); why "as treated"
  (6.5) and "per protocol" (5.1) mislead: those who were missed died most; compliers, never
  takers; two-stage least squares; weak instruments; **Mendelian randomisation** with
  simulated genes and its traps (pleiotropy). Villages were drawn, not children, and the counts
  do not show villages: the errors are too small, say so. Children died: plain and kind.
- `threshold` (`meps`): most US residents get Medicare at 65; the uninsured share jumps down by
  about 4 points (weighted: 4.4 with 5 ages a side, 3.6 with 10), out-of-pocket spending and
  visits do not visibly jump (wide intervals); **regression discontinuity**: what is compared,
  lines on each side, bandwidth, placebo ages, heaping, age in whole years as a limit, fuzzy
  jumps (link to `instruments`); retirement also happens near 65. Survey weights: say what was
  done.
- `differences` (`donors`: 27 US states, six quarters; California began to demand an answer
  in July 2011): before and after, here and there: about 2.2 points **fewer** donors than
  expected, though 4 of 26 unchanged states moved as far (p = 0.19), so luck is not ruled out; the table of four numbers; **parallel trends** as an assumption, looked at before
  the change; event study; one treated state, so errors from the other states (placebo);
  staggered starts and why the usual regression then compares wrongly, on a small simulation;
  link to `community-epidemiology/evaluation`.
- `synthetic` (`tobacco`: packs per head, 51 areas, 1970 to 2019; California's Proposition 99
  taxed cigarettes from January 1989): weights on other states so that their mixture was
  California before 1989 (`quadprog`); leave out states with large programmes or tax rises of
  their own (say which, after Abadie and others); the gap after; placebo states and years; the
  ratio of misses; no extrapolation. The time series version (a model of the series with
  others as predictors, CausalImpact) in a "Going deeper" box, link to
  `time-series/state-space`.
- `target-trial` (`clinic`, **simulated**): the trial written as a protocol, row by row; three
  mistakes in one table: starting the clock late, counting those already treated, sorting by
  the future (**immortal time**, link to `survival-analysis/time-dependent`); start within two visits
  against never: **clone, censor, weight**; the truth from `clinic.R` within
  three years: 17.3% for "never", 9.5% for "start by the second visit" (8.9% for "from the
  first visit"); TARGET reporting.
- `time-varying` (`clinic`, **simulated**): pressure brings the medicine, the medicine lowers
  the pressure: adjusting for pressure hides part of the effect, not adjusting leaves the
  confounding; **marginal structural model** with stabilised weights; the **g-formula** by
  simulating visit after visit; both near the truth of 8.9 against 17.3% where the crude
  comparison sees nothing (weights give 8.7 and 14.1, the g-formula 8.7 and 14.8: this file is a quiet draw;
  over fresh clinics both average close to the truth); patients who left. It solves the
  riddle of `question`, and opens `clinic.R` at its end. Until then it holds back the
  program's rules and what the dashed lines mean.
- `heterogeneity` (`ghana`, a **real** trial with 32 centres; simulation, **say so**): the
  scale decides (a constant ratio is not a constant difference); one factor at a time and its
  false finds; risk-based subgroups; learners with two models and with one, trees that ask
  "for whom" (with `randomForest`); honest splitting; how well such claims repeat; tested on a
  simulated trial where the truth is known. Link to `statistics/multiplicity`.
- `sensitivity` (`nhefs`, `cohort`): what if there is a hidden cause (the E-value is in
  `statistics/causal`: link); **negative controls**: an outcome that the treatment cannot
  touch, an exposure that cannot matter; probabilistic bias analysis for a misread treatment;
  different designs with different faults (triangulation); the report on one page; it closes
  the course with a map: which design for which situation.

**Do not repeat, link to it**: potential outcomes, weighting, standardising, double
robustness and the E-value in `statistics/causal`; Mantel-Haenszel, first diagrams and Hill in
`community-epidemiology/confounding`; mediation in `psychological-statistics/path`; before and after with a neighbour
in `community-epidemiology/evaluation`; the forecast as counterfactual in `time-series/intervention` and
`excess`; cluster trials in `community-epidemiology/trial`; randomisation in `statistics/design`.

### Bayesian Statistics

**The book.** You are new at a heart clinic and look after its numbers. The doctor changes
opinion after each patient and wants an exercise programme. The director, who would pay for
it, brings a firm belief from an earlier post. The statistician asks everybody to write their
belief down first. On the table is the folder of 303 records. By the end of chapter one the
reader knows that the clinic will have to act on doubtful numbers, that these colleagues would
act differently on them, and that the statistician has written "How do you know?" beside one
of the doctor's guesses.

[What We Believed Before](/lectures/statistics/bayes/) in the statistics
course is the short version (beta and binomial by hand, a Metropolis walker, 32 centres that
borrow). **This course teaches the craft**: where priors come from, how the engine works, how
to doubt a model, and how to act on a posterior. *Prior*, *likelihood*, *posterior* and
*credible interval* are explained again in a sentence each at first use.

By the end you can update by hand where a hand is enough, choose and defend a prior, run Stan
through `brms` and see when it failed, fit and check models for the usual outcomes and for
groups, compare models, monitor a trial, pool evidence, and turn a belief into a decision.

- **Conflict.** The doctor wants to act on what has just been seen and the director wants
  nothing to change. You have to say how far a number should move each of them.
- **Turn**, `trials`. The clinic rehearses the trial of its programme on the computer. After
  six months there are 7 events with the programme and 17 with usual care, and the doctor
  drafts the page asking the director for money. The sceptic's prior says much less, and by
  the end of the trial the six months prove to have been luck. The page is torn up. It was the
  move of the first morning again, when five patients seemed to show that four in five are
  ill.
- **After the turn** the doctor writes a belief and a rule down before asking for the number,
  asks in `evidence` how sceptical one should have been and in `unknowns` what a number takes
  on trust, and in `maps` will not send anybody after one red square. The director begins to
  argue in numbers.
- **End**, `decisions`. The question becomes what each mistake costs. With invented prices the
  director says no and the doctor yes. A further trial is worth most to the director, who
  doubts, and nothing to the doctor, and the director agrees to pay for the study that could
  move a belief. The doctor writes "How do you know?" in the margin of the page for Monday and
  turns it towards you, and the statistician pulls up a chair.

**Cast.**

| Who | Does and wants | Trait | How they change |
|---|---|---|---|
| you | want to say what the numbers carry and no more | plain, with the doubt attached | from cards counted by hand to an act and its cost on one page |
| the doctor | wants a clear finding, and the programme | quick, in cases; honest when shown wrong | after `trials` asks what was believed before and what a mistake costs |
| the director | pays for nothing that will not repay it | short and sure ("Where I worked before") | from a belief with no room above 40 in 100 to a sceptic who pays to find out |
| the statistician | wants beliefs written and dated before the data | mostly short questions | does not change |

**Threads.**

| Thread | Planted | Paid |
|---|---|---|
| The director's belief that about one patient in five is ill, never above 40 in 100 (folder: 46) | `updating` | `priors` (written down as one that can move), `trials` (the sceptic), `decisions` |
| The doctor moves too far on too few | `updating` (five patients, four in five) | `hierarchies` (four patients at one centre), `trials` (7 against 17), `decisions` |
| "How do you know?" | `updating`, written by the statistician | `decisions`, written by the doctor |
| Sceptic and enthusiast | `priors` | `trials`, `evidence` (a hard sceptic in 1993), `decisions` |
| The exercise programme | `updating` | `trials` (the practice trial), `decisions` |
| The child who infected 30 | `outcomes` | `checking`, `comparison` |

**Fixed wording and shared facts.**

- The folder is 303 records of patients examined at the Cleveland Clinic in the 1980s. One is
  in it twice, which leaves 302 patients. All had an X-ray of the arteries of the heart.
  "Heart disease" means at least one artery narrowed by more than half. 138 of 302 are ill,
  46 in 100. A chapter using the outcome says once that our copy had the diagnosis backwards
  and we use the repaired one. A chapter not using the folder says why.
- "The practice trial" is `trial`, declared once, in `trials`. A lottery on the computer gives
  151 of our 302 patients an exercise programme and 151 usual care, and counts a first heart
  attack or death. Later chapters link to `trials/#seven-against-seventeen`, caption figures
  "Simulated trial" and draw conclusions about method only. Fixed values: 7 and 17, then 32
  and 42; odds ratio 0.38, then 0.70; truth about 0.74; sceptic 84, then 82; bar 97.5; band
  0.9 to 1.11; hoped-for odds ratio 0.6.
- The sceptic and the enthusiast are the director and the doctor in `priors`, `trials` and
  `decisions`. The "hard sceptic" of `evidence` is our own prior and is never called the
  director's.
- The survey is US adults examined in 2017 and 2018 for NHANES, not our patients, weights
  ignored.
- Dengue figures are reported cases by province in Indonesia.
- The measles record is from Hagelloch, a German village, 1861: 188 children, 126 infected
  nobody, one infected 30, sources worked out later.
- Invented memories, answers and prices are named as "Real, simulated, invented" asks.

**The chapters.**

| Weight | Directory | Title | Shape | What happens | Ends on |
|---|---|---|---|---|---|
| 10 | `updating` | One Patient at a Time | A guess comes out wider | The doctor calls out a share after each record; beta and binomial | The doctor strikes out four in five and pins the note up. "Patients like those" |
| 20 | `families` | Curves That Stay in the Family | A shortcut and where it fails | Monthly dengue reports the folder cannot help with | One province's figure is sent back and a narrow interval that does not fit is held |
| 30 | `priors` | Where Beliefs Come From | An interview | The director's middle and limits, flat priors, three priors on a gap | All three put the gap above zero and differ about its size; the director signs under the rule |
| 40 | `computation` | From a Grid to a Skateboard | A tool built and tested | A grid that would run for millions of years, then Hamiltonian moves | Why the oldest are less often ill stays open |
| 50 | `regression` | A Line with a Doubt | A forecast before a measurement | A woman of sixty waits, and the reading is to be written down first | To know her pressure, measure it. The doctor picks up the cuff |
| 60 | `outcomes` | Yes, No, How Many | A fault found and held | "Need not fear heart disease", since none of 4 had it. Counts and tiredness | Under "What the page may say", the doctor copies the answer onto the page, the part about the prior too |
| 70 | `hierarchies` | Borrowing, Done Properly | A claim comes out smaller | Copy the centre with four patients? | "Copy nothing yet. Count the next patients" |
| 80 | `checking` | Can the Model Fake Our Data? | A game, then an inspection | Six bar charts, one real; the model invents epidemics | The program passed its test, so the faults belong to the model |
| 90 | `comparison` | Which Model Deserves the Vote? | A contest with two judges | Three forecasts disagree; leave-one-out, Bayes factors | A yes or no depends on what one thought possible, so we give the size |
| 100 | `trials` | May We Stop Now? | A draft page torn up (the turn) | The practice trial, stopping early, two priors | The rule for the next trial is written before any patient, and nothing says whether exercise works |
| 110 | `evidence` | The Magnesium Affair | A replay of history | The 1993 claim, 22 trials, a sceptic's view | No single average is safe, and nothing says who should get it |
| 120 | `unknowns` | Everything Unknown Is a Parameter | Something odd to explain | A Swiss patient with no cholesterol, a wobbling cuff, the living | A figure that holds only if the blanks hide nothing, which nobody can check |
| 130 | `maps` | Neighbours Know Something | A choice between two lenders | Where should one team go? | Look at the province's own past, and send nobody on one red square |
| 140 | `decisions` | From Belief to Action | A page for Monday | Losses, expected loss, the value of more data | "How do you know?" in the doctor's writing, and the statistician pulls up a chair |

**Anchors to keep.**

- `updating/#who-walks-in-next`
- `computation/#did-the-engine-run`
- `trials/#seven-against-seventeen`
- `trials/#put-the-doubt-on-the-scales`
- `trials/#the-winner-looks-too-good`

Other courses also link to whole chapters, so directories stay.

**Notes on each chapter.**

What each one teaches, and with which data. The numbers are ours, to notice when yours
differ:

- `updating` (`heart`, repaired label; 139 of 303 rows have heart disease, 138 of the 302
  different patients): yesterday's posterior is today's prior; patient by patient, in any
  order; how much one patient moves a strong and a weak belief; the prior as so many earlier
  patients; **predicting the next patient**, and the next ten: the range is wider than that of
  the share; two people with different priors meet; what never moves (a prior of zero).
- `families` (`dengue`, `bp`): counts with a rate: gamma and Poisson, for provinces with few
  and many cases; a mean with known spread: weights by precision; unknown spread; what the data
  need to hand over (sufficient summaries); a table of families, folded; when no family fits.
- `priors` (`heart`, `bp`): asking an expert (quantiles, not parameters; check back in plain
  words); weakly informative, sceptical, enthusiastic; flat is not neutral (on another scale it
  has an opinion: draw it); **prior predictive check**: pressures of 700 mm Hg; units and
  scaling; how far the answer moves; priors written before the data.
- `computation` (simulation, **say so**; `heart`): the grid and why it dies with more unknowns;
  Gibbs, one direction at a time; **Hamiltonian** movement as a push on a skateboard, under
  thirty lines in R; step size and energy; Stan as the same idea, tuned; reading R-hat, effective
  sample size, trace pictures, divergences. The Metropolis walker is in `statistics/bayes`:
  link. A Stan program written out, line by line, in "Going deeper".
- `regression` (`bp`): pressure on age, sex and body mass index: a cloud of lines; the doubt
  about the line against the spread of patients; centring; what a slope's posterior lets you
  say; wild values and a t distribution; comparing with least squares (nearly the same, and
  why); a real difference: a prior that matters with 15 patients.
- `outcomes` (`heart`, `measles`, `nhanes`): logistic, with a column that separates perfectly
  and an estimate that runs away until a prior holds it; Poisson and negative binomial for the
  children infected by a child; ordered answers with thresholds (item on tiredness); reading
  each on the scale of people (of 100). US adults matched on heart disease: no prevalence.
- `hierarchies` (`ghana`, a **real** trial; `therapy`, **simulated**): between all alike and
  all apart; centres with their own level and their own effect of the nurses' arm (a cluster
  trial: the arm varies between centres, so no centre has both: what can then vary?); a prior
  for a spread with few groups; the **funnel** and divergences, cured by writing the same model
  another way; shrinkage shown; predicting a new centre; beside `lme4` (link to `mixed`).
- `checking` (`measles`): the model invents data; a Poisson epidemic never has a child who
  infected 30 and hardly 126 who infected nobody; pictures chosen for the use of the model;
  the posterior p-value and its limits; **simulation-based calibration**: does the engine get
  back what we put in; a passed check is no proof.
- `comparison` (`bp`, `measles`): fit, flexibility and new data; **leave-one-out** by the
  weights trick and its warning light; differences with their errors; averaging and stacking;
  **Bayes factors** for a null, and how a wide prior buys any answer (Lindley); when not to
  choose. Link to `selection` for cross-validation.
- `trials` (`isis2`; `trial`, **simulated**): the chance that the treatment helps, and helps
  enough; a sceptic and an enthusiast must both be convinced; a **region of practical
  equivalence**; stopping early: the posterior keeps its meaning, the false alarms still rise,
  shown by simulation; how often a design errs must be reported; link to `multiplicity`.
- `evidence` (`dat.li2007` of `metadat`: 22 trials of magnesium after a heart attack, 1984 to
  2004): own truths for all 22: average odds ratio of death 0.59 (0.41 to 0.80), one truth
  0.99 (0.94 to 1.05); the 11 trials up to 1992: 0.57 (0.33 to 0.83), next trial 0.20 to 1.26; ISIS-4 alone (58,050 patients): 2,216 against 2,103 deaths; random effects
  with a prior on the spread between trials; what a sceptical prior would have said in 1993;
  small-study effects; borrowing from history with a discount. Pooling itself is in `meta`:
  link. Do not say which patients should get magnesium.
- `unknowns` (`hospitals`, `cohort`): a blank, a noisy reading and a censored time are all
  unknown numbers with a distribution; imputing inside the model (`mi()` in `brms`); error in a
  predictor with known size (**noise added by us, say so**); censored survival times with a
  Weibull model; mixture of two kinds of patients in a sentence; the assumption stays:
  link to `missing`, `error`.
- `maps` (`dengue`, one year, 33 provinces; neighbours on our map of tiles, plus the sea
  crossings that we chose: **say so**): rates of small places jump; unstructured shrinkage;
  **neighbours** (conditional autoregression) in Stan; how much is place and how much is
  chance; the probability of being above a line instead of a rank; reporting differs between
  provinces.
- `decisions` (`heart`, `trial`, **simulated**, earlier results): losses decide, not 95%;
  asymmetric mistakes; expected loss by drawing; a threshold for treating; the value of more
  data (link to `uncertainty`); the workflow on one page; reporting (Kruschke's BARG); when
  not to bother. It closes this course: back to the 303 patients and to the four words "How
  do you know?", without inventing new results.

**Engine.** `brms` with `rstan`, four chains, `cores = 1`, a fixed `seed`, `refresh = 0`,
`silent = 2`, at most 2,000 iterations unless needed; no more than four compiled models in a
chapter (each takes about a minute); report R-hat below 1.01 and no divergences, unless that is
the lesson. Round so that the text survives another seed.

**Do not repeat, link to it**: Bayes' theorem for a test in
`artificial-intelligence/mathematics`; beta-binomial by hand, Metropolis and the 32 centres in
`statistics/bayes`; meta-analysis in `psychological-statistics/meta`; mixed models in `mixed` and
`glmer`; probabilistic sensitivity analysis and the value of information in
`health-economics/uncertainty`; missing values and measurement error in `statistics/missing` and
`error`; interim looks in `statistics/multiplicity`.

### Health Informatics and Interoperability

**The book.** You are new at a heart clinic with a folder on 303 patients. In the story one of
them falls ill in another town, and the doctor on duty there asks what we know. Our doctor
wants the record there now. The records officer, up from the basement, wants it to mean the
same when it arrives. By the end of chapter one only one cholesterol with its unit has safely
gone, and the other town has asked for the rest. The patient stays in their care for the whole
book, so what is at stake is whether they act on something we never meant.

**The other courses ask what a number says. This one asks whether it still says it after a
move.** It is about records, not about analysis: no test, no model beyond a table and a
share, unless the outline asks for it. It names standards, but teaches the problem each one
solves: the problem comes first, on our own data, then the idea, then the name of the
standard with its version and year. No list of abbreviations. An abbreviation is written
out at first use in every chapter.

By the end you can say what a system must know to use a record, tell the four levels of
interoperability apart, read a message and a FHIR resource, ask a server for one, judge a
profile, choose between a classification and a terminology, match laboratory lists and units,
map codes and say what was lost, link people, check data for a purpose, ask a question of
many hospitals, count an indicator from records, describe a data set, protect it, judge an
alert, and plan an exchange that people will use. The papers are in
[interoperability-references.md](interoperability-references.md).

- **Conflict.** Each time the doctor thinks the record is ready, it says something else or
  nothing. Every chest pain is read wrong (`levels`), it passes a check while empty
  (`profiles`), a sensible question misses most patients (`terminology`). The doctor expects
  the next standard to be the last.
- **Turn**, `context`. The codes fit and the doctor has signed the sheet under which records
  go out. A woman's record goes, and the other town reads "heart attack", with a right code.
  "That was my mother," she says. No program complained and no standard was broken.
- **After the turn** the doctor asks whom a record is about, who said so and what it is for,
  and in `quality` asks "For what?" before the records officer can. The records officer
  concedes that waiting has a price (the emergency door in `access`, labelled gaps in
  `practice`).
- **End**, `practice`. The record now answers "233 what?" inside itself, and the doctor in the
  other town reads it back. Asked about medicines, we say that our folder never held any. The
  folder goes from the doctor to the records officer, who writes a date on the cover.

Part one sends the folder and sees it misread. Part two gives the record a shape and ends well
formed and empty. Part three gives it meaning and ends on the turn. Part four asks about
people and numbers in many places. Part five decides who may look and what to say, then sends.

**Cast.**

| Who | Does and wants | Trait | How they change |
|---|---|---|---|
| you | want to say what the record carries and no more | "we cannot tell" | come to ask what the reader will take a value to mean |
| the doctor | wants the record there now | short orders, quick theories | from "has it arrived?" to "who said so, about whom?" |
| the records officer | looks after the clinic's files; wants the same meaning tomorrow | dry, tries it on the desk first | learns that holding a record back can harm |
| the director (`classification`, `metadata`, `adoption`, `practice`) | wants to know the cost | money and staff | hears what each step holds up |
| the health officer (`aggregate`, `privacy`, `metadata`) | wants numbers to act on | plain questions | learns that a number needs its sentence |
| the statistician (`requests`, `quality`, `decision-support`) | wants to know what a count rests on | "For which question?" | does not change |

**Threads.**

| Thread | Planted | Paid |
|---|---|---|
| "233 what?" | `information` | `laboratory` (three answers for one tube), `practice` (the code, unit and day go with it) |
| Reading a patient back | `levels` | `context` (the woman reads her record), `practice` (the other doctor reads it) |
| Silence is not "no" | `resources` | `profiles`, `context`, `practice` |
| A rule that goes quiet when a unit is lost | `information` | `laboratory`, `decision-support` |
| Our copy writes the diagnosis backwards | `levels` | turned round in `profiles`, `terminology`, `mapping`; `metadata`; `practice` (left unrepaired, our check passes it) |

**Fixed wording and shared facts.**

- "The records officer, who looks after the clinic's files", "the other town", "the doctor on
  duty there".
- The folder is 303 patients examined at the Cleveland Clinic in the 1980s, whose records were
  published for research without their names. The 303 rows stand for 302 people. "Our folder"
  is the clinic's copy (`heart.csv`) and "the original" is `cleveland.csv`.
- "The patient who travelled" is the first row, coded male, 63, cholesterol 233 mg/dL, blood
  pressure 145 mm Hg, highest heart rate 150, typical angina, no narrowed vessel. He is "the
  patient" or "he". A chapter that uses him says once, "The call is our story. The row is
  real."
- His invented particulars appear only in `messages` and `practice` (Budi Contoh, born 8
  August 1959, blood taken and visit on 24 March 2023, identity number 9900000000000017,
  message sent at three in the morning on 25 March).
- "The district" is the invented district. "The practice clinic" is the simulated clinic of
  2,500 patients (`requests`, `decision-support`). "The test bench" is the 60 simulated tubes.
  "The log" is the simulated access log of 90 days.
- The woman of `context` is invented for that chapter and is never one of the 303.
- Disease counts keep their file. The repaired copy has 138 with a narrowed vessel, the
  original Cleveland file 139, all four hospitals 509 of 920.
- No chapter dates the story itself. Dates that belong to data stay.

**The chapters.**

| Weight | Directory | Title | Shape | What happens | Ends on |
|---|---|---|---|---|---|
| 10 | `information` | What the Folder Does Not Say | A call to answer | "233 what?" Datum, information, knowledge, interoperability | One line we can vouch for, and "Send us the rest" |
| 20 | `records` | One Patient, Five Folders | Something to find out | One visit in the folder; district registers | We send ours with a note; "not written here" is not "none" |
| 30 | `levels` | Connected Is Not Understood | A fault found and proved | The file opens and is read wrong. Four levels | Send the code book and have the receiver read a patient back |
| 40 | `exchange` | Where Should the Records Live? | A proposal comes out smaller | "Connect everybody to everybody." Hub, three homes | The doctor crosses out most wires and keeps one, to the clinic that is waiting |
| 50 | `structure` | A Place for Everything | A riddle on a form | 03/04/50, places, kinds of nothing, a schema | The records officer telephones the sender |
| 60 | `messages` | A Message at Three in the Morning | A thing to take apart | A version 2 message read bar by bar | The message cannot say whether the blood in the tube was the patient's |
| 70 | `resources` | Small Pieces That Point at Each Other | A job while a caller waits | Only the blood pressure is wanted. Pieces and references | The other doctor gets a pressure with no way to tell when it was taken |
| 80 | `requests` | Ask Politely | A question asked wrongly, then right | The last three pressures, on the practice clinic | An empty answer, explained by reading what the server says was asked |
| 90 | `profiles` | Optional Means Missing | A success that is hollow | A record passes with no content | "303 pass. 1,212 boxes say unknown" |
| 100 | `classification` | The Drawer Called Other | A form with one empty box | "Which code?" Drawers, 2020, coders, ICD-11 | A code fit for counting and too coarse to say what the patient has, so the words go along |
| 110 | `terminology` | A Heart by Any Other Name | A pile to be counted | Concepts, a tree, the obvious question misses | The doctor writes the counting rule beside the number |
| 120 | `laboratory` | Two Hundred of What? | Three slips to reconcile | One tube, three answers. LOINC, units | Keep what was sent beside the code, and telephone about March |
| 130 | `mapping` | Lost in Translation | A trial run on the desk | There and back, "how well", rows that fall off | "The codes fit." The doctor signs |
| 140 | `context` | Not Her, Her Mother | A record read by its subject (the turn) | "That was my mother." One code, five sentences; who, whether, how sure | The doctor asks for every record sent since the signature and reads each line |
| 150 | `identity` | Is This the Same Person? | A sorting with a cost | Printouts, weights, twins, who is missed | Two filed together and one apart after a call, and a pile that still needs a person |
| 160 | `quality` | Good Enough for What? | A verdict to be refused | "The data are bad." "For what?" | No mark for the director; what can and cannot be studied |
| 170 | `common-model` | Four Hospitals, One Question | A job under a ban | The script travels and only counts come back | The answer depends on who was sent for the test, and the files do not say |
| 180 | `aggregate` | Typed Again Every Monday | A gap to explain | A nurse tallies what the computer holds. DHIS2 | The sentence has to be written first, and two computers allowed to talk |
| 190 | `metadata` | A File Nobody Can Find | Something that cannot be answered | "Which version?" FAIR, a fingerprint | Which file the old report used cannot be told |
| 200 | `privacy` | Nobody's Name Is in It | A demonstration that goes too far | The neighbour in a file without names | Three columns go, and nobody opens the neighbour's row again |
| 210 | `access` | Who Looked? | An inquiry | 41 accounts on one record | Keep the emergency door, and name somebody to read what comes through it |
| 220 | `decision-support` | The Alarm That Cried Wolf | A complaint to count | "It beeps at everybody." | What to miss is written down, and the doctor puts the doctor's own name beside the first question |
| 230 | `adoption` | The System Nobody Used | A scene to explain | Notes on the screen and a paper book under the desk | Faults mended, a second pair of hands, and a rule for stopping |
| 240 | `practice` | The Folder Travels | The first call again | One record end to end, a step left out, a checklist and chapter list, the read-back | The date on the cover |

**Anchors to keep.** None inside chapters. Chapter pages are linked from other courses, and
`digital-health` leans on `requests`, `adoption` and `practice`.

**Notes on each chapter.**

What each one teaches, and with which data. The numbers are ours, to notice when yours
differ:

- `information` (`heart`): 233 is a datum; "serum cholesterol, 233 mg/dL, this patient, that
  day, fasting or not" is information; "above the limit, so talk about it" uses knowledge.
  What each step adds, on one patient. The same digits as cholesterol, weight in pounds, room
  or price. What the clinic's sheet never says: no unit, no date, no who; the code book lives
  in somebody's head. Data are recorded for a purpose. **Health informatics** as the study of
  how information about health is made, moved and used; not repairing computers, not
  statistics; Friedman's idea that a person with a tool should be better than the same
  person without it, and that this can fail. Health, medical, clinical and public health
  informatics in two sentences. Interoperability as the word for the whole course, defined once.
- `records` (`registers`, **simulated**): clinic 337 records, health centre 447, laboratory
  322, of 573 different people; 173 are in one register only, 267 in two, 133 in all three:
  no place knows everybody, nobody has everything. Electronic medical record, health record,
  personal record, registry, claims, in plain words; what paper does well; who writes, who
  reads, and why (care, payment, public health, research: primary and secondary use); one
  source of truth for each fact; copies grow old. A fact changes in one place only (a moved
  village) and what follows. Linking uses the true person number from the script: say that
  real registers have none, and that `identity` finds it.
- `levels` (`heart` against `cleveland`): one group of patients in two files. All 303 rows match
  on age, sex, blood pressure, cholesterol, highest heart rate and ST depression, and yet the
  codes for chest pain, resting ECG and slope agree in **0 of 303 rows**, and our
  diagnosis is reversed. Nothing was lost, no program complained. **Foundational, structural,
  semantic, organisational** as four questions (did it arrive, can I open it, do I
  understand it, may and will we use it), each with a failure from our two files; why it is hard
  (many right ways, no owner, nobody pays); standards as agreements, and who makes them (HL7,
  ISO, IHE, SNOMED International, Regenstrief, WHO, DICOM) in a small table by the
  problem they solve. Do not blame whoever recoded the copy.
- `exchange` (arithmetic; a small simulation, **say so**): links between every two: 4 places 6,
  10 places 45, 100 places 4,950; a hub needs one each; an agreed language is what
  makes a hub work. Record in one store, record where it was made with an index, record
  carried by the patient: what happens in each when the network fails, a place closes, a thief comes, a
  patient objects. Push and pull. The registries that any design needs (patient, facility,
  health worker, terms), as in OpenHIE; document sharing with registry and repository
  (IHE XDS). What studies of exchange found, and how sure that is.
- `structure` (`hospitals`, `followup` **simulated**, `heart`): text, number, date, code, yes
  or no; ISO 8601 dates, age against birth date; a unit beside every number; kinds of nothing:
  not asked, not known, not done, refused, zero, none (link to `missing`: 0 cholesterol for
  123 of 123 in Switzerland, 49 of 200 in Long Beach); one fact in one place: a patient table, a
  visit table, a key, from the wide `followup`; a table against a tree: the same patient in
  rows, in JSON and in XML (written by our code); a schema as a list of promises, and
  checking 617 patients against one. Validation says that a value is possible, not true.
- `messages` (built from one row of `heart`; name, number and date **invented**: say so): an
  event makes a message; the segments of HL7 version 2 read bar by bar with field positions; a
  result message (ORU^R01) made and taken apart in base R; escape characters; acknowledgement
  and what happens without one, a message sent twice; optional fields and local habits ("if
  you have seen one interface, you have seen one"); clinical documents (CDA) as something to
  read and sign; pictures (DICOM) in a paragraph; message, document, service: which
  for what. HL7 v2 is old and everywhere: respect it.
- `resources` (`heart`, `bundle.json` **synthetic**): the folder cut into **resources** that
  point at each other: Patient, Observation, Condition, Encounter; the anatomy of one
  Observation (status, code, subject, when, value, unit); references as addresses; coded
  values as system, code and text; bundle; one of our patients turned into resources by hand
  with `jsonlite`; then a stranger's bundle (Synthea) read by the same few lines of code. What
  our sheet cannot fill: a birth date, a day. FHIR R4 (4.0.1, 2019) is what most use;
  R5 came out in March 2023.
- `requests` (`clinic` **simulated**, as resources): a web address as a question; read, search,
  create, update, and the answers (200, 201, 404, 409 or 412); a toy server of some thirty
  lines of R, no network; the last three blood pressures of one patient; pages; versions, and two people
  who change one record at once; asking twice must not create twice; one patient against all
  (bulk export); SMART on FHIR: apps that plug in, in a paragraph (who may ask is `access`).
  Never call a real server when rendering.
- `profiles` (the resources of the chapter before, made again here): a valid, empty record: most
  things in FHIR are optional on purpose; **profile** as a narrower promise between partners:
  how many times (cardinality), must support, which codes (binding strength), extensions; a small
  validator in R: how many of our 303 patients pass the base rules and how many the
  profile we wrote; saying why something is absent; the International Patient Summary, a
  minimum for a stranger's emergency; national profiles, Indonesia's as one example. A
  profile that asks for everything gets "unknown".
- `classification` (`weekly-deaths`; coders **simulated**): every case in exactly one drawer, so that
  drawers can be counted; "other" and "unspecified" as necessary drawers; ICD-10 by its
  letters; the cause columns of the US file are groups of ICD-10 codes (take the ranges from
  the source or the ICD, not from memory; the influenza column includes pneumonia); COVID-19 needed a new
  drawer, and what the other drawers did in 2020 (careful: a comparison, not a cause);
  revisions break time lines; the purpose of a code (treating, paying, counting) bends it;
  how accurate codes are against the chart; ICD-11 in brief. Kappa is in `reliability`: link.
- `terminology` (`terms.csv`): word, concept, code; synonyms and one word for two things; a code
  without meaning in its digits; **SNOMED CT**: "is a" as a tree with more than one parent (angina is a heart
  disease and a chest pain); one question that finds all kinds: our small tree drawn; **the trap:
  coronary arteriosclerosis is not under ischaemic heart disease, but under disorders of the
  coronary artery**, so the obvious question misses it; Cimino's rules on a page (never reuse
  a code, no "elsewhere classified", many levels of detail); codes put together; retired codes.
  The tree holds only concepts on our list, with steps between left out: say so. The licence,
  in a sentence: check whether your country is a member.
- `laboratory` (`catalogue`, `results`, **simulated**): one tube, three answers (60 samples went to all three);
  the name of a test as six questions (**LOINC**: what, which property, when, in what, which
  scale, which method); "GLU" is a fasting test in one place and any time in another; LDL
  measured or calculated; UCUM units; cholesterol mg/dL = 38.67 times mmol/L, and other
  factors for other substances: triglycerides 88.57; matching 21 names by words, then by unit and range;
  what the values themselves betray: 46 results without a unit, and in March one
  laboratory wrote mmol/L beside mg/dL. Find it, ask, do not repair in silence.
- `mapping` (`heart`, `cleveland`, `hospitals`): the map between our codes and the original as a
  table with a column for "how well": equal, wider, narrower, related, none (FHIR calls it a
  ConceptMap); built from the pairs, 0 to 4, 1 to 2, 2 to 3, 3 to 1; what is lost there and back:
  our disease yes or no against 0 to 4 in the original; five "4" for vessels
  and two "0" that mean missing; the shared map to SNOMED CT and LOINC (below); value sets for a purpose; maps
  age, so versions; two coders disagree (Andrews: real figures from the paper); unmapped is
  not absent: count what fell off.
- `context` (invented notes, **say so**; `mind`): one code in five sentences: she has it, her
  mother had it, ruled out, feared, in 1998; who, when, how sure, said by whom belongs in the
  structure, not in the reader's head; family history has its own code and its own place in
  FHIR, so two right ways (a decision to write down); search by code
  only, on 40 invented notes, and count the false finds; information model and terminology as
  two halves; openEHR **archetypes** in brief: the model of blood pressure made by clinicians;
  a questionnaire as data: PHQ-9 with its LOINC codes; stress items of `mind` that are stored
  already reversed and do not say so (link to `constructs`): the direction of a score is
  context too.
- `identity` (`registers`, **simulated**): clinic and health centre share 254 people. The
  number finds 160 of them, and makes 3 false pairs (a number that was not their own); name, birth
  date and sex, all exact, find 195; **weights** by hand for one pair (Fellegi and Sunter): a
  shared rare thing counts for more, and 1 January counts for little; two thresholds with a
  pile for a person between; missed against false in one picture; twins; single names; who is
  missed (join `person` with `district.csv`: the poor more often lack a number); a false link
  puts another's allergy into the record. Splitting a merged record is hard. Master patient
  index. The number is from an invented scheme.
- `quality` (`cleveland`, `hospitals`): good for one use, not good in general; **conformance,
  completeness, plausibility** (Kahn), each a rule run on 920 patients in four hospitals and shown
  as a small table of traffic lights with words; vessels blank for 291 of 294 in Budapest: not a
  fault, nobody examined them; everybody has a heart rate, though the highest is missing for 55 of 920 records (53 in Long Beach); plausible one by one
  and odd together; rules every night, who gets the list, provenance: where a value
  came from; feedback to who types. Imputing is in `missing`, range checks on forms in `fieldwork`: link.
- `common-model` (`cleveland`, `hospitals`): the question travels, the data stay; **OMOP**
  tables person, condition, measurement with standard concepts, built from the four files in base
  R; the local code is kept beside the standard one; one script, four runs, only counts come back:
  share with disease (Cleveland 139 of 303, Budapest 106 of 294, Switzerland 115 of 123, Long Beach
  149 of 200) and highest heart rate with and without; the number differs since the doors differ
  (who was sent for the test); a mapping decision that changes the answer (cholesterol 0
  as a value: mean in Switzerland 0); small counts hidden before they leave; OHDSI. FHIR for
  one patient now, OMOP for many later. Validity across hospitals is in `selection`: link.
- `aggregate` (`cases`, `reports`, **simulated**): 5,387 patients behind the reports, 5,011 in
  them, and 92 of 1,248 reports never sent; an indicator is a sentence (who, what, when, where, from which
  record), written as a function that anybody can run; week of falling ill, of the
  visit or of the report: three curves; under fives; which denominator; the same patients
  counted by the machine: what it saves and what it still cannot know (who never came);
  aggregate data in **DHIS2**; one entry, many uses; targets change what is written down.
  Alarms and silence are in `surveillance`: link.
- `metadata` (this site's own data files): "Which version?" as a true problem: `heart.csv` is a
  copy whose codes differ and nobody wrote down why; **findable, accessible, interoperable,
  reusable** as four questions put to a dozen of our files, scored openly from what `docs/lectures.md` and
  the scripts say: identifier, licence, code book, origin, version; a fingerprint
  (`tools::md5sum`) to know a file again; a data sheet for `heart.csv` on one page;
  FAIR is not open: a closed file can be FAIR. Sharing with a paper is in `reporting`: link.
- `privacy` (`district`, **simulated**): without names, village, sex and age are unique for 17%
  of 20,399 adults; with wealth and smoking 66%; how few facts it takes; a pseudonym is not anonymous;
  **k-anonymity**: how many share your row, rounding ages and villages until at least 5 do, and
  what the rounding costs (a table or curve of share alone against detail); when all k have the same
  secret; the famous cases, only as the papers tell them; differential privacy in a sentence;
  take only what is needed; rules differ by country. Link to `practice` (AI) and `report`,
  which start the topic.
- `access` (`access.csv`, **simulated**): three promises: secret, unaltered, there when needed;
  too tight is dangerous too; roles, and the care team as a better rule; consent, for what, and taken back;
  emergency access that opens and rings a bell; tokens and scopes (OAuth 2.0, SMART) as a hotel
  key card; reading the log: 41 readers of one record (`record` 77), 8 of them in the care team; the usual
  record has 4 to 5; one nurse with 25 people not under their care; a
  shared account that never sleeps; what a log proves and what it does not: ask before you
  accuse. A reason that says "x".
- `decision-support` (`clinic`, **simulated**): the rule "140 or higher and no medicine": 10,819
  alerts at 26,090 visits, 2,069 of 2,500 patients; 1.3% are followed by an event before the next visit,
  and a missed visit is no reason to blame anybody; raising the limit to 160: 1,815 alerts and
  2.6%; repeated alerts; only when two visits agree; what an alert costs in attention; right
  information, person, form, channel, moment; what trials found makes such systems work (Kawamoto: from the paper);
  overridden alerts (van der Sijs: from the paper); order sets, reminders and calculators are support too; the rule
  as shared text (CQL) called by any system (CDS Hooks); it fires only if units and codes are right;
  who answers when it is wrong (link AI `practice`). Never a treatment threshold as advice.
- `adoption` (a small **simulation** of a front desk, say so; the papers): two more minutes a patient fill
  a waiting room: arrivals and service, by simulation; the note on the screen as a message to
  the designer; people, tasks, tools, organisation; unintended harm (Koppel, Harrison: from the papers); start
  small, train at the desk, plan for the day it is down, somebody to call; judge before and after (link
  `evaluation`); NASSS as questions before you buy; who does the work and who gets the benefit.
- `practice` (`heart`, `terms.csv`; other details **invented**): the first telephone call again. One
  record from end to end, each step a function used before: ask, find the person, may we, choose what is
  needed, codes and units, resources, check, send, receive, read, log. What the other doctor sees.
  Count what each step would have lost without it. Common mistakes on a page; who pays, who decides,
  who keeps it alive; national platforms, with Indonesia's circular of May 2023 as an example
  (below); a checklist; what was left out (genomics, imaging in depth, telemedicine, language models that code text);
  which chapter for which problem. The author's own project, Konsulin (`/work/konsulin/`), may be
  named once, as such.

**The map that chapters share.** `resources`, `profiles`, `mapping`, `common-model` and
`practice` turn the clinic's columns into standard codes in the same way. In words:

| Column of `heart.csv` | Standard | How well |
|---|---|---|
| `chol` | LOINC 2093-3, unit mg/dL | equal |
| `trestbps` | LOINC 8480-6, unit mm[Hg] | equal ("at rest" is lost) |
| `thalach` | LOINC 8867-4, unit /min | the standard is wider: ours is the highest in an exercise test |
| `oldpeak` | no code on our list | none: keep the local code and the words |
| `cp` 3 typical angina | SNOMED CT 429559004 | equal |
| `cp` 1 atypical angina | SNOMED CT 371807002 | equal |
| `cp` 2 non-anginal pain | SNOMED CT 29857009, chest pain | the standard is wider. Not 274668005, non-cardiac chest pain: pain can come from the heart and not be angina |
| `cp` 0 asymptomatic | SNOMED CT 84387000 | related: here it only says no chest pain |
| disease (repaired label) | SNOMED CT 53741008, coronary arteriosclerosis | related: the study called a vessel narrowed by more than half disease |
| `sex` 0, 1 | female, male (FHIR `gender`) | equal in form; the study did not say what it asked |
| `age` | no birth date can be made from it | say that it is unknown |

**Do not repeat, link to it**: the code book, double entry and range checks in
`community-epidemiology/fieldwork`; alarms, late and silent reports in `community-epidemiology/surveillance`; small
tables that give a family away in `community-epidemiology/report`; names removed and who answers for a
model in `artificial-intelligence/practice`; the reversed diagnosis in
`biostatistics/independence` (here it is known from the start, in the usual words); zeros
that mean "not measured", and imputation, in `statistics/missing`; other hospitals and
prediction in `statistics/selection`; kappa in `psychological-statistics/reliability`, reversed items in
`psychological-statistics/constructs`; sensitivity and predictive values in `community-epidemiology/measurement`
and `community-epidemiology/screening`; data and code beside a paper in `data-visualization/reporting`; before and after in
`community-epidemiology/evaluation`. **Two chapters share the name `practice` with this one's**: always link with
the course. Inside the course, each idea in bold above belongs to its chapter; elsewhere a
sentence and a link.

**An excerpt may show.** A message or a resource is the subject here, so the main path may show
up to two of them, at most twelve lines of at most 34 characters (a phone shows no more), printed by R from the data:
make the object in a chunk with its code, and print it in the next with `#| echo: false`. The
text explains each part it needs in plain words. Everything else about code holds: names of
fields only where they are what is taught, and never of our own columns.

**Facts about standards.** Give the version and the year. The lectures carry dates of 2023 and
the facts were checked in December 2026: say "since" or "in 2023" only when it is true of that
year, and never call a later thing new. Take every code from `terms.csv`; a code that is not
there is not used. For Indonesia, use only what the circular HK.02.02/D/7093/2023 of the
Ministry of Health (4 May 2023) says: electronic records in every facility by 31 December 2023,
able to exchange with the SATUSEHAT platform; HL7 FHIR as the protocol; ICD-10, ICD-9-CM, SNOMED
CT, LOINC and the national dictionary of medicines and devices (KFA) as standards. We did not
get to read the regulation behind it, Permenkes 24/2022: name it, do not describe it.

### Digital Health Systems and Infrastructure

**The book.** You look after the numbers at a heart clinic in the capital of an invented
province. The ministry telephones. It wants a record from every place of care in the province,
every day, and it wants to hear on one page how. The director believes the job is nearly done,
because the province has a shared platform, a pilot that went well and nearly every place
joined to it. The doctor asks what a patient gets, and a newly arrived engineer asks what
happens when it breaks. On the table is the ministry's envelope with a list of 40 programs.

**The course before asks whether a record keeps its meaning. This one asks what must stand
behind the screen so that the record is there at all**: power, machines, owners, money, law,
people. No statistics beyond a share, a sum, a median or a simple simulation, unless the
outline asks for it. The problem comes first, then the idea, then its name. No lists of
abbreviations; each is written out at first use in every chapter. The aim is a reader who can
ask the right question at a meeting, not one who can configure a server.

**The place** is an invented province of ten districts with 120 places of care; district 1 is
the invented district of the epidemiology course. The shared programs run on one **platform**:
the shared computers and services that all of them use. It has no name and is not on any real
map. Never draw a conclusion about a real country from it.

By the end you can sort the tools by what they are for, name the layers under a screen, check
whether a place is ready, read a national blueprint, keep a list of facilities true, decide
where machines stand, turn a percentage into hours, prepare for an attack, release a change
safely, choose which visits go online, open the record to patients, see who is left out, ask an
app for evidence, say who decides, price ten years, grow beyond a pilot, compare countries,
explain the European Health Data Space, find out what users need, build the team, learn from
the data and judge a model. The papers are in
[digital-health-references.md](digital-health-references.md).

- **Conflict.** The director, and at first others too, want one thing that settles the matter
  (an app, a bigger box, a contract, free software, a pilot's figure). Each chapter finds
  something behind the screen that it does not supply.
- **Turn**, `scale`. The director has the report ready for the ministry. The pilot places sent
  86% of their visits to the platform and nearly every place had joined, so the province is
  done. Counted over all visits, the platform saw 60%. The pilot stood on better ground and
  had the project team beside it. Connecting a place had been taken for getting its records.
- **After the turn** people ask what a share is divided by and who is there when the helpers
  have gone. The director asks what arrived in other countries before asking what was built,
  and accepts in `models` that a model stays in a drawer.
- **End**, `practice`. The page answers the ministry's call, starting from one child's missed
  vaccination and saying when to pause. The last image is Monday with the power out, a charged
  laptop, a printout and the nurse ringing the first name. Today somebody can read the records.

**Cast.** Made-up patients are also written without "he" or "she".

| Who | Does and wants | Trait | How they change |
|---|---|---|---|
| you | want to say what the numbers carry | "we cannot tell" when so | move from the screen to the desk |
| the doctor | wants something a patient gets | concrete questions, a quick theory | asks what a full-looking screen leaves out |
| the engineer | wants it to work when it breaks | dry, counts on fingers | pays for their own update and for knowledge kept in one head, then writes it down |
| the director | wants a thing to announce | likes one number | asks what it is divided by |
| the records officer | wants true and lawful records | precise, with a pencil | ends counting the list against the book |
| the health officer | wants everybody reached | asks where people went | gets the power to pause |
| the statistician (`governance`, `learning`, `practice`) | wants like compared with like | speaks rarely and to the point | does not change |
| the nurse | wants to get through the queue | few words, about the work | left out, then watched, then at the table |

**Threads.**

| Thread | Planted | Paid |
|---|---|---|
| The pilot's chart on the director's wall | `landscape` | `scale`: 86% against 60%, and the chart comes down; `practice`: the pause rule |
| The nurse nobody asked | `architecture` (one name typed seven times) | `governance`, `needs`, `practice` |
| The drawer of paper forms | `system` | `reliability` (the drill), `security`, `practice` |
| The copy that has not been brought back | `hosting` | `security`: restore takes 22 hours against a promised 8 (the promise is in `reliability`); `team`; `practice` |
| The woman expecting a child, typed seven times | `architecture` | `practice`: she is back and the programs have their own lists |
| Money with a date | `landscape` | `architecture`, `governance`, `ownership`, `practice` |

**Fixed wording and shared facts.**

- "An invented province of ten districts with 120 places of care". Say "places of care".
- "The platform" is the computers and services that all the province's programs share. It
  already runs, on a box in the health office by the kettle.
- The joining is past history in every chapter. Five pilot places from January 2022, then
  waves 2 to 6 of 23 places, 115 joined by July 2023, 5 with no network.
- "The list in the envelope" is the 40 invented programs. "Program" is software; a health
  "programme" keeps that spelling.
- "The desk" is a health centre with one desk, a fan, a drawer and the nurse. It is never
  matched to a row of the data.
- "The folder" is 303 patients examined at the Cleveland Clinic in the 1980s (302 different in
  `models`).
- One value everywhere: 51 places on a program and 69 on paper; 1,675 of 4,132 staff trained;
  18 places with a technician; 5 with no network; 24 of 40 programs with own lists; 17 of 40
  with money ending by 2024; 44 stops, 4,422 minutes, 99.16%; 13 update stops, 1,495 minutes;
  3,041 calls, 312 in July 2023; 60% of visits seen in December 2023.

**The chapters.**

| Weight | Directory | Title | Shape | What happens | Ends on |
|---|---|---|---|---|---|
| 10 | `landscape` | An App for Everything | A call, then a list to sort | The ministry rings; the director wants one app. The 40 sorted by five questions | The director writes "everything" beside "which problem" and crosses it out |
| 20 | `system` | Under the Screen | A job taken apart | Four seconds to save. Ten things, three layers | A drawer of blank forms as the second tool, which works only if somebody knows who fills one in |
| 30 | `ground` | No Power, No Record | A fault and what survives it | The fan stops at noon. Five checks, an offline queue | Yes for an afternoon without power, and most places are short of something for a year |
| 40 | `architecture` | A City Without a Plan | Something odd to explain | One woman, seven programs. Building blocks, X-Road | The first step is one shared list of places, a test of whether the province can run a shared thing |
| 50 | `registries` | Three Lists of the Same Clinics | A puzzle with a pencil | 125, 101 and 80. What one place is | A master list with a named keeper, and a date on the director's number |
| 60 | `hosting` | Somebody Else's Computer | A purchase to decide | A bigger box to sign for. Load, peak, cloud, residency | No order placed; three things to find out this week |
| 70 | `reliability` | Ninety-Nine Per Cent | A claim comes out smaller | The contract on the table. 99.16% by the clock | What to write before signing, including a return time nobody has tried |
| 80 | `security` | The Day the Screens Went Black | A story, then a drill | A restore tried. 2017, 2021, breaches, a risk register | A list of whom to call, pinned up by the kettle |
| 90 | `safety` | A Small Update on Tuesday | A fault found and repaired | An update makes allergies look like none. Hazard log, rollback | The engineer's own name and a date against the hazard |
| 100 | `telehealth` | The Doctor on the Telephone | Two people both right | Four hours' travel for four minutes. Ten visits sorted | The patient agrees to a call, with a number to ring |
| 110 | `portal` | My Own Folder | A request across the desk | "May I see that?" Release, proxies, corrections | The patient's own sentence goes beside the old line, which stays |
| 120 | `divide` | Who Is Left Outside? | An absence to explain | The empty bench. Gaps and a ladder | The desk reopens, and the health officer counts who has not come back |
| 130 | `evidence` | Does the App Work? | A claim under test | 48,000 downloads. A trial and its attrition | No order for the whole province; a trial with a date |
| 140 | `governance` | Who Decides? | A meeting | Six bring six standards. One name per decision | The sheet is signed, with two chairs still to fill |
| 150 | `ownership` | Who Pays for Year Five? | A budget | "The software is free." Ten years of cost, lock-in | Five places would cost more than half of what the whole province would |
| 160 | `scale` | The Pilot That Never Grew Up | A report that cannot be sent (the turn) | The page says done. All visits counted, waves, help calls | A new page begins with 60 of every 100 visits, and the chart comes off the wall |
| 170 | `countries` | Six Roads to One Record | A survey with fixed questions | Six countries, the same questions | A law can order a record, but what arrives has to be counted |
| 180 | `borders` | A Prescription Abroad | A traveller at a counter | The European Health Data Space, rights | Tablets the old way, and the doctor will still ask what else there is |
| 190 | `reuse` | May We Ask Your Data? | A letter to answer | Secondary use, permits, opting out | The notice to patients goes out before the reply is sent |
| 200 | `needs` | Ask the Nurse First | An afternoon observed | A drawing made without the desk. Testable requirements | The nurse changes one of five, and the drawing goes back in its tube |
| 210 | `team` | The Engineer Goes on Holiday | A crisis, then a rota | "Back on the 15th." Calls, roles, a log book | A log book in three handwritings, and the engineer starts writing down the rest |
| 220 | `learning` | What Changed Because of It? | Something that does not happen | A report unread for months. One round timed | One line with a name and a day, and the sending place gets its own curve back |
| 230 | `models` | Can We Plug In an AI? | A brochure meets the folder | 95% promised. Local check, drift, law | The director puts the passport, weak lines and all, in a drawer with the model |
| 240 | `practice` | The Plan on One Page | A job by a date | A child who does not come back. Waves, a pause rule, the page, the law | Monday with the power out, and today somebody can read the records |

**Anchors to keep.** None.

**Dates.** The European Health Data Space became law in 2025, so `borders` and what follows it
come after that, and `practice` last. A chapter speaks from its own date: "in 2023" or "since" only
where true of that day, and nothing later is called known. `borders` and `reuse` say once, in the
text, that the regulation was read as published in March 2025. Only `practice` may say what came after.
The pages are dated January to April 2024
(`landscape` to `countries`), from June 2025 (`borders` to `models`) and 28 December 2026
(`practice`).

**Notes on each chapter.**

What each one teaches, and with which data. The numbers are ours, to notice when yours differ.
All data but `online`, `connect`, `breaches` and those named real are **simulated**:

- `landscape` (`apps`, invented): **digital health** as information and communication technology used
  for health; what older words (eHealth, mHealth, telehealth) stress; WHO's **classification** of 2023
  by who uses a tool: people (11 of our 40), health workers (15), managers (8), data services (6);
  the difference between a function, a program and a service; **start from the health problem**: 3 of
  the 40 name none; 24 keep a patient list of their own; 12 can be downloaded: 713,100
  downloads, 61,990 active users; 17 whose money ends by 2024; WHO's guideline of 2019 and global strategy in a
  sentence each, for what they say, not as a list. One walkthrough: sort five tools. Do not teach
  evidence (`evidence`) or shared services (`architecture`).
- `system` (`facilities`; one visit followed by us): a **health system** and the **information
  system** inside it, which existed on paper; Winter's three layers (what people do; the programs, paper and
  forms that do it; the machines and folders they run on), with our own small drawing; one visit
  traced down through about ten things that must all work; what each layer can break in the one above;
  **infrastructure** in the sense of Star and Ruhleder: it is used without being seen, and seen when it
  fails; paper is one too; kinds of system (record, laboratory, pharmacy, pictures, administration) as
  parts, not products. Our places: 69 of 120 on paper, 51 on a program.
- `ground` (`facilities`; `connect`, real): is a place ready? Power, network, devices, trained
  people, somebody who can repair: the weakest decides. 27 of 120 have fewer than 20 hours of mains and no
  backup; 5 have no network; 10 are online for less than half of the opening hours; 1,025 of 1,316
  computers work; 1,675 of 4,132 staff are trained. **Offline first**: work without the line, send
  later; a small simulation of a queue of records that waits for the network; two people who change one record offline
  (conflict), in a sentence with a link to `requests`; coverage of a country against the line in one
  building; solar and spare parts. What surveys found about power in health facilities (Adair-Rohani).
- `architecture` (`apps`, `facilities`): the 120 places answer 1 to 9 separate programs each; **silo**,
  **monolith**, **platform**; count what is built twice: 24 patient lists; **building blocks**: who is
  who, where, what words mean, permission, exchange, sign-in; shared services used by many programs; a **national blueprint** as a city
  plan: roads and pipes, not houses; OpenHIE and the WHO and ITU platform handbook; X-Road as a road with rules,
  not a store; open interfaces so that parts can be changed; digital public infrastructure in a
  paragraph; how to get from a mess to a plan (in steps, never all at once). A drawing made by our code.
  Wires, hubs and one store or many are in `exchange`: link.
- `registries` (`lists`): ministry 125 rows, insurer 101, vaccines 80, of 119 different open places and 10
  rows of closed ones; 4 entered twice; exact names find 57% of the insurer's and 28% of the vaccine
  list's in the ministry's; put together by hand and by rule (clean the name, then district and kind); what is one
  place? (a branch, a new building, a new owner); the **master facility list**: one owner, one number that never
  is used again, a life cycle (opens, moves, changes, closes), who may propose, who approves, when
  it was last checked; health workers and their licences in the same way; what depends on it (money, vaccine,
  denominators); real efforts (Maina, South). Linking patients is in `identity`: link.
- `hosting` (`load`): a year of requests by the hour: 1,004 an hour on average, 15,179 in the fullest hour
  (4 December, 10 o'clock), because reports are due and it is Monday; growth through the year;
  **sizing** for the peak, not the mean; own room, data centre, **cloud**, mixed: compare by who does the
  work, who pays when, how far away, which law; "the cloud is somebody else's computer", and still often better
  kept than ours; shared responsibility; a **backup** is not a spare, and a copy in the same room is neither;
  where data may lie (residency) differs by country: ask; leave with your data; energy and carbon in a
  paragraph.
- `reliability` (`outages`): 44 stops in 2023, 4,422 minutes, 99.16% up, and still 2,441 of the minutes in stops that began in
  working hours (8 to 16); 99% is 3.7 days a year; the same percentage as one long stop (the expired certificate, 640 minutes) or many short ones; time
  to notice, to repair; a caller told us 26 times, an alarm 18; causes: 13 updates make 1,495 minutes;
  three things in a row multiply (one sentence, link to `exchange`); **recovery time** and **recovery
  point** as two questions (how long without, how much lost); service agreements: what counts as down, for
  whom, who measures; the drawer with paper forms and a practised drill; Larsen on what goes wrong in
  downtime; outbreaks and disasters: when the need is greatest the load is too.
- `security` (`breaches`, real, US): WannaCry (12 May 2017) and the attack on the Irish health service (14 May 2021)
  told only from the reports; availability as a matter of patients; the US list: 199 reports in 2010, 8 by
  hacking, 745 in 2023, 607 by hacking; from laptops and paper to servers and email; half of all reports concern
  3,700 people or fewer, one 78.8 million; reported, not all; layers of defence as locks: updates,
  second factor, least rights, separate networks, training without blame; **a restore that was
  tried**; a **risk register** of five lines; suppliers; who to call. No instructions for an attacker.
  Readers inside the house are in `access`: link.
- `safety` (`releases`, `outages`): 60 changes, 13 failed; tried on a copy first 5 of 40, not tried 8 of 20;
  larger changes fail more: compare like with like, urgent ones are seldom tried, so not a proof; a **hazard log** for one feature
  (allergies that fail to load look like none); kinds of faults found in studies (Magrabi, Kim); small changes, one at a time, a way
  back (**rollback**), a few places first; incident review that asks how, not who; clinical safety officer; when
  software counts as a **medical device** (its purpose decides; Regulation (EU) 2017/745, in
  a paragraph); tests cannot show that there are no faults. A model as software: `models`.
- `telehealth` (`facilities`, `clinic`, both simulated; the papers): live, stored and
  forwarded, watched from home; which visits need hands: sort ten; kilometres and hours saved, with invented
  speeds; effect on workload: a small model after Salisbury 2020 (some calls end in a visit as well), and where it
  turns from saving to costing; what reviews found and how sure (Flodgren 2015); safety: what remote care missed (Payne 2023);
  the telephone is telehealth; privacy at home; licence and payment differ by country; a **safety net**: what to do
  if it gets worse. No clinical advice.
- `portal` (`online`, real): share of people who looked at their record online, 2022: Finland 79%, Denmark 66%,
  EU 24%, Romania 8%, Germany 2%; what it depends on is not shown by a map; what
  happened when patients read the notes (Delbanco 2012) and what they found wrong (Bell 2020); review (Neves 2020);
  bad news on a screen at night; proxies: a parent, a teenager, a carer; corrections; who looked;
  data from home: devices and apps; a portal per hospital against one door. Rights in law are in `borders`.
- `divide` (`online`, `connect`, real; `district`, simulated): reading one's record online in the EU in 2022: 36%
  of those with high education, 15% with low; Finland 85% and 68%, Romania 23% and 1%: gap as
  difference and as ratio, and why they disagree; age 65 to 74 against 25 to 54; a ladder: a line, a device, skills,
  trust, a design that fits (accessible: WCAG), a language; multiply the steps (invented shares, say so) for the
  poorest and richest fifth of the district; informatics that widens a gap (Veinot); what helps; **keep another door open**; count
  those who did not come. eHealth literacy (Neter). Measures of inequality are in `inequality`: link.
- `evidence` (`beatblues`, real; `apps`, invented): downloads, users, use, benefit: four different things;
  tablets reminder: 48,000 downloads, 1,900 active; **attrition**: in the trial 48 of 100 have no score at eight
  months, in both arms alike (25 of 52, 23 of 48); what the trial says at two months, with its interval; those who stay
  differ; evidence in proportion to risk (NICE's framework; Germany's list of apps on prescription, DiGA); four
  stages: does it work as made, do people use it, does it help, does it help here; **monitoring** against
  **evaluation**; a product that changes every month; an app store is not a regulator. Before and after,
  trials: link to `community-epidemiology/evaluation`, `community-epidemiology/trial`, `psychological-statistics/replication`.
- `governance` (`rollout`, `apps`; the papers): who decides what: a table of decisions with one name each;
  strategy, money, law, standards, workforce, infrastructure, services: seven parts of the WHO and ITU toolkit (2012); a standard as
  something with an owner, a version and a way to change it; testing and **certification**; **stewardship** of data;
  top-down, bottom-up, **middle-out** (Coiera 2009), with England's programme as the best studied example
  (Sheikh 2011, Greenhalgh 2010); who sits at the table: nurse and patient; money that ends in 2024: 17 of the 40 tools by then; saying
  no; publishing decisions. Countries one by one are in `countries`.
- `ownership` (`costs`, invented, US dollars of 2023): the licence costs 0; the start US$ 1.06 million; every year
  US$ 608,200; after ten years about US$ 7.1 million, 85% of it after the start (ten full years, nothing for
  inflation or discounting: say so, link to `health-economics`); per place and per visit; **total cost of ownership**; build, buy, share
  (open source: free as in free speech, still to be fed); **lock-in** and what leaving costs; what to
  write into a contract (data out in a standard form, the code kept by a third party, service, price of changes, end); digital public goods; donors who
  pay for the start only. Value for money is in `health-economics`: link.
- `scale` (`rollout`, `facilities`): five pilots, then five waves of 23, 115 of 120 joined by July 2023, five never (no network);
  visits sent while connected: 86% in the pilot over two years, 65% to 74% in the other waves; in December 2023 60% of all visits; the
  pilot places were better off: all with fixed lines, 20 or more hours of power: compare like with like; calls
  for help jump with every wave (34 in the first month, 312 in July 2023) and fall; what is sent sinks after the team leaves;
  sizing the help desk; pilotitis (Huang 2017), best practice (Labrique 2018); waves, readiness, a stop rule,
  what to watch every week (connected, sent, complete). One desk is in `adoption`: link.
- `countries` (`online`, real; the papers): six countries, the same six questions (who
  began, where records lie, how a person is known, may one say no, what patients see, what went wrong), a
  part per country, short: **Estonia** (exchange layer X-Road, record since 2008), **Finland** (Kanta), **England** (national programme ended,
  summary record), **Australia** (My Health Record: opt-in, then opt-out, 9.9% opted out by early 2019),
  **India** (Ayushman Bharat Digital Mission: identifiers and consent, federated), **Indonesia** (SATUSEHAT:
  only the circular below). Read a source for each claim; a gap is written as a gap. No ranking. What the six share. We found no
  peer-reviewed evaluation of SATUSEHAT: say so.
- `borders` (the regulation; timeline drawn by us): **primary use** in the European Health Data Space, Regulation (EU) 2025/327:
  the problem (a prescription abroad), what existed (MyHealth@EU, first prescriptions from Finland to Estonia in January 2019;
  Jõgi 2023), rights (see at once and free, add, correct, restrict, know who looked, carry), six **priority categories** in
  two waves (26 March 2029: summaries, prescriptions, dispensations; 26 March 2031: images, results,
  discharge reports), national contact points, record systems that must pass (European interoperability and
  logging parts), opting out of access if a country allows it (Article 10), what it does not do (no one European store; treatment
  stays national); critics (Marelli 2023). Compare the right to restrict with the doctor who does not know. Cite articles.
- `reuse` (`permits`, invented; `district`, simulated; the regulation; Brück 2024): **secondary use**: who holds, who asks, who
  decides (**health data access body**), allowed purposes (Article 53) and forbidden ones (54), **data permit** (68), secure
  room (73), fees (62), opting out (71) and its exceptions; the Five Safes; our invented office: 240 requests, 193
  granted, half of the granted that were opened by the end of 2024 waited 185 days or more, and only 50 of the days were the decision; those still waiting are left out of
  that figure: say so; Finland since 2019: permits in 2023 about 47% below what was predicted, observational, with a pandemic
  between; **opting out**: an invented rule by wealth and age on the district, and how a share moves when the
  poor leave more often (label it as invented; no measured bias was found); trust: care.data (Carter 2015), a **social licence**. Say
  "may", not "will", for what applies from 2029. k-anonymity is in `privacy`: link.
- `needs` (a morning at a desk, invented): sit beside the desk; what people say, do and need; **workflow** drawn
  as it is, with paper; a requirement as a sentence that can be tested ("the nurse finds a returning patient within 20 seconds, 9 times in
  10"); persons, not averages; paper sketches with five nurses and what they find (five is a habit,
  not a law); must, should, could, not now; from a care guideline to rules a computer can follow, in five layers (WHO
  SMART guidelines, Mehl 2021), with one invented harmless rule; accessible from the start; the principles for
  digital development. Notes on the screen afterwards are in `adoption`: link.
- `team` (`rollout`, `facilities`): 3,041 calls for help in 2022 and 2023, by month and
  by place: how many people answer them, by a small sum of minutes with invented times; when one person knows everything ("bus
  factor"); roles, in plain words: owner, clinical lead, builder, keeper, trainer, help desk, security; 18 of 120 places have a technician; 1,675 of 4,132
  staff trained, and people leave (an invented share a year): how fast training leaks away; levels of help; **handover** and a log book;
  training near the desk; careers and pay; what studies say of the workforce.
- `learning` (`rollout`; `cases`, `reports`, simulated): **learning health system**: practice makes data, data make knowledge, knowledge changes practice;
  time each step of one round (invented but for the first): 104 days, of which 60 wait for a date, so a monthly meeting saves more than instant computers; a dashboard that names who does what on
  Monday; **audit and feedback** after the Cochrane review of 2025 (292 studies, on average 6 in 100 more, 4 to 8; giving it again and again went with *smaller* effects, unlike in the edition of 2012);
  chance: with every visit counted the worst five places stay the worst (39% and 40%), but in a spot check of 20 records they seem to recover (35% to 44%) with nobody
  visiting: regression to the mean; targets bend the record (link); routine data in poorer countries (Hoxha); ethics: care or
  research; feed something back to who typed.
- `models` (`heart`, real; its split as in the AI course; the papers): what must stand around a model: data in, version, log, who sees it, fallback;
  **local check** before use: a model bought elsewhere (Wong 2021: a sepsis model in use at hundreds of hospitals, area 0.63 in one
  external check); **drift**: change our own patients' input a little (we do it, say so) and watch the alarms move; silent
  trial (runs, nobody sees), then a few places, then a stop rule; large language models: fluent and wrong, what is sent where, a person who checks; law: Regulation (EU) 2024/1689, as amended by 2026/1744, in
  a paragraph with its dates; WHO's guidance on large multi-modal models; a one-page passport for a model. How models work and who answers for them
  is in the AI course (`evaluation`, `practice`); external validation in `statistics/selection`: link.
- `practice` (`costs`, `facilities`, `rollout`; the implementation guide of WHO, 2020): one page: the
  problem, the people, what we do, on what we build, what it costs (from `costs`), who decides, in which order, what we watch,
  when we stop; the steps of the guide; a plan for the province worked out with our numbers; **maturity**
  as a ladder, and its limits; the ten mistakes of this course; twelve questions for Monday; the European law as it stands today: general
  application from 26 March 2027, and three implementing acts of September 2026 (2026/2083, 2026/2098, 2026/2099: read each before naming what it says);
  what we left out; which chapter for which trouble; the author's own project, Konsulin (`/work/konsulin/`), may be named
  once, as such.

**Do not repeat, link to it** (all in `/lectures/interoperability/` unless named): kinds of record and copies in `records`; levels of
interoperability in `levels`; wires, hub, one store or index, chance that a store answers in `exchange`; messages, FHIR, profiles in
`messages`, `resources`, `requests`, `profiles`; codes in `terminology`; linking people in `identity`; many hospitals, one
question in `common-model`; reports from records in `aggregate`; names removed, k-anonymity in `privacy`; roles, logs, consent to read in `access`; alerts in
`decision-support`; one front desk, workarounds, NASSS in `adoption`. Costs, thresholds and budgets in `health-economics`; surveys, before and after,
inequality in `community-epidemiology`. **`practice` is also a chapter of other courses, `evaluation` of two, `equity` of `health-economics`**: always link with the
course. Inside this course each idea in bold above belongs to its chapter; elsewhere a sentence and a link.

**Real events and laws.** State what a source that you opened says, with its date, and name the article of a law. Hospitals and countries are not
characters: no blame, no invented detail. For Indonesia use only the circular HK.02.02/D/7093/2023, in the words of the course on interoperability.

### Health Systems and Policy Analysis

**The book.** The ministry telephones with money for one thing, US$ 60,000 a year, because
high blood pressure is killing people. You do the analysis, and the adviser has to put an
answer on a desk upstairs. Four options are tried on an invented district before anybody pays.
By the end of chapter one the reader knows that somebody upstairs wants one choice and that no
one person can order it done.

**The other courses ask whether something works. This one asks how a system behaves, how a decision is made, and what we
can find out before we act.** The problem comes first, then the idea, then its name. Every abbreviation is written out at
first use in every chapter. The aim is a reader who can take a policy apart and put a fair analysis on a table.

**One decision carries the course.** The invented district of the epidemiology course (96 villages, 8 health centres,
20,399 adults, all **simulated**) tries it out for the province (120 invented places of care, of the digital health
course). There are US$ 60,000 a year (invented), and four options in `options.csv`: **carry on as now**; **free tablets**;
**nurses and volunteers who visit** people at home; **less salt in food** (with the food makers). Always these names and
this order. Never conclude anything about a real country or medicine, and give no clinical advice.

**One real policy runs beside it: the minimum price of alcohol in Scotland.** Its facts, for every chapter:

| What | Value | Source |
|---|---|---|
| A bill passed in 2010 without the minimum price; the Act passed on 24 May 2012; the whisky trade's case ended in the UK Supreme Court on 15 November 2017; in force on 1 May 2018 at 50 pence a unit; it would have ended after six years without a new vote | | Parliament briefing, 12 April 2024 |
| On 17 April 2024 the parliament voted to keep it and to raise it to 65 pence from 30 September 2024 | 88 to 28 on the price | parliament record S6M-12872: open it before giving the count |
| Forecast of 2016 (Sheffield): alcohol drunk; deaths a year in year 1, 5, 20 | 3.5% less; 58, 93 and 121 fewer | report of April 2016, points M6, M9 and table 4.15 |
| An older forecast of 2012, often quoted | 5.7% less, 60 fewer deaths in the first year | the same briefing |
| Observed, alcohol sold over three years, against England and Wales | 3.0% less (1.8 to 4.2) | Public Health Scotland, June 2023 |
| Observed, deaths caused only by alcohol, against England, May 2018 to December 2020 | 13.4% fewer (8.3 to 18.4), 156 a year (69 to 243); stays in hospital 4.1% fewer, but plausibly none (8.3% fewer to 0.3% more) | Wyper 2023, CC BY |

The first bill came in November 2009 and passed on 10 November 2010 (legislation.gov.uk; the briefing misprints the year). The forecast and the
observation do not count the same deaths over the same time: say so. In the raw numbers deaths **rose** in both
countries (`scotland.csv`): without the comparison the policy looks like a failure. Critics exist; name their point
fairly. **Dates:** until 29 June 2024 the 65 pence are decided and not yet in force; from 12 October they are.

By the end you can say what a health system is for, compare systems without a league table,
find where care leaks out, judge whether there are enough staff and money in the right places,
draw a feedback loop, read a policy with the policy triangle, explain why its time came, map
who can stop it, read documents and interviews with rigour, state a problem, weigh options in
the open, choose and build a simulation of the right kind, doubt it properly, choose when
nobody knows the future, see a policy through to the last door, and write it on two pages. The
papers are in [health-systems-references.md](health-systems-references.md).

- **Conflict.** The adviser wants an answer that fits on a line, and it keeps growing. The
  director wants something that can be bought and seen. The health officer asks whom it
  misses. Visits become the favourite, and every sum that favours them charges nothing for
  finding the people never told that their pressure is high.
- **Turn**, `robust`. In five futures visits have the smallest worst regret, and the doctor
  says the choice holds. The health officer asks who finds these people for nothing. At US$ 10
  more for each person visited, the worst regret is no longer smallest for visits. The turn
  comes between US$ 5 and US$ 6, and nobody knows the price.
- **After the turn** nobody gives the number for visits without the price beside it. The two
  pages print the missing cost, and the director now reads for price.
- **End**, `practice`. The council votes eight to one for a year of visits with four triggers.
  The director votes against, for a reason the adviser cannot fully answer. The decision and
  the dissent are written on the old plan, now out of its wrapper.

Part one ends knowing that the system pushes back, part two with what people said and how far
to trust it, part three with four options and no winner, part four with a winner that rests on
a price, part five with a decision.

**Cast.**

| Who | Does and wants | Trait | How they change |
|---|---|---|---|
| you | want to say what the numbers carry | plain; "we cannot tell" | learn to say what was left out |
| the adviser | wants one line for upstairs | quick, knows who will be angry, not cynical | from one number to two pages with the missing price on the first |
| the doctor | wants the patient not forgotten | short questions about real use | from "which is best" to "what have you assumed?" |
| the health officer | answers for those who never came | "Whose?", "Who was asked?" | from an unread table to a question that is heard |
| the director | wants something buildable | decisive, wants a count; sometimes right | from vans and ribbons to reading the price |
| the statistician | checks before believing | dry, asks for one picture or test | does not change |
| the records officer | wants the count to be right | brings files | writes down the dissent |
| the minister (late, `brief`) | wants to be told what to do | brisk | |
| a nurse of a far centre | wants to get through the day | "On Tuesdays I go" | speaks in `simulation`, `documents`, `implementation`, `brief` |

**Threads.**

| Thread | Planted | Paid |
|---|---|---|
| Finding the never told costs money and the sum charges nothing | `coverage`, without a signal; again in `tradeoffs`, `microsimulation`, `trust` | `robust` (the turn), `brief`, `practice` |
| The plan for blood pressure still in its wrapper | `policy` | `agenda`, `practice` |
| The health officer's table, never answered | `agenda` | `brief` |
| Nobody from the villages is asked | `actors`, `documents`, `problem` | `brief`, `practice` (left open and said) |
| The food makers nobody telephoned | `policy` | `robust`, `brief`, `practice` |
| Who will do the visits | `coverage`, `workforce`, `documents` | `implementation` |

**Fixed wording and shared facts.**

- The options, always by these names and in this order, are **carry on as now**, **free
  tablets**, **nurses and volunteers who visit** and **less salt in food**.
- "The call" is the ministry's, "the sum" the envelope calculation, "the model" `policy.R`,
  "the envelopes" the five futures, "the two pages" the brief. "Triggers" are defined in
  `robust` and linked afterwards.
- The province has 120 places of care (10 hospitals, 72 health centres), 10 districts and
  4,132 staff.
- Of 6,699 with high blood pressure, 1,781 were told, 1,419 treated, 620 controlled and 4,918
  never told.
- Visits reach 4,211 at US$ 58,954; tablets add 179 (US$ 38,352); salt reaches 20,399 (US$
  20,399). Over 40 runs the deaths put off are 59, 38 and 4 (visits, salt, tablets) and the
  years of life 720, 394 and 59. One run or ten gives 61, 38, 4, so each place says which.
- Carry on as now means 4,785 dead in 20 years in one run and 4,770 as the mean of 40.
- "Avoided" means put off beyond the 20 years, said once in each chapter that uses it.
- 498 nurses are in post and 465 needed, with 26 of 72 centres short; 41 left and 35 were
  hired in 2023.
- Every chapter says what is real, simulated or invented.

**The chapters.**

| Weight | Directory | Title | Shape | What happens | Ends on |
|---|---|---|---|---|---|
| 10 | `whole` | Nobody Runs It | A job arrives by telephone | The call, four options, "Who runs it?" One invented week | Whichever option wins, people must carry it out, and the minister cannot simply order them all |
| 20 | `performance` | Good, Compared to What? | A claim comes out smaller | A league table, then a small index of our own | A national figure cannot see the village |
| 30 | `coverage` | The Leaking Pipe | Something odd to explain | 9 of 100 get through. Five doors, effective coverage | Tablets cannot reach the untold; that nobody had time is so far only hearsay |
| 40 | `workforce` | Enough Nurses, Wrong Places | A number wanted | "We need more nurses." Work-based need, distance, task sharing | Enough nurses in the wrong places, with hours scarcest where visits would start |
| 50 | `money` | Follow the Money | Something odd to explain | Cotton wool in November. Pooling, purchasing, a formula | Print a formula's weights, and give every sum a release date |
| 60 | `feedback` | The Cure That Filled the Queue | A fault explained | An evening clinic and a longer queue. Loops | No fourth evening until somebody has counted who is outside |
| 70 | `policy` | The Law on the Shelf | A parcel opened | The plan in its wrapper, Scotland, the triangle | The policy is what the desks do and leave alone, and the plan stays on the table |
| 80 | `agenda` | Why Now? | A result nobody heard | A bus crash and strokes. Streams and frames | The health officer starts on one sentence on the back of the table |
| 90 | `actors` | Who Can Say No? | A job, to draw the map | Twenty names, one veto, conflict of interest | Visits lead thinly, partly on wishes known only at second hand |
| 100 | `documents` | What the Paper Says | A claim tested by two readers | "Nine in ten", and coding by hand | "Says who?" Not one village head |
| 110 | `problem` | The Right Problem | A draft repaired | A letter about vans; a problem sentence and dated criteria | No village head and nobody never told had a hand in the page |
| 120 | `tradeoffs` | Weigh It in the Open | Three readers, one sheet | Dominance, scores, three winners | On this sheet visits and salt cannot be parted |
| 130 | `simulation` | A Province in a Box | A drawing for a plan | "Try it on somebody else first." Which kind of model | Start with nurses over years, then the smallest model that can part the options |
| 140 | `stocks` | Water in the Bath | A result for somebody who wants a ribbon | A new school and halving the leaving | Keep the nurses, train more, expect nothing before year 5 |
| 150 | `queues` | The Eight O'Clock Queue | A claim tested by replay | The door in the rain, a third nurse, spread times | Try times first and count who keeps them; the third nurse stays as fallback |
| 160 | `microsimulation` | Twenty Thousand Lives, One at a Time | Two people want two numbers | "One number." "Whose?" | Two numbers for each option, a line on who gains, and the price not counted |
| 170 | `agents` | They Talk to Each Other | An old record, then a temptation | Hagelloch, boxes and agents, closing classes | "We chose the numbers" goes under the picture |
| 180 | `trust` | The Forecast and the Facts | A letter redrafted | "The model says." Checks, calibration, Scotland | A longer, truer letter, with nobody yet named to check it |
| 190 | `robust` | Good Enough in Every Future | A winner finds its price (the turn) | Five envelopes, regret, the finding priced | A year of visits with four triggers, the first a price that can be found out |
| 200 | `implementation` | The Nurse Decides | Two people, one rule | River and hill, the chain, decision space | The stopping rule would fail, so the plan changes first |
| 210 | `brief` | Two Pages for the Minister | A draft cut | No answer found on page one; three repairs | The minister turns back to the villages left out. "The council votes next week" |
| 220 | `practice` | The Vote | A vote | Eight hands up, one down, triggers, a year from now | The decision and the dissent on the old plan. The council does not know who was right |

**Anchors to keep.**

- `/lectures/health-systems/agents/#shake-everybody-together` (linked from `trust`).

**Dates.** Saturdays, with a pause for the course on health economics. A chapter speaks from its own date: nothing later is
called known. `documents` opens after the summer: one sentence says so.

**Notes on each chapter.**

What each one teaches, and with which data. The numbers are ours, to notice when yours differ.

- `whole` (`facilities`, simulated; `spending`, real): a **health system** as everybody and everything whose main purpose is
  health, and why its edge is a choice (is a road part of it? a mother? a shop that sells tablets?); follow one patient with
  high blood pressure through a week and count who touches the case; **functions** (governance, financing, resources, delivery) and
  **goals** (health, financial protection, responsive, with equity and efficiency across them) after the framework of 2022; the six **building blocks** of WHO (2007) as a list
  of parts and its critics: a list has no arrows; public, private, informal; the province: 120 places, 4,132 staff, 47% of them in ten
  hospitals. Information systems are in `digital-health/system`: link.
- `performance` (`systems`, `spending`, real): the ranking of WHO in 2000 and why it was given up; **input, process, output, outcome,
  goal**; what an indicator must be; build a small **composite index** of four services (vaccines, births with skilled help, tuberculosis cured,
  basic sanitation) for the 77 countries with all four in 2019: Indonesia is 49th by a geometric mean, 51st by a plain one, 25th by its worst
  service; ranks move by up to 30 places when the rule changes; money against results: Sri Lanka, Thailand, Vietnam and Indonesia in 2019
  (child deaths 7.2, 10.4, 20, 21.8 per 1,000 births), the United States; health is not made by care alone; the WHO index of
  service coverage in words. The shape of the spending curve is in `health-economics/scarcity`: link.
- `coverage` (`district`, `villages`, simulated): **access** has several doors (there, near, affordable, acceptable, good enough);
  **Tanahashi's** five steps and **effective coverage**; in the district 6,699 of 20,399 have high blood pressure, 26.6% of those have been told,
  21.2% are treated, 9.3% are controlled; treated: 14.7% of the poorest fifth, 29.1% of the richest; told: 30.8% within 2 km, 13.8% beyond 10 km;
  for each leak, which part of the system lets it happen and which option would touch it (**free tablets help only those already told**);
  quality: Kruk 2018, more people die of poor care than of no care, in their estimate for treatable causes. The national cascade is in
  `community-epidemiology/screening`, gaps by wealth in `community-epidemiology/inequality`: link.
- `workforce` (`staff`, `tasks`, simulated; `systems`, real): staff per 1,000 people says nothing about where or for what; **workload-based
  need** (WISN) by hand for one centre, then all 72: 21.6 minutes of nursing a patient, 300 days, a quarter more for other work,
  220 days of 7 hours a nurse: the province needs 465 nurses and has 498, yet 26 of 72 centres have too few; median of what
  they have against need: 1.43 within 40 km of the capital, 0.52 beyond 80 km; posts follow a rule, not work; leaving; what
  brings people to far places (WHO guideline 2021); **task sharing**. The pipeline over years is in `stocks`.
- `money` (`spending`, real; `facilities`, `district`): three functions, **raising, pooling, purchasing**, drawn as a river with
  branches; Indonesia 2022: US$ 127 a person, 33% out of pocket; budgets that arrive in October; **fragmentation** (small
  invented pools: the same money buys less protection); share a budget among ten districts by heads, by beds, by need (a **needs-based formula**, weights stated as
  ours) and see who wins; passive and strategic purchasing; earmarks. How insurance spreads risk and how clinics are paid
  are in `health-economics/insurance`; who carries the bill in `health-economics/equity`: link.
- `feedback` (small simulations, ours): a new evening clinic shortens the queue, the news spreads, the queue is back; **causal loop diagram** by hand:
  plus, minus, **reinforcing** and **balancing** loops, **delay**; a thermostat with a delay swings (simulate); **policy
  resistance** (Sterman 2006); nurses leave, the rest work more, more leave: a vicious circle with a tipping point (simulate); what is a
  **complex adaptive system** and why "best practice" does not travel; how to draw a loop with the people in it; where to push. Numbers over time with stocks and flows are in `stocks`.
- `policy` (Scotland; `tobacco` in one sentence at most): is it a policy if nobody does it? On paper, in the budget, at the desk; not deciding is
  a policy too; **instruments**: inform, pay, tax, forbid, provide, nudge, for one goal (less salt); the **policy cycle** and why nobody has seen one in
  the wild; the **policy triangle** (Walt and Gilson 1994): content, context, process, actors, worked through on Scotland; analysis **of** policy and
  analysis **for** policy: the two halves of this course.
- `agenda` (`systems`, real; Scotland): high blood pressure kills quietly, and the news is about a bus crash; **issue, problem, agenda**; Kingdon's three
  **streams** (problem, policy, politics) and the **window**; Shiffman and Smith's framework (actors, ideas, context, the issue itself); **framing**: the same number three ways; early deaths
  from chronic disease in Indonesia 25.9% in 2000 and 24.2% in 2019, child deaths 51.4 and 21.8; money from donors; Scotland 2007 to 2012 from the briefing; what an analyst may do and what is
  spin. Causal claims about attention are weak: say so.
- `actors` (`actors`, invented): interest, position, power, knowledge; how to do a **stakeholder analysis** step by step (Varvasovszky and Brugha 2000);
  a map of position by power; support weighted by power: tablets +33, visits +36, salt +23, and why such a sum misleads: one veto beats ten
  smiles; those with least power (people in far villages) gain most from visits; **forms of power** (deciding, keeping off the table, shaping
  wishes); strategies to change position, power, players or perception (after Reich); coalitions; **conflict of interest** (the tablet
  supplier); your own place at the table; keep such a table confidential; a small simulation: move uncertain positions and see how often each option keeps a majority.
- `documents` (`documents`, invented): "nine in ten centres visit patients", says the report, and the nurse says something else; what **qualitative** evidence can answer; choosing
  papers and people (purposive); **document analysis** by READ (Dalglish 2020); **coding** by hand: 30 extracts, seven codes; two readers agree on 22 of 30:
  why, and what agreement does and does not prove (kappa is in `psychological-statistics/reliability`: link); themes; compare sources (triangulation); **case study**; **reflexivity**; saturation and its critics;
  consent and small places where everybody is known; reporting (COREQ, SRQR).
- `problem` (`district`, `options`, simulated and invented): "too few nurses" is a solution in disguise; a **problem statement**: what, who, how many, since when, compared with
  what; **Bardach's** eight steps; causes: ask why until somebody can act; **control knobs** (Roberts and others); build a long list, then a short one;
  **carry on as now** is an option with consequences: without a policy 4,785 of the 20,399 die in 20 years in one run of the model (say it is from a later chapter, link);
  criteria chosen **before** the options are compared; who was not asked; a first sum on the back of an envelope for each option:
  helped people 179, 4,211 and 20,399; cost US$ 38,352, 58,954 and 20,399.
- `tradeoffs` (`options`, invented; rough sums only): the options table (rows criteria, columns options); an option worse on everything can go; rough
  effect as people times mm Hg: 1,611, 21,897, 19,719: visits and salt look alike; the criteria of **GRADE evidence to decision**; **multi-criteria analysis**: score, weigh, add;
  swing weights; change the weights and the winner changes (draw it); double counting; scores hide a price; who wins and who loses; a sum does not decide, people do.
  Priority scores for a district are in `community-epidemiology/report`, cost for each year of health in `health-economics/comparison`: link. The simulation comes later: do not give its results.
- `simulation` (small examples, ours): a flight simulator for a policy; what a **model** is for: predict, explain, compare, talk; draw it before you program it (**conceptual model**, with those who work there);
  ask three questions: do people differ, do they affect each other, does waiting matter? They lead to a **decision tree or cohort model, microsimulation, system dynamics, discrete-event simulation, agent-based model**; the
  same tiny problem done three ways (100 people, one risk): average, by lot, by lot with contact; when **not** to model; what data it takes;
  steps from question to report; combine models; good practice (ISPOR-SMDM 2012); SIMULATE (2015) helps to see whether a dynamic model is needed. The cohort model is in `health-economics/model`: link.
- `stocks` (`staff`, simulated): a bath with a tap and a drain; **stock, flow, delay**; **system dynamics**: nurses in training, in post, gone; start from the province (498 in post, 41 left and 35 were hired in 2023);
  a school that takes four years to give its first nurse; double the students or halve the leaving: which helps sooner, which more; add the vicious circle
  of `feedback`; small steps of time and what goes wrong when they are too large; people read stocks badly (Sterman); check: does it stay still when it should?
- `queues` (`mornings`, simulated): 20 mornings, 1,114 patients, two nurses, first come first served: 59 minutes of waiting on average, half wait over an
  hour; the average says two nurses are nearly enough: why there is a queue all the same (**variation**, everybody at eight); **discrete-event simulation**
  by hand for five patients, then the whole; first show that the model gives back the 59 minutes; a third nurse: 27; **two nurses and patients spread over the morning: 15**; those with blood pressure on
  their own day; people who go home; compare with the **formula for a simple queue** where it holds; what the shorter wait does to who comes (link `feedback`).
- `microsimulation` (`district`, simulated; `lifetable`, real): build `policy.R` step by step: people, a yearly lot, a policy, the difference; **static**
  (who would get it today) against **dynamic** (what becomes of them); one life by hand; **synthetic population**; the **same luck** in both worlds, and what happens without
  it (the scatter is about nine times wider for visits); in 40 runs over 20 years visits avoid 59 deaths (runs vary by about 9), salt 38, free tablets 4; years of life 720, 394, 59; who gains: the poorest fifth gets 25%, 22% and 14% of (add the years of all runs first, then divide: the mean of `try_option()`'s single shares gives tablets 17%)
  the years; visit the nearest villages first instead of the poorest and their share falls from 25% to 15% at the same number of deaths: **the average cannot see this**; the chance
  error of a model against the doubt about its inputs; compare with a cohort calculation in which everybody is average; what it leaves out. A death avoided here is a death put off beyond the 20 years: say it.
- `agents` (`measles`, real, Hagelloch 1861): first the **compartment model** (susceptible, infected, recovered) in ten lines and its even mixing; then children with a house and a class who meet:
  an **agent-based model** in base R (within a house, a class, the village; ill 8 to 13 days after infection); the curve, and why every run differs; **emergence**; close the classes when five are ill: nearly as many children fall ill, but it
  lasts about 1.4 times as long (52 and 72 days): what that would be worth, and to whom; show that with even mixing the agents give back the compartment model; **ODD** as a way to write a model down; agents who copy habits (salt, smoking) and why
  that is harder to check; when it is worth the trouble (Tracy 2018). Twelve children died: be plain and kind. The reproduction number is in `community-epidemiology/transmission`: link.
- `trust` (`scotland`, real; `measles`; `policy.R`): "The model says" is not an argument; **verification** (built right) and **validation** (built the right thing): faces, parts, against data, against the future (Eddy
  2012); **calibration**: fit the contact in houses and classes of the agent model to the real curve, several answers fit; forecast and facts in Scotland; raw deaths rose;
  a **sensitivity** picture for our model: visits at 3.2 mm Hg avoid 36 deaths and at 7.1 about 81 (40 runs); what we cannot check; openness, code, somebody else's eyes; models used as shields (Saltelli 2020); a
  model passport: ten questions for a minister to ask. Calibration of forecasts is in `time-series/scoring`, the comparison itself in `community-epidemiology/evaluation`: link.
- `robust` (`policy.R`, simulated): risk with known odds and **deep uncertainty**; five futures, deaths avoided (tablets, visits, salt): as hoped 4, 61, 38; nurses leave (reach 0.4) 4, 39, 38; the makers refuse (0.3 g) 4, 61, 11; the makers do twice as much (2 g) 4, 61, 77;
  visits work less well (3.2 mm Hg) 4, 38, 38 (means of 10 runs); **scenario**; **regret**: what we lose by not having known; worst regret 73, 15 and 51: visits; and when salt wins; the threshold in grams
  at which the choice turns; **robust** against best; plans that change (**signposts and triggers**): what to measure, when to switch; keep doors open; a pilot buys knowledge. Weighing by
  probability and the value of information are in `health-economics/uncertainty` and `bayesian-statistics/decisions`: link.
- `implementation` (`ghana`, real; `documents`, invented; a small simulation, ours): the **street-level bureaucrat** (Lipsky; nurses in South Africa, Walker and Gilson 2004): rules meet a queue; a **theory of change** as a chain
  of steps with an assumption at each; what is done against what was planned (**fidelity**), and changes that help; multiply the steps (invented shares): how 80% five times becomes 33%;
  Ghana: nurse-led care in a real trial, what had to be there; **CFIR** in plain words; **decision space** (Bossert 1998): who may decide what, in districts; what to watch: inputs, steps, outcomes, harm; process evaluation (MRC 2021); start small, learn, widen.
  The rollout in waves is in `digital-health/scale`, audit and feedback in `digital-health/learning`: link.
- `brief` (`policy.R`, `options`): the adviser has ten minutes; what a decision maker asks first; a **policy brief** (Lavis 2009): title, problem, options, what we know and how sure, what it takes; **write one**: ours, in full; the first
  version (nine pages, no answer) and its repair; numbers people can picture (59 of 4,785); show doubt without hiding behind it; **policy dialogue**; evidence is one voice among several
  (Cairney and Oliver 2017); honest broker or advocate; a plain-language version for the villages; what must not be left out: who paid, who gains, what we do not know. Charts for readers are in `data-visualization/audience`: link.
- `practice` (everything): the council votes: scene. The whole analysis in one pass, each step with its number and its chapter; visits, the poorest villages first, for a year, with triggers for
  a change to salt: one person votes against and has a point; a year later what would tell us; **twelve questions** of a good analysis; ten common mistakes (of this course); what the course left out (law, global health politics, general equilibrium, participatory
  methods in depth); which chapter for which trouble. It ends on the vote and on what we owe to people we will never
  meet.

**Do not repeat, link to it.** Cohort models, budgets, thresholds: `health-economics/model`, `budget`, `comparison`. Insurance, fees, payment, burden: `health-economics/insurance`, `demand`, `equity`. Priority scores: `community-epidemiology/report`.
Trials, before and after, carrying results over: `community-epidemiology/trial`, `evaluation`, `generalizability`, `time-series/intervention`. Reproduction number: `community-epidemiology/transmission`. Governance, scale and countries in the digital sense: `digital-health/governance`, `scale`,
`countries`. Causal diagrams (not causal loops): `causal-inference/diagrams`. Meta-analysis: `psychological-statistics/meta`. Each idea in bold above belongs to its chapter; elsewhere a sentence and a link. **`practice` is also a chapter of other courses, `evaluation` of two**: always link with the course.

**The results of `policy.R` that chapters share.** Load it with `source("../files/policy.R", chdir = TRUE)`, show the call and link to `microsimulation`. Use `try_option(option, s, seed)` for seeds 1 to 40 where a chapter gives
deaths avoided (`microsimulation`, `brief`, `practice`: 59, 38, 4), and 1 to 10 for the futures of `robust`. Before `microsimulation` a chapter uses `reach_of()` at most. Say where a result is reported: simulated people, invented prices, real death rates and trial effects.

### Names and order

- Name a directory for its topic, in lower case, without a number or the name of an
  institution. It becomes the address.
- A course's `_index.md` sets the order of its chapters. `params.parts` groups them
  under titles and names every chapter once, with its directory, the question
  it answers and its data; the build stops if one is missing or listed twice. A
  new chapter must be added there. Its title comes from its own front matter.
- Give a chapter a `weight` in the same order, in steps of 10. Courses are ordered
  by their `weight`.
- A new course also needs `subtitle` (and `coverNote` if its picture shows
  simulated data) in its `params`, and a cover: add it to `illustrations/covers.R`
  and run `mise run covers`. The introductions of `/lectures/` and of the course
  state how many courses and chapters there are: keep them right. The page
  `/lectures/` is the preface of all courses. It says how they are presented (the
  clinic, the folder, real and simulated data, no R needed, code and slides), so
  the introduction of a course does not say it again.
- Renaming a directory? Change its `dir` in `params.parts`, add its old address to
  `aliases`, and that address with `slide/` behind it.
- Prefer a link with the title of a chapter to "chapter 5". A number in the text is
  its place in the course, and only means something within that course.

## The data

Shared files, in `content/lectures/data/`. A chapter reads them as
`../../data/<file>`. A new file there asks for a new render of every chapter of every
course. A file that one course alone uses goes to `<course>/files/` instead.

### Real, simulated, invented

Some of our data are real and some are made up, and the reader must never take one
for the other. The page says which, so that the story does not have to stop for it.

**The data line.** Under its title every chapter page lists the data that its numbers
come from, each marked `real`, `simulated` (made by a program), `invented` (made up by
hand) or `part real`. The line is built from two places, and neither is the chapter's
text:

- `data/lectures/datasets.yaml` names every data set once, in words for the reader, with
  its `kind` (`real`, `simulated`, `invented`, or `mixed`, which shows as "part real" and
  whose name says which part is real). The key is the name of the file without its
  ending, or of the data set in its R package (`survexp-us` for `survexp.us`). Numbers
  typed into a chapter from a published source get an entry too. Write a name as it
  would follow "the numbers come from": who or what, how many, where, when.
- In the course's `_index.md`, each chapter under `params.parts` has a `data` list of those
  keys, in the order in which the chapter uses them. The build stops if the list is
  missing or names a key that the file does not have; a chapter with no data set writes
  `data: []`. What the chapter makes up itself goes beside it, as `simulated` or
  `invented`, in a few words: the town of a million people, the trials of a drug that
  does nothing, the patient whose record we need for an example. It shows on the line
  with "(this chapter only)". A number supposed in passing ("say 1 in 100") needs no
  entry, and neither do the doctor, the clinic and the scenes of the story.

```yaml
- dir: hypothesis
  question: "Before blaming cholesterol for chest pain, what must we check?"
  data: [heart]
  simulated: "a town around the clinic"
```

**In the text**, made-up data are named as made up in four places and nowhere else:

1. **Once in a course, inside the story**, where a made-up data set first appears. Tell
   it as part of what happens (the clinic has no trial, so we rehearse one on the
   computer with our patients' ages), and give the data set a name that carries the fact
   from then on: the rehearsal trial, the practice district. Later chapters use the name
   and do not explain it again.
2. **Where the chapter makes its own**, as a step of the method: we need to know the
   truth, so we let the computer make the patients. That sentence is the story, since it
   gives the reason for simulating, and it needs no second sentence to say that these
   are not our patients.
3. **In the caption** of every figure and table drawn from made-up data, in a word or
   two ("Simulated trial."). A figure travels without its page.
4. **Where a conclusion is drawn** that somebody could take for evidence: a simulated
   trial shows how to analyse a trial, and says nothing about whether exercise works.
   This is the caution about care, and it stays on the main path.

Take out everything else: "which is simulated" as a refrain, the bold type, the
sentence that says it again at the start of a section, "we invented that too". Do not
use "borrow" for data; say where the patients come from. On the slides, which have no
data line, say it on the slide where the data first appear.

Chapters written before this rule repeat the warning at the first use in every
chapter. Take the repeats out when you rewrite a chapter, and not before its `data`
line is right. Below and in the course outlines, "say so" means: declare it for the
data line and follow the four places above.

`heart.csv`: 303 real patients, UCI Heart Disease, Cleveland Clinic, collected in
the 1980s, CC BY 4.0, <https://doi.org/10.24432/C52P4X>. This is a widely shared
copy whose codes differ from the original.

| Column | Meaning |
|---|---|
| `age`, `sex` | years; 1 male, 0 female |
| `cp` | chest pain: 0 asymptomatic, 1 atypical angina, 2 non-anginal pain, 3 typical angina |
| `trestbps`, `chol` | resting blood pressure in mm Hg; cholesterol in mg/dL |
| `fbs` | fasting blood sugar above 120 mg/dL: 1 yes, 0 no |
| `restecg` | resting ECG: 1 normal, 2 ST-T abnormality, 0 probable left ventricular hypertrophy |
| `thalach` | highest heart rate reached in an exercise test |
| `exang` | chest pain (angina) brought on by exercise: 1 yes, 0 no |
| `oldpeak` | ST depression in the ECG caused by exercise, in mm; 0 or more, skewed |
| `slope` | slope of the ST segment at peak exercise: 0 down, 1 flat, 2 up |
| `ca` | major vessels coloured by fluoroscopy, 0 to 3; **4 means missing** (5 patients) |
| `thal` | 1 fixed defect, 2 normal, 3 reversible defect; **0 means missing** (2 patients) |
| `target` | **reversed**: 1 is *no* heart disease, 0 is heart disease, in all 303 rows |

One row appears twice (302 different rows). It stands where the original has another
patient, a woman of 60 with disease, who is missing from this copy.

The reversed `target` is the turn of the story, in chapter 5. **Chapters 2, 3 and 4
do not use, plot or explain it**; for an outcome they use `exang`. Chapter 5 finds
the fault and proves it. Every later chapter, in every course, starts from the
repaired label, in these words:

```r
# the label is reversed, see chapter 5
heart$disease <- heart$target == 0
```

`cleveland.csv`: the original UCI file (`processed.cleveland.data`) with a header.
`num` is the diagnosis: 0 none, 1 to 4 disease. The same patients but for that one, in another order.
Rows match on `age`, `sex`, `trestbps`, `chol`, `thalach` and `oldpeak`.

`followup.csv`: a **simulated** follow-up of 60 of these patients, made by
`followup.R`, for repeated measurements and counts. It is `simulated` on the data line of every chapter that uses it. Columns:
`patient` (row in `heart.csv`), `age`, `sex`, `sessions` (weekly exercise
sessions offered, 1 to 3), `chol_0`, `chol_3`, `chol_6` (month 0, 3, 6),
`breath_0`, `breath_3`, `breath_6` (breathlessness, 0 none to 4 severe),
`angina_0`, `angina_6` (chest pain in exercise), `visits` (unplanned visits in the
year). There is no comparison group, so it can never show that the programme works.

The chapters from `workflow` to `neural-networks` share one split, so that their results agree:

```r
heart <- unique(read.csv("../../data/heart.csv"))
heart$disease <- factor(heart$target == 0, labels = c("no", "yes")) # the label is reversed
heart <- heart[, c("disease", "age", "sex", "trestbps", "chol", "thalach", "exang", "oldpeak")]
set.seed(2020)
test_rows <- sample(nrow(heart), 90)
train <- heart[-test_rows, ]
test <- heart[test_rows, ]
```

### Data of the statistics course

`statistics.R` makes three files from open sources; the course borrows the rest from the
other courses, with the rules written there. Say in every chapter whose data it uses, and
say it when we add noise, hide values or invent a trial.

| File | Is |
|---|---|
| `hospitals.csv` | the three other hospitals of the Heart Disease data, 617 patients: `hospital` (`budapest` 294, `switzerland` 123, from Zurich and Basel, `longbeach` 200), then the columns and codes of `cleveland.csv` (not those of `heart.csv`: here `cp` 4 is asymptomatic, and `num` above 0 is disease). Same source, licence and DOI. Empty is missing. **A cholesterol of 0 is no measurement**: all of Switzerland and 49 in Long Beach; one blood pressure of 0 too. Nearly everybody in Switzerland (115 of 123) has disease |
| `nhefs.csv` | 1,629 US smokers of 25 to 74, examined in 1971 to 1975 and again in 1982: `quit` (1: stopped in between), `sex`, `race` (as the source has it), `age`, `education` (1 to 5, low to high), `cigarettes` a day, `years` of smoking, `exercise`, `active`, `height` (cm), `weight_71`, `weight_82`, `gain` (kg; missing for 63). National Center for Health Statistics, US government data, in the selection of Hernan and Robins. For statistics only: never try to find out who somebody is |
| `isis2.csv` | a **real** trial in 17,187 patients with a suspected heart attack: `streptokinase`, `aspirin` (1 given), `patients`, `deaths` (vascular, within five weeks). ISIS-2 (1988), <https://doi.org/10.1016/S0140-6736(88)92833-4>; two cells are in the abstract, two follow by subtraction |

### Data of the health economics course

`health-econ.R` downloads the real files; `trial.R` makes the simulated one. Raw data that
we may not pass on (the RAND experiment, the Vietnamese household survey) are not here.
RAND's published averages are cited from the paper instead.

`trial.csv`: a **simulated** trial of the 302 different patients, exercise programme or
usual care. It is `simulated` on the data line of every chapter that uses it. Only `patient`, `age`,
`sex` and `disease` are real. It says nothing about whether exercise works.

| Column | Meaning |
|---|---|
| `arm` | `programme` or `usual` |
| `eq_0`, `eq_6`, `eq_12` | EQ-5D-5L answers at 0, 6 and 12 months, five digits: mobility, self-care, usual activities, pain or discomfort, anxiety or depression; 1 no problems to 5 extreme. Empty: missing, or dead |
| `sessions`, `visits`, `nights`, `days_lost` | in the first year: supervised sessions, unplanned visits, nights in hospital, days of paid work lost |
| `event_month`, `event` | months until the first heart attack or death; 1 if it happened, 0 if follow-up ended first |
| `death_month`, `died` | the same for death |

Every chapter reads it, and turns it into QALYs and costs, in these words:

```r
trial <- read.csv("../../data/trial.csv", na.strings = "",
  colClasses = c(eq_0 = "character", eq_6 = "character",
                 eq_12 = "character")) # simulated
values <- read.csv("../../data/eq5d.csv")
utility <- function(answers) {
  loss <- sapply(1:5, function(d) {
    level <- as.integer(substr(answers, d, d))
    values$loss[5 * (d - 1) + level]
  })
  1 - rowSums(loss)
}
trial$u_0 <- utility(trial$eq_0)
trial$u_6 <- utility(trial$eq_6)
trial$u_12 <- utility(trial$eq_12)
# from death on, the utility is 0
trial$u_6[trial$died == 1 & trial$death_month < 6] <- 0
trial$u_12[trial$died == 1 & trial$death_month < 12] <- 0
trial$qaly <- with(trial, (u_0 + 2 * u_6 + u_12) / 4)
trial$cost <- with(trial, 4 * sessions + 15 * visits + 60 * nights)
```

| File | Is |
|---|---|
| `eq5d.csv` | what each answer takes off full health in Indonesia: `dimension`, `level`, `loss`. Purba and others (2017), hybrid model, CC BY-NC |
| `unit-costs.csv` | `item`, `unit`, `usd`, `source`. `tariff`: Indonesian hospital tariffs from Dewi and others (2024), CC BY, turned into dollars. `illustrative`: **invented by us; say so** |
| `model.R`, `model-inputs.csv` | the Markov model and its inputs: `run_model()`, `compare()`, `draw_inputs()`. The chapter `model` builds it in full; later ones load it with `source("../../data/model.R", chdir = TRUE)`, show the call and link there. `source` in the inputs says which are `assumed` |
| `lifetable.csv` | death rates per person-year in Indonesia in 2019: `sex` (both, female, male), `age` (start of the group), `m`. World Health Organization |
| `spending.csv` | 2010 to 2023, one row per country and year: `health_usd`, `health_ppp` (Int$), `health_gdp` (%), `oop` (% paid out of pocket), `gdp_usd`, `gdp_ppp` (Int$), `rate` (currency per US$), `ppp` (currency per Int$), `cpi` (2010 = 100), `life`; also `region`, `income`. World Bank, CC BY 4.0 |
| `meps.csv` | 2022, people in US households: `age`, `sex`, `insurance` (private, public, none), `poverty` (1 poor to 5 high income), `health` (1 excellent to 5 poor), `heart` (told of coronary heart disease; adults), `spending`, `paid` (by the family), `visits`, `admissions`, `weight`. Medical Expenditure Panel Survey HC-243, Agency for Healthcare Research and Quality. For statistics only: never try to find out who somebody is |
| `kenya.csv` | 2013, **households that sought care, not all households**, amounts for a year: `urban`, `insured`, `chronic`, `adults` (size in equivalent adults), `food`, `total` (all spending, health included), `health` (paid out of pocket), `weight`. Njagi and others, CC0, <https://doi.org/10.34894/XSS05Q>. **A few households have impossible amounts of millions**; find them, say what you did |
| `statin-model.csv` | the printed inputs of Dewi and others (2024), rupiah, CC BY: `name` (`RA_MI`: from resolved to heart attack), `age` where it depends on it, `value`, `se`. Only for `appraisal` |

### Data of the psychology course

`psychology.R` makes the real files from open sources; `therapy.R` makes the simulated one.
**Three groups of people, never mixed up:** the clinic's patients (`heart`, and simulated
in `therapy`), students (`mind`), and adults in the United States (`nhanes`). Say in every
chapter whose answers it uses.

`therapy.csv`: a **simulated** trial of the 302 different patients: counselling, or
friendly phone calls. It is `simulated` on the data line of every chapter that uses it. Only `patient`,
`age`, `sex` and `disease` are real. It says nothing about whether counselling works. One
row per patient and week, 0 to 12.

| Column | Meaning |
|---|---|
| `patient`, `age`, `sex`, `disease` | as in `heart.csv` (`sex` 1 male; `disease` 1 yes, repaired label) |
| `therapist` | 1 to 16; each sees patients of both arms |
| `arm` | `counselling` or `calls` |
| `travel` | minutes to the clinic, one way |
| `phq_screen`, `stress`, `insomnia` | before the trial: PHQ-9 one week before week 0; PSS-14; ISI |
| `week` | 0 to 12 |
| `attended` | 1 if the patient came to that week's session or took the call; empty in week 0 and after leaving |
| `phq` | PHQ-9 total that week, 0 to 27; empty after leaving |
| `avoid` | weeks 0, 6 and 12: avoiding activity for fear of the heart, 0 to 40. **An invented scale: say so** |

The truth behind it is written in `therapy.R`: 2.7 points at week 12, of which 1.5 through
avoidance; a hidden cause of both steps; leaving depends on the last score and on travel. A
chapter may open that script at its end, as `glm` does with `followup.R`.

`mind.csv`: 4,000 of 24,292 students who answered online in 2021, untidied. Su (2023),
CC BY 4.0, <https://doi.org/10.5281/zenodo.10423537>. Say "students"; describe them further
only from the paper of the dataset.

| Column | Meaning |
|---|---|
| `person`, `sex`, `age` | **ages from 1 to 99: some are impossible** |
| `phq1` to `phq9` | PHQ-9, depression, last two weeks, 0 not at all to 3 nearly every day: little interest, feeling down, sleep, tired, appetite, feeling a failure, concentration, slow or restless, better off dead or self-harm |
| `gad1` to `gad7` | GAD-7, anxiety, same answers: nervous, cannot stop worrying, worrying too much, trouble relaxing, restless, irritable, afraid |
| `isi1` to `isi7` | Insomnia Severity Index, 0 to 4: falling asleep, staying asleep, waking early, dissatisfied, interferes, noticeable, worried |
| `pss1` to `pss14` | Perceived Stress Scale, 14 items, stored as 1 never to 5 very often |
| `phq_sec`, `gad_sec`, `isi_sec`, `pss_sec` | median seconds for one question |

**The trap in `mind.csv`.** Seven stress items are worded positively (4, 5, 6, 7, 9, 10,
13, such as feeling confident) and must be reversed before adding. The file does not say
so, but **they are already reversed**: a high stored value always means more stress. The proof
is in the answers: among people who took their time, the two kinds of item rise together
and rise with the PHQ-9. Among people faster than a second a question the two kinds go in
opposite directions, because they pressed the same button for every sentence. Reverse them
again and stress no longer correlates with anything. `constructs` shows this. Every later
chapter cleans in these words:

```r
mind <- read.csv("../../data/mind.csv")
# seven stress items are stored reversed, see "You Cannot Weigh Sadness"
pressed <- mind[paste0("pss", 1:14)]
turned <- c(4, 5, 6, 7, 9, 10, 13)
pressed[turned] <- 6 - pressed[turned]
same_button <- apply(pressed, 1, function(x) length(unique(x)) == 1)
too_fast <- mind$phq_sec < 1 | mind$pss_sec < 1
mind <- mind[mind$age >= 18 & mind$age <= 60 &
               !same_button & !too_fast, ]
mind$phq <- rowSums(mind[paste0("phq", 1:9)])
mind$gad <- rowSums(mind[paste0("gad", 1:7)])
mind$isi <- rowSums(mind[paste0("isi", 1:7)])
mind$stress <- rowSums(mind[paste0("pss", 1:14)]) - 14 # 0 to 56
```

**Item 12 of the stress scale stands apart**: it asks about thinking of things one has to
accomplish, and does not go with the other 13 (-0.08 after cleaning). It stays in the sum,
as published.

`efa` looks at one half and `cfa` and `sem` test on the other:

```r
set.seed(2020)
half <- sample(nrow(mind), floor(nrow(mind) / 2))
explore <- mind[half, ]
confirm <- mind[-half, ]
```

In `sem`, stress is measured by the items worded negatively that behave: `pss1`, `pss2`,
`pss3`, `pss8`, `pss11`, `pss14`; the chapter says why.

| File | Is |
|---|---|
| `nhanes.csv` | 5,054 US adults, 2005 to 2018 and 2021 to 2023: `person`, `cycle`, `age` (80 means 80 or older), `sex`, `heart` (1: ever told of coronary heart disease or a heart attack), `phq1` to `phq9` as above, asked by an interviewer. All 2,527 with a heart condition and as many others **matched on sex and age**, so it is no picture of the population: no prevalence from it. National Center for Health Statistics, US government data. For statistics only: never try to find out who somebody is |
| `insomnia.csv` | severity of insomnia after treatment: `study`, `year`, `therapy` (`cbt`, `bt` behavioural, `ct` cognitive or third wave, `re` relaxation), `control` (`wl` waiting list, `nt` nothing, `plb` placebo or attention, `pe` education), `instrument`, `format`, `rob` (risk of bias), `n_therapy`, `n_control`, `g` (positive: therapy better), `se`. Some studies have several rows. Metapsy, `insomnia-psyctr` 26.0.0, <https://doi.org/10.5281/zenodo.23977512>, Open Data Commons Attribution License. **A few values of `g` are extreme** (from -1.6 to 4.8); find them, say what you did |
| `beatblues.csv` | 100 patients of a **real** trial of a computerised CBT program: `patient`, `drug`, `episode`, `treatment` (`program`, `usual`), `bdi_0`, `bdi_2`, `bdi_3`, `bdi_5`, `bdi_8` (Beck Depression Inventory at that month; 48 are missing at 8). Proudfoot and others (2003), from the R package HSAUR3, GPL-2 |
| `words.csv` | 25 people decide whether 600 strings are words: `person`, `item`, `stimulus` (word, nonword), `frequency`, `density` (how many look-alikes), `length` in letters, `rt` in seconds, `correct`. Freeman and others (2010), from the R package afex, GPL |
| `diagnoses.csv` | 30 patients, `rater1` to `rater6`: Depression, Personality Disorder, Schizophrenia, Neurosis, Other. Fleiss (1971), from the R package irr, GPL. The raters differ from patient to patient, and the labels are those of 1971 |

### Data of the community epidemiology course

`comm-epid.R` makes the real files from open sources; `district.R` makes the simulated
ones. **Four kinds of people, never mixed up:** the clinic's patients (`heart`), adults in
the United States (`bp`, `cohort`, `meps`), people of other real places and times
(`dengue`, `ghana`, `oswego`, `measles`, `deaths`, `population`), and the people of a
district that does not exist. Say in every chapter whose data it uses.

**The district is simulated**, and its files say so on the data line of every chapter
that uses them. The truth is written in
`district.R`; a chapter may open that script at its end. Its levels of hypertension and
care are set near the Indonesian survey of 2023. It is no evidence about Indonesia.

| File | Is |
|---|---|
| `villages.csv` | **simulated**, 96 villages: `village`, `centre` (1 to 8, the health centre), `urban`, `distance` (km to the centre), `households`, `adults`, `people` (all ages) |
| `district.csv` | **simulated**, all 20,399 adults, which no real district has: `person`, `household`, `village`, `sex`, `age`, `wealth` (1 poorest fifth to 5), `smoker`, `sbp`, `dbp` (mm Hg), `told` (ever told of high blood pressure), `treated` |
| `children.csv` | **simulated**, all 1,304 children of 1 to 4 years (12 to 59 months): `child`, `household`, `village`, `wealth`, `school` (years, of the mother), `vaccinated` (all basic vaccines) |
| `forms.csv` | **simulated**, a survey of 30 villages by 12 households as it came from the field, each form typed in twice (`entry` 1 and 2): `form`, `village`, `worker`, `date`, `birth_year`, `age`, `sex`, `smoker`, `height` (cm), `weight` (kg), `sbp1`, `sbp2`, `dbp1`, `dbp2`, `told`, `treated` (9: does not know). **Full of planted faults**; the list is in `district.R`. Only `fieldwork` uses it |
| `reports.csv` | **simulated**, watery diarrhoea by health centre for 156 weeks from 3 January 2022: `week`, `centre`, `monday`, `sent`, `on_time`, `cases` (**empty when no report was sent**, which is not zero). Two planted outbreaks: centre 5, weeks 60 to 64; centre 2, weeks 121 to 124. Centre 7 is often silent |
| `cases.csv` | **simulated**, the 5,387 patients behind those reports, silent weeks included: `case`, `centre`, `village`, `age`, `sex`, `onset`, `visit`, `reported` (dates) |
| `smokefree.csv` | **simulated**, 72 months from January 2018 in two large cities, which are not the district: `city` (`capital`, `neighbour`), `month`, `date`, `people`, `attacks` (admissions for a heart attack), `rule` (1 from January 2021 in the capital) |
| `bp.csv` | 5,533 US adults of 18 and over examined in 2017 and 2018: `person`, `age` (80 means 80 or older), `sex`, `sbp`, `dbp` (mean of up to four readings), `told`, `treated`, `bmi`, `stratum`, `psu`, `weight`. Some have no reading. NHANES, National Center for Health Statistics, US government data. For statistics only: never try to find out who somebody is |
| `cohort.csv` | 9,670 US adults of 40 to 79 examined in 2005 to 2010 and followed to the end of 2019: `year`, `age`, `sex`, `income` (family income over the poverty line, 5 is 5 or more), `sbp`, `dbp`, `treated`, `bmi`, `diabetes`, `smoking` (never, former, current), `heart` (had coronary heart disease or a heart attack at the start), `months` of follow-up, `died`, `heart_death`, `stratum`, `psu`, `weight`. NHANES with the public linked mortality file, in which a few deaths are altered to protect people. Our analyses are not weighted: they speak of these people, not of the US. Same rule on privacy |
| `dengue.csv` | reported dengue in 33 provinces of Indonesia, by month, 2015 to 2024: `province`, `island`, `year`, `month`, `cases`, `population` (**of 2016, the last year of the source**), `column`, `row` (place on a map of tiles, our own drawing). OpenDengue 1.4, CC BY 4.0, <https://doi.org/10.6084/m9.figshare.24259573>; population from the World Bank, CC BY 4.0. **February 2016 and September 2020 are missing everywhere** (empty). Later splits of provinces are added up again; North Kalimantan is within East Kalimantan. Some zeros may be unsent reports: December 2016, Bali in December 2019, North Sulawesi from April to December 2015 |
| `deaths.csv` | Indonesia and Japan, 2019: `country`, `age` (start of the group, 80 is 80 and over), `people` (World Bank, CC BY 4.0), `rate` (deaths per person-year, from the life tables of the World Health Organization; at 80 and over it is somewhat too high), `standard` (WHO world standard population, %). The people and the rates come from two sources that do not agree exactly, so our crude rates (6.7 and 12.4) are near the published ones (Indonesia 7.6, Japan 11.2 per 1,000), not equal to them |
| `population.csv` | people by `country` (IDN, USA), `sex` and `age` group in 2023. World Bank, CC BY 4.0 |
| `ghana.csv` | a **real** cluster randomised trial: 757 patients with uncontrolled hypertension in 32 health centres: `person`, `centre`, `arm` (`insurance`: health insurance; `nurses`: insurance and nurse-led care), `urban`, `doctors`, `nurses` (staff of the centre), `age`, `sex`, `literate`, `sbp_0`, `dbp_0`, `sbp_6`, `sbp_12`, `dbp_12`. 115 have no pressure at 12 months. Ogedegbe and others (2018), CC0, <https://zenodo.org/records/4949370> |
| `oswego.csv` | 75 guests of a church supper, 18 April 1940, Oswego County, New York: `person`, `age`, `sex`, `meal` (time, known for 27), `ill`, `onset`, and 1 or 0 for each of 14 dishes. From the R package epitools, GPL |
| `measles.csv` | 188 children with measles in Hagelloch, Germany, 1861: `case`, `infector` (the likely source), `prodrome` (first symptoms), `rash`, `death` (dates; empty if the child lived), `age`, `sex`, `family`, `class` (`preschool`, `first`, `second`), `x`, `y` (the house, metres). Pfeilsticker (1863) and Oesterle (1992), from the R package outbreaks, GPL |

**Hypertension means the same everywhere in this course**: a mean pressure of 140/90 mm Hg
or higher, or ever told, or under treatment. It is the definition of the Indonesian paper.

```r
district <- read.csv("../../data/district.csv") # simulated
district$high <- with(district,
  sbp >= 140 | dbp >= 90 | told == 1 | treated == 1)
```

In `bp.csv` some readings and answers are missing. For the US figure of 20 and over and
its reweighting:

```r
bp <- read.csv("../../data/bp.csv")
bp <- bp[bp$age >= 20 & !is.na(bp$sbp), ]
bp$high <- with(bp, sbp >= 140 | (!is.na(dbp) & dbp >= 90) |
                      told %in% 1 | treated %in% 1)
```

Every chapter that uses the cohort starts in these words:

```r
cohort <- read.csv("../../data/cohort.csv")
cohort <- cohort[!is.na(cohort$sbp) & !is.na(cohort$dbp) &
                   !is.na(cohort$treated), ]
cohort$high <- with(cohort, sbp >= 140 | dbp >= 90 | treated == 1)
# dead within 9 years of the examination
cohort$dead <- cohort$died == 1 & cohort$months <= 108
```

Here `told` is not in the file, so `high` counts those treated and those measured high.
25 of these people who were alive at the end were followed for less than 108 months; they count as
alive in `dead`, and the chapter says so once.

### Data of the course on health informatics

Its own files are in `content/lectures/interoperability/files/`, read as
`../files/<file>`; the shared ones as `../../data/<file>`, with the rules written above.
`exchange.R` makes the simulated files, `standards.R` the others.

The simulated files are `simulated` on the data line of every chapter that uses them. Nobody in them exists,
the names are put together by lot, and the identity numbers begin with 99, which no real one
does. The truth is written in `exchange.R`; a chapter may open that script at its end.

| File | Is |
|---|---|
| `registers.csv` | **simulated**, 1,106 records of 573 adults of the invented district: `record`, `register` (`clinic`, `centre`, `laboratory`), `name`, `born` (as typed), `sex`, `village`, `number` (identity number, 16 digits; often empty), `person` (**the truth**: the person in `district.csv`; no real register has it). Read `number` as text. Faults: other spellings, swapped letters, day and month turned, years off, 1 January for "not known", villages after a move, borrowed numbers, twins |
| `catalogue.csv` | **simulated**, the test lists of three laboratories: `laboratory` (`hospital`, `private`, `centre`), `code` and `name` as used there, `unit`, `low`, `high` (usual range), `loinc` (**the truth**) |
| `results.csv` | **simulated**, 2,343 results of 2023: `result`, `sample` (one tube of blood), `record` (in the register of the laboratory), `date`, `laboratory`, `code`, `value`, `unit` (46 are empty). 60 tubes went to all three. **In March the private laboratory's cholesterol is in mg/dL and says mmol/L** |
| `access.csv` | **simulated**, 3,903 openings of records at the clinic in 90 days: `entry`, `time`, `user`, `role`, `record`, `treating` (1 in the care team), `reason` (often empty). Record 77 is the well-known patient, `u20` the curious nurse, `u45` the shared account |
| `terms.csv` | **real**, 85 codes: `system` (`snomed`, `loinc`, `icd10`, `ucum`), `code`, `display`, `version`, `parent` (SNOMED CT: the nearest wider concepts on this list, separated by a space; **our selection, steps between are left out**), and the parts of a LOINC name. Read `code` as text. From tx.fhir.org, December 2026: SNOMED CT International 2026-07-01, LOINC 2.83, ICD-10 2019, UCUM 2.2. The licences are in [interoperability-references.md](interoperability-references.md) |
| `bundle.json` | one **synthetic** patient as FHIR R4 resources, cut from the Synthea sample of 18 December 2026: Patient, 5 Encounters, 2 Conditions, 5 Observations, a MedicationRequest. Apache License 2.0, <https://doi.org/10.1093/jamia/ocx079>. Nobody real |

### Data of the course on digital health

Its own files are in `content/lectures/digital-health/files/`, read as `../files/<file>`; the shared ones as
`../../data/<file>`, with the rules written above. `province.R` makes the simulated files, `sources.R` the real ones.

The simulated files are `simulated`, and the invented ones `invented`, on the data line of every chapter that uses them. The province does not exist. The truth is written in `province.R`; a chapter may open that script at its end.

| File | Is |
|---|---|
| `apps.csv` | **invented by hand**, 40 programs: `app`, `what`, `user` (people, health workers, managers, data services), `problem` (empty: none named), `own_list` (1 keeps a patient list of its own), `until` (year its money ends, empty: none named), `downloads`, `active` (people who used it last month) |
| `facilities.csv` | **simulated**, 120 places at the end of 2023: `facility`, `kind` (health centre 72, clinic 38, hospital 10), `district` (1 to 10), `urban`, `km` (to the capital), `power` (hours of mains a day), `backup` (none, generator, solar), `network` (none, mobile, fixed), `online` (% of opening hours with a line), `staff`, `trained`, `technician` (1 on site), `computers`, `working`, `visits` (a day), `record` (paper, program), `reports` (separate programs that want numbers). Rows 1 to 8 are the health centres of the epidemiology course |
| `lists.csv` | **simulated**, 306 rows: `list` (`ministry`, `insurer`, `vaccines`), `code`, `name`, `kind`, `district`, `checked` (year), `facility` (**the truth**; from 901 on a place that has closed; no real list has it). Read `code` as text. Faults: other spellings, capitals, four entered twice, five in a wrong district, closed ones, places missing |
| `load.csv` | **simulated**, requests to the platform for each hour of 2023: `date`, `hour` (0 to 23), `requests` |
| `releases.csv` | **simulated**, 60 changes in 2023: `release`, `date`, `size`, `urgent`, `tried` (on a copy first), `failed`, `undone` (taken back) |
| `outages.csv` | **simulated**, 44 stops in 2023: `outage`, `date`, `hour`, `cause`, `minutes`, `noticed` (minutes until the team knew), `told_by`, `release` (if an update did it) |
| `rollout.csv` | **simulated**, 120 places by 24 months from January 2022: `facility`, `month`, `wave` (1 is the pilot), `connected`, `visits`, `sent` (visits that reached the platform), `complete` (of those, with every field), `calls` for help. Empty while not connected, which is not zero. Five places never join |
| `costs.csv` | **invented**, US$ of 2023: `item`, `when` (start, year), `per` (platform, facility), `amount`. Take 120 places |
| `permits.csv` | **simulated**, 240 requests to an invented data office, 2023 and 2024: `request`, `received`, `applicant`, `purpose`, `sources` (number of registers), `complete`, `decided`, `decision`, `opened` (first day of use; empty if not granted **or still waiting at the end of 2024**), `fee` (euros) |
| `online.csv` | **real**, 37 European countries and the European Union (`EU`), 2020 and 2022: `code`, `country`, `year`, `group` (everybody, three levels of education, four of age), and the % of people aged 16 to 74 who in the last three months looked at their health `record` online, looked for health `information`, used another health `service` online instead of going there. Some are empty. Eurostat, table isoc_ci_ac_i, CC BY 4.0, <https://ec.europa.eu/eurostat/databrowser/view/isoc_ci_ac_i/>. Answers to a survey; some jumps between the years are too large to be true change (Albania 2% to 30%) |
| `connect.csv` | **real**, countries by year, 2015 to 2022: `code`, `country`, `year`, `internet` (% of people who use it), `electricity` (% with access), `mobile` (subscriptions per 100 people). World Bank, World Development Indicators, CC BY 4.0. Joins `spending.csv` (region, income) by `code` |
| `breaches.csv` | **real**, 5,884 breaches of health records of 500 or more people reported in the United States, 2010 to 2023: `year` (of the report), `kind` (hacking, theft or loss, wrong eyes, other), `place`, `holder` (care provider, insurer, supplier, other), `people`. Office for Civil Rights, US Department of Health and Human Services, US government data, through <https://datahub.io/core/us-health-data-breaches>. **We left out the names of organisations: do not look them up from the numbers.** Our groups: "wrong eyes" is unauthorised access or disclosure |

### Data of the course on health systems

Its own files are in `content/lectures/health-systems/files/`, read as `../files/<file>`; the shared ones as
`../../data/<file>`, those of digital health as `../../digital-health/files/<file>`, with the rules written above.
`system.R` makes the simulated files, `sources.R` the real ones; the invented ones were typed by hand.

Simulated files are `simulated`, and invented ones `invented`, on the data line of every chapter that uses them. The truth is written in `system.R` and
`policy.R`; a chapter may open them at its end.

| File | Is |
|---|---|
| `options.csv` | **invented prices, sourced or assumed effects**: `option` (none, tablets, visits, salt), `name`, `who`, `effect` with `unit`, `low`, `high`, `effect_source`, `cost` (US$) `per`, `cost_source` |
| `policy.R` | the microsimulation of the **simulated** district: `settings`, `reach_of()`, `follow()`, `years_lived()`, `try_option()` |
| `staff.csv` | **simulated**, nurses at 72 health centres, end of 2023: `facility` (as in `facilities.csv`), `district`, `km`, `visits` (a day), `posts`, `filled`, `left`, `hired` (in 2023) |
| `tasks.csv` | **invented**, five tasks of a nurse: `task`, `share` (of patients), `minutes` |
| `mornings.csv` | **simulated**, 1,114 patients on 20 mornings at one health centre with two nurses: `morning`, `patient`, `kind`, `arrived`, `began` (minutes after 8 o'clock; before it is negative), `minutes` (with the nurse). Waiting counts from 8 o'clock or from arrival, whichever is later |
| `actors.csv` | **invented**, 20 actors: `actor`, `group`, `interest`, position on `tablets`, `visits`, `salt` (-2 against to 2 for), `power` (1 to 5), `knows` (of the plan) |
| `documents.csv` | **invented**, 30 extracts: `extract`, `source`, `kind`, `year`, `text`, `reader_a`, `reader_b` (codes: promise, money, staff, power, trust, fairness, blame) |
| `systems.csv` | **real**, 193 countries by year, 2000 to 2023, many blanks: `people`, `old` (% of 65 and over), `doctors`, `nurses` (with midwives), `beds` (each per 1,000), `vaccinated` (% of children, diphtheria, tetanus and whooping cough), `births` (% with skilled help), `tuberculosis` (% recorded as treated with success; **low values in rich countries are mostly patients without a recorded result**, France 12 in 2019), `sanitation` (% with at least basic), `child` (deaths under 5 per 1,000 births), `mother` (deaths per 100,000 births, an estimate), `early` (% who die between 30 and 70 of four chronic diseases), `public_gdp` (public health spending, % of GDP), `external` (% of health spending from abroad). World Bank, World Development Indicators, CC BY 4.0. Joins `spending.csv` by `code` and `year` |
| `scotland.csv` | **real**, deaths caused only by alcohol, registered 2001 to 2021: `place` (England, Scotland, Wales), `year`, `deaths`, `rate` (per 100,000, age-standardised), `low`, `high`. Office for National Statistics, Open Government Licence v3.0, <https://www.ons.gov.uk/peoplepopulationandcommunity/healthandsocialcare/causesofdeath/datasets/alcoholspecificdeathsintheukmaindataset> |

### Data of the courses on time series, survival, causal inference and Bayesian statistics

`courses.R` makes the real files from open sources; `clinic.R` makes the simulated one. They
borrow the rest from the other courses, with the rules written there. Say in every chapter
whose data it uses, and say it when we add noise, hide values or invent a trial.

| File | Is |
|---|---|
| `climate.csv` | 33 provinces of `dengue.csv` by month, 2014 to 2024: `province`, `year`, `month`, `rain` (mm a day), `temperature` (°C), at one point, the largest city; `nino` (Oceanic Niño Index, °C, the same for all provinces; from 0.5 up is El Niño weather). Rain and temperature come from a weather model fed with observations, not from gauges. NASA Langley Research Center, POWER project, <https://power.larc.nasa.gov/>, fetched in December 2026; index from the NOAA Climate Prediction Center. US government data |
| `weekly-deaths.csv` | deaths in the United States by week, January 2014 to 16 September 2023: `year` and `week` (**2014 and 2020 have 53 weeks**), `ending` (the Saturday), `all`, `heart`, `stroke`, `cancer`, `influenza` (and pneumonia), `covid` (as underlying cause). Final to 2019, **provisional after, and the last weeks are far from complete** as of 27 September 2023. National Center for Health Statistics, public domain, <https://data.cdc.gov/> 3yf8-kanr and muzy-jte6 |
| `chicago.csv` | Chicago by day, 1987 to 2000: `date`, `deaths` (all ages), `temperature` (°C), `pm10` and `ozone` (differences from their usual level; `pm10` is missing on some days). National Morbidity, Mortality, and Air Pollution Study, from the R package gamair, GPL |
| `tobacco.csv` | 50 US states and the District of Columbia, 1970 to 2019: `state`, `year`, `packs` sold per head, `price` of a pack and state `tax` on it, in US$ of that year. Sold in the state, not smoked by its people: some is bought across the border. Orzechowski and Walker, *The Tax Burden on Tobacco*, through the CDC, ODC-By, <https://data.cdc.gov/> 7nwe-3aj9 |
| `donors.csv` | 27 US states (one is the District of Columbia), six quarters from the end of 2010: `state`, `period` (1 to 6), `quarter`, `rate` (share of people who register as organ donors when they get a driving licence). California changed the question in period 4. Kessler and Roth (2014), <https://doi.org/10.3386/w20378>, from the R package causaldata, MIT |
| `jobs.csv` | `source` (`trial` 445 people, `survey` 15,992), `training` (1 given; only in the trial), `age`, `school` (years), `black`, `hispanic`, `married`, `no_degree`, `pay_74`, `pay_75`, `pay_78` (US$ a year; many zeros). The National Supported Work Demonstration as selected by Dehejia and Wahba (1999), <https://doi.org/10.1080/01621459.1999.10473858>, and the Current Population Survey; from causaldata, MIT |
| `vitamin-a.csv` | a **real** trial in 450 villages of Aceh: `offered`, `received`, `children`, `deaths` within a year. Counts published by Sommer and Zeger (1991), <https://doi.org/10.1002/sim.4780100110>; we compared them with the Stan case study that reprints them, not with the paper itself |
| `clinic.csv` | **simulated**, 2,500 patients with high blood pressure at visits every three months for three years: `patient`, `visit` (0 to 11), `age`, `female`, `smoker`, `diabetes`, `pressure` (mm Hg, at the visit), `medicine` (1 from the visit at which it starts; never stopped), `event` (heart attack or stroke before the next visit), `left` (stopped coming). Nobody in it exists. The truth is in `clinic.R`: with the medicine from the first visit 8.9% have an event within three years, without it 17.3% |

`clinic.csv` is `simulated` on the data line of every chapter that uses it. It says nothing about any medicine.

Data sets inside R packages (`survival`, `metadat`, base R) are read from there, not copied.
Give the study behind each, from the help page of the package.

## Text

- Short paragraphs, plain words, short sentences, but not all of one length. Dry humour is welcome,
  exclamation marks are not. No dashes as punctuation, no "Example, please?", no
  lists of definitions.
- Headings say what happens ("The average lies"), at level `##`.
- The idea comes first, then its name, in bold, with a plain explanation. A term
  from an earlier chapter is explained again in a few words, with a link, since a
  reader may start anywhere. Keep one name for one thing.
- Column names, functions, packages and codes stay in the code. Write
  "cholesterol", not `chol`, and "atypical angina", not "code 1". This holds for
  table headers, axes, legends, captions and alt text too.
- Never refer to a printout or to code: nothing like "the output shows", "in the
  second column" or "we ask `R`".
- Numbers carry their unit and are rounded as a person would say them.
- Rewriting a chapter? Keep its title, address, data and results, its place in
  the story of its course, and the headings that other chapters link to
  (`grep -rn '<course>/<chapter>/#' content/lectures`). Keep covering what it
  covers, unless that is wrong. Make the `description` in its
  front matter plain too: search results and tag pages show it.
- Dramatise the clinic, never the patients: invent no facts about real people.
- State history, medicine or literature only when certain of it. Cite no source
  you have not checked, and cite research in a footnote with its DOI. No pictures
  or videos from other sites.
- Link to another chapter as `/lectures/<course>/<directory>/`. Do not end on a
  link to the next one: the page adds "Chapter 3 of 10" and the cards to the
  previous and next chapter by itself.

### What reads as written by a machine

A reader notices these habits within a page and stops trusting the voice. Each has
a plain cure.

- **The colon that delivers.** "Shoes do not teach reading: age does both." A colon
  goes before a list, a quotation or a sum. It does not announce a reveal, a
  definition or a second half of a thought: write two sentences, or join them with
  the word that says how they connect (because, so, but, which). At most 4 colons
  for each 1,000 words of the main path. Count them with the command under "Two
  layers", ending in `sed -E 's/(Figure|Table)[^0-9:]+[0-9]+://g' | grep -oE ':( |$)' |
  wc -l` in place of the last line. The labels "Figure 1:" and "Table 1:" do not
  count.
- **"X, not Y".** "The claim is about averages, not every person." Say what the
  thing is. Deny something only where a reader would really assume it, as with the
  p-value, and then in a sentence of its own. The same holds for "not X but Y" and
  for "is not A; it is B".
- **The maxim.** "A centre without a spread is half an answer." A short sentence
  that stands alone and sounds like a proverb is cut, or becomes a sentence about
  our patients. A takeaway box states what the chapter found, in the words of the
  chapter.
- **The question as a bridge.** "So what would pull the two curves apart?" A
  question belongs to somebody in the story who wants the answer. It does not close
  a section in order to open the next, and it is not repeated as the first line of
  the next chapter.
- **The signal.** "Remember that. It will matter later." "Hold that thought." "A
  box further down says why." Plant a thing by telling it, and let a folded box be
  found: a sentence that points at one must make sense while the box stays shut.
- **The refrain.** A heading, a sentence or a frame that returns in every chapter:
  "What we tell the doctor", "Plausible values run from", "would turn up in", "The
  same people, twice", the list of what a test takes for granted. Say a recurring
  thing in the words that the place needs. The rules under "Statistics" fix what
  must be said, never the wording.
- **The term explained again.** Explain a term once in a chapter, in the sentence
  that first needs it. A term from an earlier chapter gets a few words and a link
  there, and nothing after that.
- **The riddle.** "No difference fits, and so does a difference of 15." A short
  sentence is no use if the reader has to solve it. A sentence with a number says
  what the number counts, and a row of numbers says which of them is the answer.
- **Threes.** Three examples, three adjectives, three short sentences in a row,
  because three sounds finished. Use as many as there are.
- **The paragraph of one line.** Now and then, for a turn in the story. As a habit
  it reads as a drum roll.

## Statistics

- A p-value is the probability of data at least this extreme *if the null
  hypothesis is true*. It is never the probability that a hypothesis is true.
  Never give one bare. Say what it counts, as in "if there were no difference at
  all, a gap this large would turn up in about 3 studies in 100 (p = 0.03)".
- We fail to reject a null hypothesis; we never accept or prove it.
- Report an effect with its confidence interval, not a p-value alone. Where a
  chapter first gives an interval, say what it is: the values that the data leave
  plausible, as in "plausible values run from A to B (a 95% confidence interval)".
  After that "(95% interval A to B)" is enough.
- These two rules fix what is said. The quoted sentences are examples and are not
  to be repeated word for word from chapter to chapter.
- Not significant is not "no difference". A significant association is not a cause.
- State what a test assumes, and check it, before using it. On the main path, one
  sentence says what the test takes for granted; the check goes into "Going
  deeper". An assumption that fails and changes the answer is part of the story.

## Components

Quarto computes, Hugo designs. In `index.qmd` you write Markdown, chunks and
fenced divs (`:::`), never HTML or shortcodes. The looks are in
`layouts/_partials/lectures/`.

| Written as | Reader sees | How many in a chapter |
|---|---|---|
| any chunk that shows code | nothing in place: see "Where the code goes" | one "R code" line a section |
| `fig-` chunk, `kable()` | a figure or a table with a caption, on the page | where they help |
| `.walkthrough` | "Work it out": numbered steps and a result, always open | up to three, never more than four |
| `.keynumber` | one large number and its meaning | one, at most two |
| `.takeaway` | one highlighted sentence | at most one, for what the chapter found |
| `.deeper` | a folded "Going deeper" box | two to four |

Restraint is what makes a box stand out. Never put two boxes (walkthrough, key
number, takeaway, "Going deeper") back to back: at least a sentence of story goes
between them.

### Where the code goes

The code of the chunks and what they printed fold into "R code" lines, by
themselves:

- one at the end of each section (from a `##` heading to the next, `###` does not
  split; the text before the first heading is a section too), with every chunk
  that stands outside a box, those in lists and quotes included;
- one in each walkthrough and each "Going deeper" box, with the chunks of that box.

Where the code of a box runs after code of its section, the section's line says
"then the code of: ..." at that place. So put a chunk wherever it reads well in
`index.qmd`, above the first words that quote it: the reader does not see where
it stands, no sentence has to introduce or follow it, and code may use whatever
an earlier chunk made. Figures and tables stay where their chunk is.

### What a printout becomes

| The code prints | The main path shows |
|---|---|
| messages, loading and cleaning | nothing |
| a few rows of the data | nothing, or a small table of a few patients |
| one number | the number in a sentence; a key number if the chapter turns on it |
| numbers by group | a table, or a figure |
| a sum done step by step | a walkthrough |
| a test: statistic, degrees of freedom, p | a sentence: the difference, its interval, what it means |
| the summary of a model | the few rows that matter as a table, or a figure of estimates with their intervals |
| a large grid of correlations or loadings | a figure, or a trimmed table |
| a simulation | its result in a sentence or a figure |
| assumption checks, a second method or package | a sentence at most; the rest in "Going deeper" |

A table has at most about four short columns: a fifth scrolls out of sight on a
phone. On the main path it has at most about six rows, plain column names,
sensible rounding and a caption that states the point. Use a figure instead when
the pattern matters. A new figure that replaces a printout is
welcome. A figure or table that the main path refers to never sits in a folded
box.

### When to use a walkthrough

For a calculation that a reader can redo by hand, or follow in two to five steps.
Every number it needs is in the box, and it ends in a `.result` that answers the
title. A fitted model cannot be redone by hand: show its idea on a few patients,
or walk through reading its result, one step for each number that matters.

### Before and after

Before, as `intro` first had it: the reader meets code, a printout and symbols.

````
Take the first five patients, few enough to check by hand.

```{r}
#| chunk: five
five <- heart$chol[1:5]
five
mean(five)
```

Add them up, divide by how many there are. We write each value as \(x_i\) and
their average, or **mean**, as \(\bar{x}\):

$$\bar{x} = \frac{1}{n} \sum_{i=1}^{n} x_i$$

Now look at what we got.
````

After: the same chunk, so the slide that shows it does not change. In a step, the
first paragraph is the words and each further paragraph, after a blank line, is
set as numbers: keep those short. Write the chunk first in the box, so that R has
run it before the steps quote its values; it folds to the bottom by itself, below
the formula. With two chunks in a walkthrough, inline R may use only what ran
before it: a step cannot quote a value from a chunk further down.

````
One number should stand for everybody's cholesterol. The average is the obvious
one, so we try it on five patients, few enough to check by hand.

::: {.walkthrough title="What is the average cholesterol of the first five patients?"}
```{r}
#| chunk: five
five <- heart$chol[1:5]
five
mean(five)
```

1. Add up their five values, in mg/dL.

   `r paste(five, collapse = " + ")` = `r format(sum(five), big.mark = ",")`

2. Share the total out evenly among them.

   `r format(sum(five), big.mark = ",")` / `r length(five)` = `r mean(five)`

::: {.result}
The average is `r round(mean(five))` mg/dL, yet `r sum(five < mean(five))` of the
`r length(five)` patients are below it.
:::

::: {.formula}
$$\bar{x} = \frac{1}{n} \sum_{i=1}^{n} x_i$$

\(x_i\) is the value of one patient, \(n\) the number of patients.
:::
:::

We asked for a typical patient and got a number that describes none of them. This
equal share is the **mean**, and one value of `r max(five)` lifts it for everyone.
````

`.result` and `.formula` go directly inside the walkthrough, not inside a step.

### Key number, takeaway, going deeper

The body of a key number completes the sentence that the number starts.

````
::: {.keynumber value="`r round(100 * mean(heart$chol >= 240))`%"}
of the patients have high cholesterol: 240 mg/dL or more.
:::

That is every second patient, and it still says nothing about how high.

::: {.takeaway}
The mean tells you about the total, not about the patient in the middle.
:::

Measuring how high has one catch, for those who want it.

::: {.deeper title="Why divide by one less?"}
Text, math, footnotes, tables, chunks and figures.
:::
````

### Tables and figures

A chunk may print a raw result and `kable()` a table of it: the text goes to the
"R code" line, and to the slides that show the chunk's output, and the table to
the page.

````
```{r}
#| label: tbl-sex
#| tbl-cap: "Men have the lower average cholesterol."
by_sex <- aggregate(chol ~ sex, data = heart, FUN = mean)
by_sex
knitr::kable(data.frame(Sex = c("Women", "Men"), by_sex$chol),
             col.names = c("Sex", "Mean cholesterol (mg/dL)"),
             digits = 0)
```

@tbl-sex puts the women higher.
````

- The label `tbl-...` numbers the table, so that `@tbl-sex` can cite it. Without a
  number, leave the label out. A Markdown table takes a line `: Caption.` under it.
- Numeric columns align right by themselves; columns of formatted text
  (`sprintf`) need `align = "lrr"`.
- `kable()` of a named vector, or of a data frame with row names (from
  `aggregate()` it has none, from `rbind()` or `coef()` it often has), adds a
  column of names. Say `row.names = FALSE` unless that column is the point.
- A figure chunk is labelled `fig-...` and has `fig-cap` and `fig-alt`; cite it
  as `@fig-name`. A new caption still states the point.
- A number in a caption or alt text can be computed from an earlier chunk:
  `#| fig-cap: !expr sprintf("All %d patients.", nrow(heart))`.

### Size of figures

A figure fills the column: 350px on a phone, 676px on a wide screen. With no
settings (6.1 by 3.8, `_quarto.yml` and `quarto/theme.R`) its text is about 10px
on the one and 21px on the other. So:

- Leave `fig-width` out, and take it out where a chapter has it. Wider makes every
  letter too small on a phone, narrower makes it too big on a desktop. Choose only
  `fig-height`: about 2.4 for one strip, 3.8 by default, up to 7 for panels on top
  of each other.
- Set no text sizes: `geom_text()` and `annotate("text", ...)` without `size` are
  as large as the axis labels. If a size is unavoidable, at least `size = 4.6`
  there and `size = 13` in `element_text()`.
- No `theme_void()` or other complete theme, which brings back small text. Blank
  what you do not want with `theme(axis.text = element_blank(), ...)`.
- Many panels: one column (`ncol = 1`), or two with short panel titles, and a
  taller figure. More than about four panels with their own labels: draw the few
  that make the point, and the rest in "Going deeper". Many tiny panels without
  any text, one a patient, are fine.
- Long category names go on the vertical axis, broken with `\n` if need be. A
  legend or title that runs off the side is shortened; the caption carries the
  message.
- Slides show the same figure. Look at the slide too.

### Pitfalls

- Set `math: true` in the front matter if any text, box, title or caption has math.
  In `title`, `value` and `tbl-cap` write `$x^2$`: `\(` loses its backslash.
- A double quote in a title is `\"`. An inline R result that holds a quote breaks
  the box.
- One class per box, and no attribute but `title` (walkthrough, "Going deeper") or
  `value` (key number).
- A box cannot sit inside a list or a quote, a walkthrough cannot hold another,
  and headings stay out of walkthroughs, key numbers and takeaways.
- One short formula on each display line: two side by side, or a long chain,
  scroll sideways on a phone.
- A typed non-ASCII character in an R string, such as "²", comes out as
  `<U+00B2>` in figures and results. Write `"\u00b2"`.
- Inside `kable()` even `"\u2212"` or `"\u00b1"` comes out as `<U+2212>`: use a
  plain hyphen, or words.
- Two dollar signs in one row or header of a table become math. Write "US
  dollars", or escape them, and look at the table.
- Cite each footnote once, since a second mark lists it twice. Put no mark inside a
  `.result`, where it is printed as typed, and never two marks in a row: they
  read as one number.
- A display line of math that starts with "+", or a list item that starts with
  "(a)", becomes a list of its own.
- The theme draws `panel.grid.major`, so `panel.grid = element_blank()` leaves the
  lines. Blank `panel.grid.major`.
- A figure in a "Going deeper" box is numbered as well, so the numbers on the
  folded page may skip one.
- The render stops and names the chapter for an unknown class (a raw
  `<div class=...>` too), a missing title or value, a walkthrough without steps, a
  box never closed, a fence it cannot read, two chunks with one name, a named
  figure without `fig-alt`, a table in a `fig-` chunk, a reference in `fig-cap`,
  or a reference that leads nowhere.

## Code

- R only. Base R with `|>`, and `ggplot2`. Also available: `class`, `MASS`, `boot`, `mgcv`, `splines`,
  `randomForest`, `glmnet`, `dbscan`, `survival`, `quadprog`, and for the psychology course `lme4`,
  `lmerTest`, `lavaan`, `psych`, `mirt`, `metafor`, `GPArotation`, for the course on health informatics `jsonlite`, and for the Bayesian course `brms`, `rstan`, `loo`. Nothing else: a new
  package changes `renv.lock`, and then every chapter has to be rendered again. The ten
  are from April 2024, to match R 4.3.3; lavaan 0.7-4 did not converge on our data.
- R is the source of every number. In sentences, boxes and titles, write inline R,
  and check that the sentence around it is true. `set.seed()` before anything
  random.
- Every analysis stays in a chunk that shows its code, and the code runs when
  copied in order. `#| include: false` is only for helpers that format or pick
  values for the text. `#| echo: false` is only for a chunk that lays out earlier
  results for the page: its code is in no "R code" line, and any text it prints
  shows.
- There is no need to merge chunks to save "R code" lines: the page does it. The
  chunks of `index.qmd` in order are the program.
- Chunks that `slides.yaml` names keep their name and the parts the slide shows.
  Do not merge two of them, and add no code to a chunk whose code a slide shows,
  nor printing to one whose output it shows. Where the slide shows the code, make
  the page's table in the next chunk, with `#| echo: false`.
- One figure in a chunk, and no table in a figure chunk: that would break the
  figure's number and every citation of it, so the render stops.
- Name a chunk that the slides use: a figure by its `label`, anything else with
  `#| chunk: name`, also beside a `tbl-` label.
- Lines of at most 66 characters, so that they fit a slide.
- Plots take their look from `quarto/theme.R`. For two groups use `#0f7981` and
  `#8a4b00`, and tell groups apart by more than colour.

## Slides

- 15 to 22 slides that tell the same story, not a copy of the text: one idea on
  a slide, few words, the talking in `notes`. Every slide has notes.
- Math is `\( \)` and `$$ $$`, never a single `$`.
- `split` suits short code beside its output. Use `content` for code wider than
  44 characters or longer than 8 lines.
- A slide shows a chunk's code, printed text or figure, never its table or a box.
- Rewriting a chapter keeps its slides. Change a slide only where the rewrite
  breaks it: a chunk name, a figure, or a claim that the chapter no longer makes.

## Done, for a chapter

- The main path has 1,500 to 2,000 words and makes sense with everything folded.
- No text there refers to a printout or to code; no column names; every term is
  explained at first use.
- Nothing the chapter taught before is lost.
- No figure or table that the main path cites sits in a folded box.
- `git diff` of its `chunks.json` shows the hashes and only the changes to results
  that you meant and can explain. The numbers that chapters share still hold.
- Its `data` list in the course's `_index.md` names every data set it uses, and what it
  makes up itself is there as `simulated` or `invented`. A new data set is in
  `data/lectures/datasets.yaml`.
- Made-up data are named as made up in the four places, and in no other.
- It does its part in the story of the course: what the outline has it plant is
  planted, what it pays is paid, and it ends on its own answer.
- None of the habits under "What reads as written by a machine" is left: at most 4
  colons for each 1,000 words, no heading or closing line that the chapter before
  also has.
- The rules on care and statistics are kept.
- `mise run render content/lectures/<course>/<chapter>` and `mise run build` pass;
  the build checks `slides.yaml`.
- You looked at the page on a phone and a desktop width, folded and opened, and
  could read every figure on the phone.
- A rewrite changes only the chapter's own directory and its `data`, `simulated` and
  `invented` lines in `_index.md`. A wish for another component, other data or any
  other change of `_index.md` goes to whoever asked for it.
