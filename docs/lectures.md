# Writing the lectures

For whoever writes or changes a chapter. The commands are in the README; this is
about content. `content/lectures/biostatistics/intro/` is the model: read its
`index.qmd` and `slides.yaml` before writing.

## The story

You are new at a heart clinic. A senior doctor ("the doctor": no name, no gender)
keeps asking questions about the same 303 patients. Each chapter answers one
question and ends on the next. The reader is "you"; writer and reader together
are "we".

Every chapter goes: scene, question, a naive attempt that fails, the idea that
fixes it, a worked example, what we can now say, the next question.

### Biostatistics

| Weight | Directory | Title | Opens with | Ends with |
|---|---|---|---|---|
| 10 | `intro` | Meet the Patients | "What does a typical patient look like?" | Is a cholesterol of 564 unusual? |
| 20 | `data` | What Counts as Unusual? | The woman at 564: how surprised should we be? | Averages are predictable even when patients are not. The doctor has a claim: high cholesterol is why these people get chest pain when they exercise. Can we show it? |
| 30 | `hypothesis` | Asking a Fair Question | The doctor's claim about cholesterol and chest pain | We have a fair question and a design. How sure must we be, and how many patients do we need? |
| 40 | `power` | How Sure, How Many? | A courtroom: a false alarm or a missed case | Enough planning. The folder has a column called `target`, the diagnosis. Do the sick and the healthy differ? |
| 50 | `independence` | The Label That Lied | Comparing the sick and the healthy by sex and chest pain | The label is repaired. Now compare something measured, not counted: heart rate |
| 60 | `par-meandiff` | Do the Sick Differ? | Highest heart rate in patients with and without disease | Every test here leaned on a bell curve. `oldpeak` does not look like one |
| 70 | `nonpar-meandiff` | When the Bell Curve Breaks | The skewed `oldpeak` | We can tell groups apart. But age is not a group. How does heart rate change with age? |
| 80 | `cor` | Drawing the Line | Age and highest heart rate move together | The doctor wants a yes or no: does this patient have the disease? A line cannot answer that |
| 90 | `glm` | Predicting Yes or No | A straight line predicts a risk of 118% | The doctor wants to publish. Would you believe this study? |
| 100 | `appraisal` | Would You Believe This Study? | You are the reviewer of your own investigation | The end of the course: back to the folder and the first question. The doctor wonders whether a machine could do this |

### Artificial Intelligence

Same clinic, same folder, after the first course. A reader may start here, so
explain what is needed in a sentence and link to the chapter that has the rest.

| Weight | Directory | Title | Opens with | Ends with |
|---|---|---|---|---|
| 10 | `introduction` | Could a Machine Do That? | The doctor compares each patient with earlier ones. Could a machine? | It can settle the numbers of a rule. But before the machine looks, we should |
| 20 | `visualization` | Draw It Honestly | A slide on which cholesterol towers in the sick | A chart holds a few columns. The doctor wants to compare patients on everything |
| 30 | `mathematics` | How a Machine Sees a Patient | "Find me the patient most like this one" | The machine can measure, improve and update a belief. How would we know it learnt anything? |
| 40 | `workflow` | Before the Machine Starts | Training takes a second. What will the score mean? | The plan is signed and 90 patients are in the drawer. Let it try |
| 50 | `algorithms` | Letting the Machine Try | Can a machine learn who is sick? | It gives answers. Are they any good? |
| 60 | `evaluation` | The Model That Was 95% Right | A model that is right 95 times in 100 and helps nobody | A new brochure: this machine reads X-rays |
| 70 | `neural-networks` | Can It Read a Picture? | What does it do that ours cannot? | Suppose it is good, and then it misses somebody |
| 80 | `practice` | Who Answers for It? | "Suppose we switch it on next Monday" | The end of the course: what the machine can and cannot take over from the doctor |

The first three chapters show the whole folder. `workflow` puts 90 patients in a drawer,
`evaluation` opens it, and `algorithms` and `neural-networks` leave it alone. `practice`
cross-validates on everybody.
Pictures are drawn by the chapter's own code. **Say that they are artificial**, in
the text, on the slide and in the caption.

### Names and order

- Name a directory for its topic, in lower case, without a number or the name of an
  institution. It becomes the address.
- `weight` in the front matter sets the order, in steps of 10, so that a chapter fits
  in between without touching the others. Courses have a weight too. Hugo sorts by
  weight first, and the lists and the previous and next links all follow it.
- Renaming a directory? Add its old address to `aliases`, and that address with
  `slide/` behind it.
- Prefer a link with the title of a chapter to "chapter 5". A number in the text is
  its place in the course, and only means something within that course.

## The data

Shared files, in `content/lectures/data/`. A chapter reads them as
`../../data/<file>`.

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
the fault and proves it. Every later chapter, in both courses, starts from the
repaired label, in these words:

```r
# the label is reversed, see chapter 5
heart$disease <- heart$target == 0
```

`cleveland.csv`: the original UCI file (`processed.cleveland.data`) with a header.
`num` is the diagnosis: 0 none, 1 to 4 disease. The same patients but for that one, in another order.
Rows match on `age`, `sex`, `trestbps`, `chol`, `thalach` and `oldpeak`.

`followup.csv`: a **simulated** follow-up of 60 of these patients, made by
`followup.R`, for repeated measurements and counts. **Say that it is simulated at
its first use in every chapter, in the text and on a slide**, and in the caption of every figure drawn from it. Columns:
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

## Text

- 1,800 to 2,600 words without code. Short paragraphs, plain words, short
  sentences. Dry humour is welcome, exclamation marks are not. No dashes as
  punctuation, no "Example, please?", no lists of definitions.
- Headings say what happens ("The average lies"), at level `##`.
- A formula comes after the reader needs it, with its meaning in words first. Long
  derivations go into a section at the end.
- Rewriting a chapter? Keep covering what it covers, unless that is wrong.
- Each piece of code is introduced by what it asks and followed by what it answered.
- Dramatise the clinic, never the patients: invent no facts about real people.
- State history, medicine or literature only when certain of it. Cite no source
  you have not checked, and cite research in a footnote with its DOI. No pictures or videos from other sites.
- Link to another chapter as `/lectures/<course>/<directory>/`, and end with the link
  to the next one.

## Statistics

- A p-value is the probability of data at least this extreme *if the null
  hypothesis is true*. It is never the probability that a hypothesis is true.
- We fail to reject a null hypothesis; we never accept or prove it.
- Report an effect with its confidence interval, not a p-value alone.
- Not significant is not "no difference". A significant association is not a cause.
- State what a test assumes, and check it, before using it.

## Code

- R only. Base R with `|>`, and `ggplot2`. Also available: `class`, `MASS`,
  `randomForest`, `glmnet`, `dbscan`. Nothing else: a new package changes
  `renv.lock`, and then every chapter has to be rendered again.
- Every line that produces a result is shown. The code runs when copied in order.
- Lines of at most 66 characters, so that they fit a slide. One plot in a chunk.
- Numbers in sentences are inline R. Check that the sentence around a number is
  true. `set.seed()` before anything random.
- Plots take their look from `quarto/theme.R`. For two groups use `#0f7981` and
  `#8a4b00`, and tell groups apart by more than colour.

## Slides

- 15 to 22 slides that tell the same story, not a copy of the text: one idea on
  a slide, few words, the talking in `notes`. Every slide has notes.
- Math is `\( \)` and `$$ $$`, never a single `$`.
- `split` suits short code beside its output. Use `content` for code wider than
  44 characters or longer than 8 lines.
