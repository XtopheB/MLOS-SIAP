DECISION TREE - maintenance notes
Christophe Bontemps & Patrick Jonsson - V3, November 2026

PURPOSE
Exercise on model complexity: a decision tree predicts whether a woman was
married before age 18 from education, residence, wealth quintile, age and
region. The learner moves a complexity slider, reads the tree, and compares
training and validation accuracy (overfitting). Port of the R Shiny app
(ui.R / server.R, rpart + visNetwork), with an improved data set.

FILES
index.html   The whole widget (HTML + CSS + JavaScript + embedded data, about
             110 KB). No external libraries, no CSV file, no internet needed.

HOSTING AND MOODLE
1. Put index.html in a GitHub repository (one folder or repo per widget).
2. Settings > Pages > deploy from the main branch.
3. In Moodle (HTML view of the editor), paste:
   <iframe src="https://USER.github.io/REPO/" width="100%" height="1500"
           style="border:0" title="Decision tree"></iframe>
   The page is tall (helper, tree, chart); adjust height if it is cut.

PAGE LAYOUT
- Title, foldable helper "How to use this exercise", data note.
- Side panel: complexity slider, quality measures (validation accuracy,
  baseline, number of leaves), confusion matrix, other statistics
  (sensitivity, specificity, kappa).
- Main: the tree (scrollable, Zoom -, +, Fit) with a legend of the variables
  used in its decisions, and the accuracy-by-complexity chart (training,
  validation, baseline).

STRUCTURE OF index.html
1. CSS          Look and layout. Colours are variables in :root.
2. HTML         Page skeleton. Visible texts are elements with data-text="key",
                filled from TEXT.
3. JavaScript   Sections A to G:
   A. TEXT        Every visible text (edit here to rewrite the wording).
   B. CONFIG      Slider, tree settings, drawing sizes, colours.
   C. DATA        Embedded women (encoded) and the variable definitions.
   D. TREE ENGINE bestSplit, growTree, predict, accuracy, cpForPosition.
   E. DRAWING     layoutTree, svgTree, svgChart (return SVG text).
   F. UPDATE      update(): shows the tree and measures of the slider position.
   G. INIT        Texts, one tree built per slider position, listeners.

REWRITING THE TEXTS
All wording is in TEXT (section A). helpHtml is plain HTML in backticks.
{total}, {nTrain}, {nVal}, {n}, {cls} are replaced by numbers/class names.
TEXT.classes = ["Unmarried", "Married"] (index = value of the target 0/1).
Variable names, category labels and the colour of each variable (Education,
Residence, Wealth, Age, Region A-G) are in FEATURES (section C), next to the
data. The legend follows the order of FEATURES. The region labels are generic (A to G, alphabetical order of the
original regions).

CONFIG PARAMETERS
helpOpen              true = helper open at first load, false = folded.
slider {min,max,step,start}   0 to 1.8, step 0.2 (10 positions). start 1.6 =
                      first tree (2 leaves); 1.8 = single node (the baseline).
cpLevels              One complexity level per slider position (10 values,
                      lowest slider value first): the minimum gain of a split,
                      as a multiple of the gain of the best first split.
                      0 = fully grown tree, Infinity = single node.
                      Shipped: [0, 0.0025, 0.0045, 0.0079, 0.01, 0.0126,
                      0.0398, 0.1, 0.6, Infinity], giving 313, 105, 18, 16,
                      11, 8, 5, 3, 2 and 1 leaves. Raise a level to get a
                      smaller tree at that position, lower it for a larger
                      one. The number of levels must equal the number of
                      slider positions.
minSplit, minBucket, maxDepth   20, 7, 30 (rpart defaults).
labelMaxLeaves        Up to 25 leaves: boxes with text. Above: dots (tooltips).
minLabelZoom          Smallest zoom of a labelled tree at first display (0.7).
box, compact          Node sizes and spacing (SVG units) of the two modes.
colors                class (Unmarried, Married), edge, text, headerText and
                      chart colours. Variable colours: FEATURES[].color.

DEFINITIONS
- Target: married before age 18 (1 = "Married", 0 = "Unmarried").
- Training sample (4,000 women) builds the tree. Validation sample (1,000
  women, fixed, same for all learners) is used for the accuracy and the
  confusion matrix. Both are random and stratified on the target.
- Split rule: Gini impurity. A split is kept only if its impurity reduction,
  relative to the root impurity, is at least cp (like rpart's cp). Each
  branch keeps at least minBucket women; nodes under minSplit are not split.
- Education and Wealth are treated as ORDERED (splits "<= level"); Age is
  numeric; Region and Residence are unordered categories (best partition found
  by sorting categories on their share of Married).
- Region is a secondary variable (FEATURES, field maxCp = 0.004): it is only
  available when cp <= 0.004 x the gain of the best first split, i.e. in the
  two largest trees (slider 0.0 and 0.2). Without this rule, Region (7
  categories, so favoured by chance) takes splits that Education, Residence
  and Wealth would take in small trees. Remove maxCp to make it a normal
  variable.
- A leaf predicts its majority class (ties: Unmarried).
- Baseline = accuracy of the single node on the validation sample
  (always predict the majority class of the training sample: Married).
- Confusion matrix: columns = Predicted, rows = Actual; Married = positive.
- Node colour = predicted class, stronger when the node is purer.
- Variable used in each decision: written in a coloured header band on top of
  every decision box (one colour per variable), repeated in the legend above
  the tree with the number of splits per variable. In trees too large for
  labels, decisions are dots coloured by variable and leaves are squares
  coloured by class.
- Other statistics (validation sample, Married = positive class):
  sensitivity = TP / (TP + FN), specificity = TN / (TN + FP),
  kappa = (accuracy - chance agreement) / (1 - chance agreement).
  "n/a" is shown when a denominator is zero.

CHANGES VERSUS THE R APP
- Data: target "before 18" (instead of before 15), 5 predictors (Education,
  Residence, Wealth quintile, Age, Region A-G). The cluster-level variables
  (Wealth index, Aridity, Density) were dropped because they act as cluster
  identifiers. 5,000 women, fixed 80/20 split. The sample is real data
  (no value was changed). Among 60 random samples, the shipped one was chosen
  because all of Education, Residence, Wealth and Age enter a tree of about
  10-18 leaves. In the whole survey, Residence and Wealth add little once
  Education and Age are known, so they enter trees later (about 20 leaves in
  the full data).
- The R confusion matrix used a tree fitted on ALL the data, not the displayed
  training tree. Here the matrix, accuracies and tree all come from the same
  training tree.
- The tree is not identical to rpart's (own implementation: no cross-validation
  inside rpart, ordered Education/Wealth, own cp scale, Region rule above). The
  slider is recalibrated with cpLevels (0 = fully grown, highest = single node).
- "Change font sizes" sliders are replaced by Zoom - / + / Fit.
- The training accuracy is no longer shown in the side panel (it remains only
  as the training line of the chart; remove the "train" entries in svgChart
  and the matching legend item to drop it there too).

UPDATING THE DATA
Each woman is one 8-character code, comma separated, in DATA (section C):
age (2 digits), education 0-5, wealth quintile 0-4 (Poorest...Richest),
region 0-6 (labels A-G in FEATURES), residence (0 Rural, 1 Urban),
married before 18 (0/1), validation sample (0/1).
To rebuild with a new random sample in R (the sample will differ from the
shipped one), paste the output over the text inside DATA = "...":
  d <- read.csv("ChildMarriage.csv")
  s <- na.omit(d[, c("Before18", "HV025", "HV024", "HV270", "Education", "Age")])
  s$edu <- as.integer(substr(s$Education, 1, 1))
  s$qui <- match(s$HV270, c("Poorest", "Poorer", "Middle", "Richer", "Richest")) - 1
  s$reg <- match(s$HV024, sort(unique(s$HV024))) - 1      # 0-6 = labels A-G
  s$res <- as.integer(s$HV025 == "Urban")
  set.seed(1234)
  s <- s[sample(nrow(s), 5000), ]
  s$val <- 0; s$val[sample(5000, 1000)] <- 1
  cat(paste(sprintf("%02d%d%d%d%d%d%d", s$Age, s$edu, s$qui, s$reg, s$res,
                    s$Before18, s$val), collapse = ","))
Each variable of FEATURES reads its digits from the code with tok: [start,
length] (Age [0,2], Education [2,1], Wealth [3,1], Region [4,1], Residence
[5,1]). To add a variable, append digits to the code, add an entry in FEATURES
(name, kind, nvals, labels, color, tok) and, if needed, a maxCp.

TESTING CHECKLIST AFTER EDITS
[ ] Page opens with no console errors (browser F12); the helper opens/folds.
[ ] Page opens at slider 1.6 with a tree of 2 leaves (one Education split).
[ ] With the shipped data (leaves; validation accuracy; sens. / spec. / kappa;
    variables used):
    slider 1.8:   1 leaf, 63.5%; 100.0% / 0.0% / 0.000 (baseline)
    slider 1.6:   2 leaves, 71.0%; 96.4% / 26.8% / 0.271; Education
    slider 1.4:   3 leaves, 75.4%; 86.9% / 55.3% / 0.443; Education, Age
    slider 1.2:   5 leaves, 75.8%; Education, Age
    slider 1.0:   8 leaves, 75.9%; 91.7% / 48.5% / 0.436; Education, Residence, Age
    slider 0.8:  11 leaves, 75.9%; 91.7% / 48.5% / 0.436; all four (no Region)
    slider 0.6:  16 leaves, 76.1%; all four; Residence used twice
    slider 0.4:  18 leaves, 76.1%; 89.4% / 52.9% / 0.451; all four
    slider 0.2: 105 leaves, 74.4%; Region appears (dots and squares)
    slider 0.0: 313 leaves, 71.7%; 80.9% / 55.6% / 0.375
[ ] Confusion matrix cells add up to 1,000.
[ ] Every decision box shows its variable; legend counts add up to leaves - 1.
[ ] Region appears in the legend only at slider 0.0 and 0.2.
[ ] Chart marker moves with the slider; hover on a node shows its details.
[ ] Zoom -, +, Fit work; works inside the Moodle iframe and on a phone.

KNOWN LIMITATIONS
- Trees are built once at page load (about 0.3 s).
- With very large trees the nodes are dots; zoom in to inspect them.
- Not identical to rpart; the data are a sample, so small differences with
  results computed on the full survey are expected.
- Very old browsers (no template literals, CSS flex, SVG) are not supported.
