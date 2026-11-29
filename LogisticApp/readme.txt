LOGIT AS A CLASSIFIER - maintenance notes
Christophe Bontemps & Patrick Jonsson - V3, November 2026

PURPOSE
Interactive widget: learners move the classification threshold of a logit model
and see the effect on the logit curve (points turn red/blue), the confusion
matrix, four quality measures, and the position of the threshold on the ROC
curve. Port of the R Shiny app (ui.R / server.R / Logistic.R).

FILES
index.html   The whole widget (HTML + CSS + JavaScript + embedded data).
             No external libraries (no plotly), no internet connection needed.

HOSTING AND MOODLE
1. Put index.html in a GitHub repository (one folder or repo per widget).
2. Settings > Pages > deploy from the main branch.
3. In Moodle (HTML view of the editor), paste:
   <iframe src="https://USER.github.io/REPO/" width="100%" height="1300"
           style="border:0"></iframe>
   The page is tall (two plots); adjust height if it is cut.

STRUCTURE OF index.html
1. CSS          Look and layout. Main blue is --siap in :root.
2. HTML         Title, side panel (slider, tables, details), two <svg> plots.
3. JavaScript   Sections A to G:
   A. DATA          Arrays X and Y (Y = 1 Positive, 0 Negative).
   B. CONFIG        All tunable values.
   C. MODEL / STATS fitLogit, buildRoc, areaUnderCurve, confusion, metrics.
   D. SCALES        Data -> SVG coordinates; svgAxes, svgTitles (shared).
   E. DRAWING       svgLogit (redrawn on each change), svgRoc (drawn once),
                    hover tooltip (onRocMove / hideTip).
   F. UPDATE        update(): reads the slider, refreshes everything.
   G. INIT          Slider setup, builds the ROC once, event listeners.

CONFIG PARAMETERS
slider {min,max,step,start}   Threshold slider (0 to 1, step 0.01, start 0.5).
newtonIterations              Iterations of the logit fit (25 is plenty).
width, height, margin         Plot size in SVG units. Keep width/height equal
                              to the viewBox of both <svg> in the HTML.
axisPadding                   Extra space around the data (5%).
xTicks, probTicks             Tick positions of the X axis and probability axes.
curveSteps                    Segments used to draw the logit curve.
colors                        above/below = point colours (ggplot defaults),
                              curve, threshold, roc, diagonal, grid, text, dot.
pointRadius, curveWidth, rocWidth   Sizes.
hoverDistance                 Pixels within which the ROC tooltip appears.

HTML ELEMENT IDS USED BY THE SCRIPT
thr (slider), thrv     Threshold and its displayed value.
tp, fn, fp, tn         Cells of the confusion matrix.
m_acc, m_kappa, m_sens, m_fpr   Quality measures.
logit (svg)            Logit plot (redrawn by update()).
roc (svg)              ROC plot; created elements: dot, hoverPt, tip*.

DEFINITIONS (important)
- Positive = label 1 (X + noise above 6). Predicted Positive when the fitted
  probability is ABOVE the threshold.
- Confusion matrix: columns = Predicted, rows = Actual (reference).
- Sensitivity = TP / (TP + FN) = TPR.  1 - Specificity = FP / (FP + TN) = FPR.
  Accuracy = (TP + TN) / N.  Kappa = (accuracy - chance) / (1 - chance).
- Change versus the R app: in R the table treated label 0 as "Positive" while
  the ROC (pROC) treated label 1 as the event, so the table's Sensitivity and
  "1 - Specificity" did not match the ROC axes. Here both use label 1, so the
  black dot on the ROC curve = (1 - Specificity, Sensitivity) of the table.
- The R "Details" text said circles = label 1; the plot actually showed
  circles = label 0. The text now matches the plot (triangle = Positive).
- The ROC is drawn as the full staircase from (0,0) to (1,1); AUC by the
  trapezoid rule, as in pROC. Zoom/pan (plotly) is not replicated.

DATA
The 200 points are simulated (Python, fixed seed) with the same recipe as the
R app (X uniform 0-10; Z = X - 0.2 exp(-X^2) + N(0, 2); Y = 1 if Z > 6) and
chosen to give a clear setting (AUC about 0.88, about 40% positives). R's
set.seed(1234) sample cannot be reproduced in JavaScript. To embed the exact
R data instead, run in R and paste the two lines over X and Y in section A:
  set.seed(1234); Nobs <- 200
  X <- runif(n = Nobs, min = 0, max = 10)
  Z <- X - 0.2 * exp(-X^2) + rnorm(n = Nobs, mean = 0, sd = 2)
  Y <- ifelse(Z > 6, 1, 0)
  cat("var X = [", paste(sprintf("%.2f", X), collapse = ","), "];\n", sep = "")
  cat("var Y = [", paste(Y, collapse = ","), "];\n", sep = "")
All statistics, plots and the AUC are recomputed from the arrays.

COMMON CHANGES
- Colours: CONFIG.colors (plots) and --siap in CSS (page).
- Starting threshold or step: CONFIG.slider.
- Texts: HTML section (side panel) or svgTitles() calls in the drawing section.
- Version/date: the two <p class="meta"> lines in the HTML section.

TESTING CHECKLIST AFTER EDITS
[ ] Page opens with no console errors (browser F12).
[ ] Threshold 0.50 with the shipped data: matrix 63 / 18 / 18 / 101,
    accuracy 0.8200, kappa 0.6265, sensitivity 0.7778, 1 - Specificity 0.1513,
    AUC 0.880.
[ ] Threshold 0: all points red, Sensitivity 1, 1 - Specificity 1 (dot at
    top right). Threshold 1: all blue, dot at bottom left (Kappa shows 0).
[ ] The dot on the ROC curve moves with the slider.
[ ] Hovering the ROC curve shows FPR, TPR and threshold t.
[ ] Works inside the Moodle iframe and on a phone.

KNOWN LIMITATIONS
- Fixed data: all learners see the same points (by design).
- Kappa shows "NaN" if undefined (chance agreement equal to 1).
- Very old browsers (no CSS flex, SVG, pointer events) are not supported.
