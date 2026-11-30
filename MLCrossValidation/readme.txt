VISUALIZING TRAINING AND VALIDATION SAMPLES - maintenance notes
Christophe Bontemps - V3, November 2026

PURPOSE
Exercise on the idea of validation: the learner sets aside 2 of the 11 points
(validation set), the model is estimated on the other 9 (training set) and
tested on the 2 unseen points. Two models are compared (line and parabola),
each in its own tab. Port of the R Shiny app (ui.R / server.R).

FILES
index.html   The whole widget (HTML + CSS + JavaScript + data).
             No external libraries, no internet connection needed.

HOSTING AND MOODLE
1. Put index.html in a GitHub repository (one folder or repo per widget).
2. Settings > Pages > deploy from the main branch.
3. In Moodle (HTML view of the editor), paste:
   <iframe src="https://USER.github.io/REPO/" width="100%" height="1250"
           style="border:0" title="Training and validation samples"></iframe>
   The page is tall (helper, plot, tables); adjust height if it is cut.

PAGE LAYOUT
- Title and author line.
- Foldable helper "How to use this exercise" (open at first load).
- Selection bar: two dropdowns (First / Second point) + "Random pair" button.
- Tabs (Linear, Quadratic). In each tab: plot on the left, fit information on
  the right (equation, validation table, MSE), full table below.

STRUCTURE OF index.html
1. CSS          Look and layout. Colours are variables in :root.
2. HTML         Page skeleton only. Visible texts are empty elements with a
                data-text="key" attribute, filled from TEXT.
3. JavaScript   Sections A to G:
   A. TEXT      Every visible text (edit here to rewrite the wording).
   B. CONFIG    Data points, models, axes, appearance.
   C. MATH      fitPoly (least squares by Gaussian elimination), predictPoly, mean.
   D. ANALYSIS  analyse(model, sel): fit on training points, errors, MSE.
   E. DRAWING   svgPlot, infoHtml, fullHtml, table: each returns HTML/SVG text.
   F. UPDATE    update(): reads the dropdowns, redraws all plots and tables.
   G. INIT      applyTexts, dropdowns, tabs and panels built from CONFIG.models.

REWRITING THE TEXTS
All wording is in the TEXT block (section A of the script).
- helpHtml is the foldable instructions: plain HTML inside backticks
  (<p>, <ol>, <li>, <b>, <i>). Edit freely.
- {n} and {k} in fitTitle / predictionNote are replaced by the number of
  training points and validation points. Keep them where the numbers belong.
- TEXT.models holds the tab label and plot title of each model.
- Title, subtitle, author and version are the first four entries.

CONFIG PARAMETERS
points        The data: one [x, y] pair per point (11 points). Row number =
              position in the list. The dropdowns adapt to the number of points.
models        [{key, degree}]: degree 1 = line, 2 = parabola. Adding a model
              (for example degree 3): add an entry here AND a TEXT.models entry
              with the same key. The tab, panel, plot and tables appear
              automatically.
xLimits, yLimits   Plot ranges (3 to 15 and 2 to 12, as in the R app).
xTicks, yTicks     Labelled grid lines.
width, height, margin   Plot size in SVG units (the viewBox is built from them).
curveSteps    Segments used to draw each fitted curve.
colors        point and train (SIAP teal #0385a8), all (dashed grey line),
              validation (pink), validationEdge, grid, text.
pointRadius, validationRadius, lineWidth, labelSize   Sizes.
Page colours: --siap, --train, --pink, --pink-row in the CSS :root.

DEFINITIONS
- Training set = all points except the two validation points (N = 9).
- Fitted equation uses the TRUE coefficients of x and x^2. (The R app printed
  the coefficients of orthogonal polynomials, poly(x, 2), which are not the
  coefficients of x and x^2, although its predictions were correct.)
- Error = y - predicted, in every table (the R app used the opposite sign in
  the validation table).
- MSE (validation) = mean of the squared errors of the 2 validation points
  (equal to 0.5 x sum of squares, as in R).
- MSE (training) = mean of the squared errors of the 9 training points
  (divided by 9, not by the degrees of freedom). Shown as an extra.
- Blue line = fit on the training points. Dashed grey line = fit on all 11
  points. Both are drawn over the full x range.
- Small numbers next to the points are the row numbers used in the dropdowns.

HOW IT WORKS (BRIEF)
- Nothing is selected at the start: plots show all points and the grey line,
  tables show a prompt. Both dropdowns must hold different points.
- A point chosen in one dropdown is disabled in the other.
- update() recomputes both models each time a dropdown changes (instant).

TESTING CHECKLIST AFTER EDITS
[ ] Page opens with no console errors (browser F12); helper is open and can be folded.
[ ] Before any selection: prompt message, grey dashed line only.
[ ] Select points 2 and 9 with the shipped data:
    Linear    y = 2.46 + 0.54·x       MSE validation 1.48, training 1.32
    Quadratic y = 0.30 + 1.08·x − 0.03·x²   MSE validation 1.09, training 1.25
[ ] The two selected points are pink in both plots; two pink rows in the full table.
[ ] The same point cannot be chosen twice; "Random pair" gives two different points.
[ ] Switching tabs works; works inside the Moodle iframe and on a phone.

KNOWN LIMITATIONS
- Exactly two validation points (two dropdowns).
- Rounded values: tables show 2 decimals, so Error squared may differ in the
  last digit from the square of the rounded error.
- Very old browsers (no template literals, CSS flex, SVG) are not supported.
