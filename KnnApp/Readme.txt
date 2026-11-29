K-NN REGRESSION VISUALIZATION - maintenance notes
Christophe Bontemps (SIAP) - V3, November 2026

PURPOSE
Interactive widget: learners pick an observation and a number of neighbours k,
see the k nearest observations (pink), the k-NN estimate for that point, and
the k-NN curve. Data: South Africa household survey, Singles only (1109
observations), FoodShare against Log(Exp). Port of the R Shiny app
(global.R / ui.R / server.R).

FILES
index.html   The whole widget (HTML + CSS + JavaScript + embedded data).
             No external libraries, no CSV file, no internet connection needed.

HOSTING AND MOODLE
1. Put index.html in a GitHub repository (one folder or repo per widget).
2. Settings > Pages > deploy from the main branch.
3. In Moodle (HTML view of the editor), paste:
   <iframe src="https://USER.github.io/REPO/" width="100%" height="820"
           style="border:0"></iframe>
   Increase height if the plot is cut on small screens.

STRUCTURE OF index.html
1. CSS          Look and layout. Main blue is --siap in :root.
2. HTML         Title, side panel (sliders, checkboxes), <svg id="plot">.
3. JavaScript   Sections A to G:
   A. DATA      Arrays X (ltexp) and Y (FoodShr), sorted by X.
   B. CONFIG    All tunable values.
   C. SCALES    Axis ranges; toX/toY convert data to SVG coordinates.
   D. K-NN      nearestWindow(x, k) and meanY(window).
   E. DRAWING   svgAxes, svgPoints, svgRugs, svgCurve, svgEstimate,
                svgSelected, svgText: each returns SVG text for one element.
   F. DRAW      draw() reads the controls and rebuilds the whole plot.
   G. INIT      Sets slider ranges from CONFIG, adds event listeners.

CONFIG PARAMETERS
pointStart       Initial selected observation (200).
kStart, kMax     Initial and maximum number of neighbours (20, 1100).
curveGridSize    Number of x values used for the f(.) curve (200).
width, height,   Plot size in SVG units. Keep width/height equal to the
margin           viewBox in <svg id="plot"> (HTML section).
xPadding         Extra space left/right of the data (4% of the x range).
yBottom          Lowest y shown (-0.03, so markers at y = 0 are visible).
yTopPadding      Space above the rounded maximum of Y.
xTickStep,       Axis tick spacing (0.5 and 0.2).
yTickStep
colors           point (grey), neighbor (pink), curve (teal), marker (red),
                 selected (black).
pointRadius, curveWidth, estimateWidth, rugLength   Sizes.

HTML ELEMENT IDS USED BY THE SCRIPT
p (slider), pv      Selected observation and its displayed value.
k (slider), kv      Number of neighbours and its displayed value.
readout (p)         Log(Exp) and FoodShare of the selected observation.
yhat (checkbox)     Shows the estimate for the selected point and error text.
fhat (checkbox)     Shows the k-NN curve.
plot (svg)          Target of draw().

HOW THE K-NN WORKS
- The data are sorted by X, so the k nearest observations of a value x are
  one contiguous block of indices [lo, hi). nearestWindow() finds x's
  position by binary search, then grows the block towards the closer side.
- Ties (equal distance) go to the lower index, i.e. data order, like
  arrange() + head() in the R app.
- Estimate = mean of Y in the block (meanY).
- The curve uses the same function on curveGridSize evenly spaced x values.
  The R app used two methods (caret grid for k < 400, FNN at observations
  above); here one method is used for all k. Shapes are the same.
- Order in draw() is the stacking order: points, rugs, curve, estimate,
  selected point.

UPDATING THE DATA (run in R, paste the two lines over X and Y in section A)
  d <- read.csv2("SouthAfrica.csv", fileEncoding = "UTF-8-SIG")
  s <- d[d$z10 == 1, c("ltexp", "FoodShr")]        # Singles only
  s <- s[order(s$ltexp), ]                         # sorting is REQUIRED
  cat("var X = [", paste(sprintf("%.2f", s$ltexp),   collapse = ","), "];\n", sep = "")
  cat("var Y = [", paste(sprintf("%.2f", s$FoodShr), collapse = ","), "];\n", sep = "")
Then check that the "Select a Point" slider maximum equals the new number of
rows (it is set automatically from the data length). For another group,
change the filter (z10 == 1) and the title/intro text in the HTML section.
If the variable ranges change a lot, adjust yBottom and the tick steps.

COMMON CHANGES
- Colours: CONFIG.colors (plot) and --siap in CSS (page).
- Slider ranges or start values: pointStart, kStart, kMax.
- Labels and titles: HTML section, or svgText() calls in draw().
- Version/date: the two <p class="meta"> lines in the HTML section.

TESTING CHECKLIST AFTER EDITS
[ ] Page opens with no console errors (browser F12).
[ ] "Select a Point" moves the black diamond; the readout updates.
[ ] k = 1: one pink point (the selected one); k = 1100: almost all pink.
[ ] "Estimate y" shows pink guide lines, red markers and the error text.
[ ] "Estimate f(.)" shows the teal curve; larger k gives a smoother curve.
[ ] Works inside the Moodle iframe and on a phone.

KNOWN LIMITATIONS
- Data are static: edit section A to change them (see above).
- Tie-breaking follows data order; the R app's order for ties may differ, so
  the estimate can differ in the 3rd-4th decimal in rare cases.
- Very old browsers (no CSS flex or SVG) are not supported.
