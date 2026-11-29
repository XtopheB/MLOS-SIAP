PLAYING WITH THE REGRESSION LINE - maintenance notes
Christophe Bontemps (SIAP) - V3.1, November 2026

PURPOSE
Interactive widget: learners move a line (Y = b0 + b1 X) through 150 random
points, then compare it with the OLS regression line and its 95% confidence
band. Port of the R Shiny app (ui.R / server.R).

FILES
index.html   The whole widget (HTML + CSS + JavaScript). No external
             libraries, no internet connection needed.

HOSTING AND MOODLE
1. Put index.html in a GitHub repository (one folder or repo per widget).
2. Settings > Pages > deploy from the main branch.
3. In Moodle (HTML view of the editor), paste:
   <iframe src="https://USER.github.io/REPO/" width="100%" height="820"
           style="border:0"></iframe>
   Increase height if the plot is cut on small screens.

STRUCTURE OF index.html
1. CSS          Look and layout. Main blue is --siap in :root.
2. HTML         Title, side panel (checkboxes, sliders, button), <svg id="plot">.
3. JavaScript   Sections A to F:
   A. CONFIG        All tunable values.
   B. HELPERS       toX/toY (data -> SVG coordinates), randn, fmt1, equationText.
   C. DATA / STATS  newData() simulates the sample; fitOLS() computes the fit.
   D. DRAWING       svgAxes, svgFit, svgPoints, svgUserLine, svgTitle:
                    each returns SVG text for one plot element.
   E. DRAW          draw() reads the controls and rebuilds the whole plot.
   F. INIT          Sets slider ranges from CONFIG, adds event listeners.

CONFIG PARAMETERS
nPoints                   Number of simulated points (150).
trueIntercept, trueSlope  Model used to simulate y (1 and 0.7).
noiseSd                   Standard deviation of the noise (1).
axisLimit                 Axes run from -axisLimit to +axisLimit (3).
sliderB0 {min,max,step,start}   Constant slider (-2 to 2, start -0.5).
sliderB1 {min,max,step}         Slope slider (-1 to 2).
randomSlope {min,max}     Range of the random initial slope (-1 to 1.5).
zCritical                 1.959964 = 95% band. For 90% use 1.644854.
width, height, margin     Plot size in SVG units. Keep width/height equal to
                          the viewBox in <svg id="plot"> (HTML section).
colors, pointRadius,      Appearance.
userLineWidth, fitLineWidth, bandOpacity

HTML ELEMENT IDS USED BY THE SCRIPT
show_line (checkbox)   Shows sliders and the user line.
show_reg  (checkbox)   Shows the OLS line and band.
b0, b1 (sliders)       Learner's coefficients; b0v, b1v show their values.
controls (div)         Wrapper hidden unless show_line is ticked.
new_data (button)      Draws a new random sample.
plot (svg)             Target of draw().

COMMON CHANGES
- Different true model or noise: edit trueIntercept, trueSlope, noiseSd.
- More/fewer points: nPoints.
- Colours: CONFIG.colors (plot) and --siap in CSS (page).
- New label or title: edit the HTML section, or svgTitle() calls in draw().
- Version/date: the two <p class="meta"> lines in the HTML section.

HOW IT WORKS (BRIEF)
- The plot is redrawn from scratch on every change (draw()). Order in draw()
  is the stacking order: band and OLS line, points, learner's line.
- The OLS band uses se = s * sqrt(1/n + (x - mean_x)^2 / Sxx) and a t quantile
  approximated from zCritical (error below 0.001 for n = 150).
- The first slope is random on every page load, as in the Shiny app.

TESTING CHECKLIST AFTER EDITS
[ ] Page opens with no console errors (browser F12).
[ ] Ticking "Play with" shows sliders, blue line and title; unticking hides them.
[ ] Sliders update the line and equation live.
[ ] "Show Regression Line" shows red line, grey band and equation.
[ ] "New data" changes the points and the red line.
[ ] Works inside the Moodle iframe and on a phone (layout wraps to one column).

KNOWN LIMITATIONS
- Random data: learners do not all see the same points (no seed by design).
- The t quantile is an approximation, not an exact table value.
- Very old browsers (no CSS flex or SVG) are not supported.
