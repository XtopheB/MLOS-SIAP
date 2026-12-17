SUPPORT VECTOR MACHINES - maintenance notes
Christophe Bontemps - V3, November 2026
Inspired by the interactive SVM demo of Jonas Greitemann (greitemann.dev/svm-demo).
The code of this widget was written from scratch.

PURPOSE
Interactive illustration of a soft-margin SVM with two classes of points in the
plane. Learners add points (or load a ready-made dataset), choose a kernel and
the cost C, and see the decision boundary, the margin, the support vectors and
the predicted regions update live.

FILES
index.html   The whole widget (HTML + CSS + JavaScript). No external libraries,
             no data file, no internet connection needed (about 35 KB).

HOSTING AND MOODLE
1. Put index.html in a GitHub repository (one folder or repo per widget).
2. Settings > Pages > deploy from the main branch.
3. In Moodle (HTML view of the editor), paste:
   <iframe src="https://USER.github.io/REPO/svm/" width="100%" height="1500"
           style="border:0" title="Support Vector Machines"></iframe>
   The page is tall (helper, plot, explanations); adjust height if it is cut.

PAGE LAYOUT
- Title, author line, credit line, foldable helper "How to use this exercise".
- Side panel: Points (class buttons, ready-made datasets, Clear), Kernel
  (selector, formula and explanation, parameter sliders), Cost C, Display
  (support vectors, margin, regions).
- Main: the plot, four statistics, and the explanation "How to read the graphic".

STRUCTURE OF index.html
1. CSS          Look and layout. Colours are variables in :root.
2. HTML         Page skeleton. Visible texts are elements with data-text="key",
                filled from TEXT.
3. JavaScript   Sections A to H:
   A. TEXT         Every visible text (edit here to rewrite the wording).
   B. CONFIG       Ranges, defaults, sizes, colours.
   C. DATA         Ready-made datasets (seeded random generators).
   D. SVM ENGINE   makeKernel, trainSVM (SMO solver), decision function f.
   E. DRAWING      svgAxes, evalGrid, contourPath, svgRegions, svgPoints.
   F. UPDATE       update(): trains the SVM and redraws plot and statistics.
   G. INTERACTION  Clicks on the plot, class buttons, kernel selection.
   H. INIT         Fills texts, builds controls, first display.

REWRITING THE TEXTS
All wording is in TEXT (section A). helpHtml, bottomHtml and the kernel
formulas/explanations (TEXT.kernels) are HTML. TEXT.credit holds the credit
line. TEXT.presets gives the dataset button labels.

CONFIG PARAMETERS
helpOpen            true = helper open at first load, false = folded.
startPreset         Dataset shown at first load ("overlapping"); null = empty.
startKernel         Kernel selected at first load ("linear").
seed, perClass      Seed of the first sample of each dataset; points per class
                    (30). Each click on a dataset button draws a new sample.
maxPoints           Maximum number of points (300).
sliders             min, max, step of the sliders. log: true means the slider
                    moves the exponent (C = 10^v, gamma = 10^v). C: 0.01 to
                    1000, start 1. gamma: 0.03 to 30.
kernels             Parameters used by each kernel and their start values (set
                    when the kernel is selected): poly degree 2, gamma 1,
                    c0 1; rbf gamma 2; sigmoid gamma 1, c0 0.
tolerance           SMO stopping tolerance (1e-3, as LIBSVM and scikit-learn).
maxIterations       Safety limit of the solver (100,000); a warning is shown if
                    it is reached.
width, height, margin   Plot size in SVG units (must match the viewBox of the
                    plot) and margins.
gridCells           Grid for the contours (100 x 100). Regions use every
                    second cell (50 x 50 squares).
regionOpacity       Background opacity: min + extra x min(1, |f|).
pointRadius, svRadius, hitRadius   Sizes; hitRadius = click distance to
                    select an existing point for removal.
colors              A (red), B (teal), boundary, margin, grid, text.
Page colours: --siap, --classA, --classB in the CSS :root.

HTML ELEMENT IDS USED BY THE SCRIPT
plot (svg); clsA, clsB (class buttons); presets (dataset buttons); clear;
kernel (select); kbox (kernel explanation); s_C, s_gamma, s_degree, s_c0
(sliders) with outputs o_*; rows row_degree, row_gamma, row_c0 (shown only for
the kernels that use them); showSV, showMargin, showRegions; m_n, m_sv, m_acc,
m_margin (statistics); warn.

DEFINITIONS
- Classes: A = +1 (red), B = -1 (teal). Data space = square [-1, 1] x [-1, 1];
  the kernels work on these coordinates, so gamma and c0 refer to them.
- Model: soft-margin SVM (C-SVC). f(x) = sum(alpha_i y_i K(x_i, x)) - rho.
  Solid line f = 0 (boundary), dashed lines f = +1 and f = -1 (margin),
  background colour = sign of f (stronger far from the boundary).
- Kernels (same definitions as LIBSVM / scikit-learn):
  linear x.z; polynomial (gamma x.z + c0)^d; RBF exp(-gamma |x - z|^2);
  sigmoid tanh(gamma x.z + c0). The sigmoid is not always a valid kernel.
- Support vectors = points with alpha > 0 (on or inside the margin, or
  misclassified). Black cross = misclassified training point.
- Statistics: training accuracy on the points drawn; margin width = 2 / |w|
  for the linear kernel only.
- The solver is SMO with second-order working-set selection, the algorithm
  of LIBSVM, written in JavaScript. It was checked against scikit-learn
  (SVC): same number of support vectors and same accuracy in all the
  cases tested (linear, polynomial, RBF, sigmoid; many values of C), decision
  values equal up to the solver tolerance (about 1e-3).

COMMON CHANGES
- Datasets: edit the GENERATORS in section C (each returns points {x, y, c}).
- Add a kernel: add a case in makeKernel, an entry in CONFIG.kernels and an
  entry in TEXT.kernels (label, formula, text).
- Colours: CONFIG.colors (plot) and --siap, --classA, --classB (page).
- Version/date: TEXT.version.

TESTING CHECKLIST AFTER EDITS
[ ] Page opens with no console errors (browser F12); helper opens/folds.
[ ] At first load: Overlapping dataset, Linear kernel, C = 1: 60 points (30 / 30),
    30 support vectors, training accuracy 85.0%, margin width 0.65.
[ ] Other values on a freshly loaded page (first sample of each dataset):
    Overlapping, Linear, C = 100:               19 SV, 86.7%, margin 0.39
    Overlapping, RBF, gamma = 2, C = 1:         25 SV, 88.3%
    Overlapping, RBF, gamma = 20, C = 100:      22 SV, 98.3%
    Overlapping, Polynomial d = 2, gamma = 1, c0 = 1, C = 1:  26 SV, 88.3%
    XOR (click once), Linear, C = 1:            60 SV, 71.7%
    XOR, RBF, gamma = 2, C = 10:                12 SV, 98.3%
    Circles (click once), RBF, gamma = 2, C = 1:  22 SV, 100.0%
    Moons (click once), RBF, gamma = 5, C = 10:   8 SV, 100.0%
[ ] Kernel selection shows only the sliders it uses (linear none; polynomial
    degree + gamma + c0; RBF gamma; sigmoid gamma + c0) and its explanation.
[ ] Click adds a point of the selected class, right-click the other class,
    click on a point removes it; clicks outside the axes are ignored.
[ ] With only one class present, the plot asks for points of both classes.
[ ] Display checkboxes hide/show rings, dashed margin and background.
[ ] Works inside the Moodle iframe and on a phone (use the class buttons:
    there is no right-click).

KNOWN LIMITATIONS
- Two variables only (the plane), and at most 300 points.
- Very large C or gamma with overlapping classes can need many iterations;
  a warning appears if the solver stops before converging.
- The kernel explanation and statistics refer to the points currently drawn,
  not to a separate validation sample.
- Very old browsers (no template literals, CSS flex, SVG) are not supported.
