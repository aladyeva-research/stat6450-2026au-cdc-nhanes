# Figure checks

The five descriptive figure scripts were executed from the bundled Step1 results. Their data checks verify the complete-case denominator (8,038), the pre-filter denominator (8,206), category counts, and missing-predictor exclusions. The centering figure verifies that matched histogram bins contain exactly the same observations before and after coding.

The predictor and centering plots retain one dot per participant in each continuous-variable panel. Only the vertical display positions are jittered; recorded age and BMI do not change. Age 80 is labeled as 80+. No simulated participant data or downsampling is used.

The exported SVG files contain native editable text, and the PDF labels remain extractable as text. All five descriptive figures use a final width of 183 mm. R generates the raster, PDF, and SVG outputs; the SVG serializer writes the same R-calculated geometry with text elements. This is an alternative to an additional SVG graphics package.

Source parsing and execution passed in R. Direct checks verified native SVG text elements and extractable PDF labels. Random-number calls in the descriptive source control display-only dot jitter.

Preview checks covered labels, legends, footnotes, sample denominators, clipping, and correspondence between the plotted counts and their source CSV files. Descriptive percentages are unweighted sample summaries. LASSO tuning uses survey examination weights; variation across repeated data splits is descriptive and is not a population confidence interval.
