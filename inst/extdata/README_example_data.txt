BEATOX - example data (SIMULATED for demonstration purposes; true values in the
sheet "True values (simulation)" of Plate_layouts_example.xlsx)
================================================================================================

Open the application with all these files loaded:  BEATOX::beatox_example()

Scenario:
  To evaluate the effects of trifluoroacetic acid (TFA) on marine organisms,
  blue mussels (Mytilus edulis) were exposed for 28 days to three
  experimental treatments under controlled laboratory conditions: Low TFA (1
  µg/L), High TFA (100 µg/L), and a Control. Each treatment group comprised
  three replicate tanks of eight mussels (n = 24 per condition). Biochemical
  assays were conducted on the cytosolic fraction of digestive gland
  extracts, with each sample analyzed in triplicate wells across three assay
  plates.

Samples plates: plate 1 = tanks T1 (Control), T4 (Low TFA), T7 (High TFA);
plate 2 = tanks T2, T5, T8; plate 3 = tanks T3, T6, T9. Samples: T<tank>-I<individual>.
Plate layouts: sheets of Plate_layouts_example.xlsx.

Catalase: Catalase_kinetics_all_samples.xlsx, one column per cuvette (kinetic of
120 s at 240 nm, one reading every 5 s), in the layout of a file obtained by
grouping the exports of the spectrophotometer (names in row 1, 'Time/s' / 'Abs'
in row 2). 5 uL of extract in 500 uL (495 uL of H2O2 solution); two Blank
cuvettes ("Blank 1", "Blank 2").

Sample tables (tab 01):
  Proteins : dilution factor 1.
  AChE     : sample volume 5 uL, dilution factor 1.
  GST      : sample volume 10 uL, dilution factor 1.
  SOD      : sample volume 10 uL, dilution factor 1/16; volume of standard 10 uL.
  LOOH     : sample volume 5 uL (same as the standards), dilution factor 1.

Abnormal values included on purpose:
  - Proteins, samples plate 1, well E08 (T7-I2): extract loaded twice, absorbance above the calibration range.
  - AChE, samples plate 2, well D01 (T5-I4): air bubble, erratic kinetics (R2 below the threshold).
  - GST, samples plate 1, well A12 (T1-I3): extract not dispensed, slope close to the Blank wells (visible in the technical replicate results).
  - Catalase, measurement T5-I2: cuvette not mixed at once, the decrease starts after 15 s (R2 below the threshold over 0-1 min; see the automatic selection of the most linear part of the window).
  - Catalase, measurement T2-I5: initial absorbance 1.12, above the range of the protocol (0.8-1.0).
  - Catalase, extract T7-I4 measured twice, with 5 uL and with 10 uL ("T7-I4 5UL" and "T7-I4 10UL"): the volume written in the name is used; measurements made with different volumes are not technical replicates and are not averaged (keep one of them).
  - LOOH: extract T5-I3 with an abnormally high LOOH value (to be examined in the Univariate tests and Statistical models modules).

Statistics_example.csv: one row per mussel, values obtained by processing the
plates with BEATOX (default parameters; abnormal AChE well P2-D01, GST well P1-A12
catalase measurements T5-I2 and T7-I4 10UL removed; column CAT = catalase specific activity in
U/mg protein). True values of the simulation: sheet 'True values (simulation)' of
Plate_layouts_example.xlsx.
