# Shared JavaScript and CSS of the interface ===============================

## JavaScript of the interface ---------------------------------------------


# Makes every explanation box collapsible: the title of a
# .nomenclature-box (.nomenclature-title) or of a .formula-box whose
# first element is a heading (h3) hides / shows the rest of the box.
# All explanation boxes start hidden; result boxes (no title
# heading) are not affected.
collapsible_boxes_js <- "
(function() {
  function init(root) {
    var boxes = (root || document).querySelectorAll('.nomenclature-box, .formula-box');
    boxes.forEach(function(box) {
      if (box.dataset.collapsible) return;
      var first = box.firstElementChild;
      var isTitle = first && (first.classList.contains('nomenclature-title') ||
        (box.classList.contains('formula-box') && /^H[2-4]$/.test(first.tagName)));
      if (!isTitle) return;
      box.dataset.collapsible = '1';
      box.classList.add('explain-box', 'box-collapsed');
      first.classList.add('box-toggle');
      first.setAttribute('title', 'Click to hide or show this explanation');
      first.addEventListener('click', function() {
        box.classList.toggle('box-collapsed');
      });
    });
  }
  // Collapsible check tables (<details>): ask Shiny to render the
  // outputs they contain when they are opened.
  document.addEventListener('toggle', function(e) {
    if (e.target && e.target.tagName === 'DETAILS' && window.jQuery) {
      jQuery(e.target).trigger(e.target.open ? 'shown' : 'hidden');
      jQuery(window).trigger('resize');
    }
  }, true);
  // Editable tables (plate layouts, sample tables): the mouse wheel
  // always scrolls the page. Handsontable otherwise captures the wheel
  // when the mouse is over the column headers, so that the page stays
  // stuck on the table.
  window.addEventListener('wheel', function(e) {
    var t = e.target;
    if (t && t.closest && t.closest('.handsontable')) {
      e.stopPropagation();
    }
  }, { capture: true, passive: true });
  // Plot tooltips: hide the tooltip when the mouse leaves the plot.
  document.addEventListener('mouseout', function(e) {
    var box = e.target && e.target.closest ? e.target.closest('.hover-plot') : null;
    if (!box) return;
    if (e.relatedTarget && box.contains(e.relatedTarget)) return;
    if (window.Shiny && Shiny.setInputValue) {
      Shiny.setInputValue(box.getAttribute('data-hover-id'), null);
    }
  });
  // Loading window: shown while long calculations run (Summary tabs of
  // the Univariate tests and Statistical models modules, PERMANOVA,
  // IBR-T / IBR index).
  var LOADING_IDS = {
    'stats_summary_table': 'Calculating the results of all variables...',
    'stats_model_log_table': 'Calculating the results of all variables...',
    'stats_profile_table': 'Calculating the results of all variables...',
    'uni_summary_table': 'Calculating the results of all variables...'
  };
  var LOADING_BUTTONS = {
    'multi_perm_run': 'Running the PERMANOVA (permutations)...',
    'multi_ibr_calculate': 'Calculating the index...'
  };
  var loadingPending = {};
  var loadingTimer = null;
  var loadingButton = false;
  function showLoading(msg) {
    jQuery('#stats-loading-popup .loading-message').text(msg);
    jQuery('#stats-loading-popup').addClass('show');
  }
  if (window.jQuery) {
    jQuery(document).on('shiny:recalculating', function(e) {
      var id = e.target && e.target.id;
      if (!(id in LOADING_IDS)) return;
      loadingPending[id] = true;
      clearTimeout(loadingTimer);
      showLoading(LOADING_IDS[id]);
    });
    jQuery(document).on('shiny:value shiny:error shiny:recalculated', function(e) {
      var id = e.target && e.target.id;
      if (!(id in loadingPending)) return;
      delete loadingPending[id];
      clearTimeout(loadingTimer);
      loadingTimer = setTimeout(function() {
        if (Object.keys(loadingPending).length === 0 && !loadingButton) {
          jQuery('#stats-loading-popup').removeClass('show');
        }
      }, 400);
    });
    // buttons that start a long calculation: window until the server is idle
    jQuery(document).on('click', Object.keys(LOADING_BUTTONS).map(function(b) { return '#' + b; }).join(', '), function() {
      loadingButton = true;
      showLoading(LOADING_BUTTONS[this.id]);
    });
    // downloads: the file is prepared by the server before the browser
    // opens the save window. R handles one request at a time: a message
    // sent just after the click is answered once the file is ready, and the
    // window then closes (30 seconds at most; a click on it closes it).
    var downloadTimer = null;
    function hideDownload() {
      clearTimeout(downloadTimer);
      if (!loadingButton && Object.keys(loadingPending).length === 0) {
        jQuery('#stats-loading-popup').removeClass('show');
      }
    }
    jQuery(document).on('click', 'a.shiny-download-link', function() {
      showLoading('Preparing the file... The save window opens as soon as it is ready.');
      clearTimeout(downloadTimer);
      downloadTimer = setTimeout(hideDownload, 30000);
      setTimeout(function() {
        if (window.Shiny && Shiny.setInputValue) {
          Shiny.setInputValue('beatox_download_ping', Date.now(), { priority: 'event' });
        }
      }, 400);
    });
    if (window.Shiny && Shiny.addCustomMessageHandler) {
      Shiny.addCustomMessageHandler('beatox_download_done', function(x) { hideDownload(); });
    } else {
      jQuery(document).on('shiny:connected', function() {
        Shiny.addCustomMessageHandler('beatox_download_done', function(x) { hideDownload(); });
      });
    }
    jQuery(document).on('click', '#stats-loading-popup', hideDownload);
    jQuery(document).on('shiny:idle', function() {
      if (!loadingButton) return;
      loadingButton = false;
      if (Object.keys(loadingPending).length === 0) jQuery('#stats-loading-popup').removeClass('show');
    });
  }
  document.addEventListener('DOMContentLoaded', function() {
    init(document);
    new MutationObserver(function() { init(document); })
      .observe(document.body, { childList: true, subtree: true });
  });
})();
"


shared_css <- "
  body {
    font-size: 17px;
  }

  /* Top navigation bar (one item per module) */
  .navbar {
    font-size: 18px;
  }

  .navbar .navbar-brand {
    font-weight: 700;
    letter-spacing: 0.5px;
  }

  .bslib-page-navbar > .container-fluid {
    padding-top: 14px;
  }

  .tab-content > .tab-pane {
    padding-top: 4px;
    margin-top: 0 !important;
  }

  /* Steps of a module: underlined tabs */
  .nav-tabs {
    border-bottom: 2px solid #dde3ea;
    margin-bottom: 10px;
  }

  .nav-tabs .nav-link {
    font-size: 17px;
    font-weight: 600;
    color: #1e3a5f;
    border: none;
    border-bottom: 3px solid transparent;
    background-color: transparent;
  }

  .nav-tabs .nav-link:hover {
    color: #2e7d9a;
    border-bottom-color: #b9d4de;
  }

  .nav-tabs .nav-link.active,
  .nav-tabs .nav-item.show .nav-link {
    color: #2e7d9a;
    background-color: transparent !important;
    border: none;
    border-bottom: 3px solid #2e7d9a;
  }

  h1 {
    font-size: 27px;
    font-weight: 700;
    color: #1e3a5f;
  }

  h2 {
    font-size: 22px;
    font-weight: 700;
    color: #1e3a5f;
  }

  h3 {
    font-size: 19px;
    font-weight: 700;
    color: #1e3a5f;
  }

  /* Spacing: same as in V26 (Bootstrap 3 values). Bootstrap 5 has
     no space above the titles, which stuck the subtitles to the
     table, button or text that precedes them. */
  body {
    line-height: 1.42857;
  }

  h1, h2, h3 {
    margin-top: 20px;
    margin-bottom: 10px;
  }

  h4, h5, h6 {
    margin-top: 10px;
    margin-bottom: 10px;
  }

  p {
    margin: 0 0 10px;
  }

  /* No space above the first title of a tab or sub-tab: the line
     break that starts the tab is hidden (except before a download
     button) and the first title has no top margin. */
  .tab-pane > br:first-child:not(:has(+ a.btn)) {
    display: none;
  }

  .tab-pane > br:first-child + :is(h1, h2, h3),
  .tab-pane > :is(h1, h2, h3):first-child {
    margin-top: 0;
  }

  .tab-pane > br:first-child + .nomenclature-box,
  .tab-pane > br:first-child + .formula-box,
  .tab-pane > br:first-child + .nomenclature-box > :is(h2, h3):first-child,
  .tab-pane > br:first-child + .formula-box > :is(h2, h3):first-child {
    margin-top: 0;
  }

  ul, ol {
    margin-top: 0;
    margin-bottom: 10px;
  }

  hr {
    margin-top: 20px;
    margin-bottom: 20px;
    border-top: 1px solid #eee;
    opacity: 1;
  }

  pre {
    margin: 0 0 10px;
    padding: 9.5px;
  }

  .form-group,
  .shiny-input-container {
    margin-bottom: 15px;
  }

  label {
    margin-bottom: 5px;
  }

  .well {
    font-size: 17px;
  }

  .nomenclature-box {
    border: 1px solid #d5dde5;
    border-radius: 8px;
    padding: 18px;
    margin-bottom: 20px;
    background-color: #f8f8f8;
  }

  .nomenclature-title {
    font-size: 19px;
    font-weight: 700;
    margin-bottom: 12px;
  }

  /* Explanation boxes: the title hides / shows the content */
  .explain-box {
    border: none !important;
    background-color: #f3f3f3 !important;
    padding: 10px 16px !important;
    margin-top: 8px !important;
    margin-bottom: 14px !important;
  }

  .box-toggle {
    cursor: pointer;
    user-select: none;
    font-size: 17px !important;
    font-weight: 600 !important;
    color: #333;
    margin-top: 0 !important;
    margin-bottom: 10px !important;
  }

  .box-toggle::after {
    content: '  (click to hide)';
    font-size: 14px;
    font-weight: 400;
    color: #666;
  }

  .box-collapsed > .box-toggle::after {
    content: '  (click to show)';
  }

  .box-collapsed > :not(.box-toggle) {
    display: none !important;
  }

  .box-collapsed > .box-toggle {
    margin-bottom: 0 !important;
  }

  .step-title {
    font-size: 21px;
    font-weight: 700;
    margin-top: 20px;
    margin-bottom: 15px;
  }

  .formula-box {
    border: 1px solid #d5dde5;
    border-radius: 8px;
    padding: 20px;
    margin-top: 15px;
    margin-bottom: 20px;
    background-color: #f4f6f9;
  }

  .formula {
    font-size: 26px;
    font-weight: 600;
    text-align: center;
    margin: 15px 15px 22px 15px;
  }

  .parameter-table {
    font-size: 16px;
  }

  /* space between an equation and the table of its parameters */
  .calc-step-extra {
    margin-top: 14px;
  }

  .status-box {
    padding: 15px;
    border-radius: 6px;
    margin-top: 10px;
    margin-bottom: 10px;
  }

  .warning-text {
    color: #b00020;
    font-weight: 600;
  }

  .success-text {
    color: #176b2c;
    font-weight: 600;
  }

  .rhandsontable {
    font-size: 16px;
  }

  /* Buttons: one theme, one format and one text size in the whole
     app; only the color changes with the category of the button:
       - loading data files (Browse...)         : blue
       - running a step (validate, import,
         calculate, apply)                       : teal
       - downloading results                     : green
       - removing wells / replicates / values    : orange
       - undoing a removal / restoring values    : gray */
  .btn {
    --btn-bg: #dcedf3;
    --btn-border: #7fb3c6;
    --btn-text: #1f5f75;
    --btn-hover: #c7e2ec;
    font-size: 15px;
    font-weight: 600;
    line-height: 1.4;
    padding: 7px 16px;
    border-radius: 6px;
    border: 1px solid var(--btn-border);
    background-color: var(--btn-bg);
    color: var(--btn-text);
    box-shadow: none;
  }

  .btn:hover,
  .btn:focus,
  .btn:active,
  .btn.active,
  .btn:first-child:active {
    border-color: var(--btn-border);
    background-color: var(--btn-hover);
    color: var(--btn-text);
  }

  .btn.btn-file {
    --btn-bg: #e4eaf3;
    --btn-border: #8ca3c2;
    --btn-text: #1e3a5f;
    --btn-hover: #d2dcea;
  }

  .btn.btn-primary,
  .btn.btn-apply {
    --btn-bg: #dcedf3;
    --btn-border: #7fb3c6;
    --btn-text: #1f5f75;
    --btn-hover: #c7e2ec;
  }

  /* download buttons: green (blue = calculation / processing steps) */
  .btn.shiny-download-link {
    --btn-bg: #e0f1e8;
    --btn-border: #86c2a3;
    --btn-text: #1d5a43;
    --btn-hover: #cbe7d8;
  }

  .btn.btn-remove {
    --btn-bg: #fde4d4;
    --btn-border: #e9a97f;
    --btn-text: #7a3b12;
    --btn-hover: #fad2b8;
  }

  .btn.btn-undo {
    --btn-bg: #eceef1;
    --btn-border: #a9b2bc;
    --btn-text: #3e4a56;
    --btn-hover: #dde1e6;
  }

  /* Browse button and file name box: same height and text size */
  .input-group > .input-group-btn,
  .input-group > .input-group-prepend {
    display: flex;
    margin-bottom: 0;
  }

  .input-group .btn.btn-file {
    display: flex;
    align-items: center;
    border-top-right-radius: 0;
    border-bottom-right-radius: 0;
  }

  .input-group > .form-control {
    font-size: 15px;
    padding: 7px 12px;
    line-height: 1.4;
  }

  /* Graph options (statistical results, titles) */
  .graph-options-note {
    font-size: 0.85em;
    color: #666;
    margin-top: -6px;
  }

  /* Labels of the inputs (text above a field or a button, text next
     to a check box) use the whole width available; only the field
     itself keeps its usual width. */
  .shiny-input-container:not(.shiny-input-container-inline) {
    width: auto;
    max-width: 100%;
  }

  .shiny-input-container > input.form-control,
  .shiny-input-container > .input-group,
  .shiny-input-container > .shiny-file-input-progress,
  .shiny-input-container > div > select,
  /* drop-down lists above the sticky tab bar */
  .selectize-dropdown {
    z-index: 1050;
  }

  .shiny-input-container > div > .selectize-control {
    width: 300px;
    max-width: 100%;
  }

  /* Plate layout tables: no horizontal scroll bar */
  .plate-hot .handsontable .wtHolder {
    overflow-x: hidden !important;
  }

  /* Tables: same presentation as in V26 (Bootstrap 3 tables) */
  .table {
    --bs-table-bg: transparent;
    --bs-table-striped-bg: #f9f9f9;
    --bs-table-hover-bg: #f5f5f5;
    border-color: #ddd;
    margin-bottom: 20px;
  }

  .table > :not(caption) > * > * {
    padding: 8px;
    line-height: 1.43;
    vertical-align: top;
    border-bottom-width: 0;
    border-top: 1px solid #ddd;
    box-shadow: none;
  }

  .table > thead > tr > th {
    vertical-align: bottom;
    border-top: 0;
    border-bottom: 2px solid #ddd;
  }

  .table > :not(:first-child) {
    border-top: 0;
  }

  .table-striped > tbody > tr:nth-of-type(odd) > * {
    --bs-table-accent-bg: #f9f9f9;
    background-color: #f9f9f9;
    color: inherit;
  }

  .table-bordered,
  .table-bordered > :not(caption) > * > * {
    border: 1px solid #ddd;
  }

  .table-bordered > thead > tr > th {
    border-bottom-width: 2px;
  }

  .shiny-table.spacing-s > thead > tr > th,
  .shiny-table.spacing-s > tbody > tr > td {
    padding: 5px 12px;
  }

  .dataTables_wrapper label {
    font-weight: 700;
  }

  /* Collapsible check tables (closed by default) */
  .check-details {
    margin: 10px 0 14px 0;
    padding: 8px 14px;
    background-color: #f3f3f3;
    border-radius: 6px;
  }

  .check-details > summary {
    cursor: pointer;
    font-weight: 600;
    color: #333;
  }

  .check-details-body {
    margin-top: 10px;
  }

  /* Plot tooltips (well / sample under the mouse) */
  .hover-plot {
    position: relative;
  }

  .plot-tooltip {
    position: absolute;
    z-index: 100;
    pointer-events: none;
    background-color: rgba(255, 255, 255, 0.96);
    border: 1px solid #555;
    border-radius: 5px;
    padding: 6px 10px;
    font-size: 15px;
    line-height: 1.35;
    box-shadow: 0 2px 6px rgba(0, 0, 0, 0.2);
    white-space: nowrap;
  }

  /* Calculation steps */
  .calc-step {
    border-left: 4px solid #2c7fb8;
    padding: 6px 14px;
    margin: 14px 0;
    background-color: #ffffff;
  }

  .calc-step-title {
    font-weight: 700;
    font-size: 18px;
  }

  .calc-step-number {
    display: inline-block;
    min-width: 28px;
    height: 28px;
    line-height: 28px;
    margin-right: 8px;
    border-radius: 14px;
    background-color: #2c7fb8;
    color: #ffffff;
    text-align: center;
    font-size: 15px;
  }

  .calc-step .formula {
    font-size: 23px;
    text-align: left;
    margin: 10px 0 8px 36px;
  }

  .calc-step p {
    margin-left: 36px;
    color: #444;
  }

  /* Color settings of the graphs (Statistical models) */
  .color-details {
    margin-top: 14px;
    padding: 10px 16px;
  }

  .color-details > summary {
    list-style: none;
    user-select: none;
    font-size: 17px;
    font-weight: 600;
    color: #333;
  }

  .color-details > summary::-webkit-details-marker {
    display: none;
  }

  .color-details > summary::after {
    content: '  (click to show)';
    font-size: 14px;
    font-weight: 400;
    color: #666;
  }

  .color-details[open] > summary::after {
    content: '  (click to hide)';
  }

  /* Loading window (Summary tab of the Statistical models) */
  .loading-popup {
    display: none;
    position: fixed;
    z-index: 2000;
    top: 50%;
    left: 50%;
    transform: translate(-50%, -50%);
    align-items: center;
    gap: 16px;
    min-width: 340px;
    padding: 20px 26px;
    background-color: #ffffff;
    border-top: 5px solid var(--bs-primary, #2e7d9a);
    border-radius: 8px;
    box-shadow: 0 8px 28px rgba(0, 0, 0, 0.25);
    font-size: 17px;
  }

  .loading-popup.show {
    display: flex;
  }

  .loading-popup .loading-spinner {
    flex: 0 0 auto;
    width: 38px;
    height: 38px;
    border: 4px solid #d6e6ec;
    border-top-color: var(--bs-primary, #2e7d9a);
    border-radius: 50%;
    animation: loading-spin 0.9s linear infinite;
  }

  .loading-popup small {
    color: #555;
  }

  @keyframes loading-spin {
    to { transform: rotate(360deg); }
  }


  /* Flagged rows (R2 below the threshold) */
  .flagged-wells {
    color: #b00020;
    font-weight: 600;
  }
"

# Styles of the example mode (banner, notes)
shared_css <- paste0(shared_css, "
  .example-banner {
    margin: 0 0 14px 0;
    padding: 10px 16px;
    background-color: #fff4d6;
    border: 1px solid #e8c25c;
    border-left: 6px solid #d99a00;
    border-radius: 6px;
    font-size: 16px;
    color: #5a4300;
  }

  .example-badge {
    display: inline-block;
    margin-right: 10px;
    padding: 2px 8px;
    border-radius: 4px;
    background-color: #d99a00;
    color: #ffffff;
    font-weight: 700;
    font-size: 13px;
    letter-spacing: 1px;
  }

  .example-note {
    margin: 6px 0 16px 0;
    padding: 10px 16px;
    background-color: #fff4d6;
    border-left: 5px solid #d99a00;
    border-radius: 6px;
  }

  .example-note ul {
    margin: 6px 0 0 0;
  }

  .example-intro {
    padding: 4px 0 0 0;
  }
")

# Editable tables (Handsontable) measure their width when they are drawn:
# when a tab or a hidden panel becomes visible, a resize event lets them
# take the full width of the page.
collapsible_boxes_js <- paste0(collapsible_boxes_js, "
(function() {
  if (!window.jQuery) return;
  jQuery(document).on('shown.bs.tab', function() {
    setTimeout(function() { jQuery(window).trigger('resize'); }, 50);
  });
  jQuery(document).on('shiny:value', function(e) {
    if (e.target && e.target.classList && e.target.classList.contains('rhandsontable')) {
      setTimeout(function() { jQuery(window).trigger('resize'); }, 50);
    }
  });
})();
")


## Dashboard layout (bs4Dash): sidebar, header, Home page ------------------

shared_css <- paste0(shared_css, "
  .brand-link .brand-text {
    font-weight: 700 !important;
    letter-spacing: 1px;
  }

  .main-sidebar .brand-link {
    text-align: center;
  }

  /* Button of the example dataset, above the Links and information section */
  .sidebar-example {
    padding: 10px 10px 4px 10px;
  }

  /* Links and information section at the top of the sidebar */
  .sidebar-info {
    padding: 8px 10px 10px 10px;
    margin-bottom: 6px;
    border-bottom: 1px solid rgba(255, 255, 255, 0.15);
    background-color: rgba(0, 0, 0, 0.12);
  }

  .sidebar-info-toggle {
    display: block;
    color: #ffffff !important;
    font-weight: 600;
    padding: 6px 4px;
  }

  .sidebar-info-caret {
    float: right;
    transition: transform 0.2s;
  }

  .sidebar-info-toggle[aria-expanded='false'] .sidebar-info-caret {
    transform: rotate(-90deg);
  }

  #sidebar-info-body > a,
  #sidebar-info-body > span {
    display: block;
    color: #c8d4e1;
    font-size: 14px;
    padding: 4px 6px;
  }

  #sidebar-info-body .orcid-link {
    display: inline;
    padding: 0;
    color: #9fd3e6;
  }

  #sidebar-info-body > a:hover {
    color: #ffffff;
  }

  .btn.btn-sidebar {
    --btn-bg: #ffffff;
    --btn-border: #ffffff;
    --btn-text: #1e3a5f;
    --btn-hover: #e4eaf3;
    display: block;
    width: 100%;
    margin: 6px 0 8px 0 !important;
    font-size: 14px;
  }

  /* Download of a figure: format, resolution and button on one line */
  .figure-download {
    display: flex;
    flex-wrap: wrap;
    align-items: flex-end;
    gap: 14px;
    margin: 8px 0 14px 0;
  }

  .figure-download .shiny-input-container {
    margin-bottom: 0;
  }

  .figure-download-field > .btn {
    margin-bottom: 2px;
  }

  /* Tables whose columns are as wide as their content */
  .table-narrow table.dataTable {
    width: auto !important;
    margin-left: 0 !important;
  }

  .nav-sidebar .nav-link p {
    font-size: 16px;
    white-space: nowrap;
  }

  /* Content of the modules */
  .content-wrapper > .content {
    padding: 16px 22px 30px 22px;
  }

  .content-wrapper h1:first-child {
    margin-top: 4px;
  }

  .home-credits {
    color: #555555;
    font-size: 0.92em;
  }

  /* Module under construction */
  .construction-box {
    max-width: 720px;
    margin-top: 20px;
    padding: 28px 30px;
    border-radius: 8px;
    border-left: 6px solid #e0a64a;
    background-color: #fff8ec;
  }

  .construction-box > .fa,
  .construction-box > .fas,
  .construction-box > svg {
    font-size: 34px;
    color: #c98a22;
  }

  /* Subtitles of the example description (Home page) */
  .example-intro h4 {
    font-size: 17px;
    font-weight: 700;
    color: #1e3a5f;
    margin-top: 16px;
  }

  /* Bibliography */
  .bibliography-list li {
    margin-bottom: 9px;
    line-height: 1.45;
  }
")

collapsible_boxes_js <- paste0(collapsible_boxes_js, "
(function() {
  // Reload the page with another address (example dataset on / off).
  function register() {
    Shiny.addCustomMessageHandler('beatox-navigate', function(search) {
      var url = window.location.pathname + (search || '');
      window.location.assign(url);
    });
  }
  if (window.Shiny && Shiny.addCustomMessageHandler) {
    register();
  } else {
    document.addEventListener('DOMContentLoaded', function() {
      if (window.jQuery) jQuery(document).on('shiny:connected', register);
    });
  }
})();
")


## Priority of the CSS of the application over the dashboard theme ---------
# The dashboard theme (AdminLTE compiled by 'fresh') is loaded after
# the CSS of the application and would override the titles and buttons
# (Bootstrap defaults). Every selector of the application CSS is
# therefore prefixed with "html body", which gives it a higher
# specificity, so that the titles and buttons keep the presentation of
# the application. Keyframes (from / to / %) are left unchanged.
# Splits a selector list on the commas that are not inside parentheses
# (e.g., ":is(h1, h2, h3)" stays one selector).
css_split_selectors <- function(sel) {
  chars <- strsplit(sel, "")[[1]]
  depth <- cumsum((chars == "(") - (chars == ")"))
  cut <- which(chars == "," & depth == 0)
  starts <- c(1, cut + 1)
  ends <- c(cut - 1, length(chars))
  substring(sel, starts, ends)
}

css_boost <- function(css) {
  m <- gregexpr("[^{}]+\\{[^{}]*\\}", css)
  rules <- regmatches(css, m)[[1]]
  boosted <- vapply(rules, function(rule) {
    brace <- regexpr("\\{", rule)
    sel_part <- substr(rule, 1, brace - 1)
    body <- substr(rule, brace, nchar(rule))
    comments <- paste(regmatches(sel_part, gregexpr("(?s)/\\*.*?\\*/", sel_part, perl = TRUE))[[1]], collapse = " ")
    sel <- trimws(gsub("(?s)/\\*.*?\\*/", "", sel_part, perl = TRUE))
    if (grepl("^@", sel) || grepl("^(from|to|[0-9.]+%)$", sel)) {
      return(rule)
    }
    sels <- trimws(css_split_selectors(sel))
    sels <- ifelse(grepl("^(html|body)\\b", sels), paste("html", sub("^html\\s*", "", sels)),
      paste("html body", sels)
    )
    paste0("\n  ", comments, "\n  ", paste(sels, collapse = ",\n  "), " ", body)
  }, character(1), USE.NAMES = FALSE)
  regmatches(css, m)[[1]] <- boosted
  css
}

# Brush of the plate tables and context menu of the calibration plots
# (utils_layout_tools.R)
shared_css <- paste0(shared_css, plate_tools_css, graph_style_css, figure_composer_css)
collapsible_boxes_js <- paste0(collapsible_boxes_js, plate_tools_js, settings_below_tabs_js, section_toggle_js)

shared_css <- css_boost(shared_css)
