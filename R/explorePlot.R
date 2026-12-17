#' @rdname viewResults
#' @include viewResults.R
#' @encoding UTF-8
#' @keywords MainFunction
#' @export
explorePlot <- function(x, selectable = FALSE, maxChar = 10, ...) {
  # If the plot is an upset plot, limit the x-axis labels
  if(!is.null(attr(x, "isUpset"))){
    pTemp <- plotly::ggplotly(x, ...)
    xText <- pTemp$x$layout$xaxis$ticktext
    if(!is.null(xText) && any(nchar(xText) > maxChar)){
      pTemp$x$layout$xaxis$ticktext <- ifelse(nchar(xText) > maxChar, paste0(substr(xText, 1, maxChar - 1), "\u2026"), xText)
      pTemp <- plotly::layout(pTemp, boxmode = "group", xaxis = list(tickangle = -90))
    } else{
      pTemp <- plotly::layout(pTemp, boxmode = "group")
    }
  } else{
    pTemp <- plotly::layout(plotly::ggplotly(x, ...), boxmode = "group")
  }
  if(selectable && !is.null(attr(x, "isSelectable"))){
    pTemp <-htmlwidgets::onRender(pTemp, jsCode = "
    function(el, x) {
      // el = widget container; x = object containing the plotly data
      // plotEl isolates the internal <div>
      var plotEl = el.querySelector('.js-plotly-plot') || el;
      el.setAttribute('tabindex', '0');
      el.style.outline = 'none';
      Plotly.relayout(plotEl, { 'margin.t': 60});
      // Set containing the IDs of the selected simulations (It does not duplicate)
      var simSelected = new Set();
      // Preserves the original color of each trace
      var originalColors = x.data.map(function(tr) {
        return tr.marker && tr.marker.color ? tr.marker.color : null;
      });
      // Preserves the original sizes of each trace
      var originalSizes = x.data.map(function(tr) {
        return tr.marker && tr.marker.size !== undefined ? tr.marker.size : 6;
      });
      // Modal - Outputs and buttons
      var modal = document.createElement('div');
      modal.id = 'sel-modal';
      modal.style.cssText = 'display:none;position:fixed;inset:0;z-index:99999;' +
                            'background:rgba(0,0,0,0.4);' +
                            'align-items:center;justify-content:center;';
      modal.innerHTML = '<div style=\"background:#fff;padding:20px;border-radius:8px;' +
                        'max-width:500px;width:90%;max-height:70vh;overflow:auto;' +
                        'font-family:sans-serif;box-shadow:0 4px 20px rgba(0,0,0,0.3);\">' +
                        '<h3 style=\"margin:0 0 15px;font-size:16px;\">Selected simulations</h3>' +
                        '<div id=\"modalList\" style=\"margin-bottom:15px;font-size:13px;word-break:break-word;\">(none)</div>' +
                        '<div style=\"text-align:right;\">' +
                        '<button id=\"btn-clear\" style=\"margin-right:5px;padding:6px 12px;cursor:pointer;\">Clear</button>' +
                        '<button id=\"btn-download\" style=\"margin-right:5px;padding:6px 12px;cursor:pointer;\">Download .csv</button>' +
                        '<button id=\"btn-close-modal\" style=\"padding:6px 12px;cursor:pointer;\">Close</button>' +
                        '</div>' +
                        '</div>';
      document.body.appendChild(modal);
      // Close modal using the Close button
      document.getElementById('btn-close-modal').addEventListener('click', function() {
        document.getElementById('sel-modal').style.display = 'none';
      });
      // Close modal by clicking outside
      document.getElementById('sel-modal').addEventListener('click', function(e) {
        if (e.target === this) this.style.display = 'none';
      });
      // Floating panel - Counter and Modal
      var topDiv = document.createElement('div');
      topDiv.id = 'select-counter';
      topDiv.style.cssText = 'position:absolute;top:8px;left:20px;' +
                             'z-index:9999;' +
                             'padding:6px 14px;border:1px solid #ccc;border-radius:5px;' +
                             'background:rgba(249,249,249,0.95);' +
                             'font-family:sans-serif;font-size:13px;font-weight:bold;' +
                             'white-space:nowrap;user-select:none;';
      topDiv.textContent = 'Click to select simulations';
      topDiv.addEventListener('click', function() {
        document.getElementById('sel-modal').style.display = 'flex';
      });
      el.style.position = 'relative';
      el.appendChild(topDiv);
      // Core function - updates visual feedback
      function updateAll() {
        var ids = Array.from(simSelected);
        var idText = ids.length ? ids.join(', ') : '(none)';
        // Top counter
        var counter = document.getElementById('select-counter');
        if (ids.length === 0) {
          counter.textContent = 'Click to select simulations';
          counter.style.cursor = 'default';
          counter.title = '';
        } else {
          counter.textContent = 'Selected simulations: ' + ids.length + ' \u25be';
          counter.style.cursor = 'pointer';
          counter.title = 'Click to open the selection panel';
        }
        // IDs list
        document.getElementById('modalList').textContent = idText;
        // Buttons enabled/disabled based on selection status
        document.getElementById('btn-download').disabled = (ids.length === 0);
        document.getElementById('btn-clear').disabled = (ids.length === 0);
        // Highlight on all traces
        x.data.forEach(function(tr, i) {
          if (tr.customdata === undefined) return;
          var ids_trace = Array.isArray(tr.customdata) ? tr.customdata : [tr.customdata];
          var colorOrig = originalColors[i];
          var sizeOrig = originalSizes[i];
          var currentColor = ids_trace.map(function(idPt, j) {
            if (simSelected.has(String(idPt))) return '#d62728';
            if (Array.isArray(colorOrig)) return colorOrig[j];
            return colorOrig || '#1f77b4';
          });
          var currentSize = ids_trace.map(function(idPt, j) {
            if (simSelected.has(String(idPt))) return 8;
            if (Array.isArray(sizeOrig)) return sizeOrig[j];
            return sizeOrig;
          });
          Plotly.restyle(plotEl, {
            'marker.color': [currentColor],
            'marker.size': [currentSize]
          }, [i]);
        });
      }
      // Click listener toggles the selection of the clicked point
      plotEl.on('plotly_click', function(data) {
        el.focus();
        var pt = data.points[0];
        if (pt.customdata === undefined || pt.customdata === null) return;
        var id = String(pt.customdata);
        if (simSelected.has(id)) simSelected.delete(id);
        else simSelected.add(id);
        updateAll();
      });
      // Download button
      document.getElementById('btn-download').addEventListener('click', function() {
        var csv = 'Simulation\\n' + Array.from(simSelected).join('\\n') + '\\n';
        var blob = new Blob([csv], { type: 'text/csv;charset=utf-8;' });
        var a = document.createElement('a');
        a.href = URL.createObjectURL(blob);
        a.download = 'SelectedSimulations.csv';
        a.click();
      });
      // Clear button to empty the Set and reset the graph
      document.getElementById('btn-clear').addEventListener('click', function() {
        if (simSelected.size === 0) return;
        simSelected.clear();
        updateAll();
      });
      // Esc key clears the selection
      function clearOnEsc(e) {
        var k = e.key || e.keyCode;
        if (k !== 'Escape' && k !== 'Esc' && k !== 27) return;
        e.preventDefault(); 
        var m = document.getElementById('sel-modal');
        if (m.style.display === 'flex') {
          m.style.display = 'none';
          return;
        }
        if (simSelected.size > 0) {
          simSelected.clear();
          updateAll();
        }
      }
      document.addEventListener('keydown', clearOnEsc, true);
      // Initial state
      updateAll();
    }
  ")
  } 
  return(pTemp)
}