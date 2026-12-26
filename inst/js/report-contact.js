/* The line shown once a tool's report is downloaded (R/feedback.R): where to ask for a tool of
   one's own. It comes under the report's button, once, and nothing is sent anywhere. */
(function () {
  'use strict';
  var customTools = '@url@';

  document.addEventListener('click', function (event) {
    var button = event.target.closest && event.target.closest('a.netsimr-report-download');
    if (!button || button.classList.contains('disabled')) return;
    var row = button.closest('.netsimr-downloads') || button;
    var next = row.nextElementSibling;
    if (next && next.classList.contains('netsimr-report-contact')) return;
    var line = document.createElement('p');
    line.className = 'netsimr-report-contact sim-muted mt-2 mb-0';
    line.setAttribute('role', 'status');
    row.insertAdjacentElement('afterend', line);
    line.appendChild(document.createTextNode('Need this built around your own data and systems? '));
    var link = document.createElement('a');
    link.href = customTools;
    link.target = '_blank';
    link.rel = 'noopener noreferrer';
    link.textContent = 'See custom tools';
    line.appendChild(link);
    line.appendChild(document.createTextNode('.'));
  }, true);
})();
