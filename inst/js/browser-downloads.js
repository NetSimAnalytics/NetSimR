/* The downloads of a tool on the website (see R/browser.R). There the files are made by the R
   of the page, which shinylive's service worker reaches, but Chrome sends a link with the
   download attribute (Shiny's download buttons) straight to the network, past the service
   worker (Chromium issue 468227): the website has no such file, and the download fails ("File
   wasn't available on site"). So the page fetches the file itself, which the service worker
   answers, and saves it under the name the tool gives it. */
(function () {
  'use strict';

  /* the name in the response's Content-Disposition header, as Shiny writes it */
  function savedName(response) {
    var disposition = response.headers.get('Content-Disposition') || '';
    var match = /filename\*=UTF-8''([^;]+)/i.exec(disposition);
    if (match) return decodeURIComponent(match[1]);
    match = /filename="?([^";]+)"?/i.exec(disposition);
    return match ? match[1] : 'download';
  }

  function save(blob, name) {
    var url = URL.createObjectURL(blob);
    var link = document.createElement('a');
    link.href = url;
    link.download = name;
    document.body.appendChild(link);
    link.click();
    link.remove();
    setTimeout(function () { URL.revokeObjectURL(url); }, 60000);
  }

  /* (capture, ahead of the browser's own handling of the link; Shiny still sees the click) */
  document.addEventListener('click', function (event) {
    var link = event.target.closest && event.target.closest('a.shiny-download-link');
    if (!link || !link.getAttribute('href') || link.classList.contains('disabled')) return;
    event.preventDefault();
    fetch(link.href)
      .then(function (response) {
        if (!response.ok) throw new Error('the tool answered with status ' + response.status);
        return response.blob().then(function (blob) { save(blob, savedName(response)); });
      })
      /* the tool shows its own message when it cannot make the file */
      .catch(function (error) { console.error('The download failed:', error); });
  }, true);
})();
