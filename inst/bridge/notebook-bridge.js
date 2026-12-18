// In a Shiny app's page, shown in a notebook by jupyter.htmlwidgets: the
// app's side of the bridge to the notebook, through the page around it.
(function () {
  if (window.parent === window || !window.Shiny) {
    return;
  }
  var connected = false;
  var queue = [];

  var setValue = function (message) {
    window.Shiny.setInputValue('jupyter_notebook_' + message.name, message.value);
  };

  window.addEventListener('message', function (event) {
    var data = event.data;
    if (event.source !== window.parent || !data || !data.jupyterNotebook) {
      return;
    }
    if (data.kind === 'value') {
      if (connected) {
        setValue(data);
      } else {
        queue.push(data);
      }
    }
  });

  window.jQuery(document).on('shiny:connected', function () {
    connected = true;
    queue.forEach(setValue);
    queue = [];
  });

  window.Shiny.addCustomMessageHandler('jupyter-notebook-expose', function (message) {
    window.parent.postMessage(
      { jupyterNotebook: true, kind: 'expose', name: message.name, value: message.value },
      '*'
    );
  });

  window.parent.postMessage({ jupyterNotebook: true, kind: 'ready' }, '*');
})();
