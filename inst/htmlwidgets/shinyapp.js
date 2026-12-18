// A Shiny app that runs in its own process, in an iframe, and the bridge
// between it and the notebook: values that cells set go to the app's page,
// and values that the app exposes come back as the widget's inputs.
HTMLWidgets.widget({
  name: 'shinyapp',
  type: 'output',

  factory: function (el, width, height) {
    var frame = document.createElement('iframe');
    frame.style.width = '100%';
    frame.style.height = '100%';
    frame.style.border = '0';
    el.appendChild(frame);

    // The values cells set, by name, sent again when the app's page is
    // ready: it may load after them, or load again.
    var values = {};
    var ready = false;

    var post = function (message) {
      if (ready && frame.contentWindow) {
        message.jupyterNotebook = true;
        frame.contentWindow.postMessage(message, '*');
      }
    };

    window.addEventListener('message', function (event) {
      var data = event.data;
      if (event.source !== frame.contentWindow || !data || !data.jupyterNotebook) {
        return;
      }
      if (data.kind === 'ready') {
        ready = true;
        Object.keys(values).forEach(function (name) {
          post({ kind: 'value', name: name, value: values[name] });
        });
      } else if (data.kind === 'expose' && window.Shiny) {
        window.Shiny.setInputValue(el.id + '_' + data.name, data.value);
      }
    });

    if (window.Shiny) {
      window.Shiny.addCustomMessageHandler('jupyter-notebook-value', function (message) {
        if (message.id !== el.id) {
          return;
        }
        values[message.name] = message.value;
        post({ kind: 'value', name: message.name, value: message.value });
      });
    }

    return {
      renderValue: function (x) {
        if (frame.getAttribute('src') !== x.url) {
          ready = false;
          frame.setAttribute('src', x.url);
        }
      },
      resize: function () {}
    };
  }
});
