// Botones que envían datos al servidor
function psi(id, v) { Shiny.setInputValue(id, Object.assign({ t: Math.random() }, v), { priority: 'event' }); }
$(function () {
  Shiny.addCustomMessageHandler('arriba', function (m) {
    window.scrollTo(0, 0); $('.bslib-page-main').scrollTop(0);
    // En celular el menú tapa la pantalla: se cierra al elegir un paso
    var b = $('.bslib-sidebar-layout > .collapse-toggle[aria-expanded="true"]')[0]; if (b && window.innerWidth < 768) b.click();
    var p = document.getElementById('titulo-' + m.paso); if (p) p.focus({ preventScroll: true });
  });
  // Aviso del navegador si se intenta cerrar la app con trabajo sin guardar
  var pendiente = false;
  Shiny.addCustomMessageHandler('pendiente', function (m) { pendiente = m.si; });
  window.addEventListener('beforeunload', function (e) { if (pendiente) { e.preventDefault(); e.returnValue = ''; } });
  $(document).on('shiny:disconnected', function () { pendiente = false; $('#desconectado').css('display', 'flex'); });
  // Al reordenar con las flechas, el foco sigue en la misma alternativa
  var foco = null;
  $(document).on('click', '.mover', function () { foco = this.getAttribute('aria-label'); });
  $(document).on('shiny:value', function () {
    if (!foco) return; var f = foco;
    setTimeout(function () { var b = $('.mover').filter(function () { return this.getAttribute('aria-label') === f; })[0]; if (b) { b.focus(); foco = null; } }, 60);
  });
});
