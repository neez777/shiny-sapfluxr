// Sidebar completion ticks and demo mode for the sapfluxr app.

Shiny.addCustomMessageHandler('stage-ticks', function (ticks) {
  try {
    Object.keys(ticks).forEach(function (tab) {
      var link = $('.sidebar-menu a[data-value="' + tab + '"]').first();
      if (!link.length) return;
      link.find('.stage-tick').remove();
      if (ticks[tab]) {
        link.append('<i class="fa fa-check-circle stage-tick complete" style="float: right; margin-top: 3px;"></i>');
      }
    });
  } catch (e) {
    console.error('stage ticks failed:', e);
  }
});

Shiny.addCustomMessageHandler('demo-mode', function (on) {
  $('body').toggleClass('demo-mode', !!on);
});
