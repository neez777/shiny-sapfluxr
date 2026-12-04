// Sidebar completion ticks and demo mode for the sapfluxr app.

Shiny.addCustomMessageHandler('stage-ticks', function (ticks) {
  try {
    Object.keys(ticks).forEach(function (tab) {
      var link = $('.sidebar-menu a[data-value="' + tab + '"]').first();
      if (!link.length) return;
      link.find('.stage-tick').remove();
      if (ticks[tab] === 'skip') {
        link.append('<i class="fa fa-minus-circle stage-tick skipped" title="Does not apply to these data" style="float: right; margin-top: 3px;"></i>');
      } else if (ticks[tab]) {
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

// Hover help on setting labels (Bootstrap tooltips, created on first hover
// because the inputs are often rendered after the page loads).
$(document).on('mouseenter focus', '.setting-help', function () {
  var el = $(this);
  if (!el.data('bs.tooltip')) {
    el.tooltip({container: 'body', placement: 'right', trigger: 'hover focus'});
    el.tooltip('show');
  }
});

// Collapse or expand a box by the id of the div around it, for pages that
// open the box the user needs next. Plots drawn while collapsed are resized
// once the box has opened.
Shiny.addCustomMessageHandler('box-collapse', function (msg) {
  var box = $('#' + msg.id).find('.box').first();
  if (!box.length) return;
  var collapsed = box.hasClass('collapsed-box');
  if (collapsed === !!msg.collapsed) return;
  box.find('.box-header [data-widget="collapse"]').first().trigger('click');
  if (!msg.collapsed) {
    setTimeout(function () {
      box.find('.shiny-bound-output').trigger('shown');
      $(window).trigger('resize');
    }, 600);
  }
});
