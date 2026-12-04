// GHCNM Explorer JavaScript Bridge

$(document).on('shiny:connected', function () {
    // console.log("Shiny connected to bridge");
});

// Freeze/Unfreeze UI (loading spinner overlay)
Shiny.addCustomMessageHandler('freezeUI', function (message) {
    $('body').addClass('ui-frozen');
    $('.frozen-overlay').addClass('active');
    $('.frozen-overlay-message').html(message.text || 'Loading data...');
});

Shiny.addCustomMessageHandler('unfreezeUI', function (message) {
    $('body').removeClass('ui-frozen');
    $('.frozen-overlay').removeClass('active');
});

// Update parent page URL and context
Shiny.addCustomMessageHandler('updateParentURL', function (message) {
    // console.log("Updating parent URL with GHCNM state:", message);

    // Notify parent window when embedded in an iframe
    if (window.parent !== window) {
        window.parent.postMessage({
            type: 'ghcnm-state-update',
            station: message.station || null,
            stationName: message.stationName || null,
            country: message.country || null,
            parameter: message.parameter || null,
            month: message.month || null,
            yearStart: message.yearStart || null,
            yearEnd: message.yearEnd || null
        }, '*');
    }
});

$(document).ready(function () {
    // Layer Control Interactions (using delegation for robustness)
    $(document).on('mouseenter', '.map-layer-control', function () {
        $(this).addClass('expanded');
    });

    $(document).on('mouseleave', '.map-layer-control', function () {
        $(this).removeClass('expanded');
    });

    $(document).on('change', '.map-layer-control input[type="radio"]', function () {
        $('.map-layer-control').removeClass('expanded');
    });

    // Escape key to close maximized plot
    $(document).on('keydown', function(e) {
        if (e.key === "Escape") {
            Shiny.setInputValue('escape_key_pressed', Math.random());
        }
    });
});
