// Insert the text of <unsafe-html> elements in a view,
// through the browsers's sanitizer API.
//
// Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>
//
sanitizeUnsafeHTML = function(element) {
    var unsafeHtmlElements = Array.from(element.getElementsByTagName('unsafe-html'));
    for(var i = 0; i < unsafeHtmlElements.length; ++ i)
    {
        var e = unsafeHtmlElements[i];
        var wrapperType = e.getAttribute('wrapper') || 'div';
        var wrapper = document.createElement(wrapperType);
        wrapper.setHTML(e.textContent);
        e.parentNode.replaceChild(wrapper, e);
    }
};
