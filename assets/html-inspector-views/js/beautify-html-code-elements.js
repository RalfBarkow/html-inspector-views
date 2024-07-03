processHtmlCodeElements = function(element) {
    var htmlCodeElements = element.getElementsByTagName('html-code');
    for(var i = 0; i < htmlCodeElements.length; ++ i)
    {
        var e = htmlCodeElements[i];
        var p = document.createElement('pre');
        p.textContent = html_beautify(e.innerHTML);
        e.textContent = '';
        e.appendChild(p);
    }
};
