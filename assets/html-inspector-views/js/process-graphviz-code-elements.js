// Process <graphviz-code> elements in a view
//
// Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>
//
processGraphvizCodeElements = function(element) {
    Viz.instance().then(function(viz) {
        var graphvizCodeElements = element.getElementsByTagName('graphviz-code');
        for(var i = 0; i < graphvizCodeElements.length; ++ i)
        {
            var e = graphvizCodeElements[i];
            var svg = viz.renderSVGElement(e.textContent);
            e.textContent = '';
            e.appendChild(svg);
        }
    });
};
