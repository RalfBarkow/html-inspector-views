// Process <graphviz-element> elements in a view
//
// Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>
//
processGraphvizElements = function(element) {
    Viz.instance().then(function(viz) {
        var graphvizElements = element.getElementsByTagName('graphviz-element');
        for(var i = 0; i < graphvizElements.length; ++ i)
        {
            var e = graphvizElements[i];
            var svg = viz.renderSVGElement(e.textContent, {engine: "dot"});
            e.textContent = '';
            e.appendChild(svg);
        }
    });
};
