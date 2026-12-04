'use strict';

// Motivo Info & Notes di Metafora: un solo SVG, con la verticale animata.
// Il button, gli eventi e il corpo rimangono quelli del CollapseBox nativo.
function mzStyleAccordion(control) {
    if (!control || !control.el) return;
    const root = control.el;
    const button = root.querySelector('button.silky-options-collapse-button');
    const icon = button && button.querySelector('.silky-options-collapse-icon');
    if (!icon) return;
    root.classList.add('mz-ms-info-accordion');
    button.parentElement.classList.add('mz-ms-accordion-header-cell');
    if (icon.querySelector('.mz-ms-plus-minus-icon')) return;
    const doc = root.ownerDocument;
    const svgNS = 'http://www.w3.org/2000/svg';
    const svg = doc.createElementNS(svgNS, 'svg');
    for (const [name,value] of Object.entries({class:'mz-ms-plus-minus-icon',
        viewBox:'0 0 16 16',fill:'none',stroke:'currentColor','stroke-width':'2',
        'aria-hidden':'true',focusable:'false'})) svg.setAttribute(name,value);
    for (const [name,coords] of [['horizontal',[4,8,12,8]],['vertical',[8,4,8,12]]]) {
        const line = doc.createElementNS(svgNS, 'line');
        line.setAttribute('class',name);
        ['x1','y1','x2','y2'].forEach((key,i) => line.setAttribute(key,String(coords[i])));
        svg.appendChild(line);
    }
    icon.replaceChildren(svg);
    const title = doc.createElement('span');
    title.className = 'mz-ms-accordion-title';
    // Conserva i nodi del titolo nativo, compresa l'eventuale formattazione.
    while (icon.nextSibling) title.appendChild(icon.nextSibling);
    button.appendChild(title);
}

module.exports = { style: mzStyleAccordion };
