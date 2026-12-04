'use strict';
// Aspetto riutilizzabile: valore, binding, label, tastiera e disabled restano nativi.
module.exports = function mzToggle(mzControl) {
    if (!mzControl || !mzControl.el) return;
    mzControl.el.classList.add('mz-ms-toggle');
    const mzInput = mzControl.el.querySelector('input[type="checkbox"]');
    if (mzInput) mzInput.setAttribute('role', 'switch');
    // SVG decorativo diretto: le maschere CSS data-URL non sono uniformi
    // nei runtime Linux/Windows e possono lasciare un rettangolo pieno.
    const mzLabel = mzControl.label || mzControl.el.querySelector('label > span');
    if (!mzLabel || mzLabel.querySelector('.mz-ms-back-transform-icon')) return;
    const mzDoc = mzControl.el.ownerDocument;
    const mzNS = 'http://www.w3.org/2000/svg';
    const mzIcon = mzDoc.createElementNS(mzNS, 'svg');
    for (const [mzName,mzValue] of Object.entries({class:'mz-ms-back-transform-icon',
        viewBox:'0 0 20 20',fill:'none',stroke:'currentColor','stroke-width':'1.5',
        'stroke-linecap':'round','stroke-linejoin':'round','aria-hidden':'true',focusable:'false'}))
        mzIcon.setAttribute(mzName,mzValue);
    const mzPath = mzDoc.createElementNS(mzNS, 'path');
    mzPath.setAttribute('d','M7 3 3 7l4 4M3 7h8a5 5 0 0 1 0 10H8');
    mzIcon.appendChild(mzPath);
    mzLabel.appendChild(mzIcon);
};
