"use strict";
/*! byggsteg - SPDX-License-Identifier: MIT - Copyright © Josep Bigorra <jjbigorra@gmail.com>, Mu Lei <NalaGinrut@gmail.com> */
(() => {
    const root = document.documentElement;
    let choice = null;
    try {
        choice = localStorage.getItem('data-theme');
    }
    catch {
    }
    const scheme = () => {
        root.style.colorScheme = root.getAttribute('data-theme') === 'light' ? 'light' : 'dark';
    };
    root.setAttribute('data-theme', choice === 'light' ? 'light' : 'dark');
    scheme();
    if (typeof MutationObserver !== 'undefined') {
        new MutationObserver(scheme).observe(root, {
            attributes: true,
            attributeFilter: ['data-theme'],
        });
    }
})();
