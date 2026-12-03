"use strict";
/*! byggsteg - SPDX-License-Identifier: MIT - Copyright © Josep Bigorra <jjbigorra@gmail.com>, Mu Lei <NalaGinrut@gmail.com> */
(() => {
    const reduced = typeof window.matchMedia === 'function'
        && window.matchMedia('(prefers-reduced-motion: reduce)').matches;
    const mark = (button) => {
        if (!button || button.getAttribute('data-busy') === 'true') {
            return;
        }
        button.setAttribute('data-busy', 'true');
        button.setAttribute('aria-busy', 'true');
        button.disabled = true;
        const ring = document.createElement('span');
        ring.className = 'hg-spinner inline-block align-middle mr-2 w-4 h-4';
        if (!reduced) {
            ring.className += ' animate-spin';
        }
        ring.setAttribute('aria-hidden', 'true');
        button.insertBefore(ring, button.firstChild);
    };
    const submitterOf = (form, event) => {
        const submitter = event.submitter;
        if (submitter instanceof HTMLButtonElement || submitter instanceof HTMLInputElement) {
            return submitter;
        }
        return form.querySelector('button[type="submit"]')
            || form.querySelector('button:not([type])');
    };
    document.addEventListener('submit', (event) => {
        const form = event.target;
        if (!(form instanceof HTMLFormElement)) {
            return;
        }
        if (typeof form.checkValidity !== 'function' || !form.checkValidity()) {
            return;
        }
        mark(submitterOf(form, event));
    }, true);
})();
