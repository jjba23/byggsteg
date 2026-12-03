"use strict";
/*! byggsteg - SPDX-License-Identifier: MIT - Copyright © Josep Bigorra <jjbigorra@gmail.com>, Mu Lei <NalaGinrut@gmail.com> */
(() => {
    const configNode = document.getElementById('password-strength-config');
    if (!(configNode instanceof HTMLScriptElement) || !configNode.textContent) {
        return;
    }
    let config;
    try {
        config = JSON.parse(configNode.textContent);
    }
    catch {
        return;
    }
    const tints = ['bg-stone-300 dark:bg-onyx-700',
        'bg-stone-500',
        'bg-olive-500',
        'bg-asparagus-700',
        'bg-asparagus-900'];
    const weakenedToStrongest = ['empty', 'weak', 'fair', 'good', 'strong'];
    const fields = ['new-password', 'confirm-password']
        .map((name) => document.getElementsByName(name)[0])
        .filter((field) => field instanceof HTMLInputElement);
    const reading = document.getElementById('password-strength-reading');
    const lacking = document.getElementById('password-strength-missing');
    const bars = [0, 1, 2, 3]
        .map((index) => document.getElementById('password-strength-bar-' + index));
    const kindsOf = (password) => {
        const kinds = new Set();
        for (const character of password) {
            if (character >= '0' && character <= '9') {
                kinds.add('digit');
            }
            else if (character.toLowerCase() !== character.toUpperCase()) {
                kinds.add(character === character.toUpperCase() ? 'upper' : 'lower');
            }
            else {
                kinds.add('other');
            }
        }
        return kinds;
    };
    const repeated = (password) => password.length > 1
        && [...password].every((character) => character === password[0]);
    const read = (password) => {
        const kinds = kindsOf(password);
        const misses = [];
        if (password.length < config.minimumLength) {
            misses.push('length');
        }
        if (kinds.size < config.minimumKinds && password.length < config.passphraseLength) {
            misses.push('variety');
        }
        if (repeated(password)) {
            misses.push('repetition');
        }
        let how = 'empty';
        if (password.length > 0) {
            if (password.length < config.minimumLength || kinds.size < 2 || repeated(password)) {
                how = 'weak';
            }
            else if (kinds.size < config.minimumKinds && password.length < config.passphraseLength) {
                how = 'fair';
            }
            else if (kinds.size >= 4) {
                how = 'strong';
            }
            else {
                how = 'good';
            }
        }
        return { how, misses };
    };
    const draw = () => {
        const answer = read(fields.length > 0 ? fields[0].value : '');
        const filled = weakenedToStrongest.indexOf(answer.how);
        if (reading) {
            reading.textContent = config.captions[answer.how];
        }
        if (lacking) {
            lacking.textContent = answer.misses.length > 0
                ? config.needs + ': ' + answer.misses.map((miss) => config.missing[miss]).join(', ')
                : '';
        }
        bars.forEach((bar, index) => {
            if (bar) {
                bar.className = index < filled ? tints[filled] : tints[0];
            }
        });
    };
    fields.forEach((field) => field.addEventListener('input', draw));
    draw();
})();
