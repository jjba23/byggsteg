"use strict";
/*! byggsteg - SPDX-License-Identifier: MIT - Copyright © Josep Bigorra <jjbigorra@gmail.com>, Mu Lei <NalaGinrut@gmail.com> */
(() => {
    const list = document.getElementById('logs-list');
    if (!list || !window.fetch) {
        return;
    }
    const url = list.getAttribute('data-logs-status-url') || '/logs-status';
    const head = list.getAttribute('data-logs-head');
    const seconds = 3;
    const idle = 15;
    const longest = 30;
    let wait = seconds;
    let timer = null;
    const rows = () => list.querySelectorAll('[data-log-row]');
    const stillToCome = () => {
        const nodes = rows();
        const ids = [];
        for (const node of nodes) {
            if (node.getAttribute('data-log-running') === 'true') {
                const id = node.getAttribute('data-log-row');
                if (id) {
                    ids.push(id);
                }
            }
        }
        return ids;
    };
    const place = (root, name) => root.querySelector('[' + name + ']');
    const apply = (row, answered, name) => {
        const here = place(row, name);
        const there = place(answered, name);
        if (!here || !there) {
            return;
        }
        here.innerHTML = there.innerHTML;
        here.hidden = !there.firstElementChild;
    };
    const draw = (html) => {
        const holder = document.createElement('div');
        holder.innerHTML = html;
        const answered = holder.querySelectorAll('[data-log-row]');
        const fresh = [];
        for (const answer of answered) {
            const id = answer.getAttribute('data-log-row');
            const row = id ? list.querySelector('[data-log-row="' + id + '"]') : null;
            if (!row) {
                fresh.push(answer);
                continue;
            }
            row.setAttribute('data-log-running', answer.getAttribute('data-log-running') || 'false');
            apply(row, answer, 'data-log-status');
            apply(row, answer, 'data-log-actions');
        }
        for (let index = fresh.length - 1; index >= 0; index--) {
            list.insertBefore(fresh[index], list.firstChild);
        }
    };
    const stop = () => {
        if (timer !== null) {
            clearTimeout(timer);
            timer = null;
        }
    };
    const schedule = (delay) => {
        stop();
        timer = window.setTimeout(ask, delay * 1000);
    };
    const pace = () => {
        if (stillToCome().length) {
            return seconds;
        }
        if (head) {
            return idle;
        }
        return null;
    };
    const ask = () => {
        const ids = stillToCome();
        const next = pace();
        if (next === null) {
            stop();
            return;
        }
        const query = url + '?ids=' + ids.join(',')
            + (head ? '&head=' + head : '') + '&at=' + new Date().getTime();
        fetch(query, { credentials: 'same-origin' })
            .then((response) => {
            if (!response.ok) {
                throw new Error('the rows were not answered');
            }
            return response.text();
        })
            .then((html) => {
            wait = seconds;
            draw(html);
            const after = pace();
            if (after !== null) {
                schedule(after);
            }
            else {
                stop();
            }
        })
            .catch(() => {
            wait = Math.min(wait * 2, longest);
            if (head || stillToCome().length) {
                schedule(wait);
            }
            else {
                stop();
            }
        });
    };
    if (pace() !== null) {
        schedule(seconds);
    }
})();
