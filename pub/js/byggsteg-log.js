"use strict";
/*! byggsteg - SPDX-License-Identifier: MIT - Copyright © Josep Bigorra <jjbigorra@gmail.com>, Mu Lei <NalaGinrut@gmail.com> */
(() => {
    const root = document.getElementById('job-view');
    if (!root) {
        return;
    }
    const handles = root.querySelectorAll('[data-log-resize]');
    if (!handles.length) {
        return;
    }
    const storage = 'byggsteg-log-panes';
    let sizes = {};
    try {
        const parsed = JSON.parse(localStorage.getItem(storage) || '{}');
        sizes = typeof parsed === 'object' && parsed !== null
            ? parsed
            : {};
    }
    catch {
        sizes = {};
    }
    const ids = {
        graph: 'job-graph-pane',
        output: 'job-output-pane',
        sidebar: 'job-sidebar',
    };
    const boxFor = (name) => {
        const id = ids[name];
        return id ? document.getElementById(id) : null;
    };
    const wide = () => typeof window.matchMedia === 'function'
        ? window.matchMedia('(min-width: 1024px)').matches
        : window.innerWidth >= 1024;
    const limits = (name) => {
        if (name === 'sidebar') {
            return { low: 0.2, high: 0.55 };
        }
        const page = window.innerHeight || 800;
        if (name === 'output') {
            return { low: 160, high: Math.max(240, Math.round(page * 0.82)) };
        }
        if (name === 'graph') {
            return { low: 80, high: Math.max(180, Math.round(page * 0.55)) };
        }
        return { low: 80, high: Math.max(200, Math.round(page * 0.65)) };
    };
    const clamp = (value, low, high) => Math.min(high, Math.max(low, value));
    const remembered = (name) => {
        const value = sizes[name];
        return typeof value === 'number' && isFinite(value) ? value : null;
    };
    const current = (name) => {
        const box = boxFor(name);
        if (!box) {
            return 0;
        }
        if (name === 'sidebar') {
            const row = root.getBoundingClientRect().width;
            return row ? box.getBoundingClientRect().width / row : 1 / 3;
        }
        return box.getBoundingClientRect().height;
    };
    const paint = (name, value) => {
        const box = boxFor(name);
        if (!box) {
            return;
        }
        if (name === 'sidebar') {
            if (wide()) {
                const percent = (value * 100).toFixed(3) + '%';
                box.style.width = percent;
                box.style.flex = '0 0 ' + percent;
            }
            else {
                box.style.width = '';
                box.style.flex = '';
            }
            return;
        }
        const atEnd = name === 'output'
            ? box.scrollTop + box.clientHeight >= box.scrollHeight - 24
            : false;
        box.style.height = value + 'px';
        if (name === 'output') {
            const raw = root.querySelector('[data-log-pane="raw"]');
            if (raw) {
                raw.style.height = value + 'px';
            }
            if (atEnd) {
                box.scrollTop = box.scrollHeight;
            }
        }
    };
    const announce = (handle, name, value) => {
        const range = limits(name);
        const scale = name === 'sidebar' ? 100 : 1;
        handle.setAttribute('aria-valuemin', String(Math.round(range.low * scale)));
        handle.setAttribute('aria-valuemax', String(Math.round(range.high * scale)));
        handle.setAttribute('aria-valuenow', String(Math.round(value * scale)));
        handle.setAttribute('aria-valuetext', Math.round(value * scale) +
            (name === 'sidebar' ? '%' : 'px'));
    };
    const keep = (name, value) => {
        sizes[name] = value;
        try {
            localStorage.setItem(storage, JSON.stringify(sizes));
        }
        catch { }
    };
    const handleOf = (name) => root.querySelector('[data-log-resize="' + name + '"]');
    const forget = (name) => {
        const box = boxFor(name);
        delete sizes[name];
        if (box) {
            if (name === 'sidebar') {
                box.style.width = '';
                box.style.flex = '';
            }
            else {
                box.style.height = '';
                if (name === 'output') {
                    const raw = root.querySelector('[data-log-pane="raw"]');
                    if (raw) {
                        raw.style.height = '';
                    }
                }
            }
        }
        try {
            if (Object.keys(sizes).length) {
                localStorage.setItem(storage, JSON.stringify(sizes));
            }
            else {
                localStorage.removeItem(storage);
            }
        }
        catch { }
        const handle = handleOf(name);
        if (handle) {
            announce(handle, name, name === 'sidebar' ? 1 / 3 : current(name));
        }
    };
    const start = (event) => {
        const handle = event.currentTarget;
        if (!(handle instanceof HTMLElement)) {
            return;
        }
        const name = handle.getAttribute('data-log-resize');
        if (!name) {
            return;
        }
        if (name === 'sidebar' && !wide()) {
            return;
        }
        if (!boxFor(name)) {
            return;
        }
        event.preventDefault();
        const from = current(name);
        const row = root.getBoundingClientRect().width || 1;
        const origin = name === 'sidebar' ? event.clientX : event.clientY;
        let moved = false;
        const move = (moveEvent) => {
            const delta = (name === 'sidebar' ? moveEvent.clientX : moveEvent.clientY)
                - origin;
            const range = limits(name);
            const next = clamp(from + (name === 'sidebar' ? delta / row : delta), range.low, range.high);
            paint(name, next);
            announce(handle, name, next);
            moved = true;
        };
        const finish = () => {
            window.removeEventListener('pointermove', move);
            window.removeEventListener('pointerup', finish);
            window.removeEventListener('pointercancel', finish);
            document.body.style.cursor = '';
            document.body.style.userSelect = '';
            if (moved) {
                keep(name, current(name));
            }
            else {
                announce(handle, name, current(name));
            }
        };
        window.addEventListener('pointermove', move);
        window.addEventListener('pointerup', finish);
        window.addEventListener('pointercancel', finish);
        document.body.style.cursor = name === 'sidebar' ? 'col-resize' : 'row-resize';
        document.body.style.userSelect = 'none';
    };
    const keydown = (event) => {
        const handle = event.currentTarget;
        if (!(handle instanceof HTMLElement)) {
            return;
        }
        const name = handle.getAttribute('data-log-resize');
        if (!name) {
            return;
        }
        if (name === 'sidebar' && !wide()) {
            return;
        }
        const range = limits(name);
        const step = name === 'sidebar'
            ? (event.shiftKey ? 0.05 : 0.02)
            : (event.shiftKey ? 64 : 16);
        let value = current(name);
        if (name === 'sidebar') {
            if (event.key === 'ArrowLeft') {
                value -= step;
            }
            else if (event.key === 'ArrowRight') {
                value += step;
            }
            else if (event.key === 'Home') {
                value = range.low;
            }
            else if (event.key === 'End') {
                value = range.high;
            }
            else {
                return;
            }
        }
        else {
            if (event.key === 'ArrowUp') {
                value -= step;
            }
            else if (event.key === 'ArrowDown') {
                value += step;
            }
            else if (event.key === 'Home') {
                value = range.low;
            }
            else if (event.key === 'End') {
                value = range.high;
            }
            else {
                return;
            }
        }
        event.preventDefault();
        value = clamp(value, range.low, range.high);
        paint(name, value);
        announce(handle, name, value);
        keep(name, value);
    };
    const reset = (event) => {
        event.preventDefault();
        const handle = event.currentTarget;
        if (!(handle instanceof HTMLElement)) {
            return;
        }
        const name = handle.getAttribute('data-log-resize');
        if (name) {
            forget(name);
        }
    };
    for (const handle of handles) {
        const name = handle.getAttribute('data-log-resize');
        if (!name || !boxFor(name)) {
            continue;
        }
        handle.style.display = '';
        let value = remembered(name);
        if (value !== null && !(name === 'sidebar' && !wide())) {
            value = clamp(value, limits(name).low, limits(name).high);
            paint(name, value);
        }
        announce(handle, name, name === 'sidebar' && !wide() ? 1 / 3
            : value !== null ? clamp(value, limits(name).low, limits(name).high)
                : current(name));
        handle.addEventListener('pointerdown', start);
        handle.addEventListener('keydown', keydown);
        handle.addEventListener('dblclick', reset);
    }
    window.addEventListener('resize', () => {
        for (const handle of handles) {
            const name = handle.getAttribute('data-log-resize');
            if (!name || !boxFor(name)) {
                continue;
            }
            const rememberedValue = remembered(name);
            if (name === 'sidebar' && !wide()) {
                paint(name, 1 / 3);
                announce(handle, name, 1 / 3);
            }
            else if (rememberedValue !== null) {
                const value = clamp(rememberedValue, limits(name).low, limits(name).high);
                paint(name, value);
                announce(handle, name, value);
            }
            else {
                announce(handle, name, current(name));
            }
        }
    });
})();
(() => {
    const section = document.getElementById('job-log');
    if (!section || !window.fetch) {
        return;
    }
    const url = section.getAttribute('data-log-url');
    const stateUrl = section.getAttribute('data-log-state-url');
    let view = 'output';
    const read = { output: true, raw: false };
    let timer = null;
    let stateTimer = null;
    let busy = false;
    let stateBusy = false;
    const seconds = 3;
    const longest = 30;
    let wait = seconds;
    let stateWait = seconds;
    const pane = (name) => section.querySelector('[data-log-pane="' + name + '"]');
    const running = () => section.getAttribute('data-log-running') === 'true';
    const atTheEnd = () => {
        const box = pane(view);
        if (!box) {
            return true;
        }
        return box.scrollTop + box.clientHeight >= box.scrollHeight - 24;
    };
    const followTheEnd = () => {
        const box = pane(view);
        if (box && box.scrollHeight > box.clientHeight) {
            box.scrollTop = box.scrollHeight;
        }
    };
    const unfolded = () => {
        const indexes = [];
        const open = section.querySelectorAll('[data-frames-toggle][aria-expanded="true"]');
        for (const button of open) {
            const index = button.getAttribute('data-frames-index');
            if (index) {
                indexes.push(index);
            }
        }
        return indexes;
    };
    const unfold = (button, open) => {
        const group = button.parentNode;
        const frames = group instanceof Element
            ? group.querySelector('[data-frames]')
            : null;
        const caret = button.querySelector('[data-frames-caret]');
        if (frames) {
            frames.hidden = !open;
        }
        if (caret) {
            caret.textContent = open ? '\u25be' : '\u25b8';
        }
        button.setAttribute('aria-expanded', open ? 'true' : 'false');
    };
    const unfoldAgain = (indexes) => {
        for (const index of indexes) {
            const button = section.querySelector('[data-frames-toggle][data-frames-index="' + index + '"]');
            if (button) {
                unfold(button, true);
            }
        }
    };
    const openSteps = () => {
        const indexes = [];
        const open = section.querySelectorAll('[data-log-section][open]');
        for (const step of open) {
            const index = step.getAttribute('data-log-section');
            if (index) {
                indexes.push(index);
            }
        }
        return indexes;
    };
    const drawSteps = (indexes, open) => {
        const steps = section.querySelectorAll('[data-log-section]');
        for (const step of steps) {
            const index = step.getAttribute('data-log-section');
            step.open = open && index !== null && indexes.indexOf(index) !== -1;
        }
    };
    let choseSteps = false;
    document.addEventListener('toggle', (event) => {
        const target = event.target;
        if (target instanceof Element && target.hasAttribute('data-log-section')) {
            choseSteps = true;
        }
    }, true);
    const redraw = (state) => {
        const places = ['data-log-status', 'data-log-live', 'data-log-facts',
            'data-log-actions', 'data-log-graph',
            'data-log-diagnostics', 'data-log-usage'];
        for (const name of places) {
            const here = document.querySelector('[' + name + ']');
            const there = state.querySelector('[' + name + ']');
            if (!here || !there) {
                continue;
            }
            if (here.hasAttribute('aria-busy')) {
                here.setAttribute('aria-busy', 'false');
            }
            if (here.innerHTML !== there.innerHTML) {
                here.innerHTML = there.innerHTML;
                here.hidden = !there.firstElementChild;
            }
        }
    };
    const refreshState = () => {
        if (!stateUrl || stateBusy) {
            return;
        }
        stateBusy = true;
        fetch(stateUrl + '?at=' + new Date().getTime(), { credentials: 'same-origin' })
            .then((response) => {
            if (!response.ok) {
                throw new Error('the state was not answered');
            }
            return response.text();
        })
            .then((html) => {
            stateBusy = false;
            stateWait = seconds;
            const holder = document.createElement('div');
            holder.innerHTML = html;
            const state = holder.firstElementChild;
            if (!state || !state.hasAttribute('data-log-state')) {
                if (running()) {
                    scheduleState(stateWait);
                }
                else {
                    stopState();
                }
                return;
            }
            redraw(state);
            section.setAttribute('data-log-running', state.getAttribute('data-log-running') || 'false');
            section.setAttribute('data-log-length', state.getAttribute('data-log-length') || '');
            if (running()) {
                scheduleState(seconds);
            }
            else {
                stopState();
            }
        })
            .catch(() => {
            stateBusy = false;
            stateWait = Math.min(stateWait * 2, longest);
            if (running()) {
                scheduleState(stateWait);
            }
            else {
                stopState();
            }
        });
    };
    const choose = (name) => {
        view = name;
        const tabs = section.querySelectorAll('[data-log-tab]');
        for (const tab of tabs) {
            const chosen = tab.getAttribute('data-log-tab') === name;
            tab.setAttribute('aria-pressed', chosen ? 'true' : 'false');
            const face = tab.getAttribute(chosen ? 'data-log-tab-chosen'
                : 'data-log-tab-rest');
            if (face) {
                tab.className = face;
            }
        }
        const output = pane('output');
        if (output) {
            output.hidden = name !== 'output';
        }
        const raw = pane('raw');
        if (raw) {
            raw.hidden = name !== 'raw';
        }
        try {
            localStorage.setItem('log-view', name);
        }
        catch { }
        if (!read[name]) {
            follow(name);
        }
    };
    const stop = () => {
        if (timer !== null) {
            clearTimeout(timer);
            timer = null;
        }
    };
    const stopState = () => {
        if (stateTimer !== null) {
            clearTimeout(stateTimer);
            stateTimer = null;
        }
    };
    const schedule = (delay) => {
        stop();
        timer = window.setTimeout(() => { follow(view); }, delay * 1000);
    };
    const scheduleState = (delay) => {
        stopState();
        stateTimer = window.setTimeout(refreshState, delay * 1000);
    };
    const follow = (name) => {
        if (busy || !url) {
            return;
        }
        busy = true;
        const target = pane(name);
        if (!target) {
            busy = false;
            return;
        }
        const have = target.getAttribute('data-log-have');
        const opened = unfolded();
        const openedSteps = openSteps();
        const stick = atTheEnd();
        const query = url + '?view=' + name + '&at=' + new Date().getTime()
            + (have ? '&have=' + have : '');
        fetch(query, { credentials: 'same-origin' })
            .then((response) => {
            if (!response.ok) {
                throw new Error('the log was not answered');
            }
            return response.text();
        })
            .then((html) => {
            busy = false;
            wait = seconds;
            const holder = document.createElement('div');
            holder.innerHTML = html;
            const state = holder.firstElementChild;
            if (!state || !state.hasAttribute('data-log-state')) {
                schedule(wait);
                return;
            }
            if (!stateUrl) {
                redraw(state);
                section.setAttribute('data-log-running', state.getAttribute('data-log-running') || 'false');
            }
            const content = state.querySelector('[data-log-out]');
            if (content) {
                while (target.firstChild) {
                    target.removeChild(target.firstChild);
                }
                while (content.firstChild) {
                    target.appendChild(content.firstChild);
                }
                unfoldAgain(opened);
                if (choseSteps) {
                    drawSteps(openedSteps, true);
                }
            }
            target.setAttribute('data-log-have', state.getAttribute('data-log-length') || '');
            target.setAttribute('aria-busy', 'false');
            read[name] = true;
            if (stick) {
                followTheEnd();
            }
            if (running()) {
                schedule(wait);
            }
            else {
                stop();
            }
        })
            .catch(() => {
            busy = false;
            wait = Math.min(wait * 2, longest);
            if (running()) {
                schedule(wait);
            }
            else {
                stop();
            }
        });
    };
    document.addEventListener('click', (event) => {
        let node = event.target instanceof Node ? event.target : null;
        while (node && node !== document.body) {
            if (node instanceof Element) {
                if (node.hasAttribute('data-frames-toggle')) {
                    unfold(node, node.getAttribute('aria-expanded') !== 'true');
                    return;
                }
                if (node.hasAttribute('data-log-tab')) {
                    const tab = node.getAttribute('data-log-tab');
                    if (tab === 'output' || tab === 'raw') {
                        choose(tab);
                    }
                    return;
                }
            }
            node = node.parentNode;
        }
    });
    const drawn = section.getAttribute('data-log-length');
    const outputPane = pane('output');
    if (drawn && outputPane) {
        outputPane.setAttribute('data-log-have', drawn);
    }
    let remembered = null;
    try {
        remembered = localStorage.getItem('log-view');
    }
    catch {
        remembered = null;
    }
    choose(remembered === 'raw' ? 'raw' : 'output');
    if (stateUrl) {
        refreshState();
    }
    const currentPane = pane(view);
    if (!currentPane || !currentPane.getAttribute('data-log-have')) {
        follow(view);
    }
    else if (running()) {
        followTheEnd();
        schedule(seconds);
    }
})();
