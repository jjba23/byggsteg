"use strict";
/*! byggsteg - SPDX-License-Identifier: MIT - Copyright © Josep Bigorra <jjbigorra@gmail.com>, Mu Lei <NalaGinrut@gmail.com> */
(() => {
    const scriptTag = (document.currentScript instanceof HTMLScriptElement ? document.currentScript : null)
        || document.querySelector('script[src*="symbanta"]');
    const SYMBANTA_ENDPOINT = scriptTag?.getAttribute('data-endpoint')
        || 'https://api.symbanta.jointhefreeworld.org/v1/events/register';
    const DOMAIN_NAME = scriptTag?.getAttribute('data-domain')
        || window.location.hostname;
    const rawInterval = scriptTag?.getAttribute('data-interval');
    const parsedInterval = rawInterval ? parseInt(rawInterval, 10) : NaN;
    const HEARTBEAT_INTERVAL_MS = Number.isNaN(parsedInterval) || parsedInterval <= 0 ? 4000 : parsedInterval;
    const generateUUID = () => {
        if (typeof crypto !== 'undefined' && typeof crypto.randomUUID === 'function') {
            return crypto.randomUUID();
        }
        return 'xxxxxxxx-xxxx-4xxx-yxxx-xxxxxxxxxxxx'.replace(/[xy]/g, (character) => {
            const random = Math.random() * 16 | 0;
            const value = character === 'x' ? random : (random & 0x3 | 0x8);
            return value.toString(16);
        });
    };
    let sessionId = generateUUID();
    try {
        const storedSessionId = sessionStorage.getItem('symbanta_session_id');
        if (storedSessionId) {
            sessionId = storedSessionId;
        }
        else {
            sessionStorage.setItem('symbanta_session_id', sessionId);
        }
    }
    catch {
    }
    const createPayload = (eventName) => ({
        domain: DOMAIN_NAME,
        name: eventName,
        sessionId,
        userAgent: navigator.userAgent,
        url: window.location.href,
        referrer: document.referrer || null,
        screenWidth: window.screen.width,
        screenHeight: window.screen.height,
        language: navigator.language,
    });
    const sendEvent = (eventName) => {
        try {
            const payload = createPayload(eventName);
            const blob = new Blob([JSON.stringify(payload)], { type: 'application/json' });
            let queued = false;
            if (typeof navigator.sendBeacon === 'function') {
                queued = navigator.sendBeacon(SYMBANTA_ENDPOINT, blob);
            }
            if (!queued && typeof fetch === 'function') {
                fetch(SYMBANTA_ENDPOINT, {
                    method: 'POST',
                    headers: { 'Content-Type': 'application/json' },
                    body: JSON.stringify(payload),
                    keepalive: true,
                }).catch(() => { });
            }
        }
        catch (error) {
            console.warn('Symbanta analytics error:', error);
        }
    };
    sendEvent('page-view');
    setInterval(() => {
        if (document.visibilityState === 'visible') {
            sendEvent('heartbeat');
        }
    }, HEARTBEAT_INTERVAL_MS);
    document.addEventListener('visibilitychange', () => {
        if (document.visibilityState === 'hidden') {
            sendEvent('visibility-change');
        }
    });
})();
