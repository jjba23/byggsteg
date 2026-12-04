/*! byggsteg - SPDX-License-Identifier: MIT - Copyright © Josep Bigorra <jjbigorra@gmail.com>, Mu Lei <NalaGinrut@gmail.com> */

/* byggsteg - the CI/CD orchestrator written in Guile Scheme

   SPDX-License-Identifier: MIT
   Copyright © Josep Bigorra known as "jjba23" <jjbigorra@gmail.com>
   Copyright © Mu Lei known as "NalaGinrut" <NalaGinrut@gmail.com>

   The page-view script: the self-contained client of Symbanta, the
   privacy-friendly analytics service LucidPlan reports to as well.

   A page that is read says so once, keeps saying so every few seconds while the
   tab is visible, and says one last thing as it is hidden.  An event carries
   the address that was read, the browser's language, the screen it was read on,
   the referring page and a session id that lives as long as the tab does;
   nothing about a reader outlives the tab, and nothing is sold to anybody.

   Where it reports to and how often are the deployment's: the two `data-'
   attributes the page puts on this script's tag (see `analytics-script' in
   `(byggsteg html)'), read here with a default for a tag that carries neither.

   Nothing here knows anything on its own, and nothing here is allowed to break
   the page it is on: every send is wrapped, and a browser that refuses a
   request is a browser whose page still works. */

(() => {
  type EventName = 'page-view' | 'heartbeat' | 'visibility-change'

  interface EventPayload {
    domain: string
    name: EventName
    sessionId: string
    userAgent: string
    url: string
    referrer: string | null
    screenWidth: number
    screenHeight: number
    language: string
  }

  /* The tag that asked for this script: the one the browser is running where it
     says so, and the first tag that names the script otherwise. */
  const scriptTag: HTMLScriptElement | null =
    (document.currentScript instanceof HTMLScriptElement ? document.currentScript : null)
    || document.querySelector<HTMLScriptElement>('script[src*="symbanta"]')

  const SYMBANTA_ENDPOINT = scriptTag?.getAttribute('data-endpoint')
    || 'https://api.symbanta.jointhefreeworld.org/v1/events/register'
  const DOMAIN_NAME = scriptTag?.getAttribute('data-domain')
    || window.location.hostname

  /* Safer integer parsing to avoid NaN bypassing the default fallback. */
  const rawInterval = scriptTag?.getAttribute('data-interval')
  const parsedInterval = rawInterval ? parseInt(rawInterval, 10) : NaN
  const HEARTBEAT_INTERVAL_MS =
    Number.isNaN(parsedInterval) || parsedInterval <= 0 ? 4000 : parsedInterval

  /* crypto.randomUUID() is only available in secure contexts (HTTPS), so a page
     served over plain HTTP falls back to a UUID of its own. */
  const generateUUID = (): string => {
    if (typeof crypto !== 'undefined' && typeof crypto.randomUUID === 'function') {
      return crypto.randomUUID()
    }
    return 'xxxxxxxx-xxxx-4xxx-yxxx-xxxxxxxxxxxx'.replace(/[xy]/g, (character) => {
      const random = Math.random() * 16 | 0
      const value = character === 'x' ? random : (random & 0x3 | 0x8)
      return value.toString(16)
    })
  }

  /* A session id limited to the tab's own lifecycle.  A browser that refuses
     storage -- cookies blocked, a partitioned frame -- throws on the read, and
     the id it throws for is this page's own rather than the script's last
     line: the first event is worth more than the id that would have named it. */
  let sessionId = generateUUID()
  try {
    const storedSessionId = sessionStorage.getItem('symbanta_session_id')
    if (storedSessionId) {
      sessionId = storedSessionId
    } else {
      sessionStorage.setItem('symbanta_session_id', sessionId)
    }
  } catch {
    /* The id this page made is the one it reports with. */
  }

  const createPayload = (eventName: EventName): EventPayload => ({
    domain: DOMAIN_NAME,
    name: eventName,
    sessionId,
    userAgent: navigator.userAgent,
    url: window.location.href,
    referrer: document.referrer || null,
    screenWidth: window.screen.width,
    screenHeight: window.screen.height,
    language: navigator.language,
  })

  const sendEvent = (eventName: EventName): void => {
    try {
      const payload = createPayload(eventName)
      const blob = new Blob([JSON.stringify(payload)], { type: 'application/json' })
      let queued = false

      /* sendBeacon is not available in some older browsers or strict webviews,
         and it can refuse a payload it does not like; either way the request is
         made with `fetch' instead. */
      if (typeof navigator.sendBeacon === 'function') {
        queued = navigator.sendBeacon(SYMBANTA_ENDPOINT, blob)
      }

      if (!queued && typeof fetch === 'function') {
        fetch(SYMBANTA_ENDPOINT, {
          method: 'POST',
          headers: { 'Content-Type': 'application/json' },
          body: JSON.stringify(payload),
          keepalive: true,
        }).catch(() => { /* Fail silently. */ })
      }
    } catch (error) {
      /* Analytics must never be the reason a page breaks. */
      console.warn('Symbanta analytics error:', error)
    }
  }

  sendEvent('page-view')

  /* A heartbeat only while the tab is visible: a hidden tab is not being read. */
  setInterval(() => {
    if (document.visibilityState === 'visible') { sendEvent('heartbeat') }
  }, HEARTBEAT_INTERVAL_MS)

  /* The last event of a tab that is hidden or closed. */
  document.addEventListener('visibilitychange', () => {
    if (document.visibilityState === 'hidden') { sendEvent('visibility-change') }
  })
})()
