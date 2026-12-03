/*! byggsteg - SPDX-License-Identifier: MIT - Copyright © Josep Bigorra <jjbigorra@gmail.com>, Mu Lei <NalaGinrut@gmail.com> */

/* byggsteg - the CI/CD orchestrator written in Guile Scheme

   SPDX-License-Identifier: MIT
   Copyright © Josep Bigorra known as "jjba23" <jjbigorra@gmail.com>
   Copyright © Mu Lei known as "NalaGinrut" <NalaGinrut@gmail.com>

   A job's log page, followed.

   The page is answered once with the output the job had printed by then, and
   this is what happens after that.  A job that is still writing its output has
   the pane it is read in asked for again every few seconds and drawn again with
   what came back, so a build's output arrives while the build prints it, drawn
   the way a terminal draws it.  The page used to ask for itself again instead,
   which reloaded the whole document every three seconds: the reader lost their
   place in a long log at every poll, and every reading of a line they had
   unfolded was folded again.

   Two readings of the output are on the page and this chooses between them: the
   console the job printed, and the bytes the command sent with the control
   characters spelled out.  The bytes are not in the page until they are asked
   for -- a reader who wants the console should not download the log twice --
   and are fetched the first time that reading is chosen.

   What a reader follows is the output, not the document.  The pane the log is
   read in has a height of its own and scrolls inside the page, so "the end" is
   the end of the pane's own scroll -- the page around it stays where it is, and
   the run's name, its facts and its actions stay in front of the reader while
   the output moves under them.  A page whose pane is shorter than its content
   is the only case where the page itself has to move, which is why each of
   those two readings is taken from the box it is a reading of.

   A poll of the pane is answered with the run's state as well: its status, the
   mark of work in progress, its facts and its actions (see `log-poll' in
   `(app views logs)').  Those are drawn where the page draws them, so a build
   that ends while a reader is watching it says `job succeeded' -- and offers the
   retry it now allows -- without the page being asked for again.

   A poll that is not answered is asked again rather than given up on.  The job
   is still writing whether or not this page can reach the server for a moment,
   and a page that stopped following it at the first refused request left the
   reader with a log that stops mid-line and a status that says `in progress'
   for a run that will never say anything again on that page.  So a failed ask
   is made again, each one after a longer wait -- the page backs off to the half
   minute a reader will wait before deciding the deployment is down rather than
   busy, and comes back to its own pace the moment an ask is answered.

   Nothing here knows anything on its own: the address the pane is fetched from,
   whether the job is still writing, how long the log row was when the reader was
   last sent it, and the line each folded reading belongs to, all travel in the
   markup (see `log-page' in `(app views logs)').  Everything in this file is
   read as a hint rather than a truth: a page whose script did not run is still a
   page with the job's output on it. */

/* The job view is a tiling terminal: the pipeline, the output and the facts
   column each have a splitter of their own.  A splitter remembers what it was
   last told in the browser's local storage rather than in the deployment's
   database, because the shape of a reader's screen is not a fact about the run
   -- and because the page is read without an account.

   This runs before the follower below: a remembered height is in place when the
   follower puts the reader at the end of the output for the first time.  The
   splitter is a separator to a screen reader, a pair of arrow keys to a reader
   without a pointer, and a drag to everyone else; a double-click returns the
   pane to the page's own height. */
(() => {
  const root = document.getElementById('job-view')
  if (!root) { return }

  const handles = root.querySelectorAll<HTMLElement>('[data-log-resize]')
  if (!handles.length) { return }

  const storage = 'byggsteg-log-panes'
  let sizes: Record<string, number> = {}
  try {
    const parsed: unknown = JSON.parse(localStorage.getItem(storage) || '{}')
    sizes = typeof parsed === 'object' && parsed !== null
      ? parsed as Record<string, number>
      : {}
  } catch {
    sizes = {}
  }

  const ids: Record<string, string> = {
    graph: 'job-graph-pane',
    output: 'job-output-pane',
    sidebar: 'job-sidebar',
  }

  const boxFor = (name: string): HTMLElement | null => {
    const id = ids[name]
    return id ? document.getElementById(id) : null
  }

  const wide = (): boolean => typeof window.matchMedia === 'function'
    ? window.matchMedia('(min-width: 1024px)').matches
    : window.innerWidth >= 1024

  const limits = (name: string): { low: number; high: number } => {
    if (name === 'sidebar') { return { low: 0.2, high: 0.55 } }
    const page = window.innerHeight || 800
    if (name === 'output') {
      return { low: 160, high: Math.max(240, Math.round(page * 0.82)) }
    }
    if (name === 'graph') {
      return { low: 80, high: Math.max(180, Math.round(page * 0.55)) }
    }
    return { low: 80, high: Math.max(200, Math.round(page * 0.65)) }
  }

  const clamp = (value: number, low: number, high: number): number =>
    Math.min(high, Math.max(low, value))

  const remembered = (name: string): number | null => {
    const value = sizes[name]
    return typeof value === 'number' && isFinite(value) ? value : null
  }

  const current = (name: string): number => {
    const box = boxFor(name)
    if (!box) { return 0 }
    if (name === 'sidebar') {
      const row = root.getBoundingClientRect().width
      return row ? box.getBoundingClientRect().width / row : 1 / 3
    }
    return box.getBoundingClientRect().height
  }

  /* A height is pixels; the facts column is a fraction of the row it shares
     with the log, so a remembered column stays a column when the window is
     narrower or wider on the next visit. */
  const paint = (name: string, value: number): void => {
    const box = boxFor(name)
    if (!box) { return }
    if (name === 'sidebar') {
      if (wide()) {
        const percent = (value * 100).toFixed(3) + '%'
        box.style.width = percent
        box.style.flex = '0 0 ' + percent
      } else {
        box.style.width = ''
        box.style.flex = ''
      }
      return
    }
    const atEnd = name === 'output'
      ? box.scrollTop + box.clientHeight >= box.scrollHeight - 24
      : false
    box.style.height = value + 'px'
    if (name === 'output') {
      const raw = root.querySelector<HTMLElement>('[data-log-pane="raw"]')
      if (raw) { raw.style.height = value + 'px' }
      if (atEnd) { box.scrollTop = box.scrollHeight }
    }
  }

  const announce = (handle: HTMLElement, name: string, value: number): void => {
    const range = limits(name)
    const scale = name === 'sidebar' ? 100 : 1
    handle.setAttribute('aria-valuemin', String(Math.round(range.low * scale)))
    handle.setAttribute('aria-valuemax', String(Math.round(range.high * scale)))
    handle.setAttribute('aria-valuenow', String(Math.round(value * scale)))
    handle.setAttribute('aria-valuetext',
                        Math.round(value * scale) +
                        (name === 'sidebar' ? '%' : 'px'))
  }

  const keep = (name: string, value: number): void => {
    sizes[name] = value
    try { localStorage.setItem(storage, JSON.stringify(sizes)) } catch { /* no storage */ }
  }

  const handleOf = (name: string): HTMLElement | null =>
    root.querySelector<HTMLElement>('[data-log-resize="' + name + '"]')

  const forget = (name: string): void => {
    const box = boxFor(name)
    delete sizes[name]
    if (box) {
      if (name === 'sidebar') {
        box.style.width = ''
        box.style.flex = ''
      } else {
        box.style.height = ''
        if (name === 'output') {
          const raw = root.querySelector<HTMLElement>('[data-log-pane="raw"]')
          if (raw) { raw.style.height = '' }
        }
      }
    }
    try {
      if (Object.keys(sizes).length) {
        localStorage.setItem(storage, JSON.stringify(sizes))
      } else {
        localStorage.removeItem(storage)
      }
    } catch { /* no storage */ }
    const handle = handleOf(name)
    if (handle) {
      announce(handle, name, name === 'sidebar' ? 1 / 3 : current(name))
    }
  }

  const start = (event: PointerEvent): void => {
    const handle = event.currentTarget
    if (!(handle instanceof HTMLElement)) { return }
    const name = handle.getAttribute('data-log-resize')
    if (!name) { return }
    if (name === 'sidebar' && !wide()) { return }
    if (!boxFor(name)) { return }
    event.preventDefault()
    const from = current(name)
    const row = root.getBoundingClientRect().width || 1
    const origin = name === 'sidebar' ? event.clientX : event.clientY
    let moved = false

    const move = (moveEvent: PointerEvent): void => {
      const delta = (name === 'sidebar' ? moveEvent.clientX : moveEvent.clientY)
        - origin
      const range = limits(name)
      const next = clamp(from + (name === 'sidebar' ? delta / row : delta),
                         range.low, range.high)
      paint(name, next)
      announce(handle, name, next)
      moved = true
    }

    const finish = (): void => {
      window.removeEventListener('pointermove', move)
      window.removeEventListener('pointerup', finish)
      window.removeEventListener('pointercancel', finish)
      document.body.style.cursor = ''
      document.body.style.userSelect = ''
      if (moved) { keep(name, current(name)) }
      else { announce(handle, name, current(name)) }
    }

    window.addEventListener('pointermove', move)
    window.addEventListener('pointerup', finish)
    window.addEventListener('pointercancel', finish)
    document.body.style.cursor = name === 'sidebar' ? 'col-resize' : 'row-resize'
    document.body.style.userSelect = 'none'
  }

  const keydown = (event: KeyboardEvent): void => {
    const handle = event.currentTarget
    if (!(handle instanceof HTMLElement)) { return }
    const name = handle.getAttribute('data-log-resize')
    if (!name) { return }
    if (name === 'sidebar' && !wide()) { return }
    const range = limits(name)
    const step = name === 'sidebar'
      ? (event.shiftKey ? 0.05 : 0.02)
      : (event.shiftKey ? 64 : 16)
    let value = current(name)
    if (name === 'sidebar') {
      if (event.key === 'ArrowLeft') { value -= step }
      else if (event.key === 'ArrowRight') { value += step }
      else if (event.key === 'Home') { value = range.low }
      else if (event.key === 'End') { value = range.high }
      else { return }
    } else {
      if (event.key === 'ArrowUp') { value -= step }
      else if (event.key === 'ArrowDown') { value += step }
      else if (event.key === 'Home') { value = range.low }
      else if (event.key === 'End') { value = range.high }
      else { return }
    }
    event.preventDefault()
    value = clamp(value, range.low, range.high)
    paint(name, value)
    announce(handle, name, value)
    keep(name, value)
  }

  const reset = (event: MouseEvent): void => {
    event.preventDefault()
    const handle = event.currentTarget
    if (!(handle instanceof HTMLElement)) { return }
    const name = handle.getAttribute('data-log-resize')
    if (name) { forget(name) }
  }

  for (const handle of handles) {
    const name = handle.getAttribute('data-log-resize')
    if (!name || !boxFor(name)) { continue }
    /* The markup hides the splits until this script is there to work them: a
       reader without JavaScript gets the full log and no handle that does
       nothing. */
    handle.style.display = ''
    let value = remembered(name)
    if (value !== null && !(name === 'sidebar' && !wide())) {
      value = clamp(value, limits(name).low, limits(name).high)
      paint(name, value)
    }
    announce(handle, name,
             name === 'sidebar' && !wide() ? 1 / 3
             : value !== null ? clamp(value, limits(name).low, limits(name).high)
             : current(name))
    handle.addEventListener('pointerdown', start)
    handle.addEventListener('keydown', keydown)
    handle.addEventListener('dblclick', reset)
  }

  window.addEventListener('resize', () => {
    for (const handle of handles) {
      const name = handle.getAttribute('data-log-resize')
      if (!name || !boxFor(name)) { continue }
      const rememberedValue = remembered(name)
      if (name === 'sidebar' && !wide()) {
        paint(name, 1 / 3)
        announce(handle, name, 1 / 3)
      } else if (rememberedValue !== null) {
        const value = clamp(rememberedValue, limits(name).low, limits(name).high)
        paint(name, value)
        announce(handle, name, value)
      } else {
        announce(handle, name, current(name))
      }
    }
  })
})();

(() => {
  const section = document.getElementById('job-log')
  if (!section || !window.fetch) { return }

  const url = section.getAttribute('data-log-url')
  /* The graph is asked for separately: it is small once the steps are read,
     and waiting for the console to be rendered before drawing it would leave
     a long log with no graph for as long as its output takes. */
  const stateUrl = section.getAttribute('data-log-state-url')
  let view: 'output' | 'raw' = 'output'
  const read: Record<'output' | 'raw', boolean> = { output: true, raw: false }
  let timer: number | null = null
  let stateTimer: number | null = null
  let busy = false
  let stateBusy = false
  /* The pace a page that is being written is read at, and the longest this
     waits after asks that were not answered. */
  const seconds = 3
  const longest = 30
  let wait = seconds
  let stateWait = seconds

  const pane = (name: 'output' | 'raw'): HTMLElement | null =>
    section.querySelector<HTMLElement>('[data-log-pane="' + name + '"]')

  /* Whether the run has more to say, which is the section's own reading of it:
     the pane is not asked, because a pane is what is being drawn and the state
     of the run is what says whether to draw it again. */
  const running = (): boolean =>
    section.getAttribute('data-log-running') === 'true'

  /* Whether the reader is at the end of what they are reading, which is where a
     reader following a build is: what arrives is drawn where they are looking,
     and a reader who has scrolled back to read a line keeps where they were.

     The reading is taken of the pane rather than of the page, because the pane
     is what the reader follows: the page around it stays where it is, and a
     reader who stretches the window while a build runs is still at the end of
     the output underneath it.  A page with no pane in it -- one whose script
     could not find the section it is following -- is read as a reader who is
     at the end, so that a poll still draws what it was answered with. */
  const atTheEnd = (): boolean => {
    const box = pane(view)
    if (!box) { return true }
    return box.scrollTop + box.clientHeight >= box.scrollHeight - 24
  }

  /* Put the reader at the end of the pane, which is what a page opened on a job
     that is still writing does: the last line is the one they came for, and a
     build that has printed a thousand lines should open on the thousandth.  The
     page itself is left where it is -- the run's name, its facts and its
     actions are above the pane, and a reader who opened the page to read them
     is not sent past them. */
  const followTheEnd = (): void => {
    const box = pane(view)
    if (box && box.scrollHeight > box.clientHeight) {
      box.scrollTop = box.scrollHeight
    }
  }

  /* The readings the reader has unfolded, by the line they belong to.  The pane
     that replaces this one is drawn from the log again, so the folded readings
     are folded again with it; these are the ones to unfold once it is drawn. */
  const unfolded = (): string[] => {
    const indexes: string[] = []
    const open = section.querySelectorAll<HTMLElement>(
      '[data-frames-toggle][aria-expanded="true"]')
    for (const button of open) {
      const index = button.getAttribute('data-frames-index')
      if (index) { indexes.push(index) }
    }
    return indexes
  }

  const unfold = (button: Element, open: boolean): void => {
    const group = button.parentNode
    const frames = group instanceof Element
      ? group.querySelector<HTMLElement>('[data-frames]')
      : null
    const caret = button.querySelector<HTMLElement>('[data-frames-caret]')
    if (frames) { frames.hidden = !open }
    if (caret) { caret.textContent = open ? '\u25be' : '\u25b8' }
    button.setAttribute('aria-expanded', open ? 'true' : 'false')
  }

  const unfoldAgain = (indexes: string[]): void => {
    for (const index of indexes) {
      const button = section.querySelector<HTMLElement>(
        '[data-frames-toggle][data-frames-index="' + index + '"]')
      if (button) { unfold(button, true) }
    }
  }

  /* The steps the reader has unfolded, by the index the step is drawn with.
     A poll draws the log again from what the job has printed, so a section the
     reader opened would be folded again under their hand without this.  A
     reader who has touched a section is the one whose choice is kept -- the
     server has its own reasons for opening a failed or a running step, and
     those are the ones a page that has not been touched should arrive with. */
  const openSteps = (): string[] => {
    const indexes: string[] = []
    const open = section.querySelectorAll<HTMLDetailsElement>(
      '[data-log-section][open]')
    for (const step of open) {
      const index = step.getAttribute('data-log-section')
      if (index) { indexes.push(index) }
    }
    return indexes
  }

  const drawSteps = (indexes: string[], open: boolean): void => {
    const steps = section.querySelectorAll<HTMLDetailsElement>('[data-log-section]')
    for (const step of steps) {
      const index = step.getAttribute('data-log-section')
      step.open = open && index !== null && indexes.indexOf(index) !== -1
    }
  }

  /* Whether the reader has folded or unfolded a step.  A native `toggle' does
     not bubble, so this listens in the capture phase. */
  let choseSteps = false
  document.addEventListener('toggle', (event: Event) => {
    const target = event.target
    if (target instanceof Element && target.hasAttribute('data-log-section')) {
      choseSteps = true
    }
  }, true)

  /* Draw the run's state from the answer over the place the page draws it: the
     status in the heading, the mark of work in progress beside the tabs, the
     facts in the column and the actions that become possible once the job has
     stopped writing.

     What is drawn is the server's markup for it and not a reading of the answer
     here, because the readings are the server's: only it knows how a job went,
     what it took, or what its reader may do next.  A place that is answered
     empty -- the mark of a job that is over, the actions of a reader who is
     offered none -- is hidden rather than left as a box in the layout.

     The places are looked for in the document rather than in the section the
     output is read in: the status is in the page's heading and the run's facts
     and actions are in the column beside the pane, which is the whole point of
     drawing them -- they stay in front of a reader while the output moves. */
  const redraw = (state: Element): void => {
    const places = ['data-log-status', 'data-log-live', 'data-log-facts',
                    'data-log-actions', 'data-log-graph',
                    'data-log-diagnostics', 'data-log-usage']
    for (const name of places) {
      const here = document.querySelector<HTMLElement>('[' + name + ']')
      const there = state.querySelector<HTMLElement>('[' + name + ']')
      if (!here || !there) { continue }
      if (here.hasAttribute('aria-busy')) {
        here.setAttribute('aria-busy', 'false')
      }
      if (here.innerHTML !== there.innerHTML) {
        here.innerHTML = there.innerHTML
        here.hidden = !there.firstElementChild
      }
    }
  }

  /* Ask for the run's graph and the readings beside it, without the output.
     This is what lets a long log show its steps first: the answer is the same
     state the output poll used to carry, but it never renders the console. */
  const refreshState = (): void => {
    if (!stateUrl || stateBusy) { return }
    stateBusy = true
    fetch(stateUrl + '?at=' + new Date().getTime(),
          { credentials: 'same-origin' })
      .then((response) => {
        if (!response.ok) { throw new Error('the state was not answered') }
        return response.text()
      })
      .then((html) => {
        stateBusy = false
        stateWait = seconds
        const holder = document.createElement('div')
        holder.innerHTML = html
        const state = holder.firstElementChild
        if (!state || !state.hasAttribute('data-log-state')) {
          if (running()) { scheduleState(stateWait) } else { stopState() }
          return
        }
        redraw(state)
        section.setAttribute('data-log-running',
                             state.getAttribute('data-log-running') || 'false')
        section.setAttribute('data-log-length',
                             state.getAttribute('data-log-length') || '')
        if (running()) { scheduleState(seconds) }
        else { stopState() }
      })
      .catch(() => {
        stateBusy = false
        stateWait = Math.min(stateWait * 2, longest)
        if (running()) { scheduleState(stateWait) }
        else { stopState() }
      })
  }

  /* The tab showing the reading the reader is looking at is filled and the other
     is paper.  What those two look like is the console's -- the page is drawn
     with the two faces on each tab, and this script takes whichever of the two
     it means from the tab itself, so the theme is stated once, where the rest of
     the console's faces are, and not again here. */
  const choose = (name: 'output' | 'raw'): void => {
    view = name
    const tabs = section.querySelectorAll<HTMLElement>('[data-log-tab]')
    for (const tab of tabs) {
      const chosen = tab.getAttribute('data-log-tab') === name
      tab.setAttribute('aria-pressed', chosen ? 'true' : 'false')
      const face = tab.getAttribute(chosen ? 'data-log-tab-chosen'
                                           : 'data-log-tab-rest')
      if (face) { tab.className = face }
    }
    const output = pane('output')
    if (output) { output.hidden = name !== 'output' }
    const raw = pane('raw')
    if (raw) { raw.hidden = name !== 'raw' }
    try { localStorage.setItem('log-view', name) } catch { /* no storage */ }
    if (!read[name]) { follow(name) }
  }

  const stop = (): void => {
    if (timer !== null) { clearTimeout(timer); timer = null }
  }

  const stopState = (): void => {
    if (stateTimer !== null) { clearTimeout(stateTimer); stateTimer = null }
  }

  /* When the pane is asked for again, which is after an answer and after a
     failure alike: what decides whether to ask at all is the job, not this. */
  const schedule = (delay: number): void => {
    stop()
    timer = window.setTimeout(() => { follow(view) }, delay * 1000)
  }

  const scheduleState = (delay: number): void => {
    stopState()
    stateTimer = window.setTimeout(refreshState, delay * 1000)
  }

  const follow = (name: 'output' | 'raw'): void => {
    if (busy || !url) { return }
    busy = true
    const target = pane(name)
    if (!target) { busy = false; return }
    const have = target.getAttribute('data-log-have')
    const opened = unfolded()
    const openedSteps = openSteps()
    const stick = atTheEnd()
    /* `at' is what keeps a poll from being answered out of a cache: every ask
       is a page of a log that is being written, and the one before it is not
       an answer to it. */
    const query = url + '?view=' + name + '&at=' + new Date().getTime()
      + (have ? '&have=' + have : '')
    fetch(query, { credentials: 'same-origin' })
      .then((response) => {
        /* A refusal or an error is an answer that says nothing about the job,
           which is the kind of ask this retries rather than trusts. */
        if (!response.ok) { throw new Error('the log was not answered') }
        return response.text()
      })
      .then((html) => {
        busy = false
        /* The server is answering again, so the page goes back to the pace of
           a log that is being written. */
        wait = seconds
        const holder = document.createElement('div')
        holder.innerHTML = html
        const state = holder.firstElementChild
        /* An answer that is not the state of a run -- an error page served
           with a 200, or a page from something else in front of the
           deployment -- leaves the reader with what they have and asks again. */
        if (!state || !state.hasAttribute('data-log-state')) {
          schedule(wait)
          return
        }
        /* The output endpoint carries only the pane and the two readings the
           script needs to keep asking; the graph and the run's facts arrive
           from the state endpoint, independently.  A page with no state
           endpoint -- an older answer, or a page drawn whole -- still has the
           full state in this answer, so it is drawn here. */
        if (!stateUrl) {
          redraw(state)
          section.setAttribute('data-log-running',
                               state.getAttribute('data-log-running') || 'false')
        }
        /* A pane the reader already has is answered with the state and no
           output at all, which is what a poll with nothing new to draw is: the
           job has printed no more, and the document is not drawn again. */
        const content = state.querySelector<HTMLElement>('[data-log-out]')
        if (content) {
          /* The output is moved out of the answer into the pane rather than the
             answer being put in the pane, because the answer also carries the
             run's state, which belongs outside it. */
          while (target.firstChild) { target.removeChild(target.firstChild) }
          while (content.firstChild) { target.appendChild(content.firstChild) }
          unfoldAgain(opened)
          if (choseSteps) { drawSteps(openedSteps, true) }
        }
        target.setAttribute('data-log-have', state.getAttribute('data-log-length') || '')
        target.setAttribute('aria-busy', 'false')
        read[name] = true
        if (stick) { followTheEnd() }
        /* A job that has stopped writing has said everything it will say: the
           page draws what it was answered with and stops asking.  One that is
           still writing is asked for again. */
        if (running()) { schedule(wait) }
        else { stop() }
      })
      .catch(() => {
        busy = false
        /* A page that cannot ask once is not a page that cannot ask: the job is
           still writing, and the pane it writes into is what the reader came
           for.  So the ask is made again, each failure after a longer wait, so
           that a deployment that is busy -- or a reader whose connection has
           gone -- is not hammered by every tab that is following a build.  What
           the page says meanwhile is the output it was last answered with, and
           the mark of work in progress beside it, which is still true. */
        wait = Math.min(wait * 2, longest)
        if (running()) { schedule(wait) } else { stop() }
      })
  }

  document.addEventListener('click', (event) => {
    let node: Node | null = event.target instanceof Node ? event.target : null
    while (node && node !== document.body) {
      if (node instanceof Element) {
        if (node.hasAttribute('data-frames-toggle')) {
          unfold(node, node.getAttribute('aria-expanded') !== 'true')
          return
        }
        if (node.hasAttribute('data-log-tab')) {
          const tab = node.getAttribute('data-log-tab')
          if (tab === 'output' || tab === 'raw') { choose(tab) }
          return
        }
      }
      node = node.parentNode
    }
  })

  const drawn = section.getAttribute('data-log-length')
  const outputPane = pane('output')
  if (drawn && outputPane) { outputPane.setAttribute('data-log-have', drawn) }

  let remembered: string | null = null
  try { remembered = localStorage.getItem('log-view') } catch { remembered = null }
  choose(remembered === 'raw' ? 'raw' : 'output')

  if (stateUrl) { refreshState() }

  const currentPane = pane(view)
  if (!currentPane || !currentPane.getAttribute('data-log-have')) {
    /* The page was drawn as a shell, so the output is asked for now rather
       than after a first interval. */
    follow(view)
  } else if (running()) {
    /* A job that is still writing is opened at the end of what it has written
       so far, and then asked for again: the reader is following the build, and
       the pane is where it is being written. */
    followTheEnd()
    schedule(seconds)
  }
})()
