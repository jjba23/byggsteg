/*! byggsteg - SPDX-License-Identifier: MIT - Copyright © Josep Bigorra <jjbigorra@gmail.com>, Mu Lei <NalaGinrut@gmail.com> */

/* byggsteg - the CI/CD orchestrator written in Guile Scheme

   SPDX-License-Identifier: MIT
   Copyright © Josep Bigorra known as "jjba23" <jjbigorra@gmail.com>
   Copyright © Mu Lei known as "NalaGinrut" <NalaGinrut@gmail.com>

   The list of runs, kept current.

   A list of runs is a page about runs that are still going: one of them starts
   while a reader is looking at it, another prints, stops, and says how it went.
   The page used to answer that by asking for itself again every twelve seconds,
   which is a page that takes the reader's place on the list with it every time
   -- and does it whether or not a single row can have changed.

   So the rows themselves say which of them can still change (`data-log-running',
   drawn by `make-job-link' in `(byggsteg html)'), and this asks for those rows
   alone, every few seconds, at `data-logs-status-url' on the list.  A page of
   runs that are all over asks for nothing at all.

   What comes back is a row per job -- its status, with the mark of work in
   progress inside it, and the controls the run is offered now (see `logs-status'
   in `(app views logs)') -- and the row is drawn over where it stands rather
   than the list being drawn again: the answer names the job each row is about,
   and only the places inside that row are replaced.  A reader keeps their place
   on the list, their scroll and their row.

   A run can also be taken while the reader is reading: one that was not on the
   list when it was drawn is a row the page has never had, and no amount of
   redrawing the rows it does have will produce it.  So the first page of the
   list also asks for the newest runs (`data-logs-head'), and the answer carries
   those rows whole; the ones the list does not show are put in at the top, in
   the order the list keeps.  A list with nothing left to come still asks, more
   slowly, so that it can be told about a run that starts while it is open.

   Nothing here knows anything on its own: the address, the ids of the rows still
   to come, how many newest runs to ask for and whether each row is still to come
   all travel in the markup.  Everything in this file is read as a hint rather
   than a truth: a page whose script did not run is a page of runs as they were
   when it was answered, which is what a list has always been. */

(() => {
  const list = document.getElementById('logs-list')
  if (!list || !window.fetch) { return }

  const url = list.getAttribute('data-logs-status-url') || '/logs-status'
  /* How many newest runs the answer also carries, or null on a page that is not
     the newest page of the list: an older page has no top for a run just taken
     to arrive at. */
  const head = list.getAttribute('data-logs-head')
  const seconds = 3
  /* A list with nothing left to come is not a list with nothing to say: a run
     can be taken at any moment, and this is how often the page looks for one.
     It is read more slowly than a run that is still writing, because a run
     appearing is not a reading that moves under the reader's eye. */
  const idle = 15
  const longest = 30
  let wait = seconds
  let timer: number | null = null

  const rows = (): NodeListOf<HTMLElement> =>
    list.querySelectorAll<HTMLElement>('[data-log-row]')

  /* The ids of the rows that can still change, which is what the answer is
     asked for.  A row that has stopped is not asked for again: its status is
     the reading the row was last drawn with, and there is nothing more to say
     about it. */
  const stillToCome = (): string[] => {
    const nodes = rows()
    const ids: string[] = []
    for (const node of nodes) {
      if (node.getAttribute('data-log-running') === 'true') {
        const id = node.getAttribute('data-log-row')
        if (id) { ids.push(id) }
      }
    }
    return ids
  }

  const place = (root: Element, name: string): HTMLElement | null =>
    root.querySelector<HTMLElement>('[' + name + ']')

  /* Draw one place of a row from the place the answer draws it in.  What is
     drawn is the server's markup and not a reading of it here, because the
     readings are the server's: only it knows how a run went, or what its reader
     may do next.  A place the answer leaves empty -- the actions of a run that
     is going -- is hidden rather than left as a box in the row. */
  const apply = (row: Element, answered: Element, name: string): void => {
    const here = place(row, name)
    const there = place(answered, name)
    if (!here || !there) { return }
    here.innerHTML = there.innerHTML
    here.hidden = !there.firstElementChild
  }

  /* Draw the answer over the rows it is about, put in the runs that appeared
     while the reader was reading, and leave the rest of the list alone.

     A row of the answer the list does not show is one of two things: a run that
     was taken since the list was drawn, which is a row to add, or a row of the
     list that is no longer there, which is a row this has nothing to draw on.
     The answer only carries rows the list asks for and rows of the newest page
     of it, so a row named and not shown is a run that has just started. */
  const draw = (html: string): void => {
    const holder = document.createElement('div')
    holder.innerHTML = html
    const answered = holder.querySelectorAll<HTMLElement>('[data-log-row]')
    const fresh: HTMLElement[] = []
    for (const answer of answered) {
      const id = answer.getAttribute('data-log-row')
      const row = id ? list.querySelector<HTMLElement>('[data-log-row="' + id + '"]') : null
      if (!row) { fresh.push(answer); continue }
      row.setAttribute('data-log-running',
                       answer.getAttribute('data-log-running') || 'false')
      apply(row, answer, 'data-log-status')
      apply(row, answer, 'data-log-actions')
    }
    /* The answer names the newest runs newest first, and each one put in at the
       top pushes the one before it down, so they go in from the oldest of them
       to leave the list in the order it is read in. */
    for (let index = fresh.length - 1; index >= 0; index--) {
      list.insertBefore(fresh[index], list.firstChild)
    }
  }

  const stop = (): void => {
    if (timer !== null) { clearTimeout(timer); timer = null }
  }

  const schedule = (delay: number): void => {
    stop()
    timer = window.setTimeout(ask, delay * 1000)
  }

  /* How long the list waits before asking again: the pace of a run that is
     still writing while there is one, the pace of a list that is only waiting
     for a run to be taken otherwise, and nothing at all when neither is true. */
  const pace = (): number | null => {
    if (stillToCome().length) { return seconds }
    if (head) { return idle }
    return null
  }

  const ask = (): void => {
    const ids = stillToCome()
    const next = pace()
    /* A list of finished runs on a page that is told about new ones still asks,
       more slowly: it is the page that says a run has started.  One that is
       told nothing new stops entirely. */
    if (next === null) { stop(); return }
    /* `at' keeps a poll from being answered out of a cache: every ask is about
       rows that are changing, and the answer before it is not an answer to it. */
    const query = url + '?ids=' + ids.join(',')
      + (head ? '&head=' + head : '') + '&at=' + new Date().getTime()
    fetch(query, { credentials: 'same-origin' })
      .then((response) => {
        if (!response.ok) { throw new Error('the rows were not answered') }
        return response.text()
      })
      .then((html) => {
        wait = seconds
        draw(html)
        /* What decides the next ask is the list as the answer just left it: a
           run that arrived with it is one more row that is still to come. */
        const after = pace()
        if (after !== null) { schedule(after) } else { stop() }
      })
      .catch(() => {
        /* A list that cannot ask once is not a list that cannot ask: the runs
           on it are still going, so it asks again, and each failure makes the
           next ask wait longer -- up to the half minute a reader will wait
           before deciding the deployment is down rather than busy. */
        wait = Math.min(wait * 2, longest)
        if (head || stillToCome().length) { schedule(wait) } else { stop() }
      })
  }

  if (pace() !== null) { schedule(seconds) }
})()
