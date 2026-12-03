/*! byggsteg - SPDX-License-Identifier: MIT - Copyright © Josep Bigorra <jjbigorra@gmail.com>, Mu Lei <NalaGinrut@gmail.com> */

/* byggsteg - the CI/CD orchestrator written in Guile Scheme

   SPDX-License-Identifier: MIT
   Copyright © Josep Bigorra known as "jjba23" <jjbigorra@gmail.com>
   Copyright © Mu Lei known as "NalaGinrut" <NalaGinrut@gmail.com>

   What a form says while it is being sent.

   Every control of this console is a form: running a job, saving a profile,
   retrying a run, deleting one, signing in.  Each of them leaves the page and
   comes back with an answer, and between those two moments -- a queued job
   waiting on the deployment's own work, a search over a table of logs -- the
   page a reader is looking at says nothing at all.  A reader who pressed a
   button and sees nothing happen presses it again, and the deployment runs the
   same job twice.

   So the control that was pressed carries the console's mark of work in
   progress while it waits: the framework's own ring (`.hg-spinner'), which is
   the mark a running job wears on the page that reads it (see `pending-mark' in
   `(byggsteg faces)'), with the word it stands for in a layer a screen reader
   reads.  The control is disabled for as long as the page is going away, so a
   second press lands on nothing.

   The ring is the framework's and the turning is Olive's `animate-spin'; what
   this file adds is the one class a reader who has asked for less motion does
   not get -- a ring that is simply there, which is what it says either way.

   Nothing here knows anything on its own: a form is marked when it is sent, and
   a page whose script did not run is a page with forms that work (and no mark),
   which is what a browser has always done. */

(() => {
  type Submitter = HTMLButtonElement | HTMLInputElement

  const reduced = typeof window.matchMedia === 'function'
    && window.matchMedia('(prefers-reduced-motion: reduce)').matches

  /* The mark, as the framework draws it: a ring, and the sentence it stands for
     in a box the page does not show. */
  const mark = (button: Submitter | null): void => {
    if (!button || button.getAttribute('data-busy') === 'true') { return }
    button.setAttribute('data-busy', 'true')
    button.setAttribute('aria-busy', 'true')
    button.disabled = true

    const ring = document.createElement('span')
    ring.className = 'hg-spinner inline-block align-middle mr-2 w-4 h-4'
    if (!reduced) { ring.className += ' animate-spin' }
    ring.setAttribute('aria-hidden', 'true')

    button.insertBefore(ring, button.firstChild)
  }

  /* The button a form was sent with: the one that was pressed where the browser
     says which that was, and the form's own submit control otherwise (a reader
     who sent it with the Enter key). */
  const submitterOf = (form: HTMLFormElement, event: SubmitEvent): Submitter | null => {
    const submitter = event.submitter
    if (submitter instanceof HTMLButtonElement || submitter instanceof HTMLInputElement) {
      return submitter
    }
    return form.querySelector<HTMLButtonElement>('button[type="submit"]')
      || form.querySelector<HTMLButtonElement>('button:not([type])')
  }

  /* Read on the way down -- a listener on the document, in the capturing phase
     -- so the mark is in the page before the browser starts to leave it. */
  document.addEventListener('submit', (event) => {
    const form = event.target
    if (!(form instanceof HTMLFormElement)) { return }
    /* The form's own validation is the one the browser would have run before
       the submission; a form it refuses is a form that is not being sent. */
    if (typeof form.checkValidity !== 'function' || !form.checkValidity()) { return }
    mark(submitterOf(form, event))
  }, true)
})()
