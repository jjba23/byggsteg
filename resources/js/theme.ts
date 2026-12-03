/*! byggsteg - SPDX-License-Identifier: MIT - Copyright © Josep Bigorra <jjbigorra@gmail.com>, Mu Lei <NalaGinrut@gmail.com> */

/* byggsteg - the CI/CD orchestrator written in Guile Scheme

   SPDX-License-Identifier: MIT
   Copyright © Josep Bigorra known as "jjba23" <jjbigorra@gmail.com>
   Copyright © Mu Lei known as "NalaGinrut" <NalaGinrut@gmail.com>

   The theme, chosen before the page is painted.

   A page arrives dressed for the phosphor screen -- the `data-theme' attribute
   is in the markup, so a reader without a script gets the theme byggsteg is
   read in -- and a reader who has chosen light with the framework's moon/sun
   button is honoured here.  This runs from the head, before the first paint, so
   the saved choice is the palette the reader sees rather than a dark page
   flashing into a light one.

   It is a file rather than a block of script because a block of script in a
   head is JavaScript no compiler reads; that it is not deferred is the one
   thing about it a maintainer has to keep: a deferred script would run after
   the first paint, which is the flash this exists to prevent.

   The colour scheme the browser draws its own furniture in -- a scrollbar, the
   plate a `<select>' unfolds, a checkbox, the field an autofill paints -- is
   named here too.  Olive's sheet says nothing about it (`color-scheme' is not
   one of its utilities, and there would be no class to put it on anyway), and a
   document that says nothing is read as light whatever theme the markup is
   wearing: on the phosphor screen that is a white scrollbar and a white
   dropdown.  The choice is watched as well as read, because the moon/sun button
   flips `data-theme' on its own. */

(() => {
  const root = document.documentElement
  let choice: string | null = null
  try {
    choice = localStorage.getItem('data-theme')
  } catch {
    // A browser that refuses storage is a browser with no choice saved.
  }
  const scheme = (): void => {
    root.style.colorScheme = root.getAttribute('data-theme') === 'light' ? 'light' : 'dark'
  }
  root.setAttribute('data-theme', choice === 'light' ? 'light' : 'dark')
  scheme()
  if (typeof MutationObserver !== 'undefined') {
    new MutationObserver(scheme).observe(root, {
      attributes: true,
      attributeFilter: ['data-theme'],
    })
  }
})()
