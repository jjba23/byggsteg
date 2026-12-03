/*! byggsteg - SPDX-License-Identifier: MIT - Copyright © Josep Bigorra <jjbigorra@gmail.com>, Mu Lei <NalaGinrut@gmail.com> */

/* byggsteg - the CI/CD orchestrator written in Guile Scheme

   SPDX-License-Identifier: MIT
   Copyright © Josep Bigorra known as "jjba23" <jjbigorra@gmail.com>
   Copyright © Mu Lei known as "NalaGinrut" <NalaGinrut@gmail.com>

   The strength a new password is read against, while it is being typed.

   The numbers the meter counts by are the deployment's -- `minimum-password-length'
   and `minimum-password-kinds' -- and the prose it shows is the same list the
   page draws below it, so a change to the rules is a change to both the form and
   the endpoint that takes it.  Only the reading of them is written again here,
   in the browser: a form that had to ask the server how the password it holds is
   doing would be a form that answers a page too late to be any use.  What the
   meter says is a courtesy, and the submission is what decides.

   The rules are not written into this file: the page puts them beside the meter
   as JSON (see `password-strength-meter' in `(app views me)'), which is where a
   translated word and a deployment's number can travel.  A page without that
   configuration is a page whose meter does nothing, which is what a browser
   without this script has always been given. */

(() => {
  type How = 'empty' | 'weak' | 'fair' | 'good' | 'strong'
  type Miss = 'length' | 'variety' | 'repetition'

  interface MeterConfig {
    minimumLength: number
    minimumKinds: number
    passphraseLength: number
    captions: Record<How, string>
    missing: Record<Miss, string>
    needs: string
  }

  const configNode = document.getElementById('password-strength-config')
  if (!(configNode instanceof HTMLScriptElement) || !configNode.textContent) { return }
  let config: MeterConfig
  try {
    config = JSON.parse(configNode.textContent) as MeterConfig
  } catch {
    return
  }

  /* The tints a bar is filled with, read by how many bars the reading fills:
     the form's own palette, so the meter is drawn by the stylesheet every other
     page is drawn by rather than by colours of its own. */
  const tints = ['bg-stone-300 dark:bg-onyx-700',
                 'bg-stone-500',
                 'bg-olive-500',
                 'bg-asparagus-700',
                 'bg-asparagus-900']
  const weakenedToStrongest: How[] = ['empty', 'weak', 'fair', 'good', 'strong']

  const fields = ['new-password', 'confirm-password']
    .map((name) => document.getElementsByName(name)[0])
    .filter((field): field is HTMLInputElement => field instanceof HTMLInputElement)

  const reading = document.getElementById('password-strength-reading')
  const lacking = document.getElementById('password-strength-missing')
  const bars: (HTMLElement | null)[] = [0, 1, 2, 3]
    .map((index) => document.getElementById('password-strength-bar-' + index))

  const kindsOf = (password: string): Set<string> => {
    const kinds = new Set<string>()
    for (const character of password) {
      if (character >= '0' && character <= '9') { kinds.add('digit') }
      else if (character.toLowerCase() !== character.toUpperCase()) {
        kinds.add(character === character.toUpperCase() ? 'upper' : 'lower')
      } else { kinds.add('other') }
    }
    return kinds
  }

  const repeated = (password: string): boolean => password.length > 1
    && [...password].every((character) => character === password[0])

  const read = (password: string): { how: How; misses: Miss[] } => {
    const kinds = kindsOf(password)
    const misses: Miss[] = []
    if (password.length < config.minimumLength) { misses.push('length') }
    if (kinds.size < config.minimumKinds && password.length < config.passphraseLength) {
      misses.push('variety')
    }
    if (repeated(password)) { misses.push('repetition') }
    let how: How = 'empty'
    if (password.length > 0) {
      if (password.length < config.minimumLength || kinds.size < 2 || repeated(password)) {
        how = 'weak'
      } else if (kinds.size < config.minimumKinds && password.length < config.passphraseLength) {
        how = 'fair'
      } else if (kinds.size >= 4) { how = 'strong' }
      else { how = 'good' }
    }
    return { how, misses }
  }

  const draw = (): void => {
    const answer = read(fields.length > 0 ? fields[0].value : '')
    const filled = weakenedToStrongest.indexOf(answer.how)
    if (reading) { reading.textContent = config.captions[answer.how] }
    if (lacking) {
      lacking.textContent = answer.misses.length > 0
        ? config.needs + ': ' + answer.misses.map((miss) => config.missing[miss]).join(', ')
        : ''
    }
    bars.forEach((bar, index) => {
      if (bar) { bar.className = index < filled ? tints[filled] : tints[0] }
    })
  }

  fields.forEach((field) => field.addEventListener('input', draw))
  draw()
})()
