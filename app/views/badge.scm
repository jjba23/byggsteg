;;; byggsteg - the CI/CD orchestrator written in Guile Scheme

;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra known as "jjba23" <jjbigorra@gmail.com>
;; Copyright © Mu Lei known as "NalaGinrut" <NalaGinrut@gmail.com>

;;; Commentary:
;;
;; A run's status as a picture: the SVG `GET /jobs/<id>/badge.svg' answers
;; with, so that a README can show whether the run went well.
;;
;; The colours are the console's own three inks, in the sRGB a picture has to
;; be written in: the stylesheet sets them in oklch, and these are those same
;; three values converted (asparagus-900, redwood-900, jeans-blue-700 -- the
;; inks `job-succeeded-face', `job-failed-face' and `job-running-face' name).
;; A deployment that reads its console's green and its README's green sees one
;; colour, and a table of hexes by hand is how the two come to differ, so they
;; are read off the stylesheet's values here once and not chosen again.
;;
;; The status is written as a word as well as a colour: in the badge, and in
;; its `<title>' and `aria-label' for a reader who cannot see it.  A colour
;; alone is not a status a screen reader, a colour-blind reader or a `curl' can
;; read.
;;
;; The label is the deployment's own name (`(deployment-name)'), so a -- name
;; that is not plain text is escaped by the writer that serializes the page,
;; which is the same one every other view's markup goes through.

;;; Code:

(define-module (app views badge)
  #:use-module (byggsteg preferences)
  #:use-module (ice-9 format)
  #:export (job-badge
            job-badge-status-word
            job-badge-status-colour))

(define badge-height 20)

;; How wide a word is set in the 11px sans-serif the two halves are written in,
;; in whole pixels: about 7 to the character, and a margin either side.
(define badge-character-width 7)
(define badge-margin 12)

(define badge-label-colour "#555555")
(define badge-neutral-colour "#6b7280")

(define (badge-width-of text)
  "The width TEXT is set in, in pixels."
  (+ badge-margin (* badge-character-width (string-length text))))

(define (job-badge-status-word status)
  "STATUS as the one word the badge says."
  (case status
    [(succeeded) "succeeded"]
    [(failed) "failed"]
    [(running) "running"]
    [else "queued"]))

(define (job-badge-status-colour status)
  "STATUS as the fill the word is written on, in the sRGB of the console's ink."
  (case status
    [(succeeded) "#4b6f3c"]
    [(failed) "#923526"]
    [(running) "#2e496e"]
    [else badge-neutral-colour]))

(define (xml-escape text)
  "TEXT with the characters XML reserves written as their five entities.

Not `html-escape', which is what a page of the console is written with: that
one writes the HTML4 named entities for accented letters and for a no-break
space, and XML -- which is what an SVG document is parsed as -- defines none of
them.  A label set with an `é' in it would make a badge a document a browser
refuses to read.  A character that is not reserved is written as it is, which
is the UTF-8 the answer is already in.

`sxml->xml-string' escapes an attribute's value and writes the text of an
element through as it stands, so this is for the text and the writer is left
the attributes."
  (string-join
   (map (lambda (character)
          (case character
            ((#\&) "&amp;")
            ((#\<) "&lt;")
            ((#\>) "&gt;")
            ((#\") "&quot;")
            ((#\') "&apos;")
            (else (string character))))
        (string->list text))
   ""))

(define (job-badge status)
  "Return the SVG document of a run in STATUS, for a README to show.

STATUS is one of the words `(byggsteg domain job)' answers with -- `succeeded',
`failed', `running' or `queued'.  The document is SXML, as every other view's
is: the controller serializes it with the server's own writer, which escapes
the attribute the label is written into, while the text nodes are escaped
here."
  (let* ((word (job-badge-status-word status))
         (colour (job-badge-status-colour status))
         (label (deployment-name))
         (label-width (badge-width-of label))
         (word-width (badge-width-of word))
         (width (+ label-width word-width))
         (summary (format #f "~a: ~a" label word)))
    `(svg (@ (xmlns "http://www.w3.org/2000/svg")
             (width ,width)
             (height ,badge-height)
             (role "img")
             (aria-label ,summary))
          (title ,(xml-escape summary))
          ;; The rounded corners: a white ground whose two ends are clipped to a
          ;; radius, and the two halves painted over it.
          (clipPath (@ (id "byggsteg-badge-round"))
                    (rect (@ (width ,width)
                             (height ,badge-height)
                             (rx "3")
                             (fill "#ffffff"))))
          (g (@ (clip-path "url(#byggsteg-badge-round)"))
             (rect (@ (width ,label-width)
                      (height ,badge-height)
                      (fill ,badge-label-colour)))
             (rect (@ (x ,label-width)
                      (width ,word-width)
                      (height ,badge-height)
                      (fill ,colour))))
          (g (@ (fill "#ffffff")
                (text-anchor "middle")
                (font-family "Verdana,Geneva,DejaVu Sans,sans-serif")
                (font-size "11"))
             (text (@ (x ,(/ label-width 2.0))
                      (y "14"))
                   ,(xml-escape label))
             (text (@ (x ,(+ label-width (/ word-width 2.0)))
                      (y "14"))
                   ,(xml-escape word))))))
