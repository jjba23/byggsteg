;;; byggsteg - the CI/CD orchestrator written in Guile Scheme

;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra known as "jjba23" <jjbigorra@gmail.com>
;; Copyright © Mu Lei known as "NalaGinrut" <NalaGinrut@gmail.com>

;;; Commentary:
;;
;; A run's status where a reader does not have the console: a badge an `<img>'
;; in a README asks for.
;;
;; It is a picture, so what is read here is the picture a browser is handed:
;; the document is serialized by the server's own writer and parsed back by the
;; XML reader, and the colour, the words and the geometry are read off the
;; parsed elements.  Three things are read that a picture alone would not say:
;;
;;   - the colour is the console's own three inks, converted from the oklch
;;     the stylesheet is set in to sRGB, so a README and the page cannot come
;;     to say different things about the same run;
;;   - the status is written as a word as well as a colour, in the text and in
;;     the title a reader who cannot see the picture is handed;
;;   - a deployment that named itself is escaped on its way into the document,
;;     since the label is that name -- an `&' in a name that a badge is set in
;;     must not stop the badge being XML at all.

;;; Code:

(define-module (veritas unit badge-spec)
  #:use-module (veritas veritas)
  #:use-module (app views badge)
  #:use-module (byggsteg preferences)
  #:use-module (artanis utils)
  #:use-module (sxml simple)
  #:use-module (ice-9 format)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:export (spec))

(define svg-namespace "http://www.w3.org/2000/svg")

(define (badge-text status)
  "The SVG document of STATUS's badge, as the server's writer serializes it."
  (sxml->xml-string (job-badge status)))

(define (badge-tree status)
  "STATUS's badge, parsed the way a browser reads it.

The namespace is named here so the elements come back as `svg:svg' rather than
as their whole URI, which is what the XML reader answers when it is not told."
  (xml->sxml (badge-text status)
             #:namespaces `((svg . ,svg-namespace))))

(define (elements tree name)
  "Every element NAMED NAME in TREE, depth first."
  (cond
   ((not (pair? tree)) '())
   ((and (symbol? (car tree)) (eq? (car tree) name)) (list tree))
   ((eq? (car tree) '@) '())
   (else (append-map (lambda (child)
                       (elements child name))
                     (cdr tree)))))

(define (attribute element name)
  "The value of NAME on ELEMENT, or #f."
  (let ((attributes (assq '@ (cdr element))))
    (and attributes
         (let ((found (assq name (cdr attributes))))
           (and found (cadr found))))))

(define (content element)
  "The text children of ELEMENT, joined."
  (string-join (filter string? (cdr element)) ""))

(define (texts-of tree)
  "Every `text' element of TREE, as its content."
  (map content (elements tree 'svg:text)))

(define (badge-width status)
  (string->number (attribute (car (elements (badge-tree status)
                                            'svg:svg))
                             'width)))

;; The controller that answers the badge, read the way the suite reads a file
;; of the tree: the view is no use to a README if nothing routes to it, and the
;; answer is no picture if it is sent as a page.
(define controller-file
  (let ((here (current-filename)))
    (string-append (if (string? here)
                       (dirname (dirname (dirname (dirname here)))) ".")
                   "/app/controllers/jobs.scm")))

(define controller-text
  (call-with-input-file controller-file get-string-all))

(define (status-fill status)
  "The fill of the rect the status word is written on.

The first rect is the white ground of the rounded corners; the second is the
label's half and the third the status's."
  (attribute (caddr (elements (badge-tree status) 'svg:rect))
             'fill))

;;; ====== The readings ======

(define badge-suite
  (suite "Badge Suite"

         (test "A badge is an SVG document naming the run's status"
               (let* ((tree (badge-tree 'succeeded))
                      (svg (car (elements tree 'svg:svg))))
                 (assert-true (and (string-contains (badge-text 'succeeded)
                                                    svg-namespace)
                                   #t)
                              #:name "the document names the SVG namespace")
                 (assert-equal #:expect "20"
                               #:got (attribute svg 'height)
                               #:name "it is one line high")
                 (assert-true (and (number? (badge-width 'succeeded)) #t)
                              #:name "and as wide as its two words")
                 (assert-equal #:expect '("byggsteg" "succeeded")
                               #:got (texts-of tree)
                               #:name "the deployment's name and the status word are written")
                 (assert-equal #:expect "byggsteg: succeeded"
                               #:got (content (car (elements tree 'svg:title)))
                               #:name "and said again to a reader who cannot see the picture")
                 (assert-equal #:expect "byggsteg: succeeded"
                               #:got (attribute svg 'aria-label)
                               #:name "in the label of the image itself")))

         (test "The three inks are the console's own"
               ;; okLCh from the stylesheet, converted to sRGB: asparagus-900,
               ;; redwood-900 and jeans-blue-700, the inks `job-succeeded-face',
               ;; `job-failed-face' and `job-running-face' name.  A run that has
               ;; not started wears a neutral grey.
               (assert-equal #:expect "#4b6f3c"
                             #:got (status-fill 'succeeded)
                             #:name "succeeded is the console's green")
               (assert-equal #:expect "#923526"
                             #:got (status-fill 'failed)
                             #:name "failed is the console's red")
               (assert-equal #:expect "#2e496e"
                             #:got (status-fill 'running)
                             #:name "running is the console's blue")
               (assert-equal #:expect "#6b7280"
                             #:got (status-fill 'queued)
                             #:name "a run that has not started is neither")

               (assert-equal #:expect '("byggsteg" "failed")
                             #:got (texts-of (badge-tree 'failed))
                             #:name "the word and the colour change together")
               (assert-equal #:expect '("byggsteg" "running")
                             #:got (texts-of (badge-tree 'running))
                             #:name "running is named as running")
               (assert-equal #:expect '("byggsteg" "queued")
                             #:got (texts-of (badge-tree 'queued))
                             #:name "so is a run that is still queued"))

         (test "The two halves meet and the whole is as wide as both"
               (let* ((tree (badge-tree 'succeeded))
                      (rects (elements tree 'svg:rect))
                      (ground (car rects))
                      (label-rect (cadr rects))
                      (status-rect (caddr rects))
                      (label-width (string->number (attribute label-rect 'width)))
                      (status-width (string->number (attribute status-rect 'width)))
                      (offset (string->number (attribute status-rect 'x))))
                 (assert-equal #:expect label-width
                               #:got offset
                               #:name "the status half starts where the label's ends")
                 (assert-equal #:expect (badge-width 'succeeded)
                               #:got (+ label-width status-width)
                               #:name "and the document is as wide as the two")
                 (assert-equal #:expect (badge-width 'succeeded)
                               #:got (string->number (attribute ground 'width))
                               #:name "the ground covers both of them")))

         (test "A deployment that named itself is the badge's label"
               (let ((own-width (badge-width 'succeeded)))
                 (parameterize ((deployment-name "my & <co>"))
                   (let ((badge (badge-text 'succeeded)))
                     (assert-true (and (string-contains badge "my &amp; &lt;co&gt;")
                                       #t)
                                  #:name "the name is escaped into the document")
                     (assert-equal #:expect '("my & <co>" "succeeded")
                                   #:got (texts-of (badge-tree 'succeeded))
                                   #:name "and reads back as the name it is")
                     (assert-true (> (badge-width 'succeeded) own-width)
                                  #:name "and a name that is longer makes a wider badge")))))

         (test "The console answers a run's badge where a README asks for it"
               (assert-true (and (string-contains controller-text
                                                  "(get \"/jobs/:id/badge.svg\"")
                                 #t)
                            #:name "the route is registered for a run's id")
               (assert-true (and (string-contains controller-text
                                                  "image/svg+xml")
                                 #t)
                            #:name "and its answer is the image's own type")
               (assert-true (and (string-contains controller-text "no-cache")
                                 #t)
                            #:name "and it is not cached past the run's own status"))))

(define (spec)
  (veritas-run badge-suite))
