;;; ss.rkt --- Site Synthesizer: Streamlining Static Website Development

;;; Commentary:

;; Site Synthesizer (ss) is a utility designed to simplify the
;; development of static websites by providing all the essential
;; features without adding unnecessary complexity to the core trio of
;; HTML, CSS, and JavaScript. By incorporating a few macros into your
;; meticulously crafted website files, you can access the vital
;; functionalities offered by tools like Hugo, all without the need to
;; learn any new syntax.

;;; Code:

#lang racket/base

(require file/gzip)
(require racket/cmdline)
(require racket/file)
(require racket/format)
(require racket/function)
(require racket/path)
(require racket/string)
(require (only-in srfi/13 string-contains))

;; Metadata

(define __author__ "Heinrich van Tol Taver")
(define __version__ "0.1.1")

;; Parameters

(define param-compress (make-parameter #f))
(define param-pub (make-parameter "pub/"))
(define param-src (make-parameter "src/"))
(define param-verbose (make-parameter #f))

;; Logging functions

(define (display-log level message)
  (unless (and (not (param-verbose)) (eq? level 'DEBUG))
    (printf "~a: ~a\n" (~a level #:min-width 6) message)))

(define display-debug (curry display-log 'DEBUG))
(define display-info (curry display-log 'INFO))

;; Auxiliary functions

(define (get-macro-indent macro-str file-port)
  (define macro-indent
    (for/fold ([indent 0])
              ([line (in-lines file-port)])
      (or (string-contains line macro-str) indent)))

  (file-position file-port 0)

  macro-indent)

;; Main functions

(define (build-subdomain sub)
  (display-info (format "~a: Building..." sub))

  (call-with-input-file (format "~a~a/templates/default.html" (param-src) sub)
    (lambda (template-port)
      (display-debug (format "~a template: ~v" sub template-port))

      (define main-indent (get-macro-indent "%MAIN" template-port))

      (display-debug (format "~a template main-indent: ~v" sub main-indent))

      (define src-files
        (for/list ([file (in-directory (format "~a~a/pages" (param-src) sub))]
                   #:when (not (directory-exists? file)))
          file))

      (display-debug (format "~a src-files: ~v" sub src-files))

      (for-each (curry build-file sub template-port main-indent) src-files)))

  (display-info (format "~a: Done" sub)))

(define (build-file sub template indent src-file)
  (define dest-file
    (apply build-path
           (append (list (string->path (format "~a~a" (param-pub) sub)))
                   (cdddr (explode-path src-file)))))

  (define dest-dir (path-only dest-file))

  (display-debug (format "~a src-file : ~v" sub src-file))
  (display-debug (format "~a dest-dir : ~v" sub dest-dir))
  (display-debug (format "~a dest-file: ~v" sub dest-file))

  (unless (directory-exists? dest-dir)
    (make-directory* dest-dir))

  (define src-file-for-display
    (apply build-path (cdddr (explode-path src-file))))

  (cond
    [(path-has-extension? dest-file #".html")
     (call-with-input-file src-file
       (lambda (src-port)
         (display-info (format "~a ~a: Building into ~a"
                               sub
                               src-file-for-display
                               dest-file))

         (define file-header (make-hash))
         (define file-content "")

         (define header-reading #t)
         (define content-reading #f)
         (define content-start #t)

         (for ([line (in-lines src-port)])
           (cond
             [(string-contains? line "-->")
              (set! header-reading #f)]
             [(and header-reading (not (string-contains? line "<!--")))
              (let ([kv (string-split line ":")])
                (hash-set! file-header
                           (string-trim (string-upcase (car kv)))
                           (string-trim (cadr kv))))]

             [(and (not content-reading) (not (non-empty-string? line)))
              (set! content-reading #t)]
             [content-reading
              (let* ([indent-spaces (make-string indent #\space)]
                     [indented-line (string-append "\n" indent-spaces line)])
                (cond
                  [content-start
                   (set! file-content (string-append file-content line))
                   (set! content-start #f)]
                  [else
                   (set! file-content (string-append file-content indented-line))]))]))

         (display-debug (format "~a ~a file-header : ~a"
                                sub
                                src-file-for-display
                                file-header))
         (display-debug (format "~a ~a file-content: ~a"
                                sub
                                src-file-for-display
                                file-content))

         (call-with-output-file dest-file
           #:exists 'replace
           (lambda (dest-port)
             (define dest-content "")

             (for ([line (in-lines template)])
               (cond
                 [(string-contains? line "%CURRENT-PAGE")
                  (define path (or (path-only src-file-for-display) "/"))

                  (when (path? path)
                    (set! path (string-replace (path->string path)
                                               (regexp "(\\\\|/).*")
                                               "")))

                  (define current-page
                    (cond
                      [(and (equal? path "/") (string-contains? line "href=\"/\""))
                       " page-header__link_current"] ; TODO: blank shouldn't be necessary
                      [(and (not (equal? path "/")) (string-contains? line path))
                       " page-header__link_current"] ; TODO: blank shouldn't be necessary
                      [else
                       ""]))

                  (set! dest-content
                        (string-append dest-content
                                       (string-replace line
                                                       " %CURRENT-PAGE" ; TODO: blank shouldn't be necessary
                                                       current-page)
                                       "\n"))]
                 [(string-contains? line "%MAIN")
                  (set! dest-content
                        (string-append dest-content
                                       (string-replace line
                                                       "%MAIN"
                                                       file-content)
                                       "\n"))]
                 [else
                  (set! dest-content
                        (string-append dest-content line "\n"))]))

             (file-position template 0)

             (for ([header (in-hash-keys file-header)])
               (set! dest-content
                     (string-replace dest-content
                                     (format "%~a" header)
                                     (hash-ref file-header header))))

             (display dest-content dest-port)))))]
    [else
     (display-info (format "~a ~a: Copying to ~a"
                           sub
                           src-file-for-display
                           dest-file))

     (copy-file src-file dest-file #:exists-ok? #t)])

  (when (param-compress)
    (display-info
     (format "~a ~a: Compressing..." sub src-file-for-display))

    (gzip dest-file)))

(define (main)
  (display-info "Starting Site Synthesizer...")

  (define subdomains (directory-list (param-src)))

  (display-debug (format "subdomains: ~v" subdomains))

  (for-each build-subdomain subdomains))

;; Entry point

(command-line
 #:program "ss"

 #:once-each
 [("-c" "--compress") "Compress files with gzip"
                      (param-compress #t)]
 [("-p" "--pub") PUB
                 "Override default ./pub/ build folder"
                 (param-pub PUB)]
 [("-s" "--src") SRC
                 "Override default ./src/ source folder"
                 (param-src SRC)]
 [("-v" "--verbose") "Output debug information"
                     (param-verbose #t)]
 [("-V" "--version") "Output version information and exit"
                     ((lambda ()
                        ((displayln __version__)
                         (exit))))]

 #:args () (main))

;;; ss.rkt ends here
