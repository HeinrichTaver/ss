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
(require racket/list)
(require racket/path)
(require racket/port)
(require racket/string)
(require (only-in srfi/13 string-contains))

;; Metadata

(define __author__ "Heinrich van Tol Taver")
(define __version__ "0.5.1")

;; Parameters

(define param-compress (make-parameter #f))
(define param-pub (make-parameter "pub/"))
(define param-src (make-parameter "src/"))
(define param-verbose (make-parameter #f))

;; Logging functions

(define (display-log level message)
  (let ([min-width (if (param-verbose) 5 4)])
    (unless (and (not (param-verbose)) (eq? level 'DEBUG))
      (printf "~a: ~a\n" (~a level #:min-width min-width) message))))

(define display-debug (curry display-log 'DEBUG))
(define display-info (curry display-log 'INFO))

;; Auxiliary functions

(define (get-macro-indent macro src [inline #f])
  (define macro-indent 0)

  (cond
    [inline
     (set! macro-indent (string-contains src macro))]

    [else
     (set! macro-indent
           (for/fold ([indent 0])
                     ([line (in-lines src)])
             (or (string-contains line macro) indent)))
     (file-position src 0)])

  macro-indent)

(define (empty-header? line)
  (or (string-contains? (string-downcase line) "!doctype")
      (string-contains? (string-downcase line) "class=")))

(define (get-file-header file-port)
  (define file-header (make-hash))

  (define header-reading #t)

  (for ([line (in-lines file-port)]
        #:break (or (empty-header? line) (not header-reading)))
    (cond
      [(string-contains? line "-->")
       (set! header-reading #f)]

      [(and header-reading
            (non-empty-string? line)
            (not (string-contains? line "<!--")))
       (let ([kv (string-split line ":")])
         (hash-set! file-header
                    (string-trim (string-upcase (car kv)))
                    (string-trim (cadr kv))))]))

  (file-position file-port 0)

  file-header)

(define (get-file-content file-port indent)
  (define file-content "")

  (define header-reading #t)
  (define content-reading #f)
  (define content-start #t)

  (for ([line (in-lines file-port)])
    (when (empty-header? line)
      (set! header-reading #f)
      (set! content-reading #t))

    (cond
      [(and header-reading
            (string-contains? line "-->"))
       (set! header-reading #f)]

      [(and (not header-reading)
            (not content-reading)
            (not (non-empty-string? line)))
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

  (file-position file-port 0)

  file-content)

(define (insert-include-files file-content)
  ;; TODO: doesn't work with <head>...</head>, for whatever reason

  (define content-with-includes "")

  (call-with-input-string
   file-content
   (lambda (string-port)
     (for ([line (in-lines string-port)])
       (cond
         [(string-contains? line "%INCLUDE")
          (define include-file (string-split line "/"))

          (call-with-input-file
            (string->path (format "include/~a/~a"
                                  (cadr include-file)
                                  (caddr include-file)))
            (lambda (file-port)
              (define include-indent (get-macro-indent "%INCLUDE" line #t))

              (define include-file-content (get-file-content file-port include-indent))

              (set! content-with-includes
                    (string-append content-with-includes
                                   (string-replace line
                                                   #rx"%INCLUDE.*"
                                                   include-file-content)
                                   "\n"))))]

         [else
          (set! content-with-includes
                (string-append content-with-includes line "\n"))]))))

  content-with-includes)

;; Main functions

(define (build-file sub template template-header src-file)
  (define dest-file (apply build-path
                           (cons (format "~a~a" (param-pub) sub)
                                 (cdddr (explode-path src-file)))))
  (define dest-dir (path-only dest-file))

  (display-debug (format "[~a] src-file: ~v" sub src-file))
  (display-debug (format "[~a] dest-dir: ~v" sub dest-dir))
  (display-debug (format "[~a] dest-file: ~v" sub dest-file))

  (unless (directory-exists? dest-dir)
    (make-directory* dest-dir))

  (define src-file-for-display
    (apply build-path (cdddr (explode-path src-file))))

  (cond
    [(path-has-extension? dest-file #".html")
     (call-with-input-file src-file
       (lambda (src-port)
         (display-info (format "[~a] Building ~a"
                               sub
                               src-file-for-display))

         (define file-header (get-file-header src-port))

         (display-debug (format "[~a] ~a file-header : ~a"
                                sub
                                src-file-for-display
                                file-header))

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


                 [(string-contains? line "%PAGE-CLASS")
                  ;; TODO: refactor into a less hacky solution
                  (set! dest-content
                        (string-append
                         dest-content
                         (string-replace
                          line
                          " %PAGE-CLASS" ; TODO: blank shouldn't be necessary
                          (if (hash-has-key? file-header "PAGE-CLASS")
                              (string-append
                               " "
                               (hash-ref file-header "PAGE-CLASS"))
                              ""))
                         "\n"))]

                 [(string-contains? line "%MAIN")
                  ;; TODO: isolate this section and allow macro
                  ;; replacement inside it

                  (define main-indent (get-macro-indent "%MAIN" line #t))
                  (define main-content (get-file-content src-port main-indent))

                  (set! dest-content
                        (string-append dest-content
                                       (string-replace line
                                                       "%MAIN"
                                                      (insert-include-files main-content))
                                       "\n"))]

                 [else
                  (set! dest-content
                        (string-append dest-content line "\n"))]))

             (file-position template 0)

             (define macros (make-hash))

             (for ([key (in-hash-keys template-header)])
               (hash-set! macros key (hash-ref template-header key)))

             (for ([key (in-hash-keys file-header)])
               (hash-set! macros key (hash-ref file-header key)))

             (for ([macro (in-hash-keys macros)])
               (set! dest-content
                     (string-replace dest-content
                                     (format "%~a" macro)
                                     (hash-ref macros macro))))

             (display dest-content dest-port)))))]

    [else
     (display-info (format "[~a] Copying ~a"
                           sub
                           src-file-for-display))

     (copy-file src-file dest-file #:exists-ok? #t)])

  (when (param-compress)
    (display-info
     (format "[~a] Compressing ~a" sub src-file-for-display))

    (gzip dest-file)))

(define (build-sitemap sub src-files)
  (display-info (format "[~a] Generating sitemap.xml" sub))

  (define template #<<EOF
<?xml version="1.0" encoding="UTF-8"?>
<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">
~a
</urlset>

EOF
    )

  (define urls "")
  (define first-url #t)

  (for-each
   (lambda (f)
     (let* ([file-modify-date
             (seconds->date (file-or-directory-modify-seconds f))]
            [lastmod
             (format "~a-~a-~a"
                     (date-year file-modify-date)
                     (~a (date-month file-modify-date)
                         #:align 'right
                         #:left-pad-string "0"
                         #:min-width 2)
                     (~a (date-day file-modify-date)
                         #:align 'right
                         #:left-pad-string "0"
                         #:min-width 2))]
            [subdomain
             (if (equal? sub (string->path "www"))
                 ""
                 (string-append (path->string sub) "."))]
            [path (cdddr (explode-path f))]
            [domain "deals-curator.com"] ; TODO: remove hard-coded domain
            [url #<<EOF
  <url>
    <loc>https://~a~a/~a</loc>
    <lastmod>~a</lastmod>
  </url>
EOF
                 ])

       (when (path-has-extension? f #".html")
         (cond
           [(= 1 (length path))
            (set! urls (string-append
                        urls
                        (if first-url "" "\n")
                        (format url
                                subdomain
                                domain
                                ""
                                lastmod)))]
           [else
            (let ([path
                   (format "~a/"
                           (string-replace
                            (path->string
                             (apply build-path (take path (- (length path) 1))))
                            "\\"
                            "/"))])
              (set! urls (string-append
                          urls
                          (if first-url "" "\n")
                          (format url
                                  subdomain
                                  domain
                                  path
                                  lastmod))))
            ])
         (when first-url
           (set! first-url #f)))))
   src-files)

  (call-with-output-file
    (string->path (format "~a~a/sitemap.xml" (param-pub) sub))
    #:exists 'replace
    (lambda (dest-port)
      (display (format template urls) dest-port))))

(define (build-subdomain sub)
  (display-info (format "[~a] Building into ~a~a" sub (param-pub) sub))

  (call-with-input-file (format "~a~a/templates/default.html" (param-src) sub)
    (lambda (template-port)
      (display-debug (format "[~a] template: ~v" sub template-port))

      (define template-header (get-file-header template-port))

      (display-debug (format "[~a] template-header : ~a"
                             sub
                             template-header))

      (define template-content (get-file-content template-port 0))

      (display-debug (format "[~a] template-content: ~a"
                             sub
                             template-content))

      (define src-files
        (for/list ([file (in-directory (format "~a~a/pages" (param-src) sub))]
                   #:when (not (directory-exists? file)))
          file))

      (display-debug (format "[~a] src-files: ~v" sub src-files))

      (define shared-files
        (for/list ([file (in-directory (format "~a@/pages" (param-src)))] ; TODO: maybe have a param-shared
                   #:when (not (directory-exists? file)))
          file))

      (display-debug (format "[~a] shared-files: ~v" sub shared-files))

      (call-with-input-string
       (insert-include-files template-content)
       (lambda (string-port)
         (for-each (curry build-file
                          sub
                          string-port
                          template-header)
                   src-files)

         (for-each (curry build-file
                          sub
                          string-port
                          template-header)
                   shared-files)))

      (build-sitemap sub (append src-files shared-files))))

  (display-info (format "[~a] Done" sub)))

(define (main)
  (display-info "Starting Site Synthesizer")

  (define subdomains(filter (lambda (sub)
                              (not (equal? (string->path "@") sub)))
                            (directory-list (param-src))))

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
 [("-v" "--verbose") "Output debug information" ; TODO: allow control of how much verbosity (-v and -vv)
                     (param-verbose #t)]
 [("-V" "--version") "Output version information and exit"
                     ((lambda ()
                        ((displayln __version__)
                         (exit))))]

 #:args () (main))

;;; ss.rkt ends here
