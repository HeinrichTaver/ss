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
(define __version__ "0.7.1")

;; Parameters

(define param-compress (make-parameter #f))
(define param-domain (make-parameter "example.com"))
(define param-include (make-parameter "include/"))
(define param-pub (make-parameter "pub/"))
(define param-shared (make-parameter "share/"))
(define param-src (make-parameter "src/"))
(define param-verbose (make-parameter #f))

;; Logging functions

(define (display-log level message)
  (let ([width (if (param-verbose) 5 4)])
    (unless (and (not (param-verbose)) (eq? level 'DEBUG))
      (printf "~a: ~a\n" (~a level #:min-width width) message))))

(define display-debug (curry display-log 'DEBUG))
(define display-info (curry display-log 'INFO))

;; Auxiliary functions

(define (header-delimiter? line delimiter)
  (cond
    [(eq? delimiter 'OPEN)
     (or (string-contains? line "<!--")
         (string-contains? line "/*"))]
    [(eq? delimiter 'CLOSE)
     (or (string-contains? line "-->")
         (string-contains? line "*/"))]
    [else #f]))

(define (get-file-header file-port)
  (define file-header (make-hash))

  (define first-line #t)
  (define header-reading #t)

  (for ([line (in-lines file-port)]
        #:break (not header-reading))
    (when (and first-line (not (header-delimiter? line 'OPEN)))
      (set! header-reading #f))

    (set! first-line #f)

    (cond
      [(header-delimiter? line 'CLOSE)
       (set! header-reading #f)]

      [(and header-reading
            (non-empty-string? line)
            (not (header-delimiter? line 'OPEN)))
       (let ([kv (string-split line ":")])
         (hash-set! file-header
                    (string-trim (string-upcase (car kv)))
                    (string-trim (cadr kv))))]))

  (file-position file-port 0)

  file-header)

(define (get-file-content file-port indent)
  (define file-content "")

  (define first-line #t)
  (define header-reading #t)
  (define content-reading #f)
  (define content-start #t)

  (for ([line (in-lines file-port)])
    (when (and first-line (not (header-delimiter? line 'OPEN)))
      (set! header-reading #f)
      (set! content-reading #t))

    (set! first-line #f)

    (cond
      [(and header-reading
            (header-delimiter? line 'CLOSE))
       (set! header-reading #f)]

      [(and (not header-reading)
            (not content-reading)
            (not (non-empty-string? line)))
       (set! content-reading #t)]

      [content-reading
       (let* ([indent-spaces (make-string indent #\space)]
              [indented-line (string-append indent-spaces line)])
         (cond
           [content-start
            (set! file-content (string-append file-content indented-line))
            (set! content-start #f)]
           [else
            (set! file-content (string-append file-content "\n" indented-line))]))]))

  (file-position file-port 0)

  file-content)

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

(define (include-files file-content)
  (define content-with-includes "")

  (call-with-input-string
   file-content
   (lambda (string-port)
     (for ([line (in-lines string-port)])
       (cond
         [(string-contains? line "%INCLUDE")
          (define include-file (string-replace line
                                               #rx".*%INCLUDE/"
                                               ""))

          (call-with-input-file (format "include/~a" include-file)
            (lambda (file-port)
              (define include-indent (get-macro-indent "%INCLUDE" line #t))

              (define include-file-content (get-file-content file-port include-indent))

              (set! content-with-includes
                    (string-append content-with-includes
                                   (string-replace line
                                                   #rx".*%INCLUDE.*"
                                                   include-file-content)
                                   "\n"))))]

         [else
          (set! content-with-includes
                (string-append content-with-includes line "\n"))]))))

  content-with-includes)

(define (commented-line? line)
  ;; TODO: this function should work on all supported file types
  (cond
    [(regexp-match #rx"^\\s*//" (string-trim line))
     #t]
    [else
     #f]))

(define (get-subdomain-file-path src-file)
  (let ([src-file-path (path->string src-file)])
    (cond
      [(string-contains? src-file-path (param-src))
       (cdddr (explode-path src-file))]

      [(string-contains? src-file-path (param-shared))
       (cdr (explode-path src-file))])))

;; Main functions

(define (build-file subdomain src-file dest-file)
  (define template-header null)
  (define template-content "")

  (define main-indent 0)

  (call-with-input-file (format "~a~a/templates/default~a"
                                (param-src)
                                subdomain
                                (path-get-extension src-file))
    (lambda (template-port)
      (display-debug (format "[~a] template: ~v" subdomain template-port))

      (set! template-header (get-file-header template-port))
      (set! template-content (get-file-content template-port 0))

      (set! main-indent (get-macro-indent "%MAIN" template-port))))

  (set! template-content (include-files template-content))

  (display-debug (format "[~a] template-header: ~a"
                         subdomain
                         template-header))
  (display-debug (format "[~a] template-content: ~a"
                         subdomain
                         template-content))
  (display-debug (format "[~a] main-indent: ~a"
                         subdomain
                         main-indent))

  (define src-file-header null)
  (define src-file-content "")

  (call-with-input-file src-file
    (lambda (src-file-port)
      (set! src-file-header (get-file-header src-file-port))
      (set! src-file-content (get-file-content src-file-port main-indent))))

  (set! src-file-content (include-files src-file-content))

  (display-debug (format "[~a] src-file-header: ~a"
                         subdomain
                         src-file-header))
  (display-debug (format "[~a] src-file-content: ~a"
                         subdomain
                         src-file-content))

  (call-with-output-file dest-file
    #:exists 'replace
    (lambda (dest-port)
      (define dest-file-content "")

      (call-with-input-string
       template-content
       (lambda (template-port)
         (for ([line (in-lines template-port)])
	   ;; TODO: remove commented lines here
           (cond
             [(string-contains? line "%MAIN")
              (set! dest-file-content
                    (string-append dest-file-content
                                   (string-replace line
                                                   #rx".*%MAIN"
                                                   src-file-content)))

              ]
             [else
              (set! dest-file-content
                    (string-append dest-file-content line "\n"))]))))

      (define macros (make-hash))

      (for ([key (in-hash-keys template-header)])
        (hash-set! macros key (hash-ref template-header key)))

      (for ([key (in-hash-keys src-file-header)])
        (hash-set! macros key (hash-ref src-file-header key)))

      (for ([macro (in-hash-keys macros)])
        (set! dest-file-content
              (string-replace dest-file-content
                              (format "%~a" macro)
                              (hash-ref macros macro))))

      (set! dest-file-content
            (string-replace dest-file-content
                            #rx" ?%[a-zA-Z0-9-]+"
                            ""))

      (display dest-file-content dest-port))))

(define (build-sitemap subdomain src-files)
  (display-info (format "[~a] Generating sitemap.xml" subdomain))

  (define sitemap-template #<<EOF
<?xml version="1.0" encoding="UTF-8"?>
<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">
~a
</urlset>

EOF
    )

  (define urls "")
  (define first-url #t)

  (for-each
   (lambda (src-file)
     (let* ([file-modify-date
             (seconds->date (file-or-directory-modify-seconds src-file))]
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
             (if (equal? subdomain (string->path "www"))
                 ""
                 (string-append (path->string subdomain) "."))]
            [path (get-subdomain-file-path src-file)]
            [domain (param-domain)]
            [url-template #<<EOF
  <url>
    <loc>https://~a~a/~a</loc>
    <lastmod>~a</lastmod>
  </url>
EOF
                          ])
       (cond
         [(= 1 (length path))
          (set! urls (string-append
                      urls
                      (if first-url "" "\n")
                      (format url-template subdomain domain "" lastmod)))]
         [else
          (set! urls (string-append
                      urls
                      (if first-url "" "\n")
                      (format url-template
                              subdomain
                              domain
                              (path-only (apply build-path path))
                              lastmod)))])
       (when first-url (set! first-url #f))))
   (for/list ([src-file (in-list src-files)]
              #:when (path-has-extension? src-file #".html"))
     src-file))

  (let ([sitemap-path (format "~a~a/sitemap.xml" (param-pub) subdomain)])
    (call-with-output-file sitemap-path
      #:exists 'replace
      (lambda (dest-port)
        (display (format sitemap-template urls) dest-port)))

    (when (param-compress)
      (display-info
       (format "[~a] Compressing sitemap.xml" subdomain))

      (gzip sitemap-path))))

(define (build-subdomain shared-files subdomain)
  (display-info
   (format "[~a] Building into ~a~a" subdomain (param-pub) subdomain))

  (define src-files
    (for/list ([src-file (in-directory (format "~a~a/pages"
                                               (param-src)
                                               subdomain))]
               #:when (not (directory-exists? src-file)))
      src-file))

  (display-debug (format "[~a] src-files: ~v" subdomain src-files))

  (set! src-files (append src-files shared-files))

  (for-each
   (lambda (src-file)
     (define dest-file
       (apply build-path (cons (format "~a~a" (param-pub) subdomain)
                               (get-subdomain-file-path src-file))))
     (define src-file-display
       (apply build-path (get-subdomain-file-path src-file)))

     (display-debug (format "[~a] src-file: ~v" subdomain src-file))
     (display-debug (format "[~a] dest-file: ~v" subdomain dest-file))

     (let ([dest-dir (path-only dest-file)])
       (unless (directory-exists? dest-dir)
         (make-directory* dest-dir)))

     (cond
       [(or (path-has-extension? src-file #".html")
            (path-has-extension? src-file #".css")
            (path-has-extension? src-file #".js")
            (path-has-extension? src-file #".txt"))
        (display-info (format "[~a] Building ~a" subdomain src-file-display))

        (build-file subdomain src-file dest-file)]

       [else
        (display-info (format "[~a] Copying ~a" subdomain src-file-display))

        (copy-file src-file dest-file #:exists-ok? #t)])

     (when (param-compress)
       (display-info
        (format "[~a] Compressing ~a" subdomain src-file-display))

       ;; TODO: only lines fully commented out are being removed. I
       ;; need to expand this so that inline comments are also removed

       ;; TODO: only the gzipped file is being "cleaned". I think that
       ;; the code below should be in another place and then I can get
       ;; back at simply using the `gzip` function.

       (cond
         [(or (path-has-extension? src-file #".html")
              (path-has-extension? src-file #".css")
              (path-has-extension? src-file #".js")
              (path-has-extension? src-file #".txt"))
          (define dest-file-compressed-content "")

          (call-with-input-file dest-file
            (lambda (dest-in-port)
              (for ([line (in-lines dest-in-port)]
                    #:when (and (not (commented-line? line))
                                (non-empty-string? (string-trim line))))
                (set! dest-file-compressed-content
                      (string-append dest-file-compressed-content line "\n")))))

          (call-with-input-string
           dest-file-compressed-content
           (lambda (dest-in-port)
             (call-with-output-file (string-append (path->string dest-file) ".gz")
               #:exists 'replace
               (lambda (dest-out-port)
                 (gzip-through-ports dest-in-port dest-out-port #f 0)))))]

         [else
          (gzip dest-file)])))
   src-files)

  (build-sitemap subdomain src-files)

  (display-info (format "[~a] Done" subdomain)))

(define (main)
  (display-info "Starting Site Synthesizer")

  (define subdomains (directory-list (param-src)))

  (define shared-files
    (for/list ([shared-file (in-directory (format "~a" (param-shared)))]
               #:when (not (directory-exists? shared-file)))
      shared-file))

  (display-debug (format "subdomains: ~v" subdomains))
  (display-debug (format "shared-files: ~v" shared-files))

  (for-each (curry build-subdomain shared-files) subdomains))

;; Entry point

(command-line
 #:program "ss"

 #:once-each
 [("-c" "--compress") "Compress files with gzip"
                      (param-compress #t)]
 [("-d" "--domain") DOMAIN
                    "Override default example.com domain"
                    (param-domain DOMAIN)]
 [("-i" "--include") INCLUDE
                     "Override default ./include/ include files folder"
                     (param-include INCLUDE)]
 [("-p" "--pub") PUB
                 "Override default ./pub/ build folder"
                 (param-pub PUB)]
 [("-s" "--src") SRC
                 "Override default ./src/ source folder"
                 (param-src SRC)]
 [("-S" "--shared") SHARED
                    "Override default ./share/ shared files folder"
                    (param-shared SHARED)]
 [("-v" "--verbose") "Output debug information" ; TODO: allow control of how much verbosity (-v and -vv)
                     (param-verbose #t)]
 [("-V" "--version") "Output version information and exit"
                     ((lambda ()
                        ((displayln __version__)
                         (exit))))]

 #:args () (main))

;;; ss.rkt ends here
