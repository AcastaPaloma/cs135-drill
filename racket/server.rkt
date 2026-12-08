#lang racket/base
;; CS135 drill server.  Run:  racket server.rkt   then open http://localhost:8135
(require web-server/servlet-env web-server/http racket/runtime-path racket/file racket/list
         racket/string racket/port json net/url "grader.rkt" "stepper.rkt")

(define-runtime-path ROOT "..")
(define PUBLIC (build-path ROOT "public"))
(define BANK (build-path ROOT "bank"))
(define NOTES (build-path ROOT "notes"))
(define STATE (build-path ROOT "progress.json"))
(define PORT (let ([p (getenv "PORT")]) (if p (string->number p) 8135)))

(define (json-response v [code 200])
  (response/full code #"OK" (current-seconds) #"application/json; charset=utf-8" '()
                 (list (string->bytes/utf-8 (jsexpr->string v)))))

(define (files-in dir rx)
  (if (directory-exists? dir)
      (sort (filter (lambda (p) (regexp-match? rx (path->string p))) (directory-list dir #:build? #t))
            string<? #:key path->string)
      '()))

(define (load-bank)
  (define qs
    (append*
     (for/list ([f (files-in BANK #rx"[.]json$")])
       (with-handlers ([exn? (lambda (e) (eprintf "bad bank file ~a: ~a\n" f (exn-message e)) '())])
         (define d (call-with-input-file f read-json))
         (if (hash? d) (hash-ref d 'questions '()) d)))))
  (define notes
    (for/list ([f (files-in NOTES #rx"[.]md$")])
      (define-values (_d name _b) (split-path f))
      (hasheq 'id (regexp-replace #rx"[.]md$" (path->string name) "")
              'md (file->string f))))
  (hasheq 'questions qs 'notes notes))

(define (body-json req)
  (define b (request-post-data/raw req))
  (if b (bytes->jsexpr b) (hasheq)))

(define (run-spec spec)
  (define type (hash-ref spec 'type "code"))
  (cond
    [(equal? type "step")
     (grade-trace (hash-ref spec 'lang "bsl") (hash-ref spec 'setup "") (hash-ref spec 'expr)
                  (hash-ref spec 'code ""))]
    [(equal? type "trace")   ; just produce the canonical steps (used to reveal / generated questions)
     (define-values (steps msg) (trace-steps (hash-ref spec 'lang "bsl") (hash-ref spec 'setup "") (hash-ref spec 'expr)))
     (hasheq 'ok #t 'steps (for/list ([s steps]) (string-join (map (lambda (d) (show-datum #f d)) s) "\n"))
             'error (or msg #f))]
    [else (grade spec)]))

(define (dispatch req)
  (define path (map path/param-path (url-path (request-uri req))))
  (define method (request-method req))
  (with-handlers ([exn? (lambda (e) (json-response (hasheq 'ok #f 'error (exn-message e)) 200))])
    (cond
      [(equal? path '("api" "bank")) (json-response (load-bank))]
      [(and (equal? path '("api" "run")) (equal? method #"POST"))
       (json-response (run-spec (body-json req)))]
      [(equal? path '("api" "state"))
       (cond [(equal? method #"POST")
              (call-with-output-file STATE #:exists 'truncate
                (lambda (o) (write-bytes (request-post-data/raw req) o)))
              (json-response (hasheq 'ok #t))]
             [else (json-response (if (file-exists? STATE)
                                      (with-handlers ([exn? (lambda (e) (hasheq))])
                                        (call-with-input-file STATE read-json))
                                      (hasheq)))])]
      [(and (pair? path) (equal? (car path) "api")) (json-response (hasheq 'ok #f 'error "not found") 404)]
      [else (serve-static path)])))

(define MIME (hash "html" #"text/html; charset=utf-8" "js" #"text/javascript; charset=utf-8"
                   "css" #"text/css; charset=utf-8" "json" #"application/json" "svg" #"image/svg+xml"
                   "png" #"image/png" "ico" #"image/x-icon"))
(define (serve-static path)
  (define parts (filter (lambda (p) (and (string? p) (not (member p '("" "." ".."))))) path))
  (define f (apply build-path PUBLIC (if (null? parts) '("index.html") parts)))
  (cond
    [(file-exists? f)
     (define ext (let ([m (regexp-match #rx"[.]([^.]+)$" (path->string f))]) (if m (cadr m) "")))
     (response/full 200 #"OK" (current-seconds) (hash-ref MIME ext #"application/octet-stream")
                    (list (header #"Cache-Control" #"no-cache"))
                    (list (file->bytes f)))]
    [else (json-response (hasheq 'ok #f 'error "not found") 404)]))

(printf "CS135 drill on http://localhost:~a\n" PORT)
(serve/servlet dispatch
               #:port PORT
               #:listen-ip "127.0.0.1"
               #:servlet-regexp #rx""
               #:servlet-path "/"
               #:launch-browser? #f
               #:banner? #f
               #:log-file #f)
