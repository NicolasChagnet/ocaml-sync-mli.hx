;; Sync the declarations of an OCaml .ml with its sibling .mli.
;;
;;     :ocaml-sync-mli
;;
;; Run it from either file.  Missing declarations are inserted next to their
;; .mli neighbours, so the implementation keeps roughly the .mli order.
;; The .ml buffer is updated in place and left modified; nothing is written to
;; disk until you save.
;;
;; The parser is a small OCaml script (sync_mli.ml) run with compiler-libs.
;; It lives next to this file.  The plugin finds it relative to init.scm.

(require "helix/commands.scm")
(require "helix/editor.scm")
(require "helix/misc.scm")
(require "helix/static.scm")
(require-builtin helix/core/text as text.)
(require-builtin steel/process)
(require-builtin steel/time)
(require "steel/result")

(provide ocaml-sync-mli)

(struct SyncResult (status inserted line warnings text))

;; ------------------------------------------------------------------ paths -- *)

(define (ocaml-pair path)
  (cond
    [(ends-with? path ".mli")
     (list path
           (string-append
             (substring path 0 (- (string-length path) 3))
             "ml"))]
    [(ends-with? path ".ml")
     (list (string-append path "i") path)]
    [else #f]))

(define (safe-canonicalize path)
  (with-handler (lambda (_) #f) (canonicalize-path path)))

(define (same-path? left right)
  (or (equal? left right)
      (let ([canonical-left (safe-canonicalize left)]
            [canonical-right (safe-canonicalize right)])
        (and canonical-left canonical-right
             (equal? canonical-left canonical-right)))))

(define (find-document path documents)
  (cond
    [(null? documents) #f]
    [else
     (let ([candidate-path (editor-document->path (car documents))])
       (if (and candidate-path (same-path? candidate-path path))
           (car documents)
           (find-document path (cdr documents))))]))

(define (document-text doc-id)
  (text.rope->string (editor->text doc-id)))

(define (open-document-text path current-id current-path)
  (if (and current-path (same-path? path current-path))
      (document-text current-id)
      (let ([doc-id (find-document path (editor-all-documents))])
        (and doc-id (document-text doc-id)))))

(define (helper-path)
  (define cog-helper
    (if (steel-home-location)
        (string-append (steel-home-location)
                       "/cogs/ocaml-sync-mli/sync_mli.ml")
        #f))
  (define local-helper
    (string-append (parent-name (get-init-scm-path))
                   "/plugins/ocaml-sync-mli/sync_mli.ml"))
  (cond
    [(and cog-helper (path-exists? cog-helper)) cog-helper]
    [(path-exists? local-helper) local-helper]
    [else (or cog-helper local-helper)]))

;; ----------------------------------------------------------------- files -- *)

(define *temp-counter* 0)

(define (next-temp-file extension)
  (set! *temp-counter* (+ *temp-counter* 1))
  (string-append "/tmp/ocaml-sync-mli-"
                 (number->string (current-milliseconds))
                 "-"
                 (number->string *temp-counter*)
                 extension))

(define (read-text-file path)
  (let ([port (open-input-file path)])
    (let ([contents (read-port-to-string port)])
      (close-input-port port)
      contents)))

(define (write-text-file path contents)
  (let ([port (open-output-file path #:exists 'truncate)])
    (write-string contents port)
    (close-output-port port)))

(define (delete-file-quietly path)
  (when (path-exists? path)
    (with-handler (lambda (_) void) (delete-file! path))))

;; ---------------------------------------------------------------- helper -- *)

(define (run-sync-helper helper mli-temp ml-temp mli-name ml-name)
  (let* ([script
          (string-append
            "exec ocaml -I +compiler-libs ocamlcommon.cma"
            " \"$0\" \"$1\" \"$2\" \"$3\" \"$4\" < /dev/null 2>/dev/null")]
         [builder
          (with-stdout-piped
            (command "/bin/sh"
                     (list "-c" script helper mli-temp ml-temp mli-name ml-name)))]
         [spawned (spawn-process builder)])
    (if (Ok? spawned)
        (let ([output (wait->stdout (Ok->value spawned))])
          (if (Ok? output)
              (Ok->value output)
              (string-append "ERR\nhelper failed: " (to-string output))))
        (string-append "ERR\ncould not start the helper: "
                       (to-string spawned)))))

(define (run-helper-with-text helper mli-text ml-text mli-name ml-name)
  (let ([mli-temp (next-temp-file ".mli")]
        [ml-temp (next-temp-file ".ml")])
    (dynamic-wind
      (lambda () void)
      (lambda ()
        (write-text-file mli-temp mli-text)
        (write-text-file ml-temp ml-text)
        (run-sync-helper helper mli-temp ml-temp mli-name ml-name))
      (lambda ()
        (delete-file-quietly mli-temp)
        (delete-file-quietly ml-temp)))))

(define (token-number tokens index)
  (if (< index (length tokens))
      (let ([value (string->number (list-ref tokens index))])
        (if value value 0))
      0))

(define (first-line text)
  (let ([parts (split-once text "\n")])
    (if (list? parts) (car parts) text)))

(define (parse-helper-output output)
  (let* ([parts (split-once output "\n")]
         [has-newline? (list? parts)]
         [header (if has-newline? (car parts) output)]
         [body (if (and has-newline? (not (null? (cdr parts))))
                   (car (cdr parts))
                   "")]
         [tokens (split-whitespace header)])
    (cond
      [(and (not (null? tokens)) (equal? (car tokens) "OK"))
       (SyncResult 'ok
                   (token-number tokens 1)
                   (token-number tokens 2)
                   (token-number tokens 3)
                   body)]
      [(and (not (null? tokens)) (equal? (car tokens) "ERR"))
       (SyncResult 'error 0 0 0 (if (equal? body "") header body))]
      [else
       (SyncResult 'unknown 0 0 0 output)])))

;; ------------------------------------------------------------------ apply -- *)

(define (replace-buffer! contents line)
  (select_all)
  (replace-selection-with contents)
  (normal_mode)
  (when (> line 0) (goto-line line)))

(define (report! inserted warnings)
  (cond
    [(> warnings 0)
     (set-warning!
       (string-append "ocaml-sync-mli: inserted "
                      (number->string inserted)
                      ", skipped "
                      (number->string warnings)))]
    [(> inserted 0)
     (set-status!
       (string-append "ocaml-sync-mli: inserted "
                      (number->string inserted)
                      " declaration(s)"))]
    [else (set-status! "ocaml-sync-mli: already in sync")]))

(define (one-line text)
  (string-replace text "\n" " "))

(define (message-text error)
  (let ([text (to-string error)])
    (string-replace (string-replace text "Error: Generic:  " "")
                    "Error: Generic: "
                    "")))

(define (apply-sync-result! result ml-text)
  (define status (SyncResult-status result))
  (cond
    [(equal? status 'ok)
     (let ([contents (SyncResult-text result)]
           [inserted (SyncResult-inserted result)]
           [warnings (SyncResult-warnings result)])
       (unless (equal? contents ml-text)
         (replace-buffer! contents (SyncResult-line result)))
       (report! inserted warnings))]
    [(equal? status 'error)
     (log::info! (string-append "ocaml-sync-mli: " (SyncResult-text result)))
     (set-error! (string-append "ocaml-sync-mli: "
                                (one-line (SyncResult-text result))))]
    [else
     (log::info! (string-append "ocaml-sync-mli: unexpected output: "
                                (SyncResult-text result)))
     (set-error! "ocaml-sync-mli: the helper produced no usable output")]))

;; ---------------------------------------------------------------- command -- *)

(define (current-document-id) (editor->doc-id (editor-focus)))

;;@doc
;; Ensure the sibling .ml contains every declaration from this .mli.
;;
;; Run from either the .ml or the .mli buffer.  Missing declarations are
;; inserted near their .mli neighbours.  The .ml is left modified; save it
;; when you are happy.
(define (ocaml-sync-mli)
  (with-handler
    (lambda (error)
      (set-error! (string-append "ocaml-sync-mli: "
                                 (first-line (message-text error)))))
    (let* ([current-id (current-document-id)]
           [current-path (editor-document->path current-id)])
      (unless current-path
        (error "the current buffer has no file path"))
      (let ([pair (ocaml-pair current-path)])
        (unless pair
          (error "the current file is neither .ml nor .mli"))
        (let* ([mli-path (car pair)]
               [ml-path (car (cdr pair))]
               [mli-text
                (or (open-document-text mli-path current-id current-path)
                    (read-text-file mli-path))]
               [current-is-mli? (ends-with? current-path ".mli")])
          (when current-is-mli?
            (unless (or (path-exists? ml-path)
                        (find-document ml-path (editor-all-documents)))
              (error (string-append "no .ml file: " ml-path)))
            (open ml-path))
          (let* ([ml-id (current-document-id)]
                 [ml-text (document-text ml-id)]
                 [helper (helper-path)])
            (unless (path-exists? helper)
              (error (string-append "sync helper not found: " helper)))
            (let ([result
                   (parse-helper-output
                     (run-helper-with-text helper mli-text ml-text
                                           mli-path ml-path))])
              (apply-sync-result! result ml-text))))))))
