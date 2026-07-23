;; oil-native.hx — an oil.nvim-style file manager, built entirely on top of
;; helix/buffer-types.scm (define-buffer-type + create-buffer!) instead of
;; the raw component API. The directory listing is a real, modally-editable
;; buffer: navigate it with normal Helix motions, edit lines to rename
;; things, delete a line to delete an entry, add a line to create one - then
;; `:w` shows what would happen and applies it only if you confirm.
;;
;; Scope, deliberately: this is not a port of oil.nvim's full feature set
;; (no clipboard, no git-status hints, no hidden-file toggle). It exists to
;; exercise the new buffer-native plugin primitives end to end: buffer-set-text!,
;; buffer-set-keymap!, document-will-save (via on-write), buffer-mark-saved!,
;; and define-buffer-type/create-buffer! themselves.

(require "helix/buffer-types.scm")
(require "helix/keymaps.scm")
(require "helix/editor.scm")
(require "helix/misc.scm")
(require "helix/static.scm")
(require (prefix-in helix. "helix/commands.scm"))
(require-builtin helix/core/text as text.)

(provide oil-native
         oil-native-enter
         oil-native-up
         oil-native-refresh
         oil-native-close)

(define OIL-NATIVE-TYPE "oil-native")
(define OIL-NATIVE-BUFFER-NAME "*oil-native*")
(define OIL-NATIVE-HIGHLIGHT-NS "oil-native-dirs")

;; doc-id (usize) -> (hash 'dir string 'entries (listof string))
;; 'entries is the listing as of the last successful populate/apply - the
;; snapshot `:w` diffs the live buffer text against. Entries for closed
;; buffers are never removed (doc-ids aren't reused, so this is a harmless
;; leak, same tradeoff the underlying keymap reverse-mapping table makes).
(define *oil-native-state* (hash))

(define (oil-native-get-state doc-id)
  (define key (doc-id->usize doc-id))
  (if (hash-contains? *oil-native-state* key) (hash-get *oil-native-state* key) #false))

(define (oil-native-set-state! doc-id dir entries)
  (set! *oil-native-state*
        (hash-insert *oil-native-state* (doc-id->usize doc-id) (hash 'dir dir 'entries entries))))

;; ---------------------------------------------------------------------
;; Paths
;; ---------------------------------------------------------------------

(define (oil-native-path-join base name)
  (string-append (trim-end-matches base (path-separator)) (path-separator) name))

(define (oil-native-basename full-path)
  (define parts (filter (lambda (s) (> (string-length s) 0)) (split-many full-path (path-separator))))
  (if (null? parts) full-path (list-ref parts (- (length parts) 1))))

;; Directories are marked in the listing (and in the buffer text) with a
;; trailing path separator, same convention oil.nvim uses.
(define (oil-native-dir-entry? name)
  (ends-with? name (path-separator)))

(define (oil-native-full-path dir name)
  (oil-native-path-join dir (trim-end-matches name (path-separator))))

;; ---------------------------------------------------------------------
;; Listing / rendering
;; ---------------------------------------------------------------------

(define (oil-native-read-entries dir)
  (define raw (with-handler
               (lambda (err) (error (string-append "oil-native: cannot read directory: "
                                                    (error-object-message err))))
               (read-dir dir)))
  (map (lambda (full)
         (define base (oil-native-basename full))
         (if (is-file? full) base (string-append base (path-separator))))
       raw))

;; Header (directory path) is line 1 and is never treated as an entry.
;; "../" is always the first entry so the parent directory is reachable both
;; by editing the buffer (rare) and via oil-native-up (normal case).
(define (oil-native-listing-text dir entries)
  (string-append dir "\n" (string-join (cons "../" entries) "\n")))

;; Char ranges for every directory-looking line, to hand to
;; set-document-highlights!. Computed directly while walking the same list
;; used to build the text above, rather than re-parsing the buffer - simpler
;; and always in sync with what was just written.
(define (oil-native-dir-highlight-ranges dir entries)
  (define start0 (+ (string-length dir) 1)) ; skip "dir\n"
  (let loop ([offset start0] [remaining (cons "../" entries)] [ranges '()])
    (cond
      [(null? remaining) (reverse ranges)]
      [else
       (let* ([name (car remaining)]
              [end (+ offset (string-length name))]
              [next (if (oil-native-dir-entry? name) (cons (cons offset end) ranges) ranges)])
         (loop (+ end 1) (cdr remaining) next))])))

;; Populate the *currently focused* buffer with a listing for `dir` and
;; record it as the clean state to diff against. Used both for the initial
;; create-buffer! content and for in-place navigation (enter/up/refresh),
;; which reuse the same buffer instead of creating a new one each time.
(define (oil-native-render! doc-id dir)
  (define entries (oil-native-read-entries dir))
  (buffer-set-text! (oil-native-listing-text dir entries))
  (set-document-highlights! OIL-NATIVE-HIGHLIGHT-NS
                             (oil-native-dir-highlight-ranges dir entries)
                             "constant")
  (oil-native-set-state! doc-id dir entries)
  (helix.goto-line 2))

(define (oil-native-parse-buffer doc-id)
  (define text (text.rope->string (editor->text doc-id)))
  (define lines (split-many text "\n"))
  (define body (if (null? lines) '() (cdr lines))) ; drop the header line
  (filter (lambda (e) (and (> (string-length e) 0) (not (string=? e "../"))))
          (map trim body)))

;; ---------------------------------------------------------------------
;; Diffing: buffer text (now) vs the last-rendered listing (then)
;; ---------------------------------------------------------------------

;; Positionally pairs same-type (dir-with-dir, file-with-file) removed/added
;; names as renames; anything left over after one side runs out is a plain
;; delete or create. This is a simple heuristic, not identity tracking - a
;; single-line rename is always paired correctly; several simultaneous
;; renames may pair in an order you didn't intend. The confirm prompt always
;; shows exactly what's about to happen, so nothing is ever silently wrong.
(define (oil-native-pair-same-type removed added)
  (let loop ([rem removed] [add added] [renames '()])
    (cond
      [(or (null? rem) (null? add)) (list (reverse renames) rem add)]
      [else (loop (cdr rem) (cdr add) (cons (cons (car rem) (car add)) renames))])))

(define (oil-native-compute-diff old-names new-names)
  (define removed (filter (lambda (n) (not (member n new-names))) old-names))
  (define added (filter (lambda (n) (not (member n old-names))) new-names))
  (define rem-dirs (filter oil-native-dir-entry? removed))
  (define rem-files (filter (lambda (n) (not (oil-native-dir-entry? n))) removed))
  (define add-dirs (filter oil-native-dir-entry? added))
  (define add-files (filter (lambda (n) (not (oil-native-dir-entry? n))) added))
  (define dir-result (oil-native-pair-same-type rem-dirs add-dirs))
  (define file-result (oil-native-pair-same-type rem-files add-files))
  (hash 'renames (append (list-ref dir-result 0) (list-ref file-result 0))
        'deletes (append (list-ref dir-result 1) (list-ref file-result 1))
        'creates (append (list-ref dir-result 2) (list-ref file-result 2))))

(define (oil-native-diff-total diff)
  (+ (length (hash-get diff 'renames))
     (length (hash-get diff 'deletes))
     (length (hash-get diff 'creates))))

(define (oil-native-summarize diff)
  (define lines
    (append
     (map (lambda (p) (string-append "  rename " (car p) " -> " (cdr p))) (hash-get diff 'renames))
     (map (lambda (n) (string-append "  delete " n)) (hash-get diff 'deletes))
     (map (lambda (n) (string-append "  create " n)) (hash-get diff 'creates))))
  (string-join lines "\n"))

;; ---------------------------------------------------------------------
;; Filesystem operations
;; ---------------------------------------------------------------------

(define (oil-native-run! program args)
  (define proc (~> (command program args) with-stdout-piped with-stderr-piped spawn-process))
  (if (Ok? proc)
      (let ([stderr (trim (read-port-to-string (child-stderr (Ok->value proc))))])
        (when (not (string=? stderr "")) (error stderr)))
      (error (string-append program ": could not spawn process"))))

;; Two-phase (via a temp name) so that e.g. swapping two entries' names in
;; the same batch can't clobber one with the other mid-rename.
(define (oil-native-apply-renames! dir renames)
  (define actual (filter (lambda (p) (not (string=? (car p) (cdr p)))) renames))
  (for-each (lambda (p)
              (oil-native-run! "mv"
                                (list (oil-native-full-path dir (car p))
                                      (string-append (oil-native-full-path dir (car p)) ".~oil-native~"))))
            actual)
  (for-each (lambda (p)
              (oil-native-run! "mv"
                                (list (string-append (oil-native-full-path dir (car p)) ".~oil-native~")
                                      (oil-native-full-path dir (cdr p)))))
            actual))

(define (oil-native-delete! dir name)
  (define path (oil-native-full-path dir name))
  (if (oil-native-dir-entry? name)
      (delete-directory! path) ; only removes empty directories
      (delete-file! path)))

(define (oil-native-create! dir name)
  (define path (oil-native-full-path dir name))
  (if (oil-native-dir-entry? name)
      (oil-native-run! "mkdir" (list "-p" path))
      (call-with-output-file path (lambda (_p) #t))))

;; Applies a diff, collecting errors from each individual operation instead
;; of aborting on the first one, then reports success/failure and always
;; refreshes the buffer to reflect whatever the filesystem actually ended up
;; as (which, on partial failure, may not match every requested change).
(define (oil-native-apply! doc-id dir diff)
  (define errors '())
  (define (try! label thunk)
    (with-handler (lambda (err) (set! errors (cons (string-append label ": " (error-object-message err)) errors)))
                  (thunk)))
  (try! "rename" (lambda () (oil-native-apply-renames! dir (hash-get diff 'renames))))
  (for-each (lambda (n) (try! (string-append "delete " n) (lambda () (oil-native-delete! dir n))))
            (hash-get diff 'deletes))
  (for-each (lambda (n) (try! (string-append "create " n) (lambda () (oil-native-create! dir n))))
            (hash-get diff 'creates))
  (oil-native-render! doc-id dir)
  (if (null? errors)
      (begin (buffer-mark-saved!)
             (set-status! (string-append "oil-native: applied " (number->string (oil-native-diff-total diff))
                                          " change(s)")))
      (set-error! (string-join (reverse errors) "; "))))

;; ---------------------------------------------------------------------
;; Buffer type
;; ---------------------------------------------------------------------

(define (oil-native-on-enter doc-id)
  (set-scratch-buffer-name! OIL-NATIVE-BUFFER-NAME))

(define (oil-native-on-write doc-id path)
  (define st (oil-native-get-state doc-id))
  (when st
    (let* ([dir (hash-get st 'dir)]
           [diff (oil-native-compute-diff (hash-get st 'entries) (oil-native-parse-buffer doc-id))])
      (if (= (oil-native-diff-total diff) 0)
          (begin (buffer-mark-saved!) (set-status! "oil-native: nothing to do"))
          (begin
            (set-status! (oil-native-summarize diff))
            (push-component!
             (prompt (string-append "oil-native: apply " (number->string (oil-native-diff-total diff))
                                     " change(s)? [y/N] ")
                     (lambda (answer)
                       (if (member answer (list "y" "Y" "yes" "Yes" "YES"))
                           (oil-native-apply! doc-id dir diff)
                           (set-status! "oil-native: cancelled, no changes applied")))))))))
  #true) ; always intercept the literal write - this buffer is never a real file

(define-buffer-type
 OIL-NATIVE-TYPE
 (hash 'keymap (keymap (normal (ret ":oil-native-enter")
                                (- ":oil-native-up")
                                (q ":oil-native-close")
                                (R ":oil-native-refresh")))
       'on-enter oil-native-on-enter
       'on-write oil-native-on-write))

;; ---------------------------------------------------------------------
;; Commands
;; ---------------------------------------------------------------------

;;@doc
;; Open the file manager for the current file's directory (or the Helix cwd
;; for an unnamed buffer). Always opens a fresh buffer - navigate with
;; oil-native-enter/oil-native-up from there to browse without piling up
;; buffers.
(define (oil-native)
  (define doc-id (editor->doc-id (editor-focus)))
  (define path (editor-document->path doc-id))
  (define dir (if path (parent-name path) (get-helix-cwd)))
  (define new-id (create-buffer! OIL-NATIVE-TYPE))
  (oil-native-render! new-id dir))

(define (oil-native-current-doc-id)
  (editor->doc-id (editor-focus)))

;;@doc
;; Enter the directory under the cursor, or open the file under the cursor.
(define (oil-native-enter)
  (define doc-id (oil-native-current-doc-id))
  (define st (oil-native-get-state doc-id))
  (when st
    (let* ([dir (hash-get st 'dir)]
           [line-n (get-current-line-number)]
           [lines (split-many (text.rope->string (editor->text doc-id)) "\n")]
           [entry (and (< line-n (length lines)) (trim (list-ref lines line-n)))])
      (cond
        [(or (not entry) (string=? entry "")) #f]
        [(string=? entry "../") (oil-native-render! doc-id (parent-name dir))]
        [(oil-native-dir-entry? entry)
         (oil-native-render! doc-id (oil-native-full-path dir entry))]
        [else (helix.open (oil-native-full-path dir entry))]))))

;;@doc
;; Go to the parent directory.
(define (oil-native-up)
  (define doc-id (oil-native-current-doc-id))
  (define st (oil-native-get-state doc-id))
  (when st (oil-native-render! doc-id (parent-name (hash-get st 'dir)))))

;;@doc
;; Reload the current directory from disk, discarding any unsaved edits.
(define (oil-native-refresh)
  (define doc-id (oil-native-current-doc-id))
  (define st (oil-native-get-state doc-id))
  (when st (oil-native-render! doc-id (hash-get st 'dir))))

;;@doc
;; Close the file manager buffer.
(define (oil-native-close)
  (helix.buffer-close))
