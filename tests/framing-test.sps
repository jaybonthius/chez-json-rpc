(import (chezscheme) (json-rpc framing) (check))

(define (bytes s) (string->utf8 s))

(define (frame-of s) (body->frame (bytes s)))

(define (join . pieces)
  (call-with-bytevector-output-port
    (lambda (p) (for-each (lambda (b) (put-bytevector p b)) pieces))))

(define (pieces-of bv size)
  (let loop ([start 0] [out '()])
    (if (>= start (bytevector-length bv))
        (reverse out)
        (let ([end (min (bytevector-length bv) (+ start size))])
          (loop end (cons (bytevector-copy-range bv start end) out))))))

(define (bytevector-copy-range bv start end)
  (let ([copy (make-bytevector (- end start))])
    (bytevector-copy! bv start copy 0 (- end start))
    copy))

(define (read-pieces pieces)
  (let* ([skipped '()]
         [r (make-frame-reader (lambda (b) (set! skipped (cons b skipped))))]
         [out (read-in-order r pieces)])
    (values out (apply join (reverse skipped)))))

;; map may call its procedure in any order, and the pieces must be read in
;; turn.
(define (read-in-order r pieces)
  (let loop ([pieces pieces] [out '()])
    (if (null? pieces)
        (reverse out)
        (loop (cdr pieces) (append (reverse (frame-reader-read! r (car pieces))) out)))))

(define (texts out)
  (map (lambda (x) (if (bytevector? x) (utf8->string x) 'frame-error)) out))

(test "body->frame writes a Content-Length header and the body"
  (check-equal? (bytes "Content-Length: 5\r\n\r\nhello") (frame-of "hello"))
  (check-equal? (bytes "Content-Length: 0\r\n\r\n") (frame-of "")))

(test "a frame split across pieces, at every size, gives its body once"
  (let ([f (frame-of "{\"jsonrpc\":\"2.0\",\"method\":\"initialized\"}")])
    (for-each
      (lambda (size)
        (let-values ([(out skipped) (read-pieces (pieces-of f size))])
          (check-equal? '("{\"jsonrpc\":\"2.0\",\"method\":\"initialized\"}") (texts out))
          (check-equal? (bytevector) skipped)))
      '(1 2 3 7 16 21 1000))))

(test "two frames in one piece give both bodies, oldest first"
  (let-values ([(out skipped) (read-pieces (list (join (frame-of "one") (frame-of "two"))))])
    (check-equal? '("one" "two") (texts out))))

(test "an empty body is a body"
  (let-values ([(out skipped) (read-pieces (list (join (frame-of "") (frame-of "x"))))])
    (check-equal? '("" "x") (texts out))))

(test "a Content-Type line before Content-Length goes to skipped, and the frame is read"
  (let-values ([(out skipped)
                (read-pieces
                  (list (bytes "Content-Type: application/vscode-jsonrpc; charset=utf-8\r\nContent-Length: 2\r\n\r\nhi")))])
    (check-equal? '("hi") (texts out))
    (check-equal? (bytes "Content-Type: application/vscode-jsonrpc; charset=utf-8\r\n") skipped)))

(test "headers after Content-Length other than Content-Length are ignored"
  (let-values ([(out skipped)
                (read-pieces (list (bytes "Content-Length: 2\r\nContent-Type: text/plain\r\n\r\nhi")))])
    (check-equal? '("hi") (texts out))
    (check-equal? (bytevector) skipped)))

(test "Content-Length is matched whatever its case, and a line ending in LF alone ends it"
  (let-values ([(out skipped) (read-pieces (list (bytes "content-length:3\n\nabc")))])
    (check-equal? '("abc") (texts out))))

(test "a body of 5 MB is read, in pieces of 64 KB"
  (let* ([body (make-bytevector (* 5 1024 1024) 120)]
         [f (body->frame body)])
    (let-values ([(out skipped) (read-pieces (pieces-of f 65536))])
      (check-equal? 1 (length out))
      (check (bytevector=? body (car out))))))

(test "a stray line of 10 KB before a header goes to skipped in pieces as it arrives"
  (let* ([line (join (make-bytevector 10240 (char->integer #\x)) (bytes "\n"))]
         [calls '()]
         [r (make-frame-reader (lambda (b) (set! calls (cons b calls))))])
    (for-each
      (lambda (piece)
        (let ([before (length calls)])
          (check-equal? '() (frame-reader-read! r piece))
          (check-equal? (+ before 1) (length calls))
          (check-equal? piece (car calls))))
      (pieces-of line 1024))
    (check-equal? line (apply join (reverse calls)))
    (check-equal? '("ok") (texts (frame-reader-read! r (frame-of "ok"))))))

(test "stray text without a line end, then two frames: both are read"
  (let-values ([(out skipped) (read-pieces (list (join (bytes "hello") (frame-of "x") (frame-of "y"))))])
    (check-equal? '("x" "y") (texts out))
    (check-equal? (bytes "hello") skipped))
  (let-values ([(out skipped)
                (read-pieces (list (join (bytes "Loading...") (frame-of "a") (frame-of "b"))
                                   (bytes "\n") (frame-of "c")))])
    (check-equal? '("a" "b" "c") (texts out))
    (check-equal? (bytes "Loading...\n") skipped)))

(test "a body one byte short: the slack byte goes to skipped and the later frames are read"
  (let ([body (bytes "{\"a\":\"\xe9;xx\"}")])
    (check-equal? 12 (bytevector-length body))
    (let-values ([(out skipped)
                  (read-pieces (list (join (bytes "Content-Length: 11\r\n\r\n") body
                                           (frame-of "1") (frame-of "2") (frame-of "3"))))])
      (check-equal? '("{\"a\":\"\xe9;xx\"" "1" "2" "3") (texts out))
      (check-equal? (bytes "}") skipped))))

(test "a body one byte long: it takes the next frame's first byte, and the frames after are read"
  (let-values ([(out skipped)
                (read-pieces (list (join (bytes "Content-Length: 4\r\n\r\nabc")
                                         (frame-of "lost") (frame-of "2") (frame-of "3"))))])
    (check-equal? '("abcC" "2" "3") (texts out))
    (check-equal? (bytes "ontent-Length: 4\r\n\r\nlost") skipped)))

(test "a log line that mentions Content-Length: mid-line costs the frames it overlaps, then the reader realigns"
  (let-values ([(out skipped)
                (read-pieces (list (join (bytes "debug: sent Content-Length: 5 bytes\n")
                                         (frame-of "one") (frame-of "two") (frame-of "three"))))])
    (check-equal? '(frame-error "two" "three") (texts out))
    (check-equal? (bytes "debug: sent one") skipped)))

(test "stray output that starts like a header but is not one goes to skipped"
  (let-values ([(out skipped)
                (read-pieces (list (bytes "Content-Lengthy\r\nContent: x\r\n") (frame-of "a")))])
    (check-equal? '("a") (texts out))
    (check-equal? (bytes "Content-Lengthy\r\nContent: x\r\n") skipped)))

(test "a header line over 8,192 bytes between two valid frames gives body, error, body, from one call"
  (let* ([long (make-bytevector 9000 (char->integer #\a))]
         [bad (join (bytes "Content-Length: 3\r\nX-Long: ") long (bytes "\r\n\r\nbad"))]
         [r (make-frame-reader)]
         [out (frame-reader-read! r (join (frame-of "first") bad (frame-of "second")))])
    (check-equal? 3 (length out))
    (check-equal? "first" (utf8->string (car out)))
    (check (frame-error? (cadr out)))
    (check-equal? "second" (utf8->string (caddr out)))))

(test "a length past frame-max-length is no length: body, error, the body as stray, body"
  (let* ([skipped '()]
         [r (parameterize ([frame-max-length 10])
              (make-frame-reader (lambda (b) (set! skipped (cons b skipped)))))]
         [out (frame-reader-read! r (join (frame-of "first") (frame-of "this body is too long") (frame-of "second")))])
    (check-equal? '("first" frame-error "second") (texts out))
    (check (frame-error? (cadr out)))
    (check-equal? (bytes "this body is too long") (apply join (reverse skipped)))))

(test "a garbage length costs only its block: the frames after it are read"
  (let-values ([(out skipped)
                (read-pieces (list (bytes "Content-Length: 99999999999\r\n\r\n") (frame-of "a") (frame-of "b")))])
    (check-equal? '(frame-error "a" "b") (texts out))
    (check-equal? (bytevector) skipped)))

(test "an overlong Content-Length line, split across pieces, leaves the length unknown: its body is stray"
  (let ([stream (join (bytes "Content-Length: ") (make-bytevector 9000 (char->integer #\0)) (bytes "4\r\n\r\nbody\n")
                      (frame-of "next"))])
    (let-values ([(out skipped) (read-pieces (pieces-of stream 100))])
      (check-equal? '(frame-error "next") (texts out))
      (check-equal? (bytes "body\n") skipped))))

(test "the body of a length past frame-max-length, split across pieces, goes to skipped and the next frame is read"
  (let* ([skipped '()]
         [r (parameterize ([frame-max-length 10])
              (make-frame-reader (lambda (b) (set! skipped (cons b skipped)))))]
         [stream (join (frame-of "this body is too long") (frame-of "next"))]
         [out (read-in-order r (pieces-of stream 4))])
    (check-equal? '(frame-error "next") (texts out))
    (check-equal? (bytes "this body is too long") (apply join (reverse skipped)))))

(test "a Content-Length that is not a byte count, and a second Content-Length, are frame errors"
  (let-values ([(out skipped)
                (read-pieces (list (bytes "Content-Length: many\r\n\r\n") (frame-of "a")
                                   (bytes "Content-Length: 1\r\nContent-Length: 1\r\n\r\nz")
                                   (frame-of "b")))])
    (check-equal? '(frame-error "a" frame-error "b") (texts out))
    (check-equal? (bytes "z") skipped)))

(test "a Content-Length too large for a fixnum is a frame error, and its body is stray"
  (let-values ([(out skipped)
                (read-pieces (list (bytes "Content-Length: 100000000000000000000000000000\r\n\r\nxyz")))])
    (check-equal? '(frame-error) (texts out))
    (check-equal? (bytes "xyz") skipped)))

(test "frame-reader-read! never changes the bytes it is given"
  (let* ([f (join (frame-of "one") (bytes "noise\n") (frame-of "two"))]
         [copy (bytevector-copy f)])
    (frame-reader-read! (make-frame-reader) f)
    (check-equal? copy f)))

(test "frame-max-length is read when the reader is made"
  (let ([r (parameterize ([frame-max-length 3]) (make-frame-reader))])
    (check-equal? '(frame-error) (texts (frame-reader-read! r (frame-of "four"))))
    (check-equal? '("abc") (texts (frame-reader-read! (make-frame-reader) (frame-of "abc"))))))

(test "bad arguments raise"
  (check-raises assertion-violation? (frame-reader-read! 'reader (bytevector)))
  (check-raises assertion-violation? (frame-reader-read! (make-frame-reader) "text"))
  (check-raises assertion-violation? (make-frame-reader 'skip))
  (check-raises assertion-violation? (body->frame "text"))
  (check-raises assertion-violation? (parameterize ([frame-max-length 0]) #f))
  (check-raises assertion-violation? (read-frame (open-string-input-port "x"))))

(define (port-of . pieces) (open-bytevector-input-port (apply join pieces)))

(test "read-frame reads one body at a time from a port, by the same rules"
  (let* ([skipped '()]
         [keep (lambda (b) (set! skipped (cons b skipped)))]
         [p (port-of (bytes "Starting server\n")
                     (bytes "Content-Type: x\r\nContent-Length: 3\r\n\r\none")
                     (frame-of "two"))])
    (check-equal? "one" (utf8->string (read-frame p keep)))
    (check-equal? "two" (utf8->string (read-frame p keep)))
    (check (eof-object? (read-frame p keep)))
    (check-equal? (bytes "Starting server\nContent-Type: x\r\n") (apply join (reverse skipped)))))

(test "read-frame reads no further than its frame"
  (let ([p (port-of (frame-of "one") (bytes "rest"))])
    (check-equal? "one" (utf8->string (read-frame p)))
    (check-equal? (bytes "rest") (get-bytevector-all p))))

(test "read-frame raises after consuming a bad header block, and its next call reads the frame after"
  (let ([p (port-of (frame-of "first") (frame-of "too long") (frame-of "next"))])
    (parameterize ([frame-max-length 5])
      (check-equal? "first" (utf8->string (read-frame p)))
      (check-raises frame-error? (read-frame p))
      (check-equal? "next" (utf8->string (read-frame p))))))

(test "read-frame raises after an overlong header line and reads on"
  (let ([p (port-of (bytes "Content-Length: 3\r\nX: ") (make-bytevector 9000 97) (bytes "\r\n\r\nbad")
                    (frame-of "next"))])
    (check-raises frame-error? (read-frame p))
    (check-equal? "next" (utf8->string (read-frame p)))))

(test "read-frame raises when the input ends inside a frame"
  (check-raises frame-error? (read-frame (port-of (bytes "Content-Length: 9\r\n\r\nshort"))))
  (check-raises frame-error? (read-frame (port-of (bytes "Content-Length: 9\r\n"))))
  (check (eof-object? (read-frame (port-of (bytes "trailing noise without a newline"))))))

(define (lines-of out)
  (map (lambda (x) (cons (if (bytevector? (car x)) (utf8->string (car x)) 'frame-error) (cdr x))) out))

(define (read-lines r pieces)
  (let loop ([pieces pieces] [out '()])
    (if (null? pieces)
        (reverse out)
        (loop (cdr pieces) (append (reverse (line-reader-read! r (car pieces))) out)))))

(test "a line reader gives each line's body and the stream offset after its line feed"
  (check-equal? '(("{\"a\":1}" . 8) ("{\"b\":2}" . 16))
    (lines-of (line-reader-read! (make-line-reader) (bytes "{\"a\":1}\n{\"b\":2}\n")))))

(test "a line split across pieces is given once, by the piece that holds its line feed"
  (let ([r (make-line-reader)])
    (check-equal? '() (line-reader-read! r (bytes "{\"a\"")))
    (check-equal? '() (line-reader-read! r (bytes ":1")))
    (check-equal? '(("{\"a\":1}" . 8) ("[2]" . 12)) (lines-of (line-reader-read! r (bytes "}\n[2]\n[3")))))
  (let ([stream (bytes "{\"jsonrpc\":\"2.0\",\"method\":\"x\"}\r\n\n[1]\n")])
    (for-each
      (lambda (size)
        (check-equal? '(("{\"jsonrpc\":\"2.0\",\"method\":\"x\"}" . 32) ("[1]" . 37))
          (lines-of (read-lines (make-line-reader) (pieces-of stream size)))))
      '(1 2 3 7 31 32 33 1000))))

(test "a line of 5 MB is read, in pieces of 64 KB"
  (let* ([body (make-bytevector (* 5 1024 1024) 120)]
         [out (read-lines (make-line-reader) (pieces-of (body->line body) 65536))])
    (check-equal? 1 (length out))
    (check (bytevector=? body (caar out)))
    (check-equal? (+ (* 5 1024 1024) 1) (cdar out))))

(test "a carriage return before the line feed is not part of the body"
  (check-equal? '(("{\"a\":1}" . 9))
    (lines-of (line-reader-read! (make-line-reader) (bytes "{\"a\":1}\r\n")))))

(test "empty lines give nothing, and their bytes are counted in the offsets"
  (check-equal? '(("{\"a\":1}" . 10))
    (lines-of (line-reader-read! (make-line-reader) (bytes "\n\n{\"a\":1}\n"))))
  (check-equal? '(("x" . 6))
    (lines-of (line-reader-read! (make-line-reader) (bytes "\r\n\r\nx\n")))))

(test "only a line feed separates: the bytes of U+2028 inside a body do not"
  (check-equal? '(("{\"a\":\"one\x2028;two\"}" . 18))
    (lines-of (line-reader-read! (make-line-reader) (bytes "{\"a\":\"one\x2028;two\"}\n")))))

(test "a mid-stream line reader gives the bytes before the first line feed to skipped"
  (let* ([skipped '()]
         [r (make-mid-stream-line-reader (lambda (b) (set! skipped (cons b skipped))))])
    (check-equal? '(("{\"a\":1}" . 11)) (lines-of (line-reader-read! r (bytes "1}\n{\"a\":1}\n"))))
    (check-equal? (list (bytes "1}")) skipped))
  (let* ([skipped '()]
         [r (make-mid-stream-line-reader (lambda (b) (set! skipped (cons b skipped))))])
    (check-equal? '() (line-reader-read! r (bytes "ab")))
    (check-equal? (bytevector) (line-reader-held r))
    (check-equal? '(("[1]" . 8)) (lines-of (line-reader-read! r (bytes "c\n[1]\n"))))
    (check-equal? (list (bytes "ab") (bytes "c")) (reverse skipped)))
  (check-equal? '(("[1]" . 7))
    (lines-of (line-reader-read! (make-mid-stream-line-reader) (bytes "x}\n[1]\n")))))

(test "a line longer than frame-max-length gives a frame error at its offset, is never held, and reading goes on"
  (let ([r (parameterize ([frame-max-length 10]) (make-line-reader))])
    (check-equal? '(("[1]" . 4) (frame-error . 20) ("[2]" . 24))
      (lines-of (line-reader-read! r (bytes "[1]\n0123456789abcde\n[2]\n"))))
    (check (frame-error? (car (list-ref (line-reader-read! r (bytes "0123456789abcde\n")) 0)))))
  (let ([r (parameterize ([frame-max-length 10]) (make-line-reader))])
    (check-equal? '() (line-reader-read! r (bytes "012345")))
    (check-equal? '() (line-reader-read! r (bytes "6789abcdef")))
    (check-equal? (bytevector) (line-reader-held r))
    (check-equal? '() (line-reader-read! r (bytes "ghij")))
    (check-equal? (bytevector) (line-reader-held r))
    (check-equal? '((frame-error . 21) ("[2]" . 25)) (lines-of (line-reader-read! r (bytes "\n[2]\n")))))
  (check-equal? '(("0123456789" . 12))
    (lines-of (line-reader-read! (parameterize ([frame-max-length 10]) (make-line-reader))
                (bytes "0123456789\r\n")))))

(test "line-reader-held gives the bytes of the line not yet ended, as a fresh bytevector"
  (let ([r (make-line-reader)])
    (check-equal? (bytevector) (line-reader-held r))
    (line-reader-read! r (bytes "[1]\n{\"cut"))
    (line-reader-read! r (bytes "\":tr"))
    (let ([held (line-reader-held r)])
      (check-equal? (bytes "{\"cut\":tr") held)
      (bytevector-u8-set! held 0 0)
      (check-equal? (bytes "{\"cut\":tr") (line-reader-held r)))
    (line-reader-read! r (bytes "ue}\n"))
    (check-equal? (bytevector) (line-reader-held r))))

(test "line-reader-read! never changes the bytes it is given, and its bodies are fresh"
  (let* ([stream (bytes "[1]\r\n[2")] [copy (bytevector-copy stream)] [r (make-line-reader)]
         [first (line-reader-read! r stream)])
    (check-equal? copy stream)
    (bytevector-u8-set! stream 6 (char->integer #\9))
    (check-equal? '(("[2]" . 9)) (lines-of (line-reader-read! r (bytes "]\n"))))
    (check-equal? '(("[1]" . 5)) (lines-of first))))

(test "body->line puts a line feed after the body"
  (check-equal? (bytes "{\"a\":1}\n") (body->line (bytes "{\"a\":1}")))
  (check-equal? (bytes "\n") (body->line (bytevector))))

(test "body->line raises a frame error for a body that holds a line feed"
  (check-raises frame-error? (body->line (bytes "{\"a\":\n1}")))
  (check-equal? "a body holds a line feed"
    (guard (c [(frame-error? c) (condition-message c)]) (body->line (bytes "\n")))))

(test "read-line-frame reads one body at a time, then the end-of-file object; a last line without its line feed is dropped"
  (let ([p (port-of (bytes "{\"a\":1}\n\r\n[2]\r\n{\"cut\":"))])
    (check-equal? "{\"a\":1}" (utf8->string (read-line-frame p)))
    (check-equal? "[2]" (utf8->string (read-line-frame p)))
    (check (eof-object? (read-line-frame p)))
    (check (eof-object? (read-line-frame p)))))

(test "read-line-frame reads no further than its line"
  (let ([p (port-of (bytes "[1]\nrest"))])
    (check-equal? "[1]" (utf8->string (read-line-frame p)))
    (check-equal? (bytes "rest") (get-bytevector-all p))))

(test "read-line-frame raises after consuming a line longer than frame-max-length, and its next call reads the line after"
  (let ([p (port-of (bytes "[1]\n0123456789abcde\n[2]\n"))])
    (parameterize ([frame-max-length 10])
      (check-equal? "[1]" (utf8->string (read-line-frame p)))
      (check-raises frame-error? (read-line-frame p))
      (check-equal? "[2]" (utf8->string (read-line-frame p))))))

(test "bad arguments to the line reader and writer raise"
  (check-raises assertion-violation? (line-reader-read! 'reader (bytevector)))
  (check-raises assertion-violation? (line-reader-read! (make-line-reader) "text"))
  (check-raises assertion-violation? (line-reader-held (make-frame-reader)))
  (check-raises assertion-violation? (make-mid-stream-line-reader 'skip))
  (check-raises assertion-violation? (body->line "text"))
  (check-raises assertion-violation? (read-line-frame (open-string-input-port "x")))
  (check (line-reader? (make-line-reader)))
  (check (line-reader? (make-mid-stream-line-reader)))
  (check (not (line-reader? (make-frame-reader)))))

(test-exit)
