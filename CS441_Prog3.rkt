#lang racket


;;progra-2
(define (strip-comments source)
  (let loop ([chars (string->list source)]
             [result '()]
             [in-comment? #f])
    (cond
      [(null? chars)
       (if in-comment?
           (error 'LexicalError "Unterminated comment")
           (list->string (reverse result)))]
      [in-comment?
       (cond
         [(and (char=? (car chars) #\*)
               (not (null? (cdr chars)))
               (char=? (cadr chars) #\/))
          (loop (cddr chars) (cons #\space result) #f)]
         [else
          (loop (cdr chars) result #t)])]
      [else
       (cond
         [(and (char=? (car chars) #\/)
               (not (null? (cdr chars)))
               (char=? (cadr chars) #\*))
          (loop (cddr chars) result #t)]
         [(and (char=? (car chars) #\*)
               (not (null? (cdr chars)))
               (char=? (cadr chars) #\/))
          (error 'SyntaxError "Unexpected */ found outside of a comment block")]
         [else
          (loop (cdr chars) (cons (car chars) result) #f)])])))

;; Keyword table
;;tokenize
;; Tokens are tagged lists. Examples:
;;   '(INT-TOK 42)
;;   '(FP-TOK 3.14)
;;   '(ID-TOK "myVar")
;;   '(IF-TOK)
;;   '(ASSIGN-TOK)     for :=
;;   '(EQ-TOK)         for =   (comparison only)
;;   '(NEQ-TOK)        for !=
;;   '(GT-TOK)         for >
;;   '(GTE-TOK)        for >=
;;   '(LT-TOK)         for 
;;   '(LTE-TOK)        for <=
;;   '(PLUS-TOK)
;;   '(MINUS-TOK)
;;   '(STAR-TOK)
;;   '(SLASH-TOK)
;;   '(SEMI-TOK)
;;   '(LPAREN-TOK)
;;   '(RPAREN-TOK)

;; Keyword table: maps uppercase strings to their token tags
(define keywords
  '(("IF"    . IF-TOK)
    ("THEN"  . THEN-TOK)
    ("ELSE"  . ELSE-TOK)
    ("END"   . END-TOK)
    ("WHILE" . WHILE-TOK)
    ("DO"    . DO-TOK)
    ("PRINT" . PRINT-TOK)))

;; keyword-token? : String -> Symbol or #f
;; If the string is a keyword, return its token symbol; else #f.
(define (keyword-token? s)
  (let ([entry (assoc s keywords)])
    (if entry (cdr entry) #f)))

;; valid-id-start? : Char -> Boolean
;; An identifier must start with a letter or underscore.
(define (valid-id-start? c)
  (or (char-alphabetic? c) (char=? c #\_)))

;; valid-id-tail? : Char -> Boolean
;; After the first char, an identifier may contain letters,
;; digits, underscores, or hyphens.
(define (valid-id-tail? c)
  (or (char-alphabetic? c)
      (char-numeric? c)
      (char=? c #\_)
      (char=? c #\-)))

;; lex-number : (Listof Char) String -> (values Token (Listof Char))
;; Called when we've already collected a sign (or not) and are
;; now sitting on the first digit. Reads digits, and if it finds
;; a '.', continues reading as FP.
;;
;; Returns the completed token and the remaining characters.
(define (lex-number chars sign-str)
  (let loop ([chars chars]
             [digits '()])  ; digits collected so far (before any '.')
    (cond
      [(and (not (null? chars)) (char-numeric? (car chars)))
       (loop (cdr chars) (cons (car chars) digits))]

      ;; Found a '.': this might be an FP literal
      [(and (not (null? chars)) (char=? (car chars) #\.))
       (let ([remaining (cdr chars)])
         ;; FP rule: must have at least one digit after '.'
         (when (or (null? remaining) (not (char-numeric? (car remaining))))
           (error 'LexicalError
                  "Invalid FP literal: must have at least one digit after '.'"))
         ;; Check for a second decimal point (e.g. 1.2.3)
         (let frac-loop ([chars remaining]
                         [frac-digits '()])
           (cond
             [(and (not (null? chars)) (char-numeric? (car chars)))
              (frac-loop (cdr chars) (cons (car chars) frac-digits))]
             ;; Second decimal point is illegal
             [(and (not (null? chars)) (char=? (car chars) #\.))
              (error 'LexicalError
                     "Invalid FP literal: multiple decimal points")]
             [else
              (let* ([int-part    (list->string (reverse digits))]
                     [frac-part   (list->string (reverse frac-digits))]
                     [num-str     (string-append sign-str int-part "." frac-part)]
                     [num-val     (string->number num-str)])
                (values `(FP-TOK ,num-val) chars))])))]

      ;; No '.': it's an INT
      [else
       (let* ([digit-str (list->string (reverse digits))]
              [full-str  (string-append sign-str digit-str)])
         ;; Leading-zero check: "05", "-07" etc. are illegal.
         ;; The ONLY valid exception is the single digit "0".
         (when (and (> (string-length digit-str) 1)
                    (char=? (string-ref digit-str 0) #\0))
           (error 'LexicalError
                  (format "Invalid INT: leading zero in '~a'" full-str)))
         (let ([num-val (string->number full-str)])
           (values `(INT-TOK ,num-val) chars)))])))

;; tokenize : String -> (Listof Token)
;; Converts a clean (comment-free) source string into a flat
;; list of tokens.  The string should have already been through
;; strip-comments before reaching here.
(define (tokenize clean-source)
  (let loop ([chars (string->list clean-source)]
             [tokens '()]
             ;; prev-token tracks the most recently emitted token
             ;; so we can distinguish unary from binary +/-
             [prev-tok #f])

    (cond
      ;; Done 
      [(null? chars)
       (reverse tokens)]

      ;; Skip whitespace 
      [(char-whitespace? (car chars))
       (loop (cdr chars) tokens prev-tok)]

      ;; := (must check before lone ':')
      [(and (char=? (car chars) #\:)
            (not (null? (cdr chars)))
            (char=? (cadr chars) #\=))
       (loop (cddr chars) (cons '(ASSIGN-TOK) tokens) '(ASSIGN-TOK))]

      ;; Lone ':' is a lexical error
      [(char=? (car chars) #\:)
       (error 'LexicalError "Unexpected ':' — did you mean ':='?")]

      ;; != 
      [(and (char=? (car chars) #\!)
            (not (null? (cdr chars)))
            (char=? (cadr chars) #\=))
       (loop (cddr chars) (cons '(NEQ-TOK) tokens) '(NEQ-TOK))]

      ;;  Lone '!' is a lexical error
      [(char=? (car chars) #\!)
       (error 'LexicalError "Unexpected '!' — only '!=' is valid")]

      ;;  >= 
      [(and (char=? (car chars) #\>)
            (not (null? (cdr chars)))
            (char=? (cadr chars) #\=))
       (loop (cddr chars) (cons '(GTE-TOK) tokens) '(GTE-TOK))]

      ;;  > 
      [(char=? (car chars) #\>)
       (loop (cdr chars) (cons '(GT-TOK) tokens) '(GT-TOK))]

      ;; <= 
      [(and (char=? (car chars) #\<)
            (not (null? (cdr chars)))
            (char=? (cadr chars) #\=))
       (loop (cddr chars) (cons '(LTE-TOK) tokens) '(LTE-TOK))]

      ;; < 
      [(char=? (car chars) #\<)
       (loop (cdr chars) (cons '(LT-TOK) tokens) '(LT-TOK))]

      ;;  = (comparison only) 
      [(char=? (car chars) #\=)
       (loop (cdr chars) (cons '(EQ-TOK) tokens) '(EQ-TOK))]

      ;;  / (division — NOT a comment start here, comments were stripped) ---
      [(char=? (car chars) #\/)
       (loop (cdr chars) (cons '(SLASH-TOK) tokens) '(SLASH-TOK))]

      ;;  * 
      [(char=? (car chars) #\*)
       (loop (cdr chars) (cons '(STAR-TOK) tokens) '(STAR-TOK))]

      ;;  ( 
      [(char=? (car chars) #\()
       (loop (cdr chars) (cons '(LPAREN-TOK) tokens) '(LPAREN-TOK))]

      ;;  ) 
      [(char=? (car chars) #\))
       (loop (cdr chars) (cons '(RPAREN-TOK) tokens) '(RPAREN-TOK))]

      ;;  ; 
      [(char=? (car chars) #\;)
       (loop (cdr chars) (cons '(SEMI-TOK) tokens) '(SEMI-TOK))]

      ;; --- + or - : unary vs binary ---
      ;; Binary if previous token was a number, id, or closing paren
      ;; Unary (part of the number) otherwise.
      [(or (char=? (car chars) #\+) (char=? (car chars) #\-))
       (let* ([ch (car chars)]
              [binary? (and prev-tok
                            (memv (car prev-tok)
                                  '(INT-TOK FP-TOK ID-TOK RPAREN-TOK)))])
         (if binary?
             ;; Binary operator: emit as PLUS-TOK or MINUS-TOK
             (let ([tok (if (char=? ch #\+) '(PLUS-TOK) '(MINUS-TOK))])
               (loop (cdr chars) (cons tok tokens) tok))
             ;; Unary sign: peek ahead — must be followed by a digit
             (let ([sign-str (string ch)]
                   [rest     (cdr chars)])
               (when (or (null? rest) (not (char-numeric? (car rest))))
                 (error 'LexicalError
                        (format "Unexpected '~a': unary sign must be followed by a digit" ch)))
               (define-values (num-tok remaining) (lex-number rest sign-str))
               (loop remaining (cons num-tok tokens) num-tok))))]

      ;;  Numbers (no sign — sign was handled above) 
      [(char-numeric? (car chars))
       (define-values (num-tok remaining) (lex-number chars ""))
       (loop remaining (cons num-tok tokens) num-tok)]

      ;; Identifiers and Keywords 
      [(valid-id-start? (car chars))
       (let id-loop ([chars (cdr chars)]
                     [acc   (list (car chars))])
         (if (and (not (null? chars)) (valid-id-tail? (car chars)))
             (id-loop (cdr chars) (cons (car chars) acc))
             (let* ([word (list->string (reverse acc))]
                    [kw   (keyword-token? word)]
                    [tok  (if kw `(,kw) `(ID-TOK ,word))])
               (loop chars (cons tok tokens) tok))))]

      ;;  Anything else is a lexical error
      [else
       (error 'LexicalError
              (format "Unrecognized character: '~a'" (car chars)))])))


;; scan : String -> (Listof Token)
(define (scan source)
  (tokenize (strip-comments source)))


;;parser helpers(peek, consume)
;; peek : (Listof Token) -> Token or 'EOF
;; Returns the first token without removing it.
;; Returns the symbol 'EOF if the list is empty.
(define (peek tokens)
  (if (null? tokens)
      'EOF
      (car tokens)))

;; peek-type : (Listof Token) -> Symbol
;; Returns just the tag of the first token (e.g. 'INT-TOK, 'IF-TOK).
;; This is what you'll use most often inside parser functions.
(define (peek-type tokens)
  (let ([t (peek tokens)])
    (if (eq? t 'EOF)
        'EOF
        (car t))))

;; consume : (Listof Token) Symbol -> (Listof Token)
;; Checks that the first token matches expected-type.
;; If yes, returns the REST of the list (cdr).
;; If no, raises a syntax error.
(define (consume tokens expected-type)
  (let ([t (peek tokens)])
    (cond
      [(eq? t 'EOF)
       (error 'SyntaxError
              (format "Expected ~a but reached end of input" expected-type))]
      [(eq? (car t) expected-type)
       (cdr tokens)]
      [else
       (error 'SyntaxError
              (format "Expected ~a but found ~a" expected-type (car t)))])))

;; token-value : Token -> Any
;; Extracts the value from a token that carries one (INT-TOK, FP-TOK, ID-TOK).
;; e.g. '(INT-TOK 42) -> 42,  '(ID-TOK "x") -> "x"
(define (token-value tokens)
  (cadr (peek tokens)))


;; FORWARD DECLARATION
;; Defined first so parse-factor can call it safely


(define (parse-expression tokens)
  (parse-expression-impl tokens))

;; Handles the highest precedence: numbers, IDs, and (expr)

(define (parse-factor tokens)
  (let ([type (peek-type tokens)])
    (cond

      ;;  Integer literal 
      [(eq? type 'INT-TOK)
       (let ([val (token-value tokens)])
         (cons val (cdr tokens)))]

      ;;  Floating point literal
      [(eq? type 'FP-TOK)
       (let ([val (token-value tokens)])
         (cons val (cdr tokens)))]

      ;; Identifier 
      [(eq? type 'ID-TOK)
       (let ([name (string->symbol (token-value tokens))])
         (cons name (cdr tokens)))]

      ;;Parenthesized expression
      [(eq? type 'LPAREN-TOK)
       (let* ([tokens-after-lparen (consume tokens 'LPAREN-TOK)]
              [expr-result         (parse-expression tokens-after-lparen)]
              [expr-ast            (car expr-result)]
              [tokens-after-expr   (cdr expr-result)]
              [tokens-after-rparen (consume tokens-after-expr 'RPAREN-TOK)])
         (cons expr-ast tokens-after-rparen))]

      ;; Anything else is a syntax error
      [else
       (error 'SyntaxError
              (format "Expected a number, identifier, or '(' but found ~a"
                      type))])))



;; Handles * and / (higher precedence than + and -)
;; Left-associative: 6 * 2 / 3 -> (/ (* 6 2) 3)

(define (parse-term tokens)
  (let loop ([left-result (parse-factor tokens)])
    (let ([type (peek-type (cdr left-result))])
      (cond
        [(eq? type 'STAR-TOK)
         (let* ([tokens-after-op (consume (cdr left-result) 'STAR-TOK)]
                [right-result    (parse-factor tokens-after-op)]
                [new-ast         (list '* (car left-result) (car right-result))])
           (loop (cons new-ast (cdr right-result))))]

        [(eq? type 'SLASH-TOK)
         (let* ([tokens-after-op (consume (cdr left-result) 'SLASH-TOK)]
                [right-result    (parse-factor tokens-after-op)]
                [new-ast         (list '/ (car left-result) (car right-result))])
           (loop (cons new-ast (cdr right-result))))]

        [else left-result]))))


;
;; parse-expression-impl : the real implementation
;; Handles + and - (lower precedence than * and /)
;; Left-associative: 10 - 5 - 2 -> (- (- 10 5) 2)

(define (parse-expression-impl tokens)
  (let loop ([left-result (parse-term tokens)])
    (let ([type (peek-type (cdr left-result))])
      (cond
        [(eq? type 'PLUS-TOK)
         (let* ([tokens-after-op (consume (cdr left-result) 'PLUS-TOK)]
                [right-result    (parse-term tokens-after-op)]
                [new-ast         (list '+ (car left-result) (car right-result))])
           (loop (cons new-ast (cdr right-result))))]

        [(eq? type 'MINUS-TOK)
         (let* ([tokens-after-op (consume (cdr left-result) 'MINUS-TOK)]
                [right-result    (parse-term tokens-after-op)]
                [new-ast         (list '- (car left-result) (car right-result))])
           (loop (cons new-ast (cdr right-result))))]

        [else left-result]))))


;
;; parse-comparison : (Listof Token) -> (Pair AST-Node (Listof Token))
;; Handles 6 relational operators ( =, !=, >, >=, <, <=)

(define (parse-comparison tokens)
  (let* ([left-result  (parse-expression tokens)]
         [left-ast     (car left-result)]
         [after-left   (cdr left-result)]
         [op-type      (peek-type after-left)])
    (cond
      [(eq? op-type 'EQ-TOK)
       (let* ([after-op     (consume after-left 'EQ-TOK)]
              [right-result (parse-expression after-op)])
         (cons (list 'eq left-ast (car right-result)) (cdr right-result)))]

      [(eq? op-type 'NEQ-TOK)
       (let* ([after-op     (consume after-left 'NEQ-TOK)]
              [right-result (parse-expression after-op)])
         (cons (list 'neq left-ast (car right-result)) (cdr right-result)))]

      [(eq? op-type 'GT-TOK)
       (let* ([after-op     (consume after-left 'GT-TOK)]
              [right-result (parse-expression after-op)])
         (cons (list 'gt left-ast (car right-result)) (cdr right-result)))]

      [(eq? op-type 'GTE-TOK)
       (let* ([after-op     (consume after-left 'GTE-TOK)]
              [right-result (parse-expression after-op)])
         (cons (list 'gte left-ast (car right-result)) (cdr right-result)))]

      [(eq? op-type 'LT-TOK)
       (let* ([after-op     (consume after-left 'LT-TOK)]
              [right-result (parse-expression after-op)])
         (cons (list 'lt left-ast (car right-result)) (cdr right-result)))]

      [(eq? op-type 'LTE-TOK)
       (let* ([after-op     (consume after-left 'LTE-TOK)]
              [right-result (parse-expression after-op)])
         (cons (list 'lte left-ast (car right-result)) (cdr right-result)))]

      [else
       (error 'SyntaxError
              (format "Expected a comparison operator but found ~a" op-type))])))


;; parse-assign-stmt : (Listof Token) -> (Pair AST-Node (Listof Token))
;; Handles: ID := expression ;

(define (parse-assign-stmt tokens)
  (let* ([name         (string->symbol (token-value tokens))]
         [after-id     (consume tokens 'ID-TOK)]
         [after-assign (consume after-id 'ASSIGN-TOK)]
         [expr-result  (parse-expression after-assign)]
         [expr-ast     (car expr-result)]
         [after-semi   (consume (cdr expr-result) 'SEMI-TOK)])
    (cons (list 'assign name expr-ast) after-semi)))


;; parse-print-stmt : (Listof Token) -> (Pair AST-Node (Listof Token))
;; Handles: PRINT expression ;
(define (parse-print-stmt tokens)
  (let* ([after-print (consume tokens 'PRINT-TOK)]
         [expr-result (parse-expression after-print)]
         [expr-ast    (car expr-result)]
         [after-semi  (consume (cdr expr-result) 'SEMI-TOK)])
    (cons (list 'print expr-ast) after-semi)))



;; parse-stmt-list : (Listof Token) -> (Pair AST-Node (Listof Token))
;; Keeps parsing statements until END, ELSE, or EOF
;; Defined BEFORE parse-if and parse-while so they can call it

(define (parse-stmt-list tokens)
  (let loop ([tokens tokens]
             [stmts  '()])
    (let ([type (peek-type tokens)])
      (cond
        [(or (eq? type 'END-TOK)
             (eq? type 'ELSE-TOK)
             (eq? type 'EOF))
         (cons (reverse stmts) tokens)]
        [else
         (let ([stmt-result (parse-statement tokens)])
           (loop (cdr stmt-result)
                 (cons (car stmt-result) stmts)))]))))



;; parse-if-stmt : (Listof Token) -> (Pair AST-Node (Listof Token))
;; Handles: IF comparison THEN stmtlist ELSE stmtlist END
(define (parse-if-stmt tokens)
  (let* ([after-if    (consume tokens 'IF-TOK)]
         [cmp-result  (parse-comparison after-if)]
         [cmp-ast     (car cmp-result)]
         [after-then  (consume (cdr cmp-result) 'THEN-TOK)]
         [then-result (parse-stmt-list after-then)]
         [then-ast    (car then-result)]
         [after-else  (consume (cdr then-result) 'ELSE-TOK)]
         [else-result (parse-stmt-list after-else)]
         [else-ast    (car else-result)]
         [after-end   (consume (cdr else-result) 'END-TOK)])
    (cons (list 'if cmp-ast then-ast else-ast) after-end)))


;; parse-while-stmt : (Listof Token) -> (Pair AST-Node (Listof Token))
;; Handles: WHILE comparison DO stmtlist END
(define (parse-while-stmt tokens)
  (let* ([after-while (consume tokens 'WHILE-TOK)]
         [cmp-result  (parse-comparison after-while)]
         [cmp-ast     (car cmp-result)]
         [after-do    (consume (cdr cmp-result) 'DO-TOK)]
         [body-result (parse-stmt-list after-do)]
         [body-ast    (car body-result)]
         [after-end   (consume (cdr body-result) 'END-TOK)])
    (cons (list 'while cmp-ast body-ast) after-end)))



;; parse-statement : (Listof Token) -> (Pair AST-Node (Listof Token))
;; Peeks and routes to the correct statement parser

(define (parse-statement tokens)
  (let ([type (peek-type tokens)])
    (cond
      [(eq? type 'IF-TOK)    (parse-if-stmt tokens)]
      [(eq? type 'WHILE-TOK) (parse-while-stmt tokens)]
      [(eq? type 'PRINT-TOK) (parse-print-stmt tokens)]
      [(eq? type 'ID-TOK)    (parse-assign-stmt tokens)]
      [else
       (error 'SyntaxError
              (format "Expected a statement but found ~a" type))])))



;; parse-program : (Listof Token) -> AST
;; Entry point — parses full program and checks for EOF
(define (parse-program tokens)
  (let* ([result    (parse-stmt-list tokens)]
         [ast       (car result)]
         [remaining (cdr result)])
    (if (eq? (peek-type remaining) 'EOF)
        (cons 'program ast)
        (error 'SyntaxError
               (format "Unexpected token at end of program: ~a"
                       (peek-type remaining))))))


;; run-file : String -> void
;; Full pipeline: read file -> scan -> parse -> print AST


;;(define (run-file filename)
  ;;(let* ([source  (file->string filename)]
         ;;[tokens  (scan source)]
         ;;[ast     (parse-program tokens)])
    ;;(pretty-print ast)))
 
;;End of prog2 and start of prog3
;; STEP 1: ENVIRONMENT HELPERS

(define (lookup name env);;defining a function
  (cond
    ;; all the conditions
    ;;it searches till the end of list & if not found, show error
    [(null? env)             
     (error 'RuntimeError (format "Unbound variable: ~a" name))]
    ;;checks if it matches the value from the table, if yes then return the value
    [(equal? (caar env) name) 
     (cdar env)]
    [else
      ;;searches another pair
     (lookup name (cdr env))]))
;;car-> first thing in the pair ((x. 5),(y. 3), (z. 9)), car gives first pair-(x. 5)
;;cdr-> rest of the things in the list

;;caar->first item of the pair (variable,x)
;;cdar->second item of the pair(value of variable(x) 5)


;;define func.
(define (update name value env) 
  (cond
    ;;check the first pair, variable not found->add it in the list
    [(null? env)                   
     (list (cons name value))]
     ;;if found the variable(x), update with new value
    [(equal? (caar env) name)     
     (cons (cons name value) (cdr env))]
    [else
     ;;if not this pair,check the next one
     (cons (car env) (update name value (cdr env)))]))



;; STEP 2: EVAL-EXPR
;; Evaluates a math expression and returns a number.

(define (eval-expr expr env)
  ;;all the arithmatic func. if variables are equal
  (cond

;;added two new cond-number and symbol one
    [(number? expr) expr] 
    ;if just a number-> return it

    ; Raw symbol directly from parser 
    [(symbol? expr) (lookup expr env)]   
    [(equal? (car expr) 'num)
     (cadr expr)]

    ; Variable-> look for it in the env.
    [(equal? (car expr) 'id)
     (lookup (cadr expr) env)]

    ; look for the variables and add them
    [(equal? (car expr) '+)
     (+ (eval-expr (cadr expr) env)
        (eval-expr (caddr expr) env))]

    ; look for the variables and substract them
    [(equal? (car expr) '-)
     (- (eval-expr (cadr expr) env)
        (eval-expr (caddr expr) env))]

    ; look for the variables and multiply them 
    [(equal? (car expr) '*)
     (* (eval-expr (cadr expr) env)
        (eval-expr (caddr expr) env))]

    ; look for the variables and divide them
    [(equal? (car expr) '/)
     (/ (eval-expr (cadr expr) env)
        (eval-expr (caddr expr) env))]))

;; ============================================================
;; STEP 3: EVAL-COMP
;; Evaluates a comparison and returns #t or #f
;; ============================================================


;;define comparison func.
(define (eval-comp comp env)
  ;;evaluate the left-right sides
  (let ([left  (eval-expr (cadr comp) env)]
        [right (eval-expr (caddr comp) env)])
    ;;comparing conditions like-greater than, less than, equal, not equal,greater than or equ. less than or equ
    (cond
      [(equal? (car comp) 'gt)  (> left right)]
      [(equal? (car comp) 'lt)  (< left right)]
      [(equal? (car comp) 'eq)  (= left right)]
      [(equal? (car comp) 'neq) (not (= left right))]
      [(equal? (car comp) 'gte) (>= left right)]
      [(equal? (car comp) 'lte) (<= left right)]
      ;;if the operator is not among these then show error
      [else (error 'RuntimeError "Unknown comparison operator")])))

;; ============================================================
;; STEP 4: EXEC-STMT
;; Executes a statement and returns the updated environment
;; ============================================================

(define (exec-stmt stmt env)
  (cond

    ; ASSIGN: x := 5
    ; evaluate the expression, store result in environment
    [(equal? (car stmt) 'assign)
     (let ([name  (cadr stmt)]
           [value (eval-expr (caddr stmt) env)])
       (update name value env))]

    ; PRINT: PRINT x
    ; evaluate the expression, display it, return env unchanged
    [(equal? (car stmt) 'print)
     (displayln (eval-expr (cadr stmt) env))
     env]

    ; IF: IF condition THEN stmts ELSE stmts END
    [(equal? (car stmt) 'if)
     (let ([condition (cadr stmt)]
           [then-branch (caddr stmt)]
           [else-branch (cadddr stmt)])
       (if (eval-comp condition env)
           (exec-stmts then-branch env)
           (exec-stmts else-branch env)))]

    ; WHILE: WHILE condition DO stmts END
    [(equal? (car stmt) 'while)
     (let ([condition (cadr stmt)]
           [body      (caddr stmt)])
       (if (eval-comp condition env)
           ; condition is true → run body, get new env, loop again
           (exec-stmt stmt (exec-stmts body env))
           ; condition is false → stop, return env as is
           env))]))

;; Helper: runs a LIST of statements one by one
;; threading the environment through each one
(define (exec-stmts stmts env)
  (if (null? stmts)
      env
      (exec-stmts (cdr stmts) (exec-stmt (car stmts) env))))

(define (run-program ast)
  (let ([stmts (cdr ast)])
    (exec-stmts stmts '())))

(define (interpret source)
  (run-program (parse-program (scan source))))


;;-----test cases-----

; Test while loop
(interpret "X := 3; WHILE X > 0 DO PRINT X; X := X - 1; END")
; → should print 3, 2, 1

; Test if else
(interpret "X := 10; IF X > 5 THEN PRINT X; ELSE PRINT 0; END")
; → should print 10




