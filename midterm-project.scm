;;; midterm-project.scm
;;; Time-stamp: <2025-10-14 02:10:03 olivier>
;;; PLC 2025 - CS2104 2025-2026, Sem1 *)
;;; Olivier Danvy <danvy@nus.edu.sg>

;;; Written by Group 4:
;;; Tran Gia Huy (A0305790A, huytran@u.nus.edu)
;;; Veon Lok (A0306930J, veonlok@u.nus.edu)
;;; Mashfi Ishtiaque Ahmad (A0262296X, mashfi.i@u.nus.edu)
;;; Adrian Leonardo Liang (A0272845W, adrian.liang@u.nus.edu)
;;; Chen Xinran (A0316880Y, E1518146@u.nus.edu)
;;; Adnan Atmaca (A0316851A, e1518117@u.nus.edu)
;;; Zhu Chongqiao (A0292160L, E1338699@u.nus.edu)
;;; Bach Le Tuan Khai (A0266784L, e1093633@u.nus.edu)
;;; Toh Jun Yee (A0310318U, jun.yee@u.nus.edu)
;;; Leyli Jalilova (A0317392B, e1518658@u.nus.edu) 

;;;;;;;;;;

(define check-silently
  #f)

;;;;;;;;;;

(define check-program

  (lambda (v)
    (if (cyclic-value? v)
	(begin
          (unless check-silently
            (printf "check-program -- cyclic value detected: ~s~n" v))

          #f)
	(check-toplevel-forms v))))

(define atomic-value?
  (lambda (v)
    (or (number? v)
	(boolean? v)
	(char? v)
	(string? v)
	(symbol? v)
	(null? v))))

(define cyclic-value?
  (lambda (v)
    (letrec ([visit (lambda (v cs)
                      (cond
                       [(atomic-value? v)
			#f]
                       [(memq v cs)
			#t]
                       [(pair? v)
			(let ([csp (cons v cs)])
                          (or (visit (car v) csp)
                              (visit (cdr v) csp)))]
                       [else
			(errorf 'cyclic-value "unaddressed type of value: ~s" v)]))])
      (visit v '()))))

;;;;;;;;;;

(define check-toplevel-forms
  (lambda (v)
    (cond
     [(null? v)
      #t]
     [(pair? v)
      (let* ([c1 (check-toplevel-form (car v))]
             [c2 (check-toplevel-forms (cdr v))])
	(and c1 c2))]
     [else
      (begin
	(unless check-silently
          (printf "check-program -- unrecognized input: ~s~n" v))
	#f)])))

(define check-toplevel-form
  (lambda (v)
    (cond
     [(is-definition? v)
      (check-definition (define-1 v) (define-2 v))]
     [else
      (check-expression v)])))

;;;;;;;;;;

;;;;;;;;;;
;;; basic predicates and accessors for definitions:
;;;;;;;;;;

;;; predicate:
(define is-definition?
  (lambda (v)
    (and (proper-list-of-given-length? v 3)
	 (equal? (car v) 'define))))

;;; 1st accessor:
(define define-1
  (lambda (v)
    (list-ref v 1)))

;;; 2nd accessor:
(define define-2
  (lambda (v)
    (list-ref v 2)))

;;;;;;;;;;
;;; the syntax checker proper for definitions:
;;;;;;;;;;

(define check-definition
  (lambda (name definiens)
    (let* ([name-check (is-variable? name)]
           [definiens-check (check-expression definiens)])
      (begin
	(printf-silently-if-not name-check
				"check-definition -- expected variable as definition name, got: ~s~n" name)
	(and name-check definiens-check)))))

;;;;;;;;;;

;;;;;;;;;;
;;; basic predicates and accessors for expressions:
;;;;;;;;;;

;;;;;

;;; predicate:
(define is-number?
  (lambda (v)
    (number? v)))

;;;;;

;;; predicate:
(define is-boolean?
  (lambda (v)
    (boolean? v)))

;;;;;

;;; predicate:
(define is-character?
  (lambda (v)
    (char? v)))

;;;;;

;;; predicate:
(define is-string?
  (lambda (v)
    (string? v)))

;;;;;

;;; predicate:
(define is-variable?
  (lambda (v)
    (and (symbol? v)
	 (not (keyword? v)))))

;;;;;

;;; predicate:
(define is-time?
  (lambda (v)
    (and (proper-list-of-given-length? v 2)
	 (equal? (car v) 'time))))

;;; 1st accessor:
(define time-1
  (lambda (v)
    (list-ref v 1)))

;;;;;

;;; predicate:
(define is-if?
  (lambda (v)
    (and (proper-list-of-given-length? v 4)
	 (equal? (car v) 'if))))

;;; 1st accessor:
(define if-1
  (lambda (v)
    (list-ref v 1)))

;;; 2nd accessor:
(define if-2
  (lambda (v)
    (list-ref v 2)))

;;; 3rd accessor:
(define if-3
  (lambda (v)
    (list-ref v 3)))

;;;;;

;;; predicate:
(define is-case?
  (lambda (v)
					; We need at least 3 part: case, <expression> and <else-clause>
    (and (list-strictly-longer-than? v 2)
         (equal? (car v) 'case))))

;;; 1st accessor:
(define case-value
  (lambda (v)
    (list-ref v 1)))

;;; 2nd accessor:
;;; Note(Huy): This returns a list of clauses
(define case-clauses
  (lambda (v)
    (cdr (cdr v))))

;;;;;

;;; predicate:
(define is-unless?
  (lambda (v)
    (and (proper-list-of-given-length? v 3)
	 (equal? (car v) 'unless))))

;;; 1st accessor:
(define unless-1
  (lambda (v)
    (list-ref v 1)))

;;; 2nd accessor:
(define unless-2
  (lambda (v)
    (list-ref v 2)))

;;;;;

;;; predicate:
(define is-quote?
  (lambda (v)
    (and (proper-list-of-given-length? v 2)
	 (equal? (car v) 'quote))))

;;; 1st accessor:
(define quote-1
  (lambda (v)
    (list-ref v 1)))

;;;;;

;;; predicate:
(define is-application?
  (lambda (v)
    (and (pair? v)
	 (let ([w (car v)])
           (if (symbol? w)
               (not (keyword? w))
               #t)))))

;;; 1st accessor:
(define application-operator
  car)

;;; 2nd accessor:
(define application-operands
  cdr)

;;; predicate:
(define is-or?
  (lambda (v)
    (and (pair? v)
	 (equal? (car v) 'or))))

;;; accessor:
(define or-rest
  (lambda (v)
    (cdr v)))

;;; predicate:
(define is-and?
  (lambda (v)
    (and (pair? v)
	 (equal? (car v) 'and))))

;;; accessor:
(define and-rest
  (lambda (v)
    (cdr v)))

;;;;;
;;; predicate:
(define is-lambda?
  (lambda (v)
    (and (proper-list-of-given-length? v 3)
	 (equal? (car v) 'lambda))))

;;; 1st accessor: parameter list
(define lambda-formals
  (lambda (v)
    (list-ref v 1)))

;;; 2nd accessor:
(define lambda-body
  (lambda (v)
    (list-ref v 2)))

;;; let
;;; predicate:
(define is-let?
  (lambda (v)
    (and (proper-list-of-given-length? v 3)
	 (equal? (car v) 'let))))

;;; 1st accessor: bindings
(define let-bindings
  (lambda (v)
    (list-ref v 1)))

;;; 2nd accessor: body
(define let-body
  (lambda (v)
    (list-ref v 2)))

;;; let*
;;; predicate:
(define is-letstar?
  (lambda (v)
    (and (proper-list-of-given-length? v 3)
	 (equal? (car v) 'let*))))

;;; 1st accessor: bindings
(define letstar-bindings
  (lambda (v)
    (list-ref v 1)))

;;; 2nd accessor: body
(define letstar-body
  (lambda (v)
    (list-ref v 2)))

;;; letrec
;;; predicate:
(define is-letrec?
  (lambda (v)
    (and (proper-list-of-given-length? v 3)
	 (equal? (car v) 'letrec))))

;;; 1st accessor: bindings
(define letrec-bindings
  (lambda (v)
    (list-ref v 1)))

;;; 2nd accessor: body
(define letrec-body
  (lambda (v)
    (list-ref v 2)))

;;; predicate:
(define is-trace-lambda?
  (lambda (v)
    (and (proper-list-of-given-length? v 4)
	 (equal? (car v) 'trace-lambda))))

;;; 1st accessor:
(define trace-lambda-name
  (lambda (v)
    (list-ref v 1)))

;;; 2nd accessor:
(define trace-lambda-formals
  (lambda (v)
    (list-ref v 2)))

;;; 3rd accessor:
(define trace-lambda-body
  (lambda (v)
    (list-ref v 3)))

;;; begin
(define is-begin?
  (lambda (v)
    (and (pair? v)
	 (equal? (car v) 'begin))))

(define begin-1
  (lambda (v)
    (cdr v)))

;;;;;

;;; predicate
(define is-cond-expression?
  (lambda (v)
    (and (pair? v)
	 (list-strictly-longer-than? v 1)
	 (equal? (car v) 'cond))))

(define is-cond-clauses? 
  (lambda (v)
    (cond
     [(null? v) #t] ;; we allow empty cond clauses here in predicate, check later
     [(pair? v)
      (and (or (is-cond-clause? (car v))
               (is-else-clause? (car v)))
           (is-cond-clauses? (cdr v)))]
     [else #f])))

(define cond-clause-has-arrow?
  (lambda (clause)
    (and (proper-list-of-given-length? clause 3)
	 (equal? (list-ref clause 1) '=>))))

(define is-cond-clause?
  (lambda (v)
    (and (pair? v)
	 (or (proper-list-of-given-length? v 1)       ; [expr]
             (proper-list-of-given-length? v 2)       ; [expr expr]
             (cond-clause-has-arrow? v)))))           ; [expr -> expr]

(define is-else-clause?
  (lambda (v)
    (and (proper-list-of-given-length? v 2) 
	 (equal? (car v) 'else))))

;;; accessor
(define cond-clauses
  cdr)

(define cond-clause-test                             
  car)

(define else-clause-expression
  (lambda (v)
    (list-ref (car v) 1)))

;;;;;;;;;;
;;; the syntax checker proper for expressions:
;;;;;;;;;;
(define check-expressions
  (lambda (v)
    (cond
     [(null? v)
      #t]
     [(pair? v)
      (let* ([c1 (check-expression (car v))]
             [c2 (check-expressions (cdr v))])
	(and c1 c2))]
     [else
      (begin
	(unless check-silently
          (printf "check-expressions -- unrecognized input: ~s~n" v))
	#f)])))

(define check-expression
  (lambda (v)
    (cond
     [(is-number? v)
      (check-number v)]
     [(is-boolean? v)
      (check-boolean v)]
     [(is-character? v)
      (check-character v)]
     [(is-string? v)
      (check-string v)]
     [(is-variable? v)
      (check-variable v)]
     [(is-time? v)
      (check-time-expression (time-1 v))]
     [(is-if? v)
      (check-if-expression (if-1 v) (if-2 v) (if-3 v))]
     [(is-and? v)
      (check-and-expression (and-rest v))]
     [(is-or? v)
      (check-or-expression (or-rest v))]
     [(is-case? v)
      (check-case-expression (case-value v) (case-clauses v))]
     [(is-cond-expression? v) 
      (check-cond-expression (cond-clauses v))]
     [(is-unless? v)
      (check-unless-expression (unless-1 v) (unless-2 v))]
     [(is-quote? v)
      (check-quote-expression (quote-1 v))]
     [(is-lambda? v)
      (check-lambda-expression (lambda-formals v) (lambda-body v))]
     [(is-trace-lambda? v)
      (check-trace-lambda-expression (trace-lambda-name v) (trace-lambda-formals v) (trace-lambda-body v))]
     [(is-application? v)
      (check-application (application-operator v) (application-operands v))]
     [(is-let? v)
      (check-let (let-bindings v) (let-body v))]
     [(is-letstar? v)
      (check-letstar (letstar-bindings v) (letstar-body v))]
     [(is-letrec? v)
      (check-letrec (letrec-bindings v) (letrec-body v))]
     [(is-begin? v)
      (check-begin-expression (begin-1 v))]
     [else
      (begin
        (printf-silently-if-not #f "check-expression -- unrecognized expression: ~s~n" v)
        #f)])))

(define check-number
  (lambda (n)
    #t))

(define check-boolean
  (lambda (b)
    #t))

(define check-character
  (lambda (c)
    #t))

(define check-string
  (lambda (s)
    #t))

(define check-variable
  (lambda (v)
    #t))

(define check-lambda-formals
  (lambda (v)
    (letrec ([visit
              (lambda (x xs)
                (cond
                 [(null? x)
                  #t]
                 [(is-variable? x)
                  (not (member? x xs))]
                 [(pair? x)
                  (if (is-variable? (car x))
                      (if (not (member? (car x) xs))
                          (visit (cdr x) (cons (car x) xs))
                          (begin
                            (printf-silently-if-not #f
						    "check-lambda-formals -- duplicate parameter detected: ~s~n" (car x))
                            #f))
                      
                      (begin
                        (printf-silently-if-not #f
						"check-lambda-formals -- expecting variable as parameter, got: ~s~n" (car x))
                        #f))]
                 [else
                  (begin
                    (printf-silently-if-not #f
					    "check-lambda-formals -- improper or invalid lambda formals: ~s~n" x)
                    #f)]))])
      (visit v '()))))

(define check-time-expression
  (lambda (v)
    (check-expression v)))

(define check-if-expression
  (lambda (test consequent alternative)
    (let* ([if-test-check (check-expression test)]
           [if-consequent-check (check-expression consequent)]
           [if-alternative-check (check-expression alternative)])
      (begin
					; (printf-silently-if-not if-test-check
					;                         "check-if-expression -- invalid if test: ~s~n" test)
					; (printf-silently-if-not if-consequent-check
					;                         "check-if-expression -- invalid if consequent: ~s~n" consequent)
					; (printf-silently-if-not if-alternative-check
					;                         "check-if-expression -- invalid if alternative: ~s~n" alternative)
        (and if-test-check if-consequent-check if-alternative-check)))))

(define check-unless-expression
  (lambda (test consequent)
    (let* ([test-check (check-expression test)]
           [consequent-check (check-expression consequent)])
      (begin 
					; (printf-silently-if-not test-check
					;                         "check-unless-expression -- invalid unless test: ~s~n" test)
					; (printf-silently-if-not consequent-check
					;                         "check-unless-expression -- invalid unless consequent: ~s~n" consequent)
        (and test-check consequent-check)))))

(define check-case-expression
  (lambda (value clauses)
    (let* ([value-check (check-expression value)]
           [clauses-check (check-case-clauses clauses)])
      (begin
					; (printf-silently-if-not value-check
					;                         "check-case-expression -- invalid case value: ~s~n" value)
					; (printf-silently-if-not clauses-check
					;                         "check-case-expression -- invalid case clauses: ~s~n" clauses)
        (and value-check clauses-check)))))

(define check-case-clauses
  (lambda (clauses)
    (letrec ([check-case-clause
              (lambda (clause)
		(and (proper-list-of-given-length? clause 2)
                     (let* ([quotation-check (check-quotation (car clause))]
                            [clause-check (check-expression (cdr clause))])
                       (begin
			 (printf-silently-if-not quotation-check
						 "check-case-clauses -- expecting quotations as case-clause case, got: ~s~n" (car clause))
			 (and quotation-check clause-check)))))]
             [visit
              (lambda (clauses)
		(cond
		 [(null? clauses)
                  #f]
		 [(null? (cdr clauses))
                  (check-else-clause (car clauses))]
		 [else
                  (let* ([c1 (check-case-clause (car clauses))]
			 [c2 (visit (cdr clauses))])
                    (begin
                      (printf-silently-if-not c1
                                              "check-case-clauses -- invalid case clause: ~s~n" (car clauses))
                      (and c1 c2)))]))])
      (visit clauses))))

(define check-else-clause
  (lambda (clause)
    (let* ([length-check (proper-list-of-given-length? clause 2)])
      (if length-check
          (let* (
                 [else-check (equal? (car clause) 'else)]
                 [expression-check (check-expression (cdr clause))])
            (begin
              (printf-silently-if-not else-check
                                      "check-else-clause -- else clause must start with 'else, got: ~s~n" clause)
              (printf-silently-if-not expression-check
                                      "check-else-clause -- invalid else clause expression: ~s~n" (cdr clause))
              (and length-check else-check expression-check)))
          (begin
            (printf-silently-if-not length-check
				    "check-else-clause -- else clause must be of length 2, got: ~s~n" clause)
            #f)))))

(define check-cond-expression
  (lambda (clauses)
    (if (is-cond-clauses? clauses)
	(check-cond-clauses clauses)
	(begin
          (unless check-silently
            (printf "check-cond-expression -- invalid cond clauses structure: ~s~n" clauses))
          #f))))

(define check-cond-clauses
  (lambda (clauses)
    (cond
     [(null? clauses) 
      (begin
	(printf-silently-if-not #f
				"check-cond-clauses -- empty cond clauses are invalid: ~s~n" clauses)
	#f)] ;; empty cond clauses are invalid
     [(and (proper-list-of-given-length? clauses 1) ;; only one clause, should be the else clause
           (is-else-clause? (car clauses)))
      (check-expression (list-ref (car clauses) 1))]
     [(pair? clauses)
      (begin
	(let* ([c1 (check-cond-clause (car clauses))]
               [c2 (check-cond-clauses (cdr clauses))])
          (and c1 c2)))]
     [else
      #f])))

(define check-cond-clause
  (lambda (clause)
    (cond
     [(proper-list-of-given-length? clause 1)
      (check-expression (car clause))]
     [(proper-list-of-given-length? clause 2)
      (and (check-expression (car clause))
           (check-expression (list-ref clause 1)))]
     [(and (proper-list-of-given-length? clause 3)
           (equal? (list-ref clause 1) '=>))
      (and (check-expression (car clause))
           (check-expression (list-ref clause 2)))]
     [else
      (begin
        (printf-silently-if-not #f
				"check-cond-clause -- invalid cond clause: ~s~n" clause)
        #f)])))

(define check-quote-expression
  (lambda (v)
    (check-quotation v)))

(define check-quotation
  (lambda (v)
    (cond
     [(number? v) #t]
     [(boolean? v) #t]
     [(char? v) #t]
     [(string? v) #t]
     [(symbol? v) #t]
     [(null? v) #t]
     [(pair? v)
      (let* ([c1 (check-quotation (car v))]
             [c2 (check-quotation (cdr v))])
        (and c1 c2))]
     [else
      (begin
        (printf-silently-if-not #f
				"check-quotation -- invalid quotation: ~s~n" v)
        #f)])))

(define check-application
  (lambda (operator operands)
    (let* ([c1 (check-expression operator)]
           [c2 (check-expressions operands)])
      (and c1 c2))))

(define check-or-expression
  (lambda (v)
    (check-expressions v)))

(define check-and-expression
  (lambda (v)
    (check-expressions v)))

(define check-lambda-expression
  (lambda (formals body)
    (let* ([c1 (check-lambda-formals formals)]
           [c2 (check-expression body)])
      (and c1 c2))))

(define check-let
  (lambda (bindings body)
    (let* ([c1 (check-let-bindings bindings)]
           [c2 (check-expression body)])
      (and c1 c2))))

(define check-let-bindings
  (lambda (bindings)
    (letrec
	([check-let-bindings_aux
          (lambda (bs xs)
            (cond
             [(null? bs)
              #t]
             [(pair? bs)
              (let ([b (car bs)])
                (let*
                    ([length-check (proper-list-of-given-length? b 2)]
                     [body-check (and length-check (check-expression (cadr b)))]
                     [distict-check (not (member? (car b) xs))]
                     [var-check (is-variable? (car b))]
                     [list-check (check-let-bindings_aux (cdr bs) (cons (car b) xs))])
                  (begin
                    (printf-silently-if-not length-check
                                            "check-let-bindings -- expecting binding as list of length 2, got: ~s~n" b)
                    (printf-silently-if-not distict-check
                                            "check-let-bindings -- duplicate bindings detected: ~s~n" bindings)
                    (printf-silently-if-not var-check
                                            "check-let-bindings -- expecting variable as binding name, got: ~s~n" (car b))
                    (and length-check distict-check var-check body-check list-check))))]
             [else
              (begin
                (unless check-silently
                  (printf "check-let-bindings -- expecting bindings as list, got: ~s~n" bs))
                #f)]))])
      (check-let-bindings_aux bindings '()))))

(define check-letstar
  (lambda (bindings body)
    (let* ([c1 (check-letstar-bindings bindings)]
           [c2 (check-expression body)])
      (and c1 c2))))

(define check-letstar-bindings
  (lambda (bindings)
    (cond
     [(null? bindings)
      #t]
     [(pair? bindings)
      (let ([b (car bindings)])
	(let*
            ([length-check (proper-list-of-given-length? b 2)]
             [body-check (and length-check (check-expression (cadr b)))]
             [var-check (is-variable? (car b))]
             [list-check (check-letstar-bindings (cdr bindings))])
          (begin
            (printf-silently-if-not length-check
                                    "check-letstar-bindings -- expecting binding as list of length 2, got: ~s~n" b)
            (printf-silently-if-not var-check
                                    "check-letstar-bindings -- expecting variable as binding name, got: ~s~n" (car b))
            (and length-check var-check body-check list-check))))]
     [else
      (begin
	(unless check-silently
          (printf "check-letstar-bindings -- expecting bindings as list, got: ~s~n" bindings))
	#f)])))

(define check-letrec
  (lambda (bindings body)
    (let* ([c1 (check-letrec-bindings bindings)]
           [c2 (check-expression body)])
      (and c1 c2))))

(define check-letrec-bindings
  (lambda (bindings)
    (letrec
	([check-letrec-binding-lambda
          (lambda (name expr)
            (cond
             [(is-lambda? expr)
              (check-lambda-expression (lambda-formals expr) (lambda-body expr))]
             [(is-trace-lambda? expr)
              (check-trace-lambda-expression (trace-lambda-name expr) (trace-lambda-formals expr) (trace-lambda-body expr))]
             [else
              (begin
                (unless check-silently
                  (printf "check-letrec-bindings -- expecting lambda abstraction, got: ~s~n" expr))
                #f)]))]
	 [check-letrec-bindings_aux
          (lambda (bs xs)
            (cond
             [(null? bs)
              #t]
             [(pair? bs)
              (let ([b (car bs)])
                (let*
                    ([length-check (proper-list-of-given-length? b 2)]
                     [body-check (and length-check (check-letrec-binding-lambda (car b) (cadr b)))]
                     [distict-check (not (member? (car b) xs))]
                     [var-check (is-variable? (car b))]
                     [list-check (check-letrec-bindings_aux (cdr bs) (cons (car b) xs))])
                  (begin
                    (printf-silently-if-not length-check
                                            "check-letrec-bindings -- expecting binding as list of length 2, got: ~s~n" b)
                    (printf-silently-if-not distict-check
                                            "check-letrec-bindings -- variable binding duplicated: ~s~n" (car b))
                    (printf-silently-if-not var-check
                                            "check-letrec-bindings -- expecting variable as binding name, got: ~s~n" (car b))
                    (and length-check distict-check var-check body-check list-check))))]
             [else
              (begin
                (unless check-silently
                  (printf "check-letrec-bindings -- expecting bindings as list, got: ~s~n" bs))
                #f)]))])
      (check-letrec-bindings_aux bindings '()))))

(define check-trace-lambda-expression
  (lambda (name params body)
    (let* ([c1 (is-variable? name)]
           [c2 (check-lambda-formals params)]
           [c3 (check-expression body)])
      (and c1 c2 c3))))

(define check-begin-expression
  (lambda (body)
    (let* ([body-check (check-expressions body)]
           [length-check (list-strictly-longer-than? body 0)])
      (begin
	(printf-silently-if-not length-check
				"check-begin-expression -- begin body must be non-empty, got: ~s~n" body)
	(and length-check body-check)))))

;;;;;;;;;;
;;; auxiliaries:
;;;;;;;;;;

;; (zip '(a b) '(c d)) => '((a c) (b d))
(define zip
  (lambda xs
    (apply map list xs)))

(define build-list
  (lambda (len provider)
    (letrec ([visit (lambda (len accumulator)
                      (if (= len 0)
                          accumulator
                          (visit (sub1 len) (cons (provider) accumulator))))])
      (visit len '()))))

;; This member? function operates on proper lists instead of sets like in the lectures.
;; TODO Maybe add the actual set functions here? Might help for let expressions.
(define member?
  (lambda (val xs)
    (if (list? xs)
	(letrec ([visit (lambda (xs)
                          (and (not (null? xs))
                               (or (equal? (car xs) val)
                                   (visit (cdr xs)))))])
          (visit xs))
	(errorf 'member "xs is not a proper list"))))

(define keyword-list
  '(define
     time
     if
     cond
     else
     case
     and
     or
     let
     let*
     letrec
     begin
     unless
     quote
     lambda
     trace-lambda))

(define keyword?
  (lambda (w)
    (member? w keyword-list)))

(define list-strictly-longer-than?
  (lambda (v n)
    (letrec ([visit (lambda (v i)
                      (and (pair? v)
                           (or (= i 0)
                               (visit (cdr v)
                                      (- i 1)))))])
      (if (>= n 0)
          (visit v n)
          (errorf 'list-strictly-longer-than? "negative length: ~s" n)))))

(define list-strictly-shorter-than?
  (lambda (v n)
    (if (>= n 0)
	(not (list-strictly-longer-than? v (+ n 1)))
	(errorf 'list-strictly-shorter-than? "negative length: ~s" n))))

;;; reads an entire file as a list of Scheme data
;;; use: (read-file "filename.scm")
(define read-file
  (lambda (filename)
    (call-with-input-file filename
      (lambda (p)
	(letrec ([visit (lambda ()
                          (let ([in (read p)])
                            (if (eof-object? in)
				'()
				(cons in (visit)))))])
          (visit))))))

;;; interface:
(define check-file
  (lambda (filename)
    (if (string? filename)
	(check-program (read-file filename))
	(errorf 'check-file "not a string: ~s" filename))))

(define proper-list-of-given-length?
  (lambda (v n)
    (or (and (null? v)
             (= n 0))
	(and (pair? v)
             (> n 0)
             (proper-list-of-given-length? (cdr v)
                                           (- n 1))))))

;;; prints the formatted message only if condition is false and check-silently is false
(define printf-silently-if-not
  (lambda (condition fmt . args)
    (unless condition
      (unless check-silently
	(apply printf fmt args)))))
;;;;;;;;


;;;;;;;;;;;;;;;
;; Unit Tests
;;;;;;;;;;;;;;;

(define unit-test-for-cyclic-value?
  (lambda (candidate)
    (and (equal? (candidate (list)) #f)
         (equal? (candidate (list 1)) #f)
         (equal? (candidate (list 1 2 3 4 5)) #f)
         (let* ([p1 (cons 'x '())])
           (begin
             (set-cdr! p1 p1)
             (equal? (candidate p1) #t)))
         (let* ([p1 (cons 'x '())])
           (begin
             (set-car! p1 p1)
             (equal? (candidate p1) #t)))
         (let* ([p2 (cons 'y '())]
                [p1 (cons 'x p2)])
           (begin
             (set-cdr! p2 p2)
             (equal? (candidate p1) #t)))
         (let* ([p2 (cons 'y '())]
                [p1 (cons 'x p2)])
           (begin
             (set-cdr! p2 p1)
             (equal? (candidate p1) #t)))
         (let* ([p2 (cons 'y '())]
                [p1 (cons 'x p2)])
           (begin
             (set-car! p2 p2)
             (equal? (candidate p1) #t)))
         (let* ([p2 (cons 'y '())]
                [p1 (cons 'x p2)])
           (begin
             (set-car! p2 p1)
             (equal? (candidate p1) #t)))
         (let* ([p3 (cons 'z '())]
                [p2 (cons 'y p3)]
                [p1 (cons 'x p2)])
           (begin
             (set-cdr! p3 p1)
             (equal? (candidate p3) #t)))
         (let* ([p3 (cons 'z '())]
                [p2 (cons 'y p3)]
                [p1 (cons 'x p2)])
           (begin
             (set-cdr! p3 p2)
             (equal? (candidate p3) #t)))
         (let* ([p3 (cons 'z '())]
                [p2 (cons 'y p3)]
                [p1 (cons 'x p2)])
           (begin
             (set-cdr! p3 p3)
             (equal? (candidate p3) #t)))
         (let* ([p3 (cons 'z '())]
                [p2 (cons 'y p3)]
                [p1 (cons 'x p2)])
           (begin
             (set-car! p3 p1)
             (equal? (candidate p3) #t)))
         (let* ([p3 (cons 'z '())]
                [p2 (cons 'y p3)]
                [p1 (cons 'x p2)])
           (begin
             (set-car! p3 p2)
             (equal? (candidate p3) #t)))
         (let* ([p3 (cons 'z '())]
                [p2 (cons 'y p3)]
                [p1 (cons 'x p2)])
           (begin
             (set-car! p3 p3)
             (equal? (candidate p3) #t)))
         (let* ([p1 (cons 'x '())]
                [p2 (cons p1 '())])
           (begin
             (set-cdr! p1 p1)
             (equal? (candidate p2) #t))))))


(unless (unit-test-for-cyclic-value? cyclic-value?)
  (errorf 'unit-test-for-cyclic-value? "failed for cyclic-value?"))

;; Need to update these unit tests as more functions are implemented
;; Can also match test cases with those for check-expression (which we don't have yet)
(define unit-tests-for-check-expressions
  (lambda (candidate)
    (and (candidate '())
	 (candidate '(1))
	 (candidate '(#t #f))
	 (not (candidate '(1 . 2)))
	 (not (candidate '(1 . (2 3))))
	 (not (candidate '(1 . #t)))
	 (not (candidate '(1 . #f)))
	 (not (candidate '(1 . a)))
	 (not (candidate '(#t . 2)))
	 (not (candidate '(#f . 2)))
	 (not (candidate '(a . 2)))
	 (not (candidate '1))
	 (not (candidate '#t))
	 (not (candidate '#f))
	 (not (candidate 'a)))))

(define unit-tests-for-is-character?
  (lambda (candidate)
    (and (not (candidate 1))
	 (not (candidate "string"))
	 (not (candidate (cons 'a 'b)))
	 (not (candidate 'define))
	 (candidate #\c)
	 (candidate #\space)
	 (candidate #\#))))

(unless (unit-tests-for-is-character? is-character?)
  (errorf 'unit-tests-for-is-character? "is-character? does not pass unit tests"))

(define unit-tests-for-is-string?
  (lambda (candidate)
    (and (not (candidate 1))
	 (not (candidate #\c))
	 (not (candidate (cons 'a 'b)))
	 (not (candidate 'define))
	 (candidate "string")
	 (candidate ""))))

(unless (unit-tests-for-is-string? is-string?)
  (errorf 'unit-tests-for-is-string? "is-string? does not pass unit tests"))

;;; Unit Tests for case-expressions

(define unit-tests-for-is-case?
  (lambda (candidate)
    (and
     ;; Positive cases
     (candidate '(case 1 [0 "zero"] [1 "one"] [else ""]))
     (candidate '(case 1 [1 "one"] [else ""]))
     (candidate '(case 1 [else ""]))

     ;; Negative cases
     (not (candidate 'case))
     (not (candidate '(case 1)))
     (not (candidate '(cse 1 [else ""]))))))


(define unit-tests-for-check-case-expression
  (lambda (candidate)
    (and
     ;; Positive cases
     (candidate 1 '([0 "zero"] [1 "one"] [else ""]))
     (candidate 1 '([1 "one"] [else ""]))
     (candidate 1 '([else ""]))
     (candidate "1" '([1 "one"] ["1" "str-one"] [else ""]))
     (candidate #t '([#t "true"] [#f "false"] [else ""]))
     (candidate '(1 2 3) '(['(1 2) "2-nums-list"] [else ""]))
     (candidate 2 '([1 '(0 1)] [2 '(0 1 2)] [else ""]))
     (candidate ''else '(['else "literal else"] [else ""]))
     (candidate ''() '(['() "empty"] [else ""]))

     ;; Negative cases
     (not (candidate 1 '([1 "one"])))            ; no else-clause
     (not (candidate 1 '([else "?"] [1 "one"]))) ; else-clause not at bottom
     (not (candidate 1 '(1 "one" else "")))      ; wrong case-clauses structure
     (not (candidate 1 '([1 2 3] [else ""])))    ; too many parts in case-clause
     (not (candidate 1 '([1] [else ""]))))))        ; too few parts in case-clause


(unless (unit-tests-for-is-case? is-case?)
  (errorf 'unit-tests-for-is-case? "is-case? does not pass unit tests"))

(unless (unit-tests-for-check-case-expression check-case-expression)
  (errorf 'unit-tests-for-check-case-expression "check-case-expression does not pass unit tests"))

;;; Unit Test for is-and?
(define unit-tests-for-is-and?
  (lambda (candidate)
    (and
     ;; Positive cases
     (candidate '(and))
     (candidate '(and #t))
     (candidate '(and 1 2 3))
     (candidate '(and (if #t 1 2) x))

     ;; Negative cases
     (not (candidate 'and))                 ; missing parenthesis
     (not (candidate 1))                    ; a number
     (not (candidate #\c))                  ; a character
     (not (candidate "hello"))              ; a string
     (not (candidate '()))                  ; empty list
     (not (candidate '(1 and 2)))            ; not following prefix-notation (middle)
     (not (candidate '(#f and)))             ; not following prefix-notation (end)
     (not (candidate '(or #t #f)))           ; different keyword
     (not (candidate '(and-something-else)))))) ; different symbol


(unless (unit-tests-for-is-and? is-and?)
  (errorf 'unit-tests-for-is-and? "is-and? does not pass unit tests"))

;;; Unit Test for and-rest (accessor)
(define unit-tests-for-and-rest
  (lambda (candidate)
    (and
     (equal? (candidate '(and)) '())
     (equal? (candidate '(and 1)) '(1))
     (equal? (candidate '(and #t #f)) '(#t #f))
     (equal? (candidate '(and (if #t 1 2) x)) '((if #t 1 2) x)))))


(unless (unit-tests-for-and-rest and-rest)
  (errorf 'unit-tests-for-and-rest "and-rest does not pass unit tests"))

;;; Unit Test for check-and-expression
(define unit-tests-for-check-and-expression
  (lambda (candidate)
    (and
     ;; Positive cases (lists of valid expressions)
     (candidate '())  ; (and)
     (candidate '(1))  ; (and 1)
     (candidate '(#t #f)) ; (and #t #f)
     (candidate '(1 (if #t 2 3) some-var (unless #f 42)))
     (candidate '((time 1) (or #t x) 99))

     ;; Negative cases (lists containing invalid expressions)
     (not (candidate '(1 if)))          ; keyword => not a valid expression
     (not (candidate '(#t define)))      ; keyword => not a valid expression
     (not (candidate '(#t (if #t 2))))    ; missing third argument for if (malformed)
     (not (candidate '((define x 5))))   ; define is not an expression
     (not (candidate '(1 (time))))       ; inner 'time is malformed (missing arg)
     (not (candidate '(#f (unless #t)))) ; inner 'unless is malformed (missing 2nd arg)
     (not (candidate '((quote 1 2))))    ; quote has 2 arguments (instead of 2)

     ;; Negative cases (improper lists)
     (not (candidate '(1 . if)))
     (not (candidate '(1 2 3 . #t))))))


(unless (unit-tests-for-check-and-expression check-and-expression)
  (errorf 'unit-tests-for-check-and-expression "check-and-expression does not pass unit tests"))



;;; Unit Test for is-or?
(define unit-tests-for-is-or?
  (lambda (candidate)
    (and
     ;; Positive cases
     (candidate '(or))
     (candidate '(or #t))
     (candidate '(or 1 2 3))
     (candidate '(or (if #t 1 2) x))

     ;; Negative cases
     (not (candidate 'or))                  ; just the symbol
     (not (candidate 1))                    ; a number
     (not (candidate #\c))                  ; a character
     (not (candidate "hello"))              ; a string
     (not (candidate '()))                  ; empty list
     (not (candidate '(1 or 2)))            ; not following prefix-notation (middle)
     (not (candidate '(#f or)))             ; not following prefix-notation (end)
     (not (candidate '(and #t #f)))          ; different keyword
     (not (candidate '(or-something-else))))))   ; different symbol


(unless (unit-tests-for-is-or? is-or?)
  (errorf 'unit-tests-for-is-or? "is-or? does not pass unit tests"))

;;; Unit Test for or-rest (accessor)

(define unit-tests-for-or-rest
  (lambda (candidate)
    (and
     (equal? (candidate '(or)) '())
     (equal? (candidate '(or 1)) '(1))
     (equal? (candidate '(or #t #f)) '(#t #f))
     (equal? (candidate '(or (if #t 1 2) x)) '((if #t 1 2) x)))))


(unless (unit-tests-for-or-rest or-rest)
  (errorf 'unit-tests-for-or-rest "or-rest does not pass unit tests"))

;;; Unit Test for check-or-expression
(define unit-tests-for-check-or-expression
  (lambda (candidate)
    (and
     ;; Positive cases (lists of valid expressions)
     (candidate '()) ; (or)
     (candidate '(1)) ; (or 1)
     (candidate '(#t #f)) ; (or #t #f)
     (candidate '(1 (if #t 2 3) some-var (unless #f 42)))
     (candidate '((time 1) (or #t x) 99))

     ;; Negative cases (lists containing at least one invalid expression)
     (not (candidate '(1 if)))          ; 'if is a keyword, not a valid expression
     (not (candidate '(#t define)))      ; 'define is a keyword
     (not (candidate '(#t (if #t 2))))    ; inner 'if is malformed (missing 3rd arg)
     (not (candidate '((define x 5))))   ; 'define is not an expression
     (not (candidate '(1 (time))))       ; inner 'time is malformed (missing arg)
     (not (candidate '(#f (unless #t)))) ; inner 'unless is malformed (missing 2nd arg)
     (not (candidate '((quote 1 2))))    ; quote has 2 arguments (instead of 2)

     ;; Negative cases (not a proper list of expressions)
     ;; These test the robustness of the underlying `check-expressions`
     (not (candidate '(1 . if)))        ; improper list
     (not (candidate '(1 2 3 . #t))))))   ; improper list


(unless (unit-tests-for-check-or-expression check-or-expression)
  (errorf 'unit-tests-for-check-or-expression "check-or-expression does not pass unit tests"))


(define unit-tests-for-is-variable?
  (lambda (candidate)
    (and (not (candidate 1))
         (not (candidate #\c))
         (not (candidate "string"))
         (not (candidate (cons 'a 'b)))
         (not (candidate 'define))
         (not (candidate 'time))
         (not (candidate 'if))
         (not (candidate 'cond))
         (not (candidate 'else))
         (not (candidate 'case))
         (not (candidate 'and))
         (not (candidate 'or))
         (not (candidate 'let))
         (not (candidate 'let*))
         (not (candidate 'letrec))
         (not (candidate 'begin))
         (not (candidate 'unless))
         (not (candidate 'quote))
         (not (candidate 'lambda))
         (not (candidate 'trace-lambda))
         (candidate 'test)
         (candidate 'let+))))

(unless (unit-tests-for-is-variable? is-variable?)
  (errorf 'unit-tests-for-is-variable? "is-variable? does not pass unit tests"))

(define unit-tests-for-is-application?
  (lambda (candidate)
    (and
     ;; Positive cases (should return #t)
     (candidate '(f 1 2))
     (candidate '((lambda (x) x) 42))
     (candidate '(car (list 1 2 3)))
     (candidate '((if #t + -) 1 2))

     ;; Negative cases (should return #f)
     (not (candidate '()))
     (not (candidate '(if 1 2 3)))
     (not (candidate '(define x 5)))
     (not (candidate '(lambda (x) x)))
     (not (candidate 'time))
     (not (candidate 'x)))))


(define unit-tests-for-check-application
  (lambda (candidate)
    (and
     ;; Positive cases
     (candidate 'f '(1 2))
     (candidate '(lambda (x) x) '(42))
     (candidate '+ '(1 2 3))

     ;; Negative cases
     (not (candidate 'define '(x 5)))
     (not (candidate 'f '(1 if)))
     (not (candidate 'f '(1 . 2))))))

(define unit-tests-for-check-quote-expression
  (lambda (candidate)
    (and
     ;; Positive cases
     (candidate 42)                    ; (quote 42)
     (candidate #t)                    ; (quote #t)
     (candidate #\a)                   ; (quote #\a)
     (candidate "hello")               ; (quote "hello")
     (candidate 'x)                    ; (quote x)
     (candidate '())                   ; (quote ())
     (candidate '(1 2 3))              ; (quote (1 2 3))
     (candidate '(a (b c)))            ; (quote (a (b c)))
     (not (candidate (quote if))))))     

(define unit-tests-for-is-quote?
  (lambda (candidate)
    (and
     ;; Positive cases
     (candidate '(quote 42))
     (candidate '(quote (1 2 3)))
     (candidate '(quote x))

     ;; Negative cases
     (not (candidate 'quote))
     (not (candidate '(quote)))
     (not (candidate '(quote 1 2)))
     (not (candidate 42)))))

(define unit-tests-for-is-lambda?
  (lambda (candidate)
    (and
     ;; Positive cases
     (candidate '(lambda x y))
     (candidate '(lambda () 33))
     (candidate '(lambda x (define y 3)))
     (candidate '(lambda x (display 4)))

     ;;Negative cases
     (not (candidate '(lambda)))
     (not (candidate '(lambda x)))
     (not (candidate '(lamba))))))

(unless (unit-tests-for-is-lambda? is-lambda?)
  (errorf 'unit-tests-for-is-lambda? "is-lambda does not pass unit tests"))

(define unit-tests-for-check-lambda
  (lambda (candidate)
    (and (candidate '(x y) 'x)
         (candidate '() 33)
         (candidate '(x y) 'x)
         (candidate '(x y) 'y)
         (candidate '(xs sx) 'xs)
         (candidate 'x 'x)
         (candidate 'x '(display 4))

         ;; Negative cases
         (not (candidate '(x x) 'x))
         (not (candidate '(x y z x) 'z))
         (not (candidate '(xs sx xs) 'xs)))))

(unless (unit-tests-for-check-lambda check-lambda-expression)
  (errorf 'unit-tests-for-check-lambda "check-lambda does not pass unit tests"))

(define unit-tests-for-is-let?
  (lambda (candidate)
    (and
     ;; Positive cases
     (candidate '(let ((x 1)) x))
     (candidate '(let ((x 1) (y 2)) (+ x y)))

     ;; Negative cases
     (not (candidate 'let))
     (not (candidate '(let)))
     (not (candidate '(let ((x 1) (y 2) ) (+ x y) extra)))
     (not (candidate '(let . 1))))))

(define unit-tests-for-check-let
  (lambda (candidate)
    (and
     ;; Positive cases
     (candidate '((x 1)) 'x)
     (candidate '((x 1) (y 2)) '(+ x y))

     ;; Negative cases
     (not (candidate '((x 1) (x 2)) 'x)) ; duplicate variable
     (not (candidate '((x)) 'x))         ; malformed binding
     (not (candidate '((x 1) . 2) 'x))   ; improper list of bindings

     (not (candidate '((x 1) (x 2)) 'x))    ; duplicate variable
     (not (candidate '((x)) 'x))            ; malformed binding
     (not (candidate '((x 1) . 2) 'x)))))   ; improper list of bindings

(unless (unit-tests-for-is-let? is-let?)
  (errorf 'unit-tests-for-is-let? "is-let? does not pass unit tests"))

(unless (unit-tests-for-check-let check-let)
  (errorf 'unit-tests-for-check-let "check-let does not pass unit tests"))

(define unit-tests-for-is-letstar?
  (lambda (candidate)
    (and
     ;; Positive cases
     (candidate '(let* ((x 1)) x))
     (candidate '(let* ((x 1) (y 2)) (+ x y)))

     ;; Negative cases
     (not (candidate 'let*))
     (not (candidate '(let*)))
     (not (candidate '(let* ((x 1) (y 2) ) (+ x y) extra)))
     (not (candidate '(let* . 1))))))

(define unit-tests-for-check-letstar
  (lambda (candidate)
    (and
     ;; Positive cases
     (candidate '((x 1)) 'x)
     (candidate '((x 1) (y 2)) '(+ x y))

     ;; Negative cases
     (not (candidate '((x)) 'x))            ; malformed binding
     (not (candidate '((x 1) . 2) 'x)))))   ; improper list of bindings


(unless (unit-tests-for-is-letstar? is-letstar?)
  (errorf 'unit-tests-for-is-letstar? "is-letstar? does not pass unit tests"))

(unless (unit-tests-for-check-letstar check-letstar)
  (errorf 'unit-tests-for-check-letstar "check-letstar does not pass unit tests"))

(define unit-tests-for-is-letrec?
  (lambda (candidate)
    (and
     ;; Positive cases
     (candidate '(letrec ((f (lambda (x) x))) (f 42)))
     (candidate '(letrec ((f (lambda (x) (f (- x 1))))) (f 10)))

     ;; Negative cases
     (not (candidate 'letrec))
     (not (candidate '(letrec)))
     (not (candidate '(letrec ((f (lambda (x) x))) (f 42) extra)))
     (not (candidate '(letrec . 1))))))

(define unit-tests-for-check-letrec
  (lambda (candidate)
    (and
     ;; Positive cases
     (candidate '((f (lambda (x) x))) '(f 42))
     (candidate '((fact (lambda (n) (- n 1)))) '(fact 5))
     (not (candidate '((f (lambda (x) x)) (f (lambda (y) y))) '(f 42))) ; duplicate variable
     (not (candidate '((f)) '(f 42)))                                ; malformed binding
     (not (candidate '((f x)) '(f 42)))                                 ; f binding not a lambda
     (not (candidate '((f (lambda (x) x)) . 2) '(f 42))))))             ; improper list of bindings

(unless (unit-tests-for-is-letrec? is-letrec?)
  (errorf 'unit-tests-for-is-letrec? "is-letrec? does not pass unit tests"))

(unless (unit-tests-for-check-letrec check-letrec)
  (errorf 'unit-tests-for-check-letrec "check-letrec does not pass unit tests"))


(define unit-tests-for-is-trace-lambda?
  (lambda (candidate)
    (and
     ;; Positive cases
     (candidate '(trace-lambda foo (x) x))                ; one variable in parameter list
     (candidate '(trace-lambda bar (x y) x))              ; two variable in parameter list
     (candidate '(trace-lambda baz (x) (+ x 1)))          ; the body is a expression
     (candidate '(trace-lambda courseCode () 2104))              ; empty parameter list
     (candidate '(trace-lambda foobar (a b c) (if #t a b)))  ; multiple paraameters, body is a expression

     ;; Negative cases
     (not (candidate 'trace-lambda))
     (not (candidate '(trace-lambda)))
     (not (candidate '(trace-lambda foo (+ x 1))))           ; missing params
     (not (candidate '(trace-lambda bar (x))))           ; missing body
     (not (candidate '(trace-lambda (x) x))))))          ; missing name

(unless (unit-tests-for-is-trace-lambda? is-trace-lambda?)
  (errorf 'unit-tests-for-is-trace-lambda? "is-trace-lambda? does not pass unit tests"))

(define unit-tests-for-check-trace-lambda-expression
  (lambda (candidate)
    (and
     ;; Positive cases
     (candidate 'foo '(x) '(x))                     ; one param, one body
     (candidate 'bar '() '(42))                     ; no params
     (candidate 'baz '(x y) '((+ x y)))             ; two params
     (candidate 'foobar '(a b) '((if #t a b)))      ; conditional body
     (candidate 'foo 'x '(x))                       ; params not a list

     ;; Negative cases
     (not (candidate 'foo '(1 2) '((+ 1 2))))       ; invalid params
     (not (candidate 'bar '(x y) '(1 . 2)))         ; improper body list
     (not (candidate 'baz '(x y) '()))              ; no body
     (not (candidate  42  '(x) (+ 1 2))))))            ; invalid name

(unless (unit-tests-for-check-trace-lambda-expression check-trace-lambda-expression)
  (errorf 'unit-tests-for-check-trace-lambda-expression "check-trace-lambda-expression does not pass unit tests"))

(define unit-tests-for-is-begin?
  (lambda (candidate)
    (and
     ;; Positive cases
     (candidate '(begin))
     (candidate '(begin 1))
     (candidate '(begin (+ 1 2) (* 3 4)))
     (candidate '(begin (define x 1) (set! x (+ x 1))))

     ;; Negative cases
     (not (candidate 'begin))                     ; not a list
     (not (candidate '(begins 1 2))))))              ; wrong keyword

(define unit-tests-for-check-begin-expression
  (lambda (candidate)
    (and
     ;; Positive cases
     (candidate '(1))                             ; single expression
     (candidate '(1 2 3))                         ; multiple literals
     (candidate '((if #t 1 2) (+ 3 4)))            ; compound expressions

     ;; Negative cases
     (not (candidate '(1 . 2)))                   ; improper list
     (not (candidate '(1 (lambda 1 2))))          ; malformed lambda
     (not (candidate '((if #t 1)))))))              ; malformed if

(unless (unit-tests-for-is-begin? is-begin?)
  (errorf 'unit-tests-for-is-begin? "is-begin? does not pass unit tests"))

(unless (unit-tests-for-check-begin-expression check-begin-expression)
  (errorf 'unit-tests-for-check-begin-expression "check-begin-expression does not pass unit tests"))

(define unit-tests-for-is-cond-expression?
  (lambda (candidate)
    (and 
     ;; Positive cases
     (candidate '(cond [#t 1]))
     (candidate '(cond [#t]))
     (candidate '(cond [(> x 0) 1] [else 0]))
     (candidate '(cond [(< x 0) -1] [(> x 0) 1] [else 0]))
     (candidate '(cond [test => proc] [else #f]))
     
     ;; Negative cases
     (not (candidate 'cond))
     (not (candidate '(cond)))
     (not (candidate '(case [else 0])))
     (not (candidate 42)))))

(define unit-tests-for-check-cond-expression
  (lambda (candidate)
    (and 
     ;; Valid cond expressions - single expression form
     (candidate '([#t] [else 0]))
     (candidate '([x] [else 42]))
     
     ;; Valid cond expressions - test and result
     (candidate '([#t 1] [else 0]))
     (candidate '([(> x 0) 1] [else 0]))
     (candidate '([#t 1] [else 0]))
     (candidate '([(< x 0) -1] [(> x 0) 1] [else 0]))
     
     ;; Valid cond expressions - with => 
     (candidate '([(assoc 'x alist) => cdr] [else #f]))
     (candidate '([test => proc] [else 42]))
     
     ;; Valid cond with just else
     (candidate '([else 42]))
     
     ;; Invalid cond expressions
     (not (candidate '()))  ; no clauses
     (not (candidate '([else])))  ; else with no expression
     (not (candidate '([test result1 result2])))  ; too many expressions
     (not (candidate '([test -> result])))  ; wrong arrow
     (not (candidate '([#t 1])))  ; no else clause
     (not (candidate '([else 0] [#t 1])))  ; else not at end
     (not (candidate '([test]))))))  ; no else clause at end


;;; Run the unit tests
(unless (unit-tests-for-is-cond-expression? is-cond-expression?)
  (errorf 'unit-tests-for-is-cond-expression? "is-cond-expression? does not pass unit tests"))

(unless (unit-tests-for-check-cond-expression check-cond-expression)
  (errorf 'unit-tests-for-check-cond-expression "check-cond-expression does not pass unit tests"))

(define unit-tests-for-check-program
  (lambda (candidate)
    (and
     ;; Positive cases
     (candidate '())
     (candidate '((define x 5)))
     (candidate '((define x 5) (define y (+ x 2)) (trace-lambda foo (a) (+ a x))))
     (candidate '((define x 5) (+ x 2)))
     (candidate '(1 2 3))  ; program with no definitions'
     (check-file "midterm-project.scm") ; sanity check
     
     ;; Negative cases
     (not (candidate '(define x 5))) ; not a list of toplevel forms
     (not (candidate '((define)))) ; malformed define
     (begin
       (let ([bad-program '((define x 5) 42 (define y 10))])
         (begin
           (set-cdr! (cdr bad-program) bad-program) ; make it cyclic
           (not (candidate bad-program)))))
     )))

(unless (unit-tests-for-check-program check-program)
  (errorf 'unit-tests-for-check-program "check-program does not pass unit tests"))

;;;;;;;;;;;;;;;;;;;;;;;;
;; Randomized testing:
;;;;;;;;;;;;;;;;;;;;;;;;

;; NOTE(Mashfi): This is common lisp's idiom of naming constants by surrounding
;; them with ** e.g. *constant*
(define *variable-id-upper-bound* 500)
(define *number-value-upper-bound* 100)
(define *max-string-length* 15)

;;; Constructors

(define make-variable
  (lambda (variable-number)
    (string->symbol (string-append "x" (number->string variable-number)))))

(define make-random-boolean
  (lambda ()
    (= (random 2) 0)))

(define make-if
  (lambda (test consequent alternative)
    (list 'if test consequent alternative)))

(define make-time
  (lambda (expression)
    (list 'time expression)))

(define make-and
  (lambda expressions
    (cons 'and expressions)))

(define make-or
  (lambda expressions
    (cons 'or expressions)))

(define make-begin
  (lambda (first-expression . rest)
    (cons 'begin (cons first-expression rest))))

(define make-application
  (lambda (expression . expressions) (cons expression expressions)))

(define make-let
  (lambda (bindings expression)
    (list 'let bindings expression)))

(define make-let*
  (lambda (bindings expression)
    (list 'let* bindings expression)))

(define make-letrec
  (lambda (bindings expression)
    (list 'letrec bindings expression)))

(define make-unless
  (lambda (condition alternative)
    (list 'unless condition alternative)))

(define make-quote
  (lambda (quotation)
    (list 'quote quotation)))

(define make-case
  (lambda (expression clauses else-expression)
    ;; I miss using quasiquote.
    (append (list 'case expression) clauses (list (list 'else else-expression)))))

(define make-lambda
  (lambda (parameters expression)
    (list 'lambda parameters expression)))

(define make-trace-lambda
  (lambda (name parameters expression)
    (list 'trace-lambda name parameters expression)))

(define make-define
  (lambda (variable expression)
    (list 'define variable expression)))

;;; Random terminals

(define make-random-char
  (lambda ()
    (integer->char (+ (random 26) (char->integer #\a)))))

(define make-random-string
  (lambda (len)
    (letrec ([generate (lambda (len accumulator)
                         (if (= len 0)
                             (list->string accumulator)
                             (generate (sub1 len) (cons (make-random-char) accumulator))))])
      (generate len '()))))

(define make-random-number
  (lambda (upper-bound)
    (random upper-bound)))

;; NOTE(Mashfi): Making the formal parameter names truly random seems
;; difficult, so in this case I've opted to make them follow a sequence
(define make-random-lambda-formals
  (lambda (max-length)
    (letrec ([visit (lambda (len variable-number accumulator)
                      (if (= len 0)
                          accumulator
                          (case (random 3)
                            [(0) accumulator]
                            [(1) (cons (make-variable variable-number) accumulator)]
                            [(2) (visit (sub1 len) (add1 variable-number)
					(cons (make-variable variable-number) accumulator))]
                            [else (errorf 'make-random-lambda-formals "Random number out of bounds")])))])
      ;; Assume that the upper bound is greater than max-legth + 1
      (let ([starting-variable-id (random (- *variable-id-upper-bound* max-length 1))])
        (visit max-length
               (add1 starting-variable-id)
               (case (random 2)
                 [(0) '()]
                 [(1) (make-variable starting-variable-id)]
                 [else (errorf 'make-random-lambda-formals "Random number out of bounds")]))))))

;;; Helpers

(define make-random-let-variable-list
  (lambda (len variable-upper-bound)
    (letrec ([visit (lambda (len accumulator)
                      (let ([variable-id (random variable-upper-bound)])
                        (if (= len 0)
                            accumulator
                            (if (member? variable-id accumulator)
				(visit len accumulator)
				(visit (sub1 len) (cons variable-id accumulator))))))])
      (map make-variable (visit len '())))))


(define make-random-quotation
  (lambda (max-depth max-length)
    (letrec ([make-terminal
              (lambda ()
                (case (random 7)
                  [(0) (make-random-number *number-value-upper-bound*)]
                  [(1) (make-random-boolean)]
                  [(2) (make-random-char)]
                  [(3) (make-random-string (random *max-string-length*))]
                  [(4) (make-variable (random *variable-id-upper-bound*))]
                  [(5) (list-ref keyword-list (random (length keyword-list)))]
                  [(6) '()]
                  [else (errorf 'make-random-quotation "Random number out of bounds")]))]
             [make-quotation
              (lambda (len depth accumulator)
                (if (= len 0)
                    accumulator
                    (make-quotation (sub1 len) depth (cons (generate (sub1 depth)) accumulator))))]
             [generate
              (lambda (depth)
                (if (= depth 0)
                    (make-terminal)
                    (make-quotation (random max-length) (sub1 depth) (make-terminal))))])
      (generate max-depth))))

;;; Expression and program generators

(define make-random-scheme-expression
  (lambda (max-depth max-length)
    (letrec ([make-terminal
              (lambda ()
                (case (random 5)
                  [(0) (make-random-number *number-value-upper-bound*)]
                  [(1) (make-random-boolean)]
                  [(2) (make-random-char)]
                  [(3) (make-random-string (random *max-string-length*))]
                  [(4) (make-variable (random *variable-id-upper-bound*))]
                  [else (errorf 'make-random-scheme-expression "Random number out of bounds")]))]
             [make-any-expression
              (lambda (depth)
                (case (random 15)
                  [(00) (make-terminal)]
                  [(01) (make-time (generate (sub1 depth)))]
                  [(02) (make-if (generate (sub1 depth)) (generate (sub1 depth)) (generate (sub1 depth)))]
                  [(03) (apply make-and (generate-list (random max-length) (sub1 depth)))]
                  [(04) (apply make-or (generate-list (random max-length) (sub1 depth)))]
                  [(05) (let ([case-length (random (sub1 max-length))])
                          (make-case (generate (sub1 depth))
                                     (zip (build-list case-length
                                                      (lambda ()
							(build-list
                                                         (random max-length)
                                                         (lambda ()
                                                           (make-random-quotation (sub1 depth) max-length)))))
                                          (generate-list case-length (sub1 depth)))
                                     (generate (sub1 depth))))]
                  [(06) (let ([bindings-length (random max-length)])
                          (make-let (zip (make-random-let-variable-list
                                          bindings-length
                                          *variable-id-upper-bound*)
                                         (generate-list bindings-length (sub1 depth)))
                                    (generate (sub1 depth))))]
                  [(07) (let ([bindings-length (random max-length)])
                          (make-let* (zip (build-list
                                           bindings-length
                                           (lambda () (make-variable (random *variable-id-upper-bound*))))
                                          (generate-list bindings-length (sub1 depth)))
                                     (generate (sub1 depth))))]
                  [(08) (let ([bindings-length (random max-length)])
                          (make-letrec
                           (zip (make-random-let-variable-list
                                 bindings-length
                                 *variable-id-upper-bound*)
                                (build-list
                                 bindings-length
                                 (lambda ()
                                   (case (random 2)
                                     [(0) (make-lambda (make-random-lambda-formals max-length)
                                                       (generate (sub1 depth)))]
                                     [(1) (make-trace-lambda
                                           (make-variable *variable-id-upper-bound*)
                                           (make-random-lambda-formals max-length)
                                           (generate (sub1 depth)))]
                                     [else (errorf 'make-any-expression-letrec "Random number out of bounds")]))))
                           (generate (sub1 depth))))]
                  [(09) (apply make-begin (generate (sub1 depth))
                               (generate-list (random (sub1 max-length)) (sub1 depth)))]
                  [(10) (make-unless (generate (sub1 depth)) (generate (sub1 depth)))]
                  [(11) (make-quote (make-random-quotation (sub1 depth) max-length))]
                  [(12) (make-lambda (make-random-lambda-formals max-length)
                                     (generate (sub1 depth)))]
                  [(13) (make-trace-lambda (make-variable *variable-id-upper-bound*)
                                           (make-random-lambda-formals max-length)
                                           (generate (sub1 depth)))]
                  [(14) (apply make-application (generate (sub1 depth))
                               (generate-list (random max-length) (sub1 depth)))]
                  [else (errorf 'make-random-scheme-expression "Random number out of bounds")]))]
             [generate
              (lambda (depth)
                (if (= depth 0)
                    (make-terminal)
                    (make-any-expression depth)))]
             [generate-list
              (lambda (len depth)
                (build-list
                 len
                 (lambda () (generate depth))))])
      (generate max-depth))))


(define make-random-scheme-program
  (lambda (number-of-top-level-forms max-depth max-expression-length)
    (letrec ([visit
              (lambda (len accumulator)
                (if (= len 0)
                    accumulator
                    (let ([next-form (case (random 2)
                                       [(0) (make-define
                                             (make-variable (random *variable-id-upper-bound*))
                                             (make-random-scheme-expression
                                              (sub1 max-depth)
                                              max-expression-length))]
                                       [(1) (make-random-scheme-expression
                                             max-depth
                                             max-expression-length)]
                                       [else (errorf 'make-random-scheme-program "Random number out of bounds")])])
                      (visit (sub1 len) (cons next-form accumulator)))))])
      (visit number-of-top-level-forms '()))))

(define test-make-random-scheme-program
  (lambda (number-of-iterations max-top-level-forms max-depth max-expression-length)
    (letrec ([repeat (lambda (n)
                       (or (= n 0)
                           (let ([program (make-random-scheme-program
                                           (random max-top-level-forms)
                                           max-depth
                                           max-expression-length)])
                             (begin
                               (unless check-silently
                                 (printf "Checking program: ~s\n" program))
                               (let ([current-result (check-program program)])
                                 (begin
                                   (unless (and (not current-result) (not check-silently))
                                     (printf "Passed\n"))
                                   (and current-result (repeat (sub1 n)))))))))])
      (if (and (integer? number-of-iterations) (positive? number-of-iterations))
          (if (and (integer? max-depth) (positive? max-depth))
              (repeat number-of-iterations)
              (errorf 'test-make-random-scheme-program
                      "max-depth is not a positive number: ~s"
                      max-depth))
          (errorf 'test-make-random-scheme-program
                  "number-of-iterations is not a positive number: ~s"
                  number-of-iterations)))))

(unless (test-make-random-scheme-program 100 5 5 3)
  (errorf 'test-make-random-scheme-program "does not pass random tests"))

;;; end of midterm-project.scm

"midterm-project.scm"
