"cptypes.ss"
;;; cptypes.ss
;;; Copyright 1984-2017 Cisco Systems, Inc.
;;; 
;;; Licensed under the Apache License, Version 2.0 (the "License");
;;; you may not use this file except in compliance with the License.
;;; You may obtain a copy of the License at
;;; 
;;; http://www.apache.org/licenses/LICENSE-2.0
;;; 
;;; Unless required by applicable law or agreed to in writing, software
;;; distributed under the License is distributed on an "AS IS" BASIS,
;;; WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
;;; See the License for the specific language governing permissions and
;;; limitations under the License.

#|
Notes:
 - (cptypes ir ctxt types) -> (values ir ret types t-types f-types)
   + arguments
     ir: expression to be optimized
     ctxt: 'effect 'test 'value 'tail
     types: an immutable dictionary (currently an intmap).
            The dictionary connects the counter of a prelex with the types
            discovered previously.
            (fxmap ([prelex-counter x] . 'pair)
                   ([prelex-counter y] . 'vector)
                   ([prelex-counter z] . `(quote 0)))
     plxc: an opaque object that must be passed around (it is actually
           a (mutable) box with a counter for numbering the prelex)
   + results
     ir: the optimized expression
     ret: type of the result of the expression
     types: like the types in the argument, with the addition of the types
            discover during the optimization of the expression
     t-types: types to be used in case the expression is not #f, to be used in
              the "then" branch of an if.
              This is usually only filled in a text context.
              It may be #f, and in this case the `if` clause will use the value
              of types as a replacement.
              (Also the clauses for `let[rec/*]` handle the #f case specialy.)
     f-types: idem for the "else" branch. (if x (something) <here x is #f>)


 - The possible types are defined and explained in cptypes-lattice.ss

 - Primitives are marked as procedures, without distinction.
 - Most of the time I'm using eq? and eqv? as if they were equivalent.
   I assume that the differences are hidden by unspecified behavior.

 - The result of predicate-union may be bigger than the actual union. 
 - The result of predicate-intersect is exact for now, but it may change in the future.
   In that case it's necesary to ensure that the order of the arguments is correct
   to make decreasing sequences of predicates.

|#

  
(define $cptypes)
(let ()
  (import (nanopass))
  (include "base-lang.ss")
  (include "fxmap.ss")
  (include "cptypes-lattice.ss")
  (import cptypes-lattice)

  (define (prelex-counter x plxc)
    (or (prelex-operand x)
        (let ([c (unbox plxc)])
          (set-box! plxc (fx+ c 1))
          (prelex-operand-set! x c)
          c)))

  (with-output-language (Lsrc Expr)

    (module (simple?)  ; Simplified version copied from cp0. TODO: copy the rest.
      (define default-fuel 5)
      (define (simple? e)
        (sp? e default-fuel))
      (define (sp? e fuel)
        (and (fx> fuel 0)
             (let ([fuel (fx- fuel 1)])
               (nanopass-case (Lsrc Expr) e
                 [(quote ,d) #t]
                 [(if ,e1 ,e2 ,e3)
                   ; useful to recognize the expansion of `not`
                   (and (sp? e1 fuel) (sp? e2 fuel) (sp? e3 fuel))]
                 [(ref ,maybe-src ,x) #t]
                 [(case-lambda ,preinfo ,cl* ...) #t]
                 [,pr #t]
                 [(moi) #t]
                 [(record-type ,rtd ,e) (sp? e fuel)]
                 [else #f]
                 #;[else ($oops who "unrecognized record ~s" e)])))))

    ;; Unlike `single-valued?` in cp0, the result is always #t for aborting operations
    (module (single-valued?)
      (define default-fuel 5)
      (define (single-valued? e)
        (sv? e default-fuel))
      (define (sv? e fuel)
        (and (fx> fuel 0)
             (let ([fuel (fx- fuel 1)])
               (nanopass-case (Lsrc Expr) e
                 [(quote ,d) #t]
                 [(seq ,e1 ,e2)
                  (sv? e2 fuel)]
                 [(if ,e1 ,e2, e3)
                  (and (sv? e2 fuel)
                       (sv? e3 fuel))]
                 [(call ,preinfo ,e0 ,e* ...)
                  (guard (preinfo-call-single-valued? preinfo))
                  #t]
                 [(call ,preinfo ,pr ,e* ...)
                  (let ([flags (primref-flags pr)])
                    (or (all-set? (prim-mask abort-op) flags)
                        (all-set? (prim-mask single-valued) flags)))]
                 [(call ,preinfo1 (case-lambda ,preinfo2 (clause (,x* ...) ,interface ,body)) ,e*  ...) ; let-like expressions
                  (guard (fx= interface (length e*)))
                  (sv? body fuel)]
                 [(call ,preinfo (foreign (,conv* ...) ,name ,e (,arg-type* ...) ,result-type) ,e* ...) #t]
                 [(letrec ((,x* ,e*) ...) ,body)
                  (sv? body fuel)]
                 [(letrec* ((,x* ,e*) ...) ,body)
                  (sv? body fuel)]
                 [(ref ,maybe-src ,x) #t]
                 [(case-lambda ,preinfo ,cl* ...) #t]
                 [(set! ,maybe-src ,x ,e) #t]
                 [(immutable-list (,e* ...) ,e) #t]
                 [(immutable-vector (,e* ...) ,e) #t]
                 [,pr #t]
                 [(record-cd ,rcd ,rtd-expr ,e) #t]
                 [(record-ref ,rtd ,type ,index ,e) #t]
                 [(record-set! ,rtd ,type ,index ,e1 ,e2) #t]
                 [(foreign (,conv* ...) ,name ,e (,arg-type* ...) ,result-type) #t]
                 [(record-type ,rtd ,e) #t]
                 [(record ,rtd ,rtd-expr ,e* ...) #t]
                 [(pariah) #t]
                 [(profile ,src) #t]
                 [(moi) #t]
                 [(fcallable (,conv* ...) ,e (,arg-type* ...) ,result-type) #t]
                 [else #f]))))
    )

    ;; Check that the expression will never raise an error in the tail position
    (module (safe-tail?)
      (define default-fuel 5)
      (define (safe-tail? e)
        (st? e default-fuel))
      (define (st? e fuel)
        (and (fx> fuel 0)
             (let ([fuel (fx- fuel 1)])
               (nanopass-case (Lsrc Expr) e
                 [(quote ,d) #t]
                 [(seq ,e1 ,e2)
                  (st? e2 fuel)]
                 [(if ,e1 ,e2, e3)
                  (and (st? e2 fuel)
                       (st? e3 fuel))]
                 [(call ,preinfo ,pr ,e* ...)
                  (let ([flags (primref-flags pr)])
                    (and (if (all-set? (prim-mask unsafe) flags)
                             (all-set? (prim-mask discard) flags)
                             (all-set? (prim-mask (or discard unrestricted)) flags))
                         (arity-okay? (primref-arity pr) (length e*))))]
                 [(call ,preinfo1 (case-lambda ,preinfo2 (clause (,x* ...) ,interface ,body)) ,e*  ...) ; let-like expressions
                  (guard (fx= interface (length e*)))
                  (st? body fuel)]
                 [(ref ,maybe-src ,x) #t]
                 [(case-lambda ,preinfo ,cl* ...) #t]
                 [(set! ,maybe-src ,x ,e) #t]
                 [(immutable-list (,e* ...) ,e) #t]
                 [(immutable-vector (,e* ...) ,e) #t]
                 [,pr #t]
                 [(record-type ,rtd ,e) #t]
                 [(record ,rtd ,rtd-expr ,e* ...) #t]
                 [(pariah) #t]
                 [(profile ,src) #t]
                 [(moi) #t]
                 [else #f]))))
    )

    ; Reprocess expression when it is changed from a 'value or 'test context
    ; to a 'effect context, in a reduction like (pair? x) => (begin x #t)
    ; Assume that cptypes has already analyzed the expression.
    (module (drop)
      (define default-fuel 5)
      (define (drop ir)
        (dr ir default-fuel))
      (define-pass dr : Lsrc (ir fuel) -> Lsrc ()
        (Expr : Expr (ir fuel) -> Expr ()
          [(quote ,d)
           void-rec]
          [(ref ,maybe-src ,x)
           void-rec]
          [(seq ,e1 ,[dr : e2 fuel -> e2])
           (make-seq/no-drop 'effect e1 e2)]
          [(if ,e1 ,[dr : e2 fuel -> e2] ,[dr : e3 fuel -> e3])
           (cond
             [(eq? e2 e3)
              (make-1seq 'effect e1 e2)]
             [else
              `(if ,e1 ,e2 ,e3)])]
          [(case-lambda ,preinfo ,cl* ...)
           void-rec]
          [(call ,preinfo ,pr ,e)
           (guard (eq? (primref-name pr) '$value))
           (cond
             [(single-valued? e)
              (make-seq 'effect e void-rec)]
             [else ir])]
          [(call ,preinfo ,pr ,e* ...)
           (let ([flags (primref-flags pr)])
             (cond
               [(and (if (all-set? (prim-mask unsafe) flags)
                         (all-set? (prim-mask discard) flags)
                         (all-set? (prim-mask (or discard unrestricted)) flags))
                     (arity-okay? (primref-arity pr) (length e*))
                  (make-1seq 'effect (make-1seq* 'effect e*) void-rec))]
               [else
                ir]))]
          [(call ,preinfo1 (case-lambda ,preinfo2 (clause (,x* ...) ,interface ,body)) ,e*  ...) ; let-like expressions
           (guard (fx= interface (length e*)))
           (let ([body (dr body fuel)])
             (if (eq? body void-rec)
                 (make-1seq 'effect (make-1seq* 'effect e*) void-rec)
                 `(call ,preinfo1 (case-lambda ,preinfo2 (clause (,x* ...) ,interface ,body)) ,e*  ...)))]
          [(letrec ((,x* ,e*) ...) ,[dr : body fuel -> body])
           `(letrec ([,x* ,e*] ...) ,body)]
          [(letrec* ((,x* ,e*) ...) ,[dr : body fuel -> body])
           `(letrec* ([,x* ,e*] ...) ,body)]
          [,pr
           void-rec]
          [(foreign (,conv* ...) ,name ,e (,arg-type* ...) ,result-type)
           (make-1seq 'effect e void-rec)]
          [(fcallable (,conv* ...) ,e (,arg-type* ...) ,result-type)
           (make-1seq 'effect e void-rec)]
          [(record ,rtd ,rtd-expr ,e* ...)
           (make-1seq* 'effect (cons rtd-expr e*))]
          [(record-ref ,rtd ,type ,index ,e)
           (make-1seq 'effect e void-rec)]
          [(record-type ,rtd ,e)
           (make-1seq 'effect e void-rec)]
          [(record-cd ,rcd ,rtd-expr ,e)
           (make-1seq 'effect rtd-expr e void-rec)]
          [(immutable-list (,e* ...) ,e)
           (make-1seq 'effect (make-1seq* 'effect e*) e void-rec)]
          [(immutable-vector (,e* ...) ,e)
           (make-1seq 'effect (make-1seq* 'effect e*) e void-rec)]
          [(moi) void-rec]
          [else ir]
          #;[else ($oops who "unrecognized record ~s" ir)])
    
       ; body of dr
       (if (fx> fuel 0)
           (Expr ir (fx- fuel 1))
           ir)
      )
    )

    (define (unsafe-unreachable? ir)
      (nanopass-case (Lsrc Expr) ir
        [(call ,preinfo ,pr)
         (guard (and (eq? (primref-name pr) 'assert-unreachable)
                     (all-set? (prim-mask unsafe) (primref-flags pr))))
         #t]
        [else #f]))

    (define make-seq
      ; ensures that the right subtree of the output seq is not a seq if the
      ; last argument is similarly constrained, to facilitate result-exp
      (case-lambda
        [(ctxt e1 e2)
         (make-seq/no-drop ctxt (drop e1) e2)]
        [(ctxt e1 e2 e3)
         (make-seq ctxt (make-seq 'effect e1 e2) e3)]))

    (define make-seq/no-drop
      ; like make-seq, but don't call drop on the not-last arguments to avoid
      ; quadratic runtime in some cases when it is known that can't be removed
      (case-lambda
        [(ctxt e1 e2)
         (if (simple? e1)
               e2
               (if (and (eq? ctxt 'effect) (simple? e2))
                   e1
                   (nanopass-case (Lsrc Expr) e2
                     [(seq ,e21 ,e22) `(seq (seq ,e1 ,e21) ,e22)]
                     [else `(seq ,e1 ,e2)])))]
        [(ctxt e1 e2 e3)
         (make-seq/no-drop ctxt (make-seq/no-drop 'effect e1 e2) e3)]))

    (define make-1seq
      ; like `make-seq`, but preserves the requirement that all
      ; the arguments are single-valued
      (case-lambda
        [(ctxt e1 e2)
         (make-seq ctxt (ensure-single-value e1 #f)
                        (ensure-single-value e2 #f))]
        [(ctxt e1 e2 e3)
         (make-1seq ctxt (make-1seq 'effect e1 e2) e3)]))

    (define ensure-single-value
      ; the second argument is the ret-type of the expression in case it is known
      (case-lambda
        [(e1) (ensure-single-value e1 #f)]
        [(e1 ret)
         (if (or ret (single-valued? e1))
             e1
             `(call ,(make-preinfo-call) ,(lookup-primref 3 '$value) ,e1))]))

    (define (make-seq* ctxt e*)
      ; requires at least one operand, unless for effect
      (cond
        [(null? e*)
         (if (eq? ctxt 'effect)
             void-rec
             ($oops make-seq "empty operand list"))]
        [else
         (let loop ([e1 (car e*)] [e* (cdr e*)])
           (if (null? e*)
               e1
               (make-seq ctxt e1
                              (loop (car e*) (cdr e*)))))]))

    (define (make-1seq* ctxt e*)
      ; requires at least one operand, unless for effect
      ; the last one must be single valued too.
      (cond
        [(null? e*)
         (if (eq? ctxt 'effect)
             void-rec
             ($oops make-1seq "empty operand list"))]
        [else
         (let loop ([e1 (car e*)] [e* (cdr e*)])
           (if (null? e*)
               (ensure-single-value e1 #f)
               (make-seq ctxt (ensure-single-value e1 #f)
                              (loop (car e*) (cdr e*)))))]))

    (define (prepare-let e* r*) ; ==> (before* var* e* ref*)
      ; The arguments e* and r* must have the same length.
      ; In the results:
      ;   before*, var* and e* may be shorter than the arguments.
      ;   var* and e* have the same length.
      ;   ref* has the same length as the arguments.
      ;        It may be a mix of: references to the new variables
      ;                            references to variables in the context
      ;                            propagated constants
      (let loop ([rev-rbefore* '()] [rev-rvar* '()] [rev-re* '()] [rev-rref* '()]
                 [e* e*] [r* r*])
        (cond
          [(and (null? e*) (null? r*))
           (values (reverse rev-rbefore*) (reverse rev-rvar*) (reverse rev-re*) (reverse rev-rref*))]
          [(check-constant-is? (car r*))
           (loop (cons (car e*) rev-rbefore*) rev-rvar* rev-re* (cons (car r*) rev-rref*)
                 (cdr e*) (cdr r*))]
          [(try-ref->prelex/not-assigned (car e*))
           => (lambda (v)
                (set-prelex-multiply-referenced! v #t) ; just in case it was singly referenced
                (loop rev-rbefore* rev-rvar* rev-re* (cons (car e*) rev-rref*)
                      (cdr e*) (cdr r*)))]
          [else
           (let ([v (make-temp-prelex #t)])
             (loop rev-rbefore* (cons v rev-rvar*) (cons (car e*) rev-re*) (cons (build-ref v) rev-rref*)
                   (cdr e*) (cdr r*)))])))

    (define (build-let ctxt e* r* body-k)
      (let-values ([(before* var* val* e*) (prepare-let e* r*)])
        (let ([body (body-k e*)])
          (make-seq ctxt (make-1seq* 'effect before*)
            (if (null? var*)
              body
              `(call ,(make-preinfo-call) ,(build-lambda var* body) ,val* ...))))))

    (define (build-let1 ctxt e r body-k)
      (build-let ctxt (list e) (list r) (lambda (e*) (body-k (car e*)))))

    (define build-lambda
      (case-lambda
        [(ids body) (build-lambda (make-preinfo-lambda) ids body)]
        [(preinfo ids body) `(case-lambda ,preinfo (clause (,ids ...) ,(length ids) ,body))]))

    (define (make-temp-prelex multiply-referenced?) ; returns an unassigned temporary
      (let ([t (make-prelex*)])
        (when multiply-referenced?
          (set-prelex-multiply-referenced! t #t))
        (set-prelex-referenced! t #t)
        t))

    (define (build-ref x)
      `(ref #f ,x))

    (define (try-ref->prelex/not-assigned v)
      (and (Lsrc? v)
           (nanopass-case (Lsrc Expr) v
             [(ref ,maybe-src ,x) (and (not (prelex-assigned x)) x)]
             [else #f])))

    (define (real-expr->flonum-expr x r plxc)
      ; Transform 0 into 0.0 as usual
      ; Assume (predicate-implies r real-pred)
      (cond
        [(and (Lsrc? r)
              (nanopass-case (Lsrc Expr) r
                [(quote ,d) d]
                [else #f])) =>
         (lambda (d) (make-1seq 'value x `(quote ,(real->flonum d))))]
        [(predicate-implies? r flonum-pred)
         x]
        [else
         (let-values ([(ir ret ntypes ttypes ftypes)
                       (fold-call/primref/shallow (make-preinfo-call) (lookup-primref 3 'real->flonum) (list x) flonum-pred (list r) 'value pred-env-empty pred-env-empty plxc)])
           ir)]))

    (define (real-expr->flonum-expr/- x r plxc)
      ; Transform 0 into -0.0 instead of 0.0
      ; Assume (predicate-implies r real-pred)
      (cond
        [(and (Lsrc? r)
              (nanopass-case (Lsrc Expr) r
                [(quote ,d) d]
                [else #f])) =>
         (lambda (d) (make-1seq 'value x `(quote ,(if (eqv? d 0) -0.0 (real->flonum d)))))]
        [(predicate-implies? r flonum-pred)
         x]
        [(predicate-disjoint? r `(quote 0))
         (let-values ([(ir ret ntypes ttypes ftypes)
                       (fold-call/primref/shallow (make-preinfo-call) (lookup-primref 3 'real->flonum) (list x) flonum-pred (list r) 'value pred-env-empty pred-env-empty plxc)])
           ir)]
        [else
         (build-let1 'value x r
           (lambda (x)
             `(if (call ,(make-preinfo-call) ,(lookup-primref 3 'eqv?) ,x (quote 0))
                  (quote -0.0)
                  ,(let-values ([(ir ret ntypes ttypes ftypes)
                                 (fold-call/primref/shallow (make-preinfo-call) (lookup-primref 3 'real->flonum) (list x) flonum-pred (list (predicate-substract r `(quote 0))) 'value pred-env-empty pred-env-empty plxc)])
                     ir))))]))

    (define (filter/head+rest pred? l)
      ; (filter/head+rest odd? '(1 3 2 5 4 6))
      ; ==> (values '(1 3) '(2 5 4 6))
      (let loop ([l l] [rev-head '()])
        (if (or (null? l) (not (pred? (car l))))
            (values (reverse rev-head) l)
            (loop (cdr l) (cons (car l) rev-head)))))
  )

  (module (pred-env-empty pred-env-bottom
           pred-env-add pred-env-add/not pred-env-remove/base pred-env-lookup
           pred-env-intersect/base pred-env-union/super-base
           pred-env-rebase
           predicate-intersect predicate-union)
    (import fxmap)
    (import cptypes-lattice)
    
    ; a fake fxmap that is full of 'bottom
    (define-record-type $bottom
      (nongenerative #{$bottom koj7zosgebxioicmj4lgopip0-0})
      (sealed #t))

    (define bottom-fxmap (make-$bottom))

    (define pred-env-empty empty-fxmap)

    (define pred-env-bottom bottom-fxmap)

    (define (pred-env-add/key types key pred)
      (cond
        [(and pred
              (not (predicate-is-ptr? pred)) ; filter 'ptr to reduce the size
              (not (eq? types bottom-fxmap)))
         (let ([old (fxmap-ref types key #f)])
           (cond
             [(not old)
              (fxmap-set types key pred)]
             [else (let ([new (predicate-intersect old pred)])
                     (cond
                       [(eq? new old) types]
                       [(eq? new 'bottom) bottom-fxmap]
                       [else (fxmap-set types key new)]))]))]
        [else
         types]))

    (define (pred-env-add/not/key types key pred)
      (cond
        [(and pred
              (not (eq? pred 'bottom))
              (not (eq? types bottom-fxmap)))
         (let* ([old (fxmap-ref types key ptr-pred)]
                [new (predicate-substract old pred)])
           (cond
             [(eq? new old) types]
             [(eq? new 'bottom) bottom-fxmap]
             [else (fxmap-set types key new)]))]
        [else
         types]))

    (define (pred-env-add types x pred plxc)
      (cond
        [(and x (not (prelex-assigned x)))
         (pred-env-add/key types (prelex-counter x plxc) pred)]
        [else types]))

    (define (pred-env-add/not types x pred plxc)
      (cond
        [(and x (not (prelex-assigned x)))
         (pred-env-add/not/key types (prelex-counter x plxc) pred)]
        [else types]))

    ; When types is bottom-fxmap, the "association" is not removed
    (define (pred-env-remove/base types x base plxc)
      (cond
        [(eq? types bottom-fxmap)
         bottom-fxmap]
        [else
         (fxmap-remove/base types (prelex-counter x plxc) base)]))

    (define (pred-env-lookup types x plxc)
      (cond
        [(eq? types bottom-fxmap)
         'bottom]
        [else
         (and (not (prelex-assigned x))
              (fxmap-ref types (prelex-counter x plxc) #f))]))

    ; This is conceptually the intersection of the types in `types` and `from`
    ; but since 'ptr is not stored to save space and time, the implementation
    ; looks like an union of the fxmaps.
    ; [missing 'ptr] _and_ 'vector -> 'vector
    ; 'box _and_ 'vector -> 'bottom
    ; 'number _and_ 'flonum -> 'flonum
    (define (pred-env-intersect/base types from base)
      (cond
        [(or (eq? types bottom-fxmap)
             (eq? from bottom-fxmap))
         bottom-fxmap]
        [(fx> (fxmap-changes from) (fxmap-changes types))
         ;TODO: don't swap the order in case the result of predicate-intersect is not exact.
         (pred-env-intersect/base from types base)]
        [else
        (let ([ret types])
          (fxmap-for-each/diff (lambda (key x y)
                                 (let ([z (fxmap-ref types key #f)])
                                   ;x-> from
                                   ;y-> base
                                   ;z-> types
                                   (set! ret (pred-env-add/key ret key (predicate-intersect x z)))))
                               (lambda (key x)
                                 (set! ret (pred-env-add/key ret key x)))
                               (lambda (key x)
                                 ($impoops 'pred-env-intersect/base "unexpected value ~s in base environment ~s" x base))
                               from
                               base)
           ret)]))

    ; This is conceptually the union of the types in `types` and `from`
    ; but since 'ptr is not stored to save space and time, the implementation
    ; looks like an intersection of the fxmaps.
    ; [missing 'ptr] _or_ 'vector -> [missing 'ptr]
    ; 'box _or_ 'boolean -> [missing 'ptr]
    ; 'number _or_ 'flonum -> 'number
    ; *Internals auxilary function. Does not check bottom-fxmap.*
    (define ($pred-env-union/from from base types new-base)
      ; Calculate the union of types and from, and intersect it with new-base
      ; Iterate over the difference of from and base.
      (let ([ret new-base])
        (fxmap-for-each/diff (lambda (key x y)
                               (let ([z (fxmap-ref types key #f)])
                                 ;x-> from
                                 ;y-> base
                                 ;z-> types
                                 (set! ret (pred-env-add/key ret key (predicate-union x z)))))
                             (lambda (key x)
                               (let ([z (fxmap-ref types key #f)])
                                 ;x-> from
                                 ;z-> types
                                 (set! ret (pred-env-add/key ret key (predicate-union x z)))))
                             (lambda (key x)
                               ($impoops 'pred-env-union/from "unexpected value ~s in base environment ~s" x base))
                             from
                             base)
          ret))

    (define (pred-env-union/super-base types types/b
                                       from from/b
                                       base
                                       new-base)
      ; Calculate the union of types and from, and intersect it with new-base
      ; Use the intermediate bases types/b and from/b to minimize the amount
      ; of operations required.
      ; In particular, base should be the base of types/b, from/b and new-base.
      (cond
        [(eq? new-base bottom-fxmap)
         bottom-fxmap]
        [(eq? types bottom-fxmap)
         (pred-env-rebase from base new-base)]
        [(eq? from bottom-fxmap)
         (pred-env-rebase types base new-base)]
        [else
         (let ([size-types (fx- (fxmap-changes types) (fxmap-changes base))]
               [size-from (fx- (fxmap-changes from) (fxmap-changes base))]
               [size-new (fx+ (fx- (fxmap-changes types) (fxmap-changes types/b))
                              (fx- (fxmap-changes from) (fxmap-changes from/b)))])
           (cond
             [(and (fx<= size-types size-from) (fx<= size-types size-new))
              ($pred-env-union/from types base from new-base)]
             [(fx<= size-from size-new)
              ($pred-env-union/from from base types new-base)]
             [else
              (let ([temp ($pred-env-union/from from from/b types new-base)])
                ; temp is never bottom-fxmap here
                ($pred-env-union/from types types/b from temp))]))]))

    (define (pred-env-rebase types base new-base)
      (cond
        [(or (eq? types bottom-fxmap)
             (eq? new-base bottom-fxmap))
         bottom-fxmap]
        [else
         (let ([ret types])
           (fxmap-for-each/diff (lambda (key x y)
                                  (let ([z (fxmap-ref types key #f)])
                                    ;x-> new-base
                                    ;y-> base
                                    ;z-> types
                                    (if (eq? x z)
                                        (set! ret (fxmap-reset/base ret key new-base))
                                        (set! ret (fxmap-advance/base ret key new-base)))))
                                (lambda (key x)
                                  (let ([z (fxmap-ref types key #f)])
                                    ;x-> new-base
                                    ;z-> types
                                    (if (eq? x z)
                                        (set! ret (fxmap-reset/base ret key new-base))
                                        (set! ret (fxmap-advance/base ret key new-base)))))
                                (lambda (key x)
                                  ($impoops 'pred-env-rebase "unexpected value ~s in base environment ~s" x base))
                                new-base
                                base)
           ret)]))
 )

  (define (pred-env-add/ref types r pred plxc)
    (nanopass-case (Lsrc Expr) r
      [(ref ,maybe-src ,x)
       (pred-env-add types x pred plxc)]
      [else types]))

  (define (pred-env-add/not/ref types r pred plxc)
    (nanopass-case (Lsrc Expr) r
      [(ref ,maybe-src ,x)
       (pred-env-add/not types x pred plxc)]
      [else types]))

  ;copied from cp0.ss
  (define (arity-okay? arity n)
    (or (not arity) ; presumably system routine w/no recorded arity
        (ormap
          (lambda (a)
            (or (fx= n a)
                (and (fx< a 0) (fx>= n (fx- -1 a)))))
          arity)))

  ;copied from cp0.ss
  (define okay-to-copy?
    (lambda (obj)
      ; okay to copy obj if (eq? (faslin (faslout x)) x) => #t or (in the case of numbers and characters)
      ; the value of (eq? x x) is unspecified
      (or (and (symbol? obj) (not (uninterned-symbol? obj)))
          (number? obj)
          (char? obj)
          (boolean? obj)
          (null? obj)
          (eqv? obj "")
          (eqv? obj (string->immutable-string ""))
          (eqv? obj '#())
          (eqv? obj (vector->immutable-vector '#()))
          (eqv? obj '#vu8())
          (eqv? obj (bytevector->immutable-bytevector '#vu8()))
          (eqv? obj '#vfx())
          ; no null-immutable-fxvector
          (eqv? obj '#vfl())
          ; no null-immutable-flvector
          (eq? obj (void))
          (eof-object? obj)
          (bwp-object? obj)
          (eq? obj '#6=#6#)
          ($unbound-object? obj)
          (record-type-descriptor? obj)))) ;removed in datum->predicate

  (define (datum->predicate d ir)
    (cond
      [(#3%$record? d) '$record] ;check first to avoid double representation of rtd
      [(okay-to-copy? d) ir]
      [(list? d) list-pair-pred] ; quoted list should not be modified.
      [(pair? d) pair-pred]
      [(box? d) box-pred]
      [(vector? d) vector*-pred]
      [(string? d) string*-pred]
      [(bytevector? d) bytevector*-pred]
      [(fxvector? d) fxvector*-pred]
      [(flvector? d) flvector*-pred]
      [else #f]))

  (define (rtd->record-predicate rtd extend?)
    (cond
      [(Lsrc? rtd)
       (nanopass-case (Lsrc Expr) rtd
         [(quote ,d)
          (guard (record-type-descriptor? d))
          (make-pred-$record/rtd d)]
         [(ref ,maybe-src ,x)
          (guard (not (prelex-assigned x)))
          (make-pred-$record/ref x #f)]
         [(record-type ,rtd (ref ,maybe-src ,x))
          (guard (not (prelex-assigned x)))
          (make-pred-$record/ref x rtd)]
         [(record-type ,rtd ,e)
          (rtd->record-predicate e extend?)]
         [else (if (not extend?) 'bottom '$record)])]
      [else (if (not extend?) 'bottom '$record)]))

  (define check-constant-is?
    (case-lambda
      [(x)
       (and (Lsrc? x)
            (nanopass-case (Lsrc Expr) x
              [(quote ,d) #t]
              [else #f]))]
      [(x pred?)
       (and (Lsrc? x)
            (nanopass-case (Lsrc Expr) x
              [(quote ,d) (pred? d)]
              [else #f]))]))

  (define (primref->result-predicate pr arity)
    (define parameterlike? box?)
    (define parameterlike-type unbox)
    (let ([type ($sgetprop (primref-name pr) '*result-type* #f)])
      (and type
           (cond
             [(parameterlike? type)
              (cond
                [(not arity) ; unknown
                 (predicate-union void-rec 
                                  (primref-name/nqm->predicate (parameterlike-type type) #t))]
                [(fx= arity 0)
                 (primref-name/nqm->predicate (parameterlike-type type) #t)]
                [else
                 void-rec])]
             [else
              (primref-name/nqm->predicate type #t)]))))

  (define (primref->argument-predicate pr pos arity extend?)
    (let ([arguments-type ($sgetprop (primref-name pr) '*arguments-type* #f)])
      (and arguments-type
           (cond
             [(fx< pos (vector-length arguments-type))
              (primref-name/nqm->predicate (vector-ref arguments-type pos) extend?)]
             [(not arity)
              #f]
             [(fx< pos (fx- arity 1))
              (let ([rest ($sgetprop (primref-name pr) '*rest-type* #f)])
                (primref-name/nqm->predicate rest extend?))]
             [else
              (let ([last ($sgetprop (primref-name pr) '*last-type* #f)])
                (cond
                  [last
                   (primref-name/nqm->predicate last extend?)]
                  [else
                   (let ([rest ($sgetprop (primref-name pr) '*rest-type* #f)])
                     (primref-name/nqm->predicate rest extend?))]))]))))

  (define (primref->predicate pr extend?)
    (let ([type ($sgetprop (primref-name pr) '*pred-type* #f)])
      (primref-name/nqm->predicate type extend?)))

  (define (primref->unsafe-primref pr)
    (lookup-primref 3 (primref-name pr)))

  (define (preinfo->preinfo/no-return preinfo)
     (make-preinfo-call (preinfo-src preinfo)
                       (preinfo-sexpr preinfo)
                       (preinfo-call-mask unchecked no-inline no-return single-valued)))

  (define (non-literal-fixmediate? e x)
    (and (not (check-constant-is? e))
         (predicate-implies? x $fixmediate-pred)))

  (define (unwrapped-error ctxt e)
    (let ([e (cond
               [(or (and (fx< (debug-level) 2)
                         ;; Calling functions for continuation-attachment operations
                         ;; will not count as `single-valued?` (even though we get
                         ;; here because we know an error will be raised); we need to keep
                         ;; those non-tail:
                         (single-valued? e))
                    ;; A 'test, 'effect or 'value context cannot have an active attachment,
                    ;; and they are non-tail with respect to the enclosing function,
                    ;; so ok to have `e` immediately:
                    (not (eq? 'tail ctxt)))
                ;; => It's ok to potentially move `e` into tail position
                ;; from a continuation-marks perspective. Although an
                ;; error may trigger a handler that has continuation-mark
                ;; operations, but the handler is called by `raise` in
                ;; non-tail position.
                e]
               [else
                ;; Wrap `e` to keep it non-tail
                (with-output-language (Lsrc Expr)
                  `(seq ,e ,void-rec))])])
      (values e 'bottom pred-env-bottom #f #f)))

  (module ()
    (with-output-language (Lsrc Expr)

      (define get-type-key)

      (define (expr-is-rtd? x types)
        (nanopass-case (Lsrc Expr) x ; ensure that it is actually a rtd
          [(quote ,d)
           (record-type-descriptor? d)]
          [(record-type ,rtd ,e) #t]
          ; TODO: extend the type system to include rtd
          [else #f]))

      ; Similar to the define-inline in other passes, the result can be #f or (void)
      ; to use the default values.
      ; The arguments have already been analyzed, and the type of the result
      ; is available with the macro (get-type <arg>).
      ; If the primitive is unsafe, (get-type <arg>) is the intersection of the
      ; type of the result of <arg> and the type declared for that argumnet.
      ; A good default is (values `(call ,preinfo ,pr ,<args> ...) ret ntypes #f #f)
      ; In particular, ntypes has all the types discovered in the arguments and
      ; the types implied by the signatures. For the types before the arguments
      ; were analyzed, use oldtypes.
      ; Also, prim-name and level repeat the information available in pr,
      ; and ctxt and plxc are available.
      (define-syntax define-specialize
        (lambda (x)
          (define (make-get-type-name id)
            (datum->syntax-object id
              (gensym (string-append (symbol->string (syntax->datum id))
                                     "-ret-type"))))
          (syntax-case x ()
            [(_key lev prim clause ...)
             (identifier? #'prim)
             #'(_key lev (prim) clause ...)]
            [(_key lev (prim ...) clause ...)
             (andmap identifier? #'(prim ...))
             (with-implicit (_key level prim-name preinfo pr ret ctxt ntypes oldtypes plxc)
               (with-syntax
                 ([key (case (datum lev)
                         [(2) #'cptypes2]
                         [(3) #'cptypes3]
                         [else ($oops #f "invalid inline level ~s" (datum lev))])]
                  [body
                    (let loop ([clauses #'(clause ...)])
                      (if (null? clauses)
                          #'#f
                          (with-syntax ((rest (loop (cdr clauses))))
                            (syntax-case (car clauses) ()
                              [((x ...) b1 b2 ...)
                               #;guard: (andmap identifier? #'(x ...))
                               (with-syntax ([n (length #'(x ...))]
                                             [(x_r ...) (map make-get-type-name #'(x ...))])
                                 #'(if (eq? count n)
                                       (apply
                                        (apply (lambda (x ...)
                                                 (lambda (x_r ...)
                                                   (begin (define-property x get-type-key #'x_r) ...)
                                                   (begin b1 b2 ...))) e*) r*)
                                       rest))]
                              [(r b1 b2 ...)
                               #;guard: (identifier? #'r)
                               (with-syntax ([r_r (make-get-type-name #'r)])
                                 #'(apply
                                    (apply (lambda r
                                             (lambda r_r
                                               (define-property r get-type-key #'r_r)
                                               b1 b2 ...)) e*) r*))]
                              [((x ... . r) b1 b2 ...)
                               #;guard: (and (andmap identifier? #'(x ...)) (identifier? #'r))
                               (with-syntax ([n (length #'(x ...))]
                                             [(x_r ...) (map make-get-type-name #'(x ...))]
                                             [r_r (make-get-type-name #'r)])
                                 #'(if (fx>= count n)
                                       (apply 
                                         (apply (lambda (x ... . r)
                                                  (lambda (x_r ... . r_r)
                                                    (begin (define-property x get-type-key #'x_r) ...)
                                                    (define-property r get-type-key #'r_r)
                                                     b1 b2 ...)) e*) r*)
                                       rest))]))))])
                 (for-each
                   (lambda (sym-name)
                     (let ([sym-key (datum key)])
                       (if (getprop sym-name sym-key #f)
                           (warningf #f "duplicate ~s handler for ~s" sym-key sym-name)
                           (putprop sym-name sym-key #t))
                       (unless (all-set?
                                 (case (datum lev)
                                   [(2) (prim-mask cptypes2)]
                                   [(3) (prim-mask cptypes3)])
                                 ($sgetprop sym-name '*flags* 0))
                         (warningf #f "undeclared ~s handler for ~s~%" sym-key sym-name))))
                   (datum (prim ...)))
                 #'(begin
                     (let ([handler (lambda (preinfo pr e* ret r* ctxt ntypes oldtypes plxc)
                                      (let ([level (if (all-set? (prim-mask unsafe) (primref-flags pr)) 3 2)]    
                                            [prim-name 'prim]
                                            [count (length e*)])
                                        body))])
                       ($sputprop 'prim 'key handler)) ...)))])))

      ; Similar to define-specialize, but the arguments are not analyzed yet,
      ; so it's necesary to use Expr, Expr/call or a similar function to analyze them.
      ; Also, the variables ret, ntypes and (get-type <arg>) are not available.
      (define-syntax define-specialize/unrestricted
        (lambda (x)
          (define (make-get-type-name id)
            (datum->syntax-object id
              (gensym (string-append (symbol->string (syntax->datum id))
                                     "-ret-type"))))
          (syntax-case x ()
            [(_key lev prim clause ...)
             (identifier? #'prim)
             #'(_key lev (prim) clause ...)]
            [(_key lev (prim ...) clause ...)
             (andmap identifier? #'(prim ...))
             (with-implicit (_key level prim-name preinfo pr ctxt oldtypes plxc)
               (with-syntax
                 ([key (case (datum lev)
                         [(2) #'cptypes2x]
                         [(3) #'cptypes3x]
                         [else ($oops #f "invalid inline level ~s" (datum lev))])]
                  [body
                    (let loop ([clauses #'(clause ...)])
                      (if (null? clauses)
                          #'#f
                          (with-syntax ((rest (loop (cdr clauses))))
                            (syntax-case (car clauses) ()
                              [((x ...) b1 b2 ...)
                               #;guard: (andmap identifier? #'(x ...))
                               (with-syntax ([n (length #'(x ...))])
                                 #'(if (eq? count n)
                                       (apply (lambda (x ...)
                                                b1 b2 ...) e*)
                                       rest))]
                              [(r b1 b2 ...)
                               #;guard: (identifier? #'r)
                               #'(apply
                                  (lambda r
                                    b1 b2 ...) e*)]
                              [((x ... . r) b1 b2 ...)
                               #;guard: (and (andmap identifier? #'(x ...)) (identifier? #'r))
                               (with-syntax ([n (length #'(x ...))])
                                 #'(if (fx>= count n)
                                       (apply 
                                         (lambda (x ... . r)
                                           b1 b2 ...) e*)
                                       rest))]))))])
                 (for-each
                   (lambda (sym-name)
                     (let ([sym-key (datum key)])
                       (if (getprop sym-name sym-key #f)
                           (warningf #f "duplicate ~s handler for ~s" sym-key sym-name)
                           (putprop sym-name sym-key #t))
                       (unless (all-set?
                                 (case (datum lev)
                                   [(2) (prim-mask cptypes2x)]
                                   [(3) (prim-mask cptypes3x)])
                                 ($sgetprop sym-name '*flags* 0))
                         (warningf #f "undeclared ~s handler for ~s~%" sym-key sym-name))))
                   (datum (prim ...)))
                 #'(begin
                     (let ([handler (lambda (preinfo pr e* ctxt oldtypes plxc)
                                      (let ([level (if (all-set? (prim-mask unsafe) (primref-flags pr)) 3 2)]    
                                            [prim-name 'prim]
                                            [count (length e*)])
                                        body))])
                       ($sputprop 'prim 'key handler)) ...)))])))

      (define-syntax (get-type stx)
        (lambda (lookup)
          (syntax-case stx ()
            [(_ id) (or (lookup #'id #'get-type-key)
                        ($oops 'get-type "invalid identifier ~s" #'id))])))

      ; To avoid problems with cross compilation and eq?-ness
      ; ensure that it's a fixnum in both machines.
      (define (try-same-constants? e1 e2 prim-name)
        (and (Lsrc? e1)
             (Lsrc? e2)
             (nanopass-case (Lsrc Expr) e1
               [(quote ,d1)
                (nanopass-case (Lsrc Expr) e2
                  [(quote ,d2)
                   (and (eqv? d1 d2)
                        (or (not (eq? prim-name 'eq?))
                            (not (number? d1))
                            (and (fixnum? d1)
                                 (target-fixnum? d1))))]
                  [else #f])]
               [else #f])))

      (define (try-constant? x prim-name)
        (and (Lsrc? x)
             (nanopass-case (Lsrc Expr) x
               [(quote ,d)
                (or (not (eq? prim-name 'eq?))
                    (not (number? d))
                    (and (fixnum? d)
                         (target-fixnum? d)))]
               [else
                #f])))

      (define-specialize 2 (eq? eqv?)
        [e* (define (finish drop* e* r-int)
              (let* ([ir (make-seq ctxt
                                   (make-1seq* 'effect drop*)
                                   `(call ,preinfo ,pr ,e* ...))]
                     [ttypes (fold-left (lambda (x e) (pred-env-add/ref x e r-int plxc)) ntypes e*)]
                     [ftypes (cond
                               [(or (not (= (length e*) 2))
                                    (not (try-constant? r-int prim-name)))
                                ntypes]
                               [else
                                (let* ([ftypes ntypes]
                                       [ftypes (if (try-constant? (car e*) prim-name)
                                                   (pred-env-add/not/ref ftypes (cadr e*) r-int plxc)
                                                   ftypes)]
                                       [ftypes (if (try-constant? (cadr e*) prim-name)
                                                   (pred-env-add/not/ref ftypes (car e*) r-int plxc)
                                                   ftypes)])
                                  ftypes)])])
                (values ir ret ntypes ttypes ftypes)))
            (let* ([r* (get-type e*)]
                   [r-int (fold-left predicate-intersect ptr-pred r*)]
                   [e-ini* e*])
              (cond
                [(predicate-implies? r-int 'bottom)
                 (values (make-1seq ctxt (make-1seq* 'effect e*) false-rec)
                         false-rec ntypes #f #f)]
                [(try-constant? r-int prim-name)
                 (let loop ([r* r*] [e* e*]
                            [drop* '()] [keep* '()] [rkeep* '()])
                   (cond
                     [(not (null? e*))
                      (if (try-same-constants? (car r*) r-int prim-name)
                          (loop (cdr r*) (cdr e*) 
                                (cons (car e*) drop*) keep* rkeep*)
                          (loop (cdr r*) (cdr e*)
                                drop* (cons (car e*) keep*) (cons (car r*) rkeep*)))]
                    [(null? keep*)
                     (values (make-1seq ctxt (make-1seq* 'effect e-ini*) true-rec)
                             true-rec ntypes #f #f)]
                    [(null? drop*)
                     (finish '() e-ini* r-int)]
                    [(try-constant? (fold-left predicate-intersect ptr-pred rkeep*) prim-name)
                     ; The remaining arguments are enough to ensure the result is correct.
                     (finish drop* keep* r-int)]
                    [(and (fx= (length drop*) 1)
                          (check-constant-is? (car drop*)))
                     ; We only can drop a constant that we must add again, so keep the original arguments.
                     (finish '() e-ini* r-int)]
                    [else 
                     ; Add a constant to ensure the result is correct.
                     (finish drop* (reverse (cons r-int keep*)) r-int)]))]
                [else
                  (finish '() e* r-int)]))])

      (let ()
        (define-syntax define-specialize/fxfl
          (syntax-rules ()
            [(_ lev prim fxprim flprim)
             (define-specialize lev prim
               ; Arity is checked before calling this handle.
               [e* (let* ([r* (get-type e*)]
                          [pr (cond
                                [(andmap (lambda (r) (predicate-implies? r fixnum-pred)) r*)
                                 (lookup-primref 3 'fxprim)]
                                [(andmap (lambda (r) (predicate-implies? r flonum-pred)) r*)
                                 (lookup-primref 3 'flprim)]
                                [else #f])])
                     (when pr
                       (fold-call/primref/shallow preinfo pr e* #f r* ctxt ntypes oldtypes plxc)))])]))

        (define-specialize/fxfl 2 (< r6rs:<) fx< fl<)
        (define-specialize/fxfl 2 (<= r6rs:<=) fx<= fl<=)
        (define-specialize/fxfl 2 (= r6rs:=) fx= fl=)
        (define-specialize/fxfl 2 (> r6rs:>) fx> fl>)
        (define-specialize/fxfl 2 (>= r6rs:>=) fx>= fl>=)
        (define-specialize/fxfl 2 min fxmin flmin)
        (define-specialize/fxfl 2 max fxmax flmax)
        (define-specialize/fxfl 3 even? fxeven? fleven?)
        (define-specialize/fxfl 3 odd? fxodd? flodd?)
        (define-specialize/fxfl 2 positive? fxpositive? flpositive?)
        (define-specialize/fxfl 2 negative? fxnegative? flnegative?)
        (define-specialize/fxfl 2 nonpositive? fxnonpositive? flnonpositive?)
        (define-specialize/fxfl 2 nonnegative? fxnonnegative? flnonnegative?)
      )

      (let ()
        (define-syntax define-specialize/real
          (syntax-rules ()
            [(_ lev prim realprim)
             (define-specialize lev prim
               ; Arity is checked before calling this handle.
               [e* (let ([r* (get-type e*)])
                     (when (andmap (lambda (r) (predicate-implies? r real-pred)) r*)
                       (fold-call/primref/shallow preinfo (lookup-primref 3 'realprim) e* #f r* ctxt ntypes oldtypes plxc)))])]))

        #;(define-specialize/real 2 real-valued? real?) ; it's not necesary
        (define-specialize/real 2 rational-valued? rational?)
        (define-specialize/real 2 integer-valued? integer?)
      )

      (let ()
        (define-syntax define-specialize/bitwise
          (syntax-rules ()
            [(_ lev prim fxprim retfnexpr?)
             (define-specialize lev prim
               ; Arity is checked before calling this handle.
               [e* (let*-values ([(r*) (get-type e*)]
                                 [(r-head* r-rest*)  (filter/head+rest (lambda (r) (predicate-implies? r fixnum-pred)) r*)]
                                 [(all-fixnum) (null? r-rest*)]
                                 [(ret) (if (or all-fixnum (retfnexpr? r*))
                                            fixnum-pred
                                            exact-integer-pred)])
                     (values (cond
                               [(or all-fixnum
                                    (predicate-disjoint? (car r-rest*) fixnum-pred) ; this arguments may be a bignum
                                    (not (andmap (lambda (r) (predicate-implies? r fixnum-pred)) (cdr r-rest*))))
                                (let ([pr (if all-fixnum (lookup-primref 3 'fxprim) pr)])
                                  `(call ,preinfo ,pr ,e* (... ...)))]
                               [else
                                (build-let ctxt e* r*
                                  (lambda (e*)
                                    (let ([bad-e (list-ref e* (length r-head*))])
                                          `(if (call ,(make-preinfo-call) ,(lookup-primref 2 'fixnum?) ,bad-e)
                                               (call ,(make-preinfo-call) ,(lookup-primref 3 'fxprim) ,e* (... ...))
                                               (call ,preinfo ,pr ,e* (... ...))))))])
                             ret ntypes #f #f))])]))

        (define-specialize/bitwise 2 bitwise-and
                                     fxand
                                     (lambda (r*) (ormap (lambda (r) (check-constant-is? r (lambda (x) 
                                                                                             (and (target-fixnum? x)
                                                                                                  (>= x 0)))))
                                                         r*)))
        (define-specialize/bitwise 2 bitwise-ior
                                     fxior
                                     (lambda (r*) (ormap (lambda (r) (check-constant-is? r (lambda (x)
                                                                                             (and (target-fixnum? x)
                                                                                                  (< x 0)))))
                                                         r*)))
        (define-specialize/bitwise 2 bitwise-xor fxxor (lambda (r*) #f))
        (define-specialize/bitwise 2 bitwise-not fxnot (lambda (r*) #f))
      )

      (define-specialize 2 list
        [() (values null-rec null-rec ntypes #f #f)] ; should have been reduced by cp0
        [e* (values `(call ,preinfo ,pr ,e* ...) pair-pred ntypes #f #f)])

      (define-specialize 2 cdr
        [(v) (values `(call ,preinfo ,pr ,v)
                     (cond
                       [(predicate-implies? (predicate-intersect (get-type v) pair-pred) list-pair-pred)
                        $list-pred]
                       [else
                        ptr-pred])
                     ntypes #f #f)])

      (define-specialize 2 $record
        [(rtd . e*) (values `(call ,preinfo ,pr ,rtd ,e* ...) (rtd->record-predicate rtd #t) ntypes #f #f)])

      (let ()
        (define-syntax define-set-immediate
          (syntax-rules ()
            [(_ set (args ... val))
             (define-set-immediate set (args ... val) void-rec)]
            [(_ set (args ... val) ret)
             (define-specialize 2 set
               [(args ... val) (values `(call ,preinfo ,pr
                                              ,args ...
                                              ,(if (non-literal-fixmediate? val (get-type val))
                                                   `(call ,(make-preinfo-call)
                                                          ,(lookup-primref 3 '$fixmediate)
                                                          ,val)
                                                   val))
                                       ret ntypes #f #f)])]))
        (define-set-immediate $record-set! (rec i val))
        (define-set-immediate $record-cas! (rec i old new) boolean-pred)
        (define-set-immediate vector-set! (vec i val))
        (define-set-immediate vector-cas! (vec i old new) boolean-pred)
        (define-set-immediate set-box! (b val))
        (define-set-immediate box-cas! (b old new) boolean-pred)
        (define-set-immediate set-car! (p val))
        (define-set-immediate set-cdr! (p val))
        (define-set-immediate car-cas! (p old new) boolean-pred)
        (define-set-immediate cdr-cas! (p old new) boolean-pred))

      (define-specialize 2 (record? $sealed-record? record-instance? $sealed-record-instance?)
        [(val rtd) (let* ([alt-if-record (case (primref-name pr)
                                           [record? 'record-instance?]
                                           [$sealed-record? '$sealed-record-instance?]
                                           [else #f])]
                          [val-type (get-type val)]
                          [to-unsafe (and (fx= level 2) 
                                          (expr-is-rtd? rtd oldtypes) ; use the old types
                                          (or alt-if-record
                                              (predicate-implies? val-type '$record)))]
                          [level (if to-unsafe 3 level)]
                          [pr (if to-unsafe
                                  (primref->unsafe-primref pr)
                                  pr)]
                          [pr (if (and alt-if-record
                                       (predicate-implies? val-type '$record))
                                  (lookup-primref (primref-level pr) alt-if-record)
                                  pr)])
                     (cond
                       [(predicate-implies? val-type (rtd->record-predicate rtd #f))
                        (values (make-seq ctxt val rtd true-rec)
                                true-rec ntypes #f #f)]
                       [(predicate-disjoint? val-type (rtd->record-predicate rtd #t))
                        (cond
                          [(fx= level 3)
                           (let ([rtd (ensure-single-value rtd (get-type rtd))]) ; ensure that rtd is a single valued expression
                             (values (make-seq ctxt val rtd false-rec)
                                     false-rec ntypes #f #f))]
                          [else
                           (values (make-seq ctxt `(call ,preinfo ,pr ,val ,rtd) false-rec)
                                   false-rec ntypes #f #f)])]
                       [else
                        (values `(call ,preinfo ,pr ,val ,rtd)
                                  ret
                                  ntypes
                                  (and (eq? ctxt 'test)
                                       (pred-env-add/ref ntypes val (rtd->record-predicate rtd #t) plxc))
                                  #f)]))])
      
      (let ()
        (define (predicate-implies-real? r) (predicate-implies? r real-pred))
        (define (predicate-implies-fixnum? r) (predicate-implies? r fixnum-pred))
        (define (predicate-implies-integer? r) (predicate-implies? r integer-pred))
        (define (predicate-implies-flonum? r) (predicate-implies? r flonum-pred))
        (define (predicate-implies-exact? r) (predicate-implies? r exact-pred))
        (define (predicate-implies-inexact? r) (predicate-implies? r inexact-pred))
        (define fixnum-or-flonum-pred (predicate-union fixnum-pred flonum-pred))
        (define (predicate-implies-fixnum-or-flonum? r) (predicate-implies? r fixnum-or-flonum-pred))

        (define max-float-exponent (float-type-case [(ieee) 1023]))
        (define min-float-exponent (float-type-case [(ieee) -1023]))

        (define (predicate-implies-good->flonum? r)
          ; ensure real->flonum will not overflow or underflow, matching
          ; floatable? in 5_3.ss, so it's possible to add/substract it to a flonum
          (or (predicate-implies-fixnum-or-flonum? r)
              (check-constant-is?
                r
                (lambda (d)
                  (and (real? d)
                       (cond
                         [(fixnum? d) #t]
                         [(bignum? d) (fx<= (integer-length d) max-float-exponent)]
                         [(ratnum? d) (fx<= min-float-exponent
                                          (fx- (integer-length (numerator d))
                                               (integer-length (denominator d)))
                                          max-float-exponent)]
                         [(flonum? d) (rational? d)]
                         [else #f]))))))

        (define (predicate-implies-flrational/nan? r)
          ; identify only a subset, for now
          (or (predicate-implies? r flinteger-pred)
              (check-constant-is? r (lambda (d) (and (flonum? d)
                                                     (or (rational? d)
                                                         (nan? d)))))))

        (define (predicate-close/plus r* prim)
          (cond
            [(andmap predicate-implies-exact? r*)
             (if (andmap predicate-implies-real? r*)
                 (if (andmap predicate-implies-integer? r*)
                     exact-integer-pred
                     exact-real-pred)
                 exact-pred)]
            [(ormap predicate-implies-inexact? r*)
             (if (andmap predicate-implies-real? r*)
                 flonum-pred
                 inexact-pred)]
            [else
             (if (andmap predicate-implies-real? r*)
                 real-pred
                 number-pred)]))

      (define-specialize 2 +
        [() (values `(quote 0) `(quote 0) ntypes #f #f)]
        [(x) (values `(call ,preinfo ,pr ,x)
                     (predicate-intersect (get-type x) number-pred) ntypes #f #f)]
        [x* ; x* has at least 2 arguments
            (let* ([r* (get-type x*)]
                   [ret (predicate-close/plus
                          (map (lambda (r) (predicate-intersect r number-pred)) r*)
                          pr)]
                   [ir (and (andmap predicate-implies-real? r*)
                            (cond
                              [(andmap predicate-implies-fixnum? r*)
                               `(call ,preinfo ,(lookup-primref 3 '$fxx+) ,x* ...)]
                              [(or (and (cond
                                          [(enable-arithmetic-left-associative)
                                           ; if they can't be reordered, check that at least
                                           ; one of the first two is a flonum
                                           (or (predicate-implies-flonum? (car r*))
                                               (predicate-implies-flonum? (cadr r*)))]
                                          [else
                                           ; otherwise, checkt that all or all but one are flonums,
                                           ; in case they are reordered
                                           (let-values ([(head* rest*)
                                                         (filter/head+rest predicate-implies-flonum? r*)])
                                             (or (null? rest*)
                                                (andmap predicate-implies-flonum? (cdr rest*))))])
                                        (andmap predicate-implies-good->flonum? r*))
                                   (and (fx= (length r*) 2)
                                        (ormap predicate-implies-flrational/nan? r*)))
                               (cond
                                 [(ormap (lambda (r) (and (predicate-disjoint? r `(quote -0.0))
                                                          (predicate-disjoint? r `(quote 0))))
                                         r*)
                                  ; If one argument is neither 0 or -0.0 it's possible
                                  ; to replace 0 with 0.0 instead of -0.0
                                  ; because the rounding mode is never FE_DOWNWARD
                                  `(call ,preinfo ,(lookup-primref 3 'fl+)
                                                  ,(map (lambda (x r) (real-expr->flonum-expr x r plxc)) x* r*) ...)]
                                 [else
                                  `(call ,preinfo ,(lookup-primref 3 'fl+)
                                                  ,(map (lambda (x r) (real-expr->flonum-expr/- x r plxc)) x* r*) ...)])]
                              [else
                               #f]))])
              (values (or ir `(call ,preinfo ,pr ,x* ...)) ret ntypes #f #f))])

      (define-specialize 2 -
        [(x) (values `(call ,preinfo ,pr ,x)
                     (predicate-close/plus (list `(quote 0)
                                                 (predicate-intersect (get-type x) number-pred))
                                           pr)
                     ntypes #f #f)]
        [x* ; x* has at least 2 arguments
            (let* ([r* (get-type x*)]
                   [ret (predicate-close/plus
                          (map (lambda (r) (predicate-intersect r number-pred)) r*)
                          pr)]
                   [ir (and (andmap predicate-implies-real? r*)
                            (cond
                              [(andmap predicate-implies-fixnum? r*)
                               `(call ,preinfo ,(lookup-primref 3 '$fxx-) ,x* ...)]
                              [(or (and (or ; check if the first argument is a flonum
                                            (predicate-implies-flonum? (car r*))
                                            (cond
                                              [(enable-arithmetic-left-associative)
                                               ; if they can't be reordered, check that the second
                                               ; is a flonum
                                               (predicate-implies-flonum? (cadr r*))]
                                              [else
                                               ; otherwise, checkt that all are flonums,
                                               ; in case they are reordered
                                               (andmap predicate-implies-flonum? (cdr r*))]))
                                        (andmap predicate-implies-good->flonum? r*))
                                   (and (fx= (length r*) 2)
                                        (ormap predicate-implies-flrational/nan? r*)))
                               (cond
                                 [(or (and (predicate-disjoint? (car r*) `(quote -0.0))
                                           (predicate-disjoint? (car r*) `(quote 0)))
                                      (ormap (lambda (r) (and (predicate-disjoint? r `(quote 0.0))
                                                              (predicate-disjoint? r `(quote 0))))
                                             (cdr r*)))
                                  ; The only way to get a result -0.0 is when the first
                                  ; argument is -0.0 and the rest are 0.0, or any of them is 0
                                  ; because the rounding mode is never FE_DOWNWARD
                                  `(call ,preinfo ,(lookup-primref 3 'fl-)
                                                  ,(map (lambda (x r) (real-expr->flonum-expr x r plxc)) x* r*) ...)]
                                 [else
                                  `(call ,preinfo ,(lookup-primref 3 'fl-)
                                                  ,(real-expr->flonum-expr/- (car x*) (car r*) plxc)
                                                  ,(map (lambda (x r) (real-expr->flonum-expr x r plxc)) (cdr x*) (cdr r*)) ...)])]
                              [else
                               #f]))])
              (values (or ir `(call ,preinfo ,pr ,x* ...)) ret ntypes #f #f))])
      )

      (define-specialize 2 (add1 sub1 1+ 1- -1+)
        [(n) (let ([r (get-type n)])
               (cond
                 [(predicate-implies? r fixnum-pred)
                  (let ([fxprim-name (if (memq prim-name '(add1 1+)) '$fxx+ '$fxx-)])
                    (values `(call ,preinfo ,(lookup-primref 3 fxprim-name) ,n (quote 1))
                            exact-integer-pred ntypes #f #f))]
                 [(predicate-implies? r exact-integer-pred)
                  (values `(call ,preinfo ,pr ,n)
                          exact-integer-pred ntypes #f #f)]
                 [(predicate-implies? r flonum-pred)
                  (let ([flprim-name (if (memq prim-name '(add1 1+)) 'fl+ 'fl-)])
                    (values `(call ,preinfo ,(lookup-primref 3 flprim-name) ,n (quote 1.0))
                            flonum-pred ntypes #f #f))]
                 [(predicate-implies? r real-pred)
                  (values `(call ,preinfo ,pr ,n)
                          real-pred ntypes #f #f)]))])

      (define-specialize 2 abs
        [(n) (let ([r (get-type n)])
               (cond
                 [(predicate-implies? r fixnum-pred)
                  (values (build-let ctxt (list n) (list r)
                            (lambda (n*)
                              (let ([n (car n*)])
                                `(if (call ,(make-preinfo-call) ,(lookup-primref 3 'fx>=)  ,n (quote 0))
                                     ,n
                                     (call ,preinfo ,(lookup-primref 3 '$fxx-) ,n)))))
                          exact-integer-pred ntypes #f #f)]
                 [(predicate-implies? r bignum-pred)
                  (values `(call ,preinfo ,pr ,n)
                          bignum-pred ntypes #f #f)]
                 [(predicate-implies? r exact-integer-pred)
                  (values `(call ,preinfo ,pr ,n)
                          exact-integer-pred ntypes #f #f)]
                 [(predicate-implies? r flonum-pred)
                  (values `(call ,preinfo ,(lookup-primref 3 'flabs) ,n)
                          flonum-pred ntypes #f #f)]))])

      (let ()
        (define (tfx-good-divisor? x)
          (and (target-fixnum? x)
               (not (eqv? x 0))
               (not (eqv? x -1))))

        (define-syntax define-specialize/div
          (syntax-rules ()
            [(_ lev prim fxprim flprim)
             (define-specialize lev prim
               ; only errors in the case (div[0] <exact-number> 0)
               [(x y) (let ([rx (get-type x)]
                            [ry (get-type y)])
                        (cond
                          [(and (predicate-implies? rx fixnum-pred)
                                (check-constant-is? ry tfx-good-divisor?))
                           (values `(call ,preinfo ,(lookup-primref 3 'fxprim) ,x ,y)
                                   fixnum-pred ntypes #f #f)]
                          [(and (predicate-implies? rx real-pred)
                                (predicate-implies? ry real-pred))
                           (cond
                             [(or (predicate-implies? rx flonum-pred)
                                  (predicate-implies? ry flonum-pred))
                              (values `(call ,preinfo ,(lookup-primref 3 'flprim)
                                                      ,(real-expr->flonum-expr x rx plxc)
                                                      ,(real-expr->flonum-expr y ry plxc))
                                      flonum-pred ntypes #f #f)]
                             [(and (fx= level 2)
                                   (predicate-disjoint? ry `(quote 0)))
                              (values `(call ,preinfo ,(lookup-primref 3 'prim) ,x ,y)
                                      ret ntypes #f #f)])]))])]))

        (define-syntax define-specialize/mod
          (syntax-rules ()
            [(_ lev prim fxprim flprim)
             (define-specialize lev prim
               ; only errors in the case (mod[0] <exact-number> 0)
               [(x y) (let ([rx (get-type x)]
                            [ry (get-type y)])
                        (cond
                          [(and (predicate-implies? rx fixnum-pred)
                                (predicate-implies? ry fixnum*-pred))
                           (values `(call ,preinfo ,(lookup-primref 3 'fxprim) ,x ,y)
                                   fixnum-pred ntypes #f #f)]
                          [(and (predicate-implies? rx real-pred)
                                (predicate-implies? ry real-pred))
                           (cond
                             [(or (predicate-implies? rx flonum-pred)
                                  (predicate-implies? ry flonum-pred))
                              (values `(call ,preinfo ,(lookup-primref 3 'flprim)
                                                      ,(real-expr->flonum-expr x rx plxc)
                                                      ,(real-expr->flonum-expr y ry plxc))
                                      flonum-pred ntypes #f #f)]
                             [(and (fx= level 2)
                                   (predicate-disjoint? ry `(quote 0)))
                              (values `(call ,preinfo ,(lookup-primref 3 'prim) ,x ,y)
                                      ret ntypes #f #f)])]))])]))

        (define-syntax define-specialize/div-and-mod
          (syntax-rules ()
            [(_ lev prim fxprim flprim)
             (define-specialize lev prim
               ; only errors in the case (div[0]-and-mod <exact-number> 0)
               [(x y) (let ([rx (get-type x)]
                            [ry (get-type y)])
                        (cond
                          [(and (predicate-implies? rx fixnum-pred)
                                (check-constant-is? ry tfx-good-divisor?))
                           (values `(call ,preinfo ,(lookup-primref 3 'fxprim) ,x ,y)
                                   ret ntypes #f #f)] ; multiple value
                          [(and (predicate-implies? rx real-pred)
                                (predicate-implies? ry real-pred))
                           (cond
                             [(or (predicate-implies? rx flonum-pred)
                                  (predicate-implies? ry flonum-pred))
                              (values `(call ,preinfo ,(lookup-primref 3 'flprim)
                                                      ,(real-expr->flonum-expr x rx plxc)
                                                      ,(real-expr->flonum-expr y ry plxc))
                                      ret ntypes #f #f)] ; multiple value
                             [(and (fx= level 2)
                                   (predicate-disjoint? ry `(quote 0)))
                              (values `(call ,preinfo ,(lookup-primref 3 'prim) ,x ,y)
                                      ret ntypes #f #f)])]))])]))

        (define-syntax define-specialize/remainder
          (syntax-rules ()
            [(_ lev prim fxprim)
             (define-specialize lev prim
               [(x y) (let ([rx (get-type x)]
                            [ry (get-type y)])
                        (cond
                          [(and (predicate-implies? rx fixnum-pred)
                                (predicate-implies? ry fixnum*-pred))
                           (values `(call ,preinfo ,(lookup-primref 3 'fxprim) ,x ,y)
                                   fixnum-pred ntypes #f #f)]
                          [(and (fx= level 2)
                                (predicate-implies? rx integer-pred)
                                (predicate-implies? ry integer*-pred))
                           (values `(call ,preinfo ,(lookup-primref 3 'prim) ,x ,y)
                                   ret ntypes #f #f)]
                          [else
                           (values `(call ,preinfo ,pr ,x ,y)
                                   ret (pred-env-add/ref ntypes y integer*-pred plxc) #f #f)]))])]))
        
        (define-specialize/div 2 div fxdiv fldiv)
        (define-specialize/div 2 div0 fxdiv0 fldiv0)
        (define-specialize/mod 2 mod fxmod flmod)
        (define-specialize/mod 2 mod0 fxmod0 flmod0)
        (define-specialize/div-and-mod 2 div-and-mod fxdiv-and-mod fldiv-and-mod)
        (define-specialize/div-and-mod 2 div0-and-mod0 fxdiv0-and-mod0 fldiv0-and-mod0)

        (define-specialize 2 (fxdiv fxdiv0 fxdiv-and-mod fxdiv0-and-mod0)
          [(x y) (let ([rx (get-type x)]
                       [ry (get-type y)]
                       [ntypes (pred-env-add/not/ref ntypes y `(quote 0) plxc)])
                    (cond
                      [(and (fx= level 2)
                            (predicate-implies? rx fixnum-pred)
                            (check-constant-is? ry tfx-good-divisor?))
                       (values `(call ,preinfo ,(primref->unsafe-primref pr) ,x ,y)
                               ret ntypes #f #f)]
                      [else
                       (values `(call ,preinfo ,pr ,x ,y) ret ntypes #f #f)]))])

        (define-specialize 2 (fxmod fxmod0)
          [(x y) (let ([rx (get-type x)]
                       [ry (get-type y)])
                    (cond
                      [(and (fx= level 2)
                            (predicate-implies? rx fixnum-pred)
                            (predicate-implies? ry fixnum*-pred))
                       (values `(call ,preinfo ,(primref->unsafe-primref pr) ,x ,y)
                               ret ntypes #f #f)]
                      [else
                       (values `(call ,preinfo ,pr ,x ,y)
                               ret (pred-env-add/not/ref ntypes y `(quote 0) plxc) #f #f)]))])

        (define-specialize 2 quotient
          [(x y) (let ([rx (get-type x)]
                       [ry (get-type y)]
                       [ntypes (pred-env-add/ref ntypes y integer*-pred plxc)])
                   (cond
                     [(and (predicate-implies? rx fixnum-pred)
                           (check-constant-is? ry tfx-good-divisor?))
                      (values `(call ,preinfo ,(lookup-primref 3 'fxquotient) ,x ,y)
                              fixnum-pred ntypes #f #f)]
                     [(and (fx= level 2)
                           (predicate-implies? rx integer-pred)
                           (predicate-implies? ry integer*-pred))
                      (values `(call ,preinfo ,(lookup-primref 3 'quotient) ,x ,y)
                              ret ntypes #f #f)]
                     [else
                      (values `(call ,preinfo ,pr ,x ,y) ret ntypes #f #f)]))])

        (define-specialize 2 (fxquotient fx/)
          [(x) (let ([rx (get-type x)]
                     [ntypes (pred-env-add/not/ref ntypes x `(quote 0) plxc)])
                 (cond
                   [(and (fx= level 2)
                         (check-constant-is? rx tfx-good-divisor?))
                    (values `(call ,preinfo ,(primref->unsafe-primref pr) ,x)
                            ret ntypes #f #f)]
                   [else
                    (values `(call ,preinfo ,pr ,x) ret ntypes #f #f)]))]
          [(x . y*) (let ([rx (get-type x)]
                          [ry* (get-type y*)]
                          [ntypes (fold-left (lambda (t y) (pred-env-add/not/ref t y `(quote 0) plxc)) ntypes y*)])
                      (cond
                        [(and (fx= level 2)
                              (predicate-implies? rx fixnum-pred)
                              (andmap (lambda (ry) (check-constant-is? ry tfx-good-divisor?)) ry*))
                         (values `(call ,preinfo ,(primref->unsafe-primref pr) ,x ,y* ...)
                                 ret ntypes #f #f)]
                        [else
                         (values `(call ,preinfo ,pr ,x ,y* ...) ret ntypes #f #f)]))])

        (define-specialize/remainder 2 remainder fxremainder)
        (define-specialize/remainder 2 modulo fxmodulo)

        (define-specialize 2 (fxremainder fxmodulo)
          [(x y) (let ([rx (get-type x)]
                       [ry (get-type y)])
                   (cond
                     [(and (fx= level 2)
                           (predicate-implies? rx fixnum-pred)
                           (predicate-implies? ry fixnum*-pred))
                      (values `(call ,preinfo ,(primref->unsafe-primref pr) ,x ,y)
                              ret ntypes #f #f)]
                     [else
                      (values `(call ,preinfo ,pr ,x ,y)
                              ret (pred-env-add/not/ref ntypes y `(quote 0) plxc) #f #f)]))])
      )

      (let ()
        (define-syntax define-specialize/fl
          (syntax-rules ()
            [(_ lev prim flprim)
             (define-specialize lev prim
               [(n) (let ([r (get-type n)])
                      (when (predicate-implies? r flonum-pred)
                        (fold-call/primref/shallow preinfo (lookup-primref 3 'flprim) (list n) ret (list r) ctxt ntypes oldtypes plxc)))])]))

        (define-specialize/fl 2 integer? flinteger?)
        (define-specialize/fl 2 rational? flfinite?)
        (define-specialize/fl 2 finite? flfinite?)
        (define-specialize/fl 2 infinite? flinfinite?)
        (define-specialize/fl 2 nan? flnan?)
      )

      (define-specialize 2 real->flonum
        [(n) (let ([r (get-type n)])
               (cond
                 [(predicate-implies? r flonum-pred)
                  (fold-call/primref/shallow preinfo (lookup-primref 3 'fl+) (list n) ret (list r) ctxt ntypes oldtypes plxc)]
                 [(predicate-implies? r fixnum-pred)
                  (fold-call/primref/shallow preinfo (lookup-primref 3 'fixnum->flonum) (list n) ret (list r) ctxt ntypes oldtypes plxc)]
                 [(predicate-disjoint? r fixnum-pred)
                  ; $real->flonum does not inline the test for fixnums 
                  (fold-call/primref/shallow preinfo (lookup-primref 3 '$real->flonum) (list `(quote ,'real->flonum) n) ret (list `(quote ,'real->flonum) r) ctxt ntypes oldtypes plxc)]
                 [else
                  (values (build-let1 ctxt n r
                            (lambda (n)
                              (let-values ([(irfx retfx ntfx ttfx ftfx)
                                            (fold-call/primref/shallow (make-preinfo-call) (lookup-primref 3 'fixnum->flonum) (list n) ret (list (predicate-intersect r fixnum-pred)) ctxt ntypes oldtypes plxc)]
                                           [(irot retot ntot ttot ftot)
                                            (fold-call/primref/shallow preinfo (lookup-primref level '$real->flonum) (list `(quote ,'real->flonum) n) ret (list `(quote ,'real->flonum) (predicate-substract r fixnum-pred)) ctxt ntypes oldtypes plxc)])
                                `(if (call ,(make-preinfo-call) ,(lookup-primref 2 'fixnum?) ,n)
                                     ,irfx
                                     ,irot))))
                          ret ntypes #f #f)]))])

      (define-specialize 2 $real->flonum
        [(w n) (let ([rw (get-type w)]
                     [rn (get-type n)])
                 (when (predicate-implies? rw maybe-symbol-pred)
                   (let ([pr (cond
                               [(predicate-implies? rn fixnum-pred)
                                (lookup-primref 3 'fixnum->flonum)]
                               [(predicate-implies? rn bignum-or-ratnum-pred)
                                (lookup-primref 3 '$real->flonum/slow)]
                               [(predicate-implies? rn flonum-pred)
                                (lookup-primref 3 'fl+)]
                               [else #f])])
                     (when pr
                       (let-values ([(ir ret ntypes ttypes ftypes)
                                     (fold-call/primref/shallow preinfo pr (list n) ret (list rn) ctxt ntypes oldtypes plxc)])
                         (values (make-seq ctxt w ir)
                                 ret ntypes ttypes ftypes))))))])

      (define-specialize 2 (inexact exact->inexact)
        [(n) (let ([r (get-type n)])
               (cond
                 [(predicate-implies? r inexact-pred)
                  (fold-call/primref/shallow preinfo (lookup-primref 3 '$value) (list n) ret (list r) ctxt ntypes oldtypes plxc)]
                 [(predicate-implies? r real-pred)
                  (fold-call/primref/shallow preinfo (lookup-primref 3 'real->flonum) (list n) ret (list r) ctxt ntypes oldtypes plxc)]
                 [else
                   (let* ([rr (predicate-intersect r number-pred)]
                          [ret (cond
                                 [(predicate-implies? rr inexact-pred)
                                  rr]
                                 [(predicate-implies? rr real-pred)
                                  flonum-pred]
                                 [else
                                  ret])]
                          [ir `(call ,preinfo ,pr ,n)])
                     (if (check-constant-is? ret)
                         (wrap/result ctxt ir ret ntypes)
                         (values ir ret ntypes #f #f)))]))])

      (define-specialize 2 (exact inexact->exact)
        [(n) (let ([r (get-type n)])
               (cond
                 [(and (fx= level 2)
                       (predicate-implies? r subset-of-complex-rational-pred))
                  ; exact is not safeongoodargs
                  (fold-call/primref/shallow preinfo (primref->unsafe-primref pr) (list n) ret (list r) ctxt ntypes oldtypes plxc)]
                 [(predicate-implies? r exact-pred)
                  (fold-call/primref/shallow preinfo (lookup-primref 3 '$value) (list n) ret (list r) ctxt ntypes oldtypes plxc)]
                 [else
                  (let* ([rr (predicate-intersect r number-pred)]
                         [ret (cond
                                [(predicate-implies? rr zero-pred)
                                 `(quote 0)]
                                [(predicate-implies? rr exact-pred)
                                 rr]
                                [(predicate-implies? rr real-pred)
                                 exact-real-pred]
                                [else
                                 ret])]
                         [ir (cond
                               [(and (predicate-implies? r real-pred)
                                     (not (predicate-implies? r flonum-pred)))
                                (build-let1 ctxt n r
                                  (lambda (n)
                                   `(if (call ,(make-preinfo-call) ,(lookup-primref 2 'flonum?) ,n)
                                        (call ,preinfo ,pr ,n)
                                        ,n)))]
                               [else
                                `(call ,preinfo ,pr ,n)])])
                    (if (check-constant-is? ret)
                        (wrap/result ctxt ir ret ntypes)
                        (values ir ret ntypes #f #f)))]))])

      (define-specialize 2 ($value values)
        ; try to change $value to fl+, to allow flonum unboxing
        [(n) (let ([r (get-type n)])
               (if (predicate-implies? r flonum-pred)
                  (values `(call ,preinfo ,(lookup-primref 3 'fl+) ,n)
                          r ntypes #f #f)
                  (values `(call ,preinfo ,pr ,n) (or r ptr-pred) ntypes #f #f)))])

      (define-specialize 2 zero?
        [(n) (let ([r (get-type n)])
               (cond
                 [(predicate-implies? r fixnum-pred)
                  (fold-call/primref/shallow preinfo (lookup-primref 3 'fxzero?)
                                             (list n) ret (list r)
                                             ctxt ntypes oldtypes plxc)]
                 [(predicate-implies? r exact-integer-pred)
                  (fold-call/primref/shallow preinfo (lookup-primref 3 'eq?)
                                             (list n `(quote 0)) ret (list r `(quote 0))
                                             ctxt ntypes oldtypes plxc)]
                 [(predicate-implies? r flonum-pred)
                  (fold-call/primref/shallow preinfo (lookup-primref 3 'flzero?)
                                             (list n) ret (list r)
                                             ctxt ntypes oldtypes plxc)]))])

      (define-specialize 2 atan
        [(n) (let ([r (get-type n)])
               (cond
                 [(predicate-disjoint? r number-pred)
                  (values `(call ,(preinfo->preinfo/no-return preinfo) ,pr ,n)
                          'bottom pred-env-bottom #f #f)]
                 [else
                  (values `(call ,preinfo ,pr ,n) ret 
                          (pred-env-add/ref ntypes n number-pred plxc) #f #f)]))]
        [(x y) (let ([rx (get-type x)]
                     [ry (get-type y)])
                 (cond
                   [(or (predicate-disjoint? rx real-pred)
                        (predicate-disjoint? ry real-pred))
                    (values `(call ,(preinfo->preinfo/no-return preinfo) ,pr ,x ,y)
                            'bottom pred-env-bottom #f #f)]
                   [else
                    (values `(call ,preinfo ,pr ,x ,y) ret 
                            (pred-env-add/ref (pred-env-add/ref ntypes
                                                                x real-pred plxc)
                                              y real-pred plxc)
                            #f #f)]))])

      (define-specialize 2 char-name
        [(n) (let ([r (get-type n)]
                   [ir `(call ,preinfo ,pr ,n)])
               (cond
                 [(predicate-implies? r char-pred)
                  (values ir maybe-symbol-pred ntypes #f #f)]
                 [(predicate-implies? r symbol-pred)
                  (values ir maybe-char-pred ntypes #f #f)]
                 [(and (predicate-disjoint? r char-pred)
                       (predicate-disjoint? r symbol-pred))
                  (values `(call ,(preinfo->preinfo/no-return preinfo) ,pr ,n)
                          'bottom pred-env-bottom #f #f)]
                 [else
                  (values ir (predicate-union maybe-char-pred symbol-pred)
                          (pred-env-add/ref ntypes n (predicate-union char-pred symbol-pred) plxc) #f #f)]))]
        [(n c) (let ([rn (get-type n)]
                     [rc (get-type c)]
                     [ir `(call ,preinfo ,pr ,n ,c)])
                 (cond
                   [(or (predicate-disjoint? rn symbol-pred)
                        (predicate-disjoint? rc maybe-char-pred))
                    (values `(call ,(preinfo->preinfo/no-return preinfo) ,pr ,n ,c)
                            'bottom pred-env-bottom #f #f)]
                   [else
                    (values ir void-rec
                            (pred-env-add/ref (pred-env-add/ref ntypes
                                                                n symbol-pred plxc)
                                              c maybe-char-pred plxc)
                             #f #f)]))])

      (define-specialize/unrestricted 2 call-with-values
        [(e1 e2) (let-values ([(e1 ret1 types1 t-types1 f-types1 bottom1?)
                               (Expr/call e1 'value oldtypes oldtypes plxc)])
                   (let-values ([(e2 ret2 types2 t-types2 f-types2 bottom2?)
                                 (Expr/call e2 ctxt types1 oldtypes plxc)])
                     (values `(call ,preinfo ,pr ,e1 ,e2)
                             (if (predicate-implies? ret1 'bottom) ; check if necesary
                                 'bottom
                                 ret2)
                             types2 t-types2 f-types2)))])

      (define-specialize/unrestricted 2 apply
        [(proc . e*) (let-values ([(e* r* t* t-t* f-t*)
                                   (map-values 5 (lambda (e) (Expr e 'value oldtypes plxc)) e*)])
                       (cond
                         [(ormap (lambda (e r) (and (predicate-implies? r 'bottom) e)) e* r*)
                          => (lambda (e) (unwrapped-error ctxt e))]
                         [else
                          (let ([mtypes (fold-left (lambda (f t) (pred-env-intersect/base f t oldtypes)) oldtypes t*)])
                            (let-values ([(proc retproc typesproc t-typesproc f-typesproc proc-bottom?)
                                          (Expr/call proc ctxt mtypes oldtypes plxc)])
                              (cond
                                [proc-bottom? (unwrapped-error ctxt proc)]
                                [else
                                 (values `(call ,preinfo ,pr ,proc ,e* ...)
                                         retproc typesproc t-typesproc f-typesproc)])))]))])
  
      (define-specialize/unrestricted 2 $apply
        [(proc n args) (let*-values ([(n rn tn t-tn f-tn)
                                      (Expr n 'value oldtypes plxc)]
                                     [(args rargs targs t-targs f-targs)
                                      (Expr args 'value oldtypes plxc)])
                         (let* ([predn (primref->argument-predicate pr 1 3 #t)]
                                [tn (if (predicate-disjoint? rn predn)
                                        'bottom
                                        tn)]
                                [tn (pred-env-add/ref tn n predn plxc)]
                                [predargs (primref->argument-predicate pr 2 3 #t)]
                                [targs (if (predicate-disjoint? rargs predargs)
                                        'bottom
                                        targs)]
                                [targs (pred-env-add/ref targs args predargs plxc)]
                                [mtypes (pred-env-intersect/base tn targs oldtypes)])
                           (let-values ([(proc retproc typesproc t-typesproc f-typesproc proc-bottom?)
                                         (Expr/call proc ctxt mtypes oldtypes plxc)])
                             (values `(call ,preinfo ,pr ,proc ,n ,args)
                                     retproc typesproc t-typesproc f-typesproc))))])

      (let ()
        (define (handle-call-attachment preinfo pr e1 e2 ctxt oldtypes plxc body-ctxt)
          (let-values ([(e1 ret1 types1 t-types1 f-types1)
                        (Expr e1 'value oldtypes plxc)])
            (cond
              [(predicate-implies? ret1 'bottom) (unwrapped-error ctxt e1)]
              [else
               (let-values ([(e2 ret2 types2 t-types2 f-types2 bottom2?)
                             (Expr/call e2 body-ctxt types1 oldtypes plxc)])
                 (values `(call ,preinfo ,pr ,e1 ,e2)
                         (if (predicate-implies? ret1 'bottom) ; check if necesary
                             'bottom
                             ret2)
                         types2 t-types2 f-types2))])))

        (define-specialize/unrestricted 2 $call-setting-continuation-attachment
          ;; body is in 'tail context, because called with a mark
          [(e1 e2) (handle-call-attachment preinfo pr e1 e2 ctxt oldtypes plxc 'tail)])

        (define-specialize/unrestricted 2 $call-getting-continuation-attachment
          [(e1 e2) (handle-call-attachment preinfo pr e1 e2 ctxt oldtypes plxc ctxt)])

        (define-specialize/unrestricted 2 $call-consuming-continuation-attachment
          [(e1 e2) (handle-call-attachment preinfo pr e1 e2 ctxt oldtypes plxc ctxt)]))
        
      (let ()
        (define (handle-dynamic-wind critical? in body out ctxt oldtypes plxc)
          (let*-values ([(critical? rcritical? tcritical? t-tcritical? f-tcritical?)
                         (if critical?
                             (Expr critical? 'value oldtypes plxc)
                             (values #f #f oldtypes #f #f))]
                        [(ìn rin tin t-tin f-tin in-bottom?)
                         (Expr/call in 'value tcritical? oldtypes plxc)]
                        [(body rbody tbody t-tbody f-tbody body-bottom?)
                         (Expr/call body 'value tin oldtypes plxc)] ; it's almost possible to use ctxt instead of 'value here
                        [(out rout tout t-tout f-tout out-bottom?)
                         (Expr/call out 'value tin oldtypes plxc)]) ; use tin instead of tbody in case of error or jump.
            (let* ([n-types (pred-env-intersect/base tbody tout tin)]
                   [t-types (and (eq? ctxt 'test)
                                 t-tbody
                                 (pred-env-rebase t-tbody tin n-types))]
                   [f-types (and (eq? ctxt 'test)
                                 f-tbody
                                 (pred-env-rebase f-tbody tin n-types))])
              (values critical? in body out rbody n-types t-types f-types))))
        
        (define-specialize/unrestricted 2 r6rs:dynamic-wind
          [(in body out) (let-values ([(critical? in body out ret n-types t-types f-types)
                                       (handle-dynamic-wind #f in body out ctxt oldtypes plxc)])
                           (values `(call ,preinfo ,pr ,in ,body ,out)
                                   ret n-types t-types f-types))])
        (define-specialize/unrestricted 2 dynamic-wind
          [(in body out) (let-values ([(critical? in body out ret n-types t-types f-types)
                                       (handle-dynamic-wind #f in body out ctxt oldtypes plxc)])
                           (values `(call ,preinfo ,pr ,in ,body ,out)
                                   ret n-types t-types f-types))]
          [(critical? in body out) (let-values ([(critical? in body out ret n-types t-types f-types)
                                                 (handle-dynamic-wind critical? in body out ctxt oldtypes plxc)])
                                     (values `(call ,preinfo ,pr ,critical? ,in ,body ,out)
                                             ret n-types t-types f-types))])
      )

  ))

  (with-output-language (Lsrc Expr)
  
  ; Main entry point to analyze a call to a primitive
  ; recursively analyze the expressions in e*
  (define (fold-call/primref preinfo pr e* ctxt oldtypes plxc)
    (fold-primref/unrestricted preinfo pr e* ctxt oldtypes plxc))

  ; Good reentry point after a reduction changes the primitive,
  ; to apply the special cases and handlers of the new primivive.
  ; This does not call the hanldlers defined usind define-specialize/unrestricted
  (define (fold-call/primref/shallow preinfo pr e* ret r* ctxt ntypes oldtypes plxc)
    (fold-primref/add-ret preinfo pr e* ret r* ctxt ntypes oldtypes plxc))

  (define (fold-primref/unrestricted preinfo pr e* ctxt oldtypes plxc)
    (let* ([flags (primref-flags pr)]
           [prim-name (primref-name pr)]
           [handler (or (and (all-set? (prim-mask unsafe) flags)
                             (all-set? (prim-mask cptypes3x) flags)
                             ($sgetprop prim-name 'cptypes3x #f))
                        (and (all-set? (prim-mask cptypes2x) flags)
                             ($sgetprop prim-name 'cptypes2x #f)))])
      (if handler
          (call-with-values
            (lambda () (handler preinfo pr e* ctxt oldtypes plxc))
            (case-lambda
              [(ir2 ret2 types2 t-types2 f-types2)
               (values ir2 ret2 types2 t-types2 f-types2)]
              [(v)
               (if (or (not v) (eq? v (void)))
                   (fold-primref/expand preinfo pr e* ctxt oldtypes plxc)
                   ($oops 'fold-primref "wrong result of handler of  ~s" prim-name))]
              [else
               ($oops 'fold-primref "wrong result of handler of ~s" prim-name)]))
          (fold-primref/expand preinfo pr e* ctxt oldtypes plxc))))

  (define (fold-primref/expand preinfo pr e* ctxt oldtypes plxc)
    (let-values ([(ntypes e* r* t* t-t* f-t*)
                  (map-Expr/delayed e* oldtypes plxc)])
      (cond
        [(ormap (lambda (e r) (and (predicate-implies? r 'bottom) e)) e* r*)
         => (lambda (e) (unwrapped-error ctxt e))]
        [(eq? ntypes pred-env-bottom)
         (let ([e* (map ensure-single-value e* r*)])
           (values (make-seq ctxt (make-seq* 'effect e*) void-rec)
                   'bottom pred-env-bottom #f #f))]
         [else
          (fold-primref/add-ret preinfo pr e* #f r* ctxt ntypes oldtypes plxc)])))

  (define (fold-primref/add-ret preinfo pr e* ret r* ctxt ntypes oldtypes plxc)
    (let ([ret (predicate-intersect ret (primref->result-predicate pr (length e*)))])
      (fold-primref/try-unsafe preinfo pr e* ret r* ctxt ntypes oldtypes plxc)))

  (define (fold-primref/try-unsafe preinfo pr e* ret r* ctxt ntypes oldtypes plxc)
    (let* ([unsafe (all-set? (prim-mask unsafe) (primref-flags pr))]
           [len (length e*)]
           [err/immed (or (predicate-implies? ret 'bottom)
                          (not (arity-okay? (primref-arity pr) len))
                          (preinfo-call-no-return? preinfo))]
           [to-unsafe (and (not unsafe)
                           (all-set? (prim-mask safeongoodargs) (primref-flags pr)))])
      (let-values ([(err/cptypes nr* ntypes to-unsafe)
                    (let loop ([e* e*] [r* r*] [n 0] [rev-nr* '()] [ntypes ntypes] [err err/immed] [to-unsafe to-unsafe])
                      (if (null? e*)
                          (values err (reverse rev-nr*) ntypes to-unsafe)
                          (let* ([r (car r*)]
                                 [pred (primref->argument-predicate pr n len #t)]
                                 [pred* (primref->argument-predicate pr n len #f)]
                                 [nr (predicate-intersect r pred)])
                            (loop (cdr e*)
                                  (cdr r*)
                                  (fx+ n 1)
                                  (cons nr rev-nr*)
                                  (pred-env-add/ref ntypes (car e*) pred plxc)
                                  (or err (predicate-implies? nr 'bottom))
                                  (and to-unsafe (predicate-implies? r pred*))))))])
        (cond
          [err/immed
           (values `(call ,preinfo ,pr ,e* ...) 'bottom pred-env-bottom #f #f)]
          [(or err/cptypes (eq? ntypes pred-env-bottom))
           (values `(call ,(preinfo->preinfo/no-return preinfo) ,pr ,e* ...)
                   'bottom pred-env-bottom #f #f)]
          [else
           (let ([pr (if to-unsafe
                         (primref->unsafe-primref pr)
                         pr)]
                 [r* (if unsafe nr* r*)])
             (fold-primref/try-predicate preinfo pr e* ret r* ctxt ntypes oldtypes plxc))]))))

  (define (wrap/result ctxt ir qret ntypes)
    ; Assume qret is a quoted constant, that can be used as result in the expression
    ; and also as the the predicate in ret.
    (let ([ir (cond
                [(eq? ctxt 'effect)
                 ir]
                [(and (eq? ctxt 'tail)
                      (>= (debug-level) 2)
                      (not (safe-tail? ir)))
                 ir]
                [else
                 (make-seq ctxt ir qret)])])
       (values ir qret ntypes #f #f)))

  (define (fold-primref/try-predicate preinfo pr e* ret r* ctxt ntypes oldtypes plxc)
    (cond
      [(not (and (fx= (length e*) 1) (primref->predicate pr #t)))
       (fold-primref/normal preinfo pr e* ret r* ctxt ntypes #f #f oldtypes plxc)]
      [else
       (let ([e (car e*)]
             [r (predicate-intersect (car r*)
                                     (primref->argument-predicate pr 0 1 #t))])
         (cond
           [(predicate-implies? r (primref->predicate pr #f))
            (wrap/result ctxt `(call ,preinfo ,pr ,e) true-rec ntypes)]
           [(predicate-disjoint? r (primref->predicate pr #t))
            (wrap/result ctxt `(call ,preinfo ,pr ,e) false-rec ntypes)]
           [else
            (let ([ttypes (and (eq? ctxt 'test)
                               (pred-env-add/ref ntypes e (primref->predicate pr #t) plxc))]
                  [ftypes (and (eq? ctxt 'test)
                               (pred-env-add/not/ref ntypes e (primref->predicate pr #f) plxc))])
              (fold-primref/normal preinfo pr e* ret r* ctxt ntypes ttypes ftypes oldtypes plxc))]))]))

  (define (fold-primref/normal preinfo pr e* ret r* ctxt ntypes ttypes ftypes oldtypes plxc)
    (let* ([flags (primref-flags pr)]
           [prim-name (primref-name pr)]
           [handler (or (and (all-set? (prim-mask unsafe) flags)
                             (all-set? (prim-mask cptypes3) flags)
                             ($sgetprop prim-name 'cptypes3 #f))
                        (and (all-set? (prim-mask cptypes2) flags)
                             ($sgetprop prim-name 'cptypes2 #f)))])
      (if handler
          (call-with-values
            (lambda () (handler preinfo pr e* ret r* ctxt ntypes oldtypes plxc))
            (case-lambda
              [(ir2 ret2 types2 t-types2 f-types2)
               (values ir2 ret2 types2 t-types2 f-types2)]
              [(v)
               (if (or (not v) (eq? v (void)))
                   (fold-primref/default preinfo pr e* ret r* ctxt ntypes ttypes ftypes oldtypes plxc)
                   ($oops 'fold-primref "wrong result of handler of ~s" prim-name))]
              [else
               ($oops 'fold-primref "wrong result of handler of ~s" prim-name)]))
          (fold-primref/default preinfo pr e* ret r* ctxt ntypes ttypes ftypes oldtypes plxc))))

  (define (fold-primref/default preinfo pr e* ret r* ctxt ntypes ttypes ftypes oldtypes plxc)
    (values `(call ,preinfo ,pr ,e* ...) ret ntypes ttypes ftypes))

  (define (fold-call/lambda preinfo e0 e* ctxt oldtypes plxc)
    (define (finish preinfo preinfo2 x* interface body e* r* ntypes)
       (let ([ntypes/x (fold-left (lambda (t x p) (pred-env-add t x p plxc)) ntypes x* r*)])
         (let*-values ([(body ret n-types/x t-types/x f-types/x)
                       (Expr body ctxt ntypes/x plxc)]
                       [(n-types t-types f-types)
                        (pred-env-triple-filter/base n-types/x t-types/x f-types/x x* ctxt ntypes plxc)])
          (values `(call ,preinfo (case-lambda ,preinfo2 (clause (,x* ...) ,interface ,body)) ,e* ...)
                  ret n-types t-types f-types))))
    (define (bad-arity preinfo e0 e* ctxt ntypes)
      (let*-values ([(e0 ret0 n-types0 t-types0 f-types0)
                     (Expr e0 'value ntypes plxc)])
        (values `(call ,preinfo ,e0 ,e* ...)
               'bottom pred-env-bottom #f #f)))
    (define (cut-r* r* n)
      (let loop ([i n] [r* r*])
        (if (fx= i 0)
            (list (if (null? r*) null-rec pair-pred))
            (cons (car r*) (loop (fx- i 1) (cdr r*))))))
    (let*-values ([(ntypes e* r* t* t-t* f-t*)
                   (map-Expr/delayed e* oldtypes plxc)])
      (cond
        [(ormap (lambda (e r) (and (predicate-implies? r 'bottom) e)) e* r*)
         => (lambda (e) (unwrapped-error ctxt e))]
        [else
         (nanopass-case (Lsrc Expr) e0
           [(case-lambda ,preinfo2 (clause (,x** ...) ,interface* ,body*) ...)
            (let ([len (length e*)])
              (let loop ([x** x**] [interface* interface*] [body* body*])
                (cond
                  [(null? interface*)
                   (bad-arity preinfo e0 e* ctxt ntypes)]
                  [else
                   (let ([interface (car interface*)])
                     (cond
                       [(fx< interface 0)
                        (let ([nfixed (fxlognot interface)])
                          (if (fx>= len nfixed)
                              (let ([r* (cut-r* r* nfixed)])
                                (finish preinfo preinfo2 (car x**) interface (car body*) e* r* ntypes))
                              (loop (cdr x**) (cdr interface*) (cdr body*))))]
                       [else
                        (if (fx= interface len)
                            (finish preinfo preinfo2 (car x**) interface (car body*) e* r* ntypes)
                            (loop (cdr x**) (cdr interface*) (cdr body*)))]))])))])])))

   (define (pred-env-triple-filter/base ntypes ttypes ftypes x* ctxt base plxc)
     (let* ([ttypes (and (not (eq? ntypes ttypes)) ttypes)]
            [ntypes (and (not (eq? ntypes ttypes)) ntypes)] 
            [ntypes (fold-left (lambda (f x) (pred-env-remove/base f x base plxc)) ntypes x*)]
            [ttypes (and (eq? ctxt 'test)
                          ttypes
                          (fold-left (lambda (f x) (pred-env-remove/base f x ntypes plxc)) ttypes x*))]
            [ftypes (and (eq? ctxt 'test)
                          ftypes
                          (fold-left (lambda (f x) (pred-env-remove/base f x ntypes plxc)) ftypes x*))])
       (for-each (lambda (x) (prelex-operand-set! x #f)) x*)
       (values ntypes ttypes ftypes)))

  (define (fold-call/other preinfo e0 e* ctxt oldtypes plxc)
    (let*-values ([(ntypes e* r* t* t-t* f-t*)
                   (map-Expr/delayed e* oldtypes plxc)]
                  [(e0 ret0 types0 t-types0 f-types0 e0-bottom?)
                   (Expr/call e0 'tail ntypes oldtypes plxc)])
      (cond
        [(or (and e0-bottom? e0)
             (ormap (lambda (e r) (and (predicate-implies? r 'bottom) e)) e* r*))
         => (lambda (e) (unwrapped-error ctxt e))]
        [else
         (values `(call ,preinfo ,e0 ,e* ...)
                 (if (preinfo-call-no-return? preinfo) 'bottom ret0) types0 t-types0 f-types0)])))

  (define (map-Expr/delayed e* oldtypes plxc)
    (define first-pass* (map (lambda (e)
                               (nanopass-case (Lsrc Expr) e
                                 [(case-lambda ,preinfo ,cl* ...)
                                  (cons 'delayed e)]
                                 [else
                                   (cons 'ready
                                         (call-with-values
                                           (lambda () (Expr e 'value oldtypes plxc))
                                           list))]))
                             e*))
    (define fp-types (fold-left (lambda (t x)
                                  (if (eq? (car x) 'ready)
                                      (pred-env-intersect/base t (caddr (cdr x)) oldtypes)
                                      t))
                                oldtypes
                                first-pass*))
    (define second-pass* (map (lambda (e)
                                (cond
                                  [(eq? (car e) 'delayed)
                                   (call-with-values
                                            (lambda () (Expr (cdr e) 'value fp-types plxc))
                                            list)]
                                  [else
                                   (cdr e)]))
                              first-pass*))
    (define sp-types fp-types) ; since they are only lambdas, they add no new info.
    (define untransposed (if (null? second-pass*)
                             '(() () () () ())
                             (apply map list second-pass*)))
    (apply values sp-types untransposed))

  (define (map-values l f v*)
    ; `l` is the default length, in case `v*` is null. 
    (if (null? v*)
      (apply values (make-list l '()))
      (let ()
        (define transposed (map (lambda (x)
                                  (call-with-values
                                    (lambda () (f x))
                                    list))
                                v*))
        (define good (apply map list transposed))
        (apply values good))))

  (define (Expr/fix-tf-types ir ctxt types plxc)
    (let-values ([(ir ret types t-types f-types)
                  (Expr ir ctxt types plxc)])
      (values ir ret
              types
              (if (predicate-implies? ret false-rec)
                  pred-env-bottom
                  (or t-types types))
              (if (predicate-implies? ret true-pred)
                  pred-env-bottom
                  (or f-types types)))))

  (define (Expr/call ir ctxt types outtypes plxc) ; TODO: Add arity
    (nanopass-case (Lsrc Expr) ir
      [,pr (values pr (primref->result-predicate pr #f) types #f #f #f)]
      [(case-lambda ,preinfo ,cl* ...)
       (let loop ([cl* cl*]
                  [rev-rcl* '()]
                  [rret 'bottom]
                  [rtypes types]
                  [rt-types (and (eq? ctxt 'test) types)]
                  [rf-types (and (eq? ctxt 'test) types)])
         (cond
           [(null? cl*)
            (let ([retcl* (reverse rev-rcl*)]) 
              (values `(case-lambda ,preinfo ,retcl* ...)
                      rret rtypes rt-types rf-types #f))] 
           [else
            (nanopass-case (Lsrc CaseLambdaClause) (car cl*)
              [(clause (,x* ...) ,interface ,body)
               (let-values ([(body ret2 types2 t-types2 f-types2)
                             (Expr body ctxt types plxc)])
                 (let* ([cl2 (with-output-language (Lsrc CaseLambdaClause)
                                 `(clause (,x* ...) ,interface ,body))]
                        [t-types2 (or t-types2 types2)]
                        [f-types2 (or f-types2 types2)])
                   (for-each (lambda (x) (prelex-operand-set! x #f)) x*)
                   (cond
                     [(predicate-implies? ret2 'bottom)
                      (loop (cdr cl*) (cons cl2 rev-rcl*)
                            rret rtypes rt-types rf-types)]
                     [(predicate-implies? rret 'bottom)
                      (loop (cdr cl*) (cons cl2 rev-rcl*)
                            ret2 types2 t-types2 f-types2)]
                     [else
                      (let ([ntypes (pred-env-union/super-base rtypes types
                                                               types2 types
                                                               types
                                                               types)])
                        (loop (cdr cl*)
                              (cons cl2 rev-rcl*)
                              (predicate-union rret ret2)
                              ntypes 
                              (cond
                                [(not (eq? ctxt 'test))
                                 #f] ; don't calculate nt-types outside a test context
                                [(and (eq? rtypes rt-types)
                                      (eq? types2 t-types2))
                                 ntypes] ; don't calculate nt-types when it will be equal to ntypes
                                [else
                                 (pred-env-union/super-base rt-types rtypes
                                                            t-types2 types2
                                                            types
                                                            ntypes)])
                              (cond
                                [(not (eq? ctxt 'test))
                                 #f] ; don't calculate nt-types outside a test context
                                [(and (eq? rtypes rf-types)
                                      (eq? types2 f-types2))
                                 ntypes] ; don't calculate nt-types when it will be equal to ntypes
                                [else
                                 (pred-env-union/super-base rf-types rtypes
                                                            f-types2 types2
                                                            types
                                                            ntypes)])))])))])]))]
      [else
       (let-values ([(ir ret n-types t-types f-types)
                     (Expr ir 'value outtypes plxc)])
         (values ir
                (if (predicate-disjoint? ret 'procedure)
                    'bottom
                    #f)
                (pred-env-add/ref (pred-env-intersect/base n-types types outtypes)
                                  ir 'procedure plxc)
                #f #f (predicate-implies? ret 'bottom)))]))
  )

  (define-pass cptypes : Lsrc (ir ctxt types plxc) -> Lsrc (ret types t-types f-types)
    (Expr : Expr (ir ctxt types plxc) -> Expr (ret types t-types f-types)
      [(quote ,d)
       (values ir (datum->predicate d ir) types #f #f)]
      [(ref ,maybe-src ,x)
       (case ctxt
         [(test)
          (let ([t (pred-env-lookup types x plxc)])
            (cond
              [(predicate-implies? t true-pred)
               (values true-rec true-rec types #f #f)]
              [(predicate-implies? t false-rec)
               (values false-rec false-rec types #f #f)]
              [else
               (values ir t
                      types
                      (pred-env-add/ref types ir true-pred plxc) ; don't confuse it with true-rec
                      (pred-env-add/ref types ir false-rec plxc))]))]
         [else
           (let ([t (pred-env-lookup types x plxc)])
            (cond
              [(Lsrc? t)
               (nanopass-case (Lsrc Expr) t
                 [(quote ,d)
                  (guard (or (not (number? d))
                             ; To avoid problems with cross compilation and eq?-ness
                             ; ensure that it's a fixnum in both machines.
                             (and (fixnum? d)
                                  (target-fixnum? d))))
                  (values t t types #f #f)]
                 [else
                  (values ir t types #f #f)])]
               [else
                (values ir (or t ptr-pred) types #f #f)]))])] ; In case there is no saved type, use ptr-pred to mark it as single valued 
      [(seq ,[e1 'effect types plxc -> e1 ret1 types t-types f-types] ,e2)
       (cond
         [(predicate-implies? ret1 'bottom)
          (unwrapped-error ctxt e1)]
         [else
          (let-values ([(e2 ret types t-types f-types)
                        (Expr e2 ctxt types plxc)])
            (values (make-seq ctxt e1 e2) ret types t-types f-types))])]
      [(if ,[Expr/fix-tf-types : e1 'test types plxc -> e1 ret1 types1 t-types1 f-types1] ,e2 ,e3)
       (cond
         [(predicate-implies? ret1 'bottom) ;check bottom first
          (unwrapped-error ctxt e1)]
         [(predicate-implies? ret1 true-pred)
          (let-values ([(e2 ret types t-types f-types)
                        (Expr e2 ctxt types1 plxc)])
            (values (make-seq ctxt e1 e2) ret types t-types f-types))]
         [(predicate-implies? ret1 false-rec)
          (let-values ([(e3 ret types t-types f-types)
                        (Expr e3 ctxt types1 plxc)])
            (values (make-seq ctxt e1 e3) ret types t-types f-types))]
         [else
          (let-values ([(e2 ret2 types2 t-types2 f-types2)
                        (Expr/fix-tf-types e2 ctxt t-types1 plxc)]
                       [(e3 ret3 types3 t-types3 f-types3)
                        (Expr/fix-tf-types e3 ctxt f-types1 plxc)])
            (let ([ir `(if ,e1 ,e2 ,e3)])
              (cond
                [(and (predicate-implies? ret2 'bottom)  ;check bottom first
                      (predicate-implies? ret3 'bottom)) ;check bottom first
                 (values ir 'bottom pred-env-bottom #f #f)]
                [(predicate-implies? ret2 'bottom) ;check bottom first
                 (values (if (unsafe-unreachable? e2)
                             (make-seq ctxt e1 e3)
                             (if (or (< (debug-level) 2)
                                     (not (eq? ctxt 'tail)))
                                 (make-seq ctxt `(if ,e1 ,e2 ,void-rec) e3)
                                 ;; If `debug-level` >= 2, may need to keep in tail position
                                 ir))
                         ret3 types3 t-types3 f-types3)]
                [(predicate-implies? ret3 'bottom) ;check bottom first
                 (values (if (unsafe-unreachable? e3)
                             (make-seq ctxt e1 e2)
                             (if (or (< (debug-level) 2)
                                     (not (eq? ctxt 'tail)))
                                 (make-seq ctxt `(if ,e1 ,void-rec ,e3) e2)
                                 ;; As above:
                                 ir))
                         ret2 types2 t-types2 f-types2)]
                [else
                 (let ([new-types (pred-env-union/super-base types2 t-types1
                                                             types3 f-types1
                                                             types1
                                                             types1)])
                   (values ir
                           (predicate-union ret2 ret3)
                           new-types
                           (cond
                             [(not (eq? ctxt 'test))
                              #f] ; don't calculate t-types outside a test context
                             [(and (eq? types2 t-types2)
                                   (eq? types3 t-types3))
                              #f] ; don't calculate t-types when it will be equal to new-types
                             [else
                              (pred-env-union/super-base t-types2 t-types1
                                                         t-types3 f-types1
                                                         types1
                                                         new-types)])
                           (cond
                             [(not (eq? ctxt 'test))
                              #f] ; don't calculate f-types outside a test context
                             [(and (eq? types2 f-types2)
                                   (eq? types3 f-types3))
                              #f] ; don't calculate t-types when it will be equal to new-types
                             [else
                              (pred-env-union/super-base f-types2 t-types1
                                                         f-types3 f-types1
                                                         types1
                                                         new-types)])))])))])]
      [(set! ,maybe-src ,x ,[e 'value types plxc -> e ret types t-types f-types])
       (cond
         [(predicate-implies? ret 'bottom)
          (unwrapped-error ctxt e)]
         [else
          (values `(set! ,maybe-src ,x ,(if (non-literal-fixmediate? e ret)
                                            `(call ,(make-preinfo-call) ,(lookup-primref 3 '$fixmediate) ,e)
                                            e))
                  void-rec types #f #f)])]
      [(call ,preinfo ,pr ,e* ...)
       (fold-call/primref preinfo pr e* ctxt types plxc)]
      [(case-lambda ,preinfo ,cl* ...)
       (let ([cl* (map (lambda (cl)
                        (nanopass-case (Lsrc CaseLambdaClause) cl
                          [(clause (,x* ...) ,interface ,body)
                           (let-values ([(body ret types t-types f-types)
                                         (Expr body 'tail types plxc)]) ;use 'tail context just in case
                             (for-each (lambda (x) (prelex-operand-set! x #f)) x*)
                             (with-output-language (Lsrc CaseLambdaClause)
                               `(clause (,x* ...) ,interface ,body)))]))
                       cl*)])
         (values `(case-lambda ,preinfo ,cl* ...) 'procedure types #f #f))]
      [(call ,preinfo (case-lambda ,preinfo2 ,cl* ...) ,e*  ...)
       (fold-call/lambda preinfo `(case-lambda ,preinfo2 ,cl* ...) e* ctxt types plxc)]
      [(call ,preinfo (foreign (,conv* ...) ,name ,[e 'value types plxc -> e ret types t-types f-types] (,arg-type* ...) ,result-type)
             ,e* ...)
       (let-values ([(e* types)
                     (let loop ([e* e*] [e*-accum '()] [types types])
                       (cond
                         [(null? e*) (values (reverse e*-accum) types)]
                         [else
                          (let-values ([(e ret types t-type f-tyoes) (Expr (car e*) 'value types plxc)])
                            (loop (cdr e*) (cons e e*-accum) types))]))])
         (let ([ret (nanopass-case (Ltype Type) result-type
                      [(fp-fixnum) fixnum-pred]
                      [(fp-double-float) flonum-pred]
                      [(fp-single-float) flonum-pred]
                      [else #f])])
           (values `(call ,preinfo (foreign (,conv* ...) ,name ,e (,arg-type* ...) ,result-type) ,e* ...)
                   ret types #f #f)))]
      [(call ,preinfo ,e0 ,e*  ...)
       (fold-call/other preinfo e0 e* ctxt types plxc)]
      [(letrec ((,x* ,e*) ...) ,body)
       (let-values ([(ntypes e* r* t* t-t* f-t*)
                     (map-Expr/delayed e* types plxc)])
         (let ([ntypes/x (fold-left (lambda (t x p) (pred-env-add t x p plxc)) ntypes x* r*)])
           (let*-values ([(body ret n-types/x t-types/x f-types/x)
                         (Expr body ctxt ntypes/x plxc)]
                         [(n-types t-types f-types)
                          (pred-env-triple-filter/base n-types/x t-types/x f-types/x x* ctxt ntypes plxc)])
               (values `(letrec ([,x* ,e*] ...) ,body)
                       ret n-types t-types f-types))))]
      [(letrec* ((,x* ,e*) ...) ,body)
       (let*-values ([(e* ntypes/x)
                      (let loop ([x* x*] [e* e*] [types types] [rev-e* '()]) ; this is similar to an ordered-map
                        (if (null? x*)
                          (values (reverse rev-e*) types)
                          (let-values ([(e ret types t-types f-types)
                                        (Expr (car e*) 'value types plxc)])
                            (let ([types (pred-env-add types (car x*) ret plxc)])
                              (loop (cdr x*) (cdr e*) types (cons e rev-e*))))))]
                     [(body ret n-types/x t-types/x f-types/x)
                      (Expr body ctxt ntypes/x plxc)]
                     [(n-types t-types f-types)
                      (pred-env-triple-filter/base n-types/x t-types/x f-types/x x* ctxt types plxc)])
         (values `(letrec* ([,x* ,e*] ...) ,body)
                 ret n-types t-types f-types))]
      [,pr
       (values ir
               (and (all-set? (prim-mask proc) (primref-flags pr)) 'procedure)
               types #f #f)]
      [(foreign (,conv* ...) ,name ,[e 'value types plxc -> e ret types t-types f-types] (,arg-type* ...) ,result-type)
       (values `(foreign (,conv* ...) ,name ,e (,arg-type* ...) ,result-type)
               #f types #f #f)]
      [(fcallable (,conv* ...) ,[e 'value types plxc -> e ret types t-types f-types] (,arg-type* ...) ,result-type)
       (values `(fcallable (,conv* ...) ,e (,arg-type* ...) ,result-type)
               #f types #f #f)]
      [(record ,rtd ,[rtd-expr 'value types plxc -> rtd-expr ret-re types-re t-types-re f-types-re]
               ,[e* 'value types plxc -> e* r* t* t-t* f-t*] ...)
       (values `(record ,rtd ,rtd-expr ,e* ...)
               (rtd->record-predicate rtd-expr #t)
               (fold-left (lambda (f x) (pred-env-intersect/base f x types)) types t*)
               #f #f)]
      [(record-ref ,rtd ,type ,index ,[e 'value types plxc -> e ret types t-types f-types])
       (values `(record-ref ,rtd ,type ,index ,e)
               #f
               (pred-env-add/ref types e '$record plxc)
               #f #f)]
      [(record-set! ,rtd ,type ,index ,[e1 'value types plxc -> e1 ret1 types1 t-types1 f-types1]
                    ,[e2 'value types plxc -> e2 ret2 types2 t-types2 f-types2])
       (values `(record-set! ,rtd ,type ,index ,e1
                             ,(cond
                               [(and (eq? type 'scheme-object)
                                     (non-literal-fixmediate? e2 ret2))
                                `(call ,(make-preinfo-call)
                                       ,(lookup-primref 3 '$fixmediate)
                                       ,e2)]
                               [else e2]))
               void-rec
               (pred-env-add/ref (pred-env-intersect/base types1 types2 types)
                                 e1 '$record plxc)
               #f #f)]
      [(record-type ,rtd ,[e 'value types plxc -> e ret types t-types f-types])
       (values `(record-type ,rtd ,e)
               #f types #f #f)]
      [(record-cd ,rcd ,rtd-expr ,[e 'value types plxc -> e ret types t-types f-types])
       (values `(record-cd ,rcd ,rtd-expr ,e)
               #f types #f #f)]
      [(immutable-list (,[e* 'value types plxc -> e* r* t* t-t* f-t*] ...)
                       ,[e 'value types plxc -> e ret types t-types f-types])
       (values `(immutable-list (,e*  ...) ,e)
               (if (null? e*) null-rec $list-pred) types #f #f)]
      [(immutable-vector (,[e* 'value types plxc -> e* r* t* t-t* f-t*] ...)
                         ,[e 'value types plxc -> e ret types t-types f-types])
       (values `(immutable-vector (,e*  ...) ,e)
               ret types t-types f-types)]
      [(moi) (values ir #f types #f #f)]
      [(pariah) (values ir void-rec types #f #f)]
      [(cte-optimization-loc ,box ,[e 'value types plxc -> e ret types t-types f-types] ,exts)
       (values `(cte-optimization-loc ,box ,e ,exts)
               ret types #f #f)]
      [(cpvalid-defer ,e) (sorry! who "cpvalid leaked a cpvalid-defer form ~s" ir)]
      [(profile ,src) (values ir #f types #f #f)]
      [else ($oops who "unrecognized record ~s" ir)])

   ; body of cptypes
   (Expr ir ctxt types plxc)

    )

  ; friendly name to use in other internal functions
  ; so it is similar to Expr/call and Expr/fix-tf-types
  (define Expr cptypes)

  ; external version of cptypes: Lsrc -> Lsrc 
  (define (Scptypes ir)
    (let-values ([(ir ret types t-types f-types)
                  (Expr ir 'tail pred-env-empty (box 0))])
      ir))

    (set! $cptypes Scptypes)
)

; check to make sure all required handlers were seen, after expansion of the
; expression above has been completed
(let ()
  (define-syntax (test-handlers sxt)
    (for-each
      (lambda (sym)
        (let ([flags ($sgetprop sym '*flags* 0)])
          (when (all-set? (prim-mask cptypes2) flags)
            ; currently all the flags use the same bit
            (let ([used (map (lambda (key) (and (getprop sym key #f)
                                                (begin (remprop sym 'cp02) #t)))
                             '(cptypes2 cptypes3 cptypes2x cptypes3x))])
              (when (andmap not used)
                ($oops 'çptypes "no cptypes handler for ~s" sym))))))
      (oblist))
    #'(void))
  (test-handlers)
)
