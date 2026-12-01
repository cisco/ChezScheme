;;; fx.ms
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

(mat fixnum?
   (fixnum? (bitwise-and (- (random 1) 1) 7))
   (fixnum? (bitwise-and (- (random 1) 1) (most-positive-fixnum)))
   (not (fixnum? (bitwise-and (- (random 1) 1) (add1 (most-positive-fixnum)))))
   (fixnum? (bitwise-ior -7 (random 1)))
   (fixnum? (bitwise-ior (most-negative-fixnum) (random 1)))
   (not (fixnum? (bitwise-ior (sub1 (most-negative-fixnum)) (random 1))))
 )

(mat fx=
   (not (fx= 3 4))
   (not (fx= 4 3))
   (fx= 4 4)
   (not (fx= -4 4))
   (not (fx= 4 -4))
   (not (fx= -4 -3))
   (not (fx= -3 -4))
   (fx= -4)
   (fx= -4 -4)
   (fx= -4 -4 -4)
   (error? (fx= (list 'a)))
   (error? (fx= (+ (most-positive-fixnum) 1) 3 2))
   (error? (fx= (- (most-negative-fixnum) 1) 3))
   (guard (c [#t #t]) (fx= 3 4 (error #f "oops")))
   (guard (c [#t #t]) (fx= 3 (error #f "oops") 4))
   (guard (c [#t #t]) (fx= (error #f "oops") 3 4))
   (guard (c [#t #t]) (not (fx= (error #f "oops"))))
   (test-cp0-expansion eqv? '(fx= -3 -7) #f)
   (test-cp0-expansion eqv? '(fx= -3 0) #f)
   (test-cp0-expansion eqv? '(fx= 0 -3) #f)
   (test-cp0-expansion eqv? '(fx= 0 0) #t)
   (test-cp0-expansion eqv? '(fx= -3 -3) #t)
   (test-cp0-expansion eqv? '(fx= 12 12) #t)
   (test-cp0-expansion eqv? '(fx= -3 -7 -7) #f)
   (test-cp0-expansion eqv? '(fx= -3 -3 0) #f)
   (test-cp0-expansion eqv? '(fx= 0 -3 0) #f)
   (test-cp0-expansion eqv? '(fx= 0 0 0) #t)
   (test-cp0-expansion eqv? '(fx= -3 -3 -3) #t)
   (test-cp0-expansion eqv? '(fx= 12 12 12) #t)
 )

(mat fx<
   (fx< 3 4)
   (not (fx< 4 3))
   (not (fx< 4 4))
   (fx< -4 4)
   (not (fx< 4 -4))
   (fx< -4 -3)
   (not (fx< -3 -4))
   (not (fx< -4 -4))
   (not (fx< -4 -4))
   (not (fx< -4 -4 -4))
   (error? (fx< 'a))
   (error? (fx< (+ (most-positive-fixnum) 1) 3 2))
   (error? (fx< (- (most-negative-fixnum) 1) 3))
   (guard (c [#t #t]) (fx< 4 3 (error #f "oops")))
   (guard (c [#t #t]) (fx< 4 (error #f "oops") 3))
   (guard (c [#t #t]) (fx< (error #f "oops") 4 3))
   (guard (c [#t #t]) (not (fx< (error #f "oops"))))
   (test-cp0-expansion eqv? '(fx< -3 -7) #f)
   (test-cp0-expansion eqv? '(fx< -3 0) #t)
   (test-cp0-expansion eqv? '(fx< 0 -3) #f)
   (test-cp0-expansion eqv? '(fx< 0 0) #f)
   (test-cp0-expansion eqv? '(fx< -3 -3) #f)
   (test-cp0-expansion eqv? '(fx< 12 12) #f)
   (test-cp0-expansion eqv? '(fx< -3 -7 -7) #f)
   (test-cp0-expansion eqv? '(fx< -3 -2 0) #t)
   (test-cp0-expansion eqv? '(fx< -3 -3 0) #f)
   (test-cp0-expansion eqv? '(fx< 0 -3 0) #f)
   (test-cp0-expansion eqv? '(fx< 0 0 0) #f)
   (test-cp0-expansion eqv? '(fx< -3 -3 -3) #f)
   (test-cp0-expansion eqv? '(fx< 12 12 12) #f)
 )

(mat fx>
   (not (fx> 3 4))
   (fx> 4 3)
   (not (fx> 4 4))
   (not (fx> -4 4))
   (fx> 4 -4)
   (not (fx> -4 -3))
   (fx> -3 -4)
   (fx> -4)
   (not (fx> -4 -4))
   (not (fx> -4 -4 -4))
   (error? (fx> "hi"))
   (error? (fx> (+ (most-positive-fixnum) 1) 3 2))
   (error? (fx> (- (most-negative-fixnum) 1) 3))
   (guard (c [#t #t]) (fx> 3 4 (error #f "oops")))
   (guard (c [#t #t]) (fx> 3 (error #f "oops") 4))
   (guard (c [#t #t]) (fx> (error #f "oops") 3 4))
   (guard (c [#t #t]) (not (fx> (error #f "oops"))))
   (test-cp0-expansion eqv? '(fx> -3 -7) #t)
   (test-cp0-expansion eqv? '(fx> -3 0) #f)
   (test-cp0-expansion eqv? '(fx> 0 -3) #t)
   (test-cp0-expansion eqv? '(fx> 0 0) #f)
   (test-cp0-expansion eqv? '(fx> -3 -3) #f)
   (test-cp0-expansion eqv? '(fx> 12 12) #f)
   (test-cp0-expansion eqv? '(fx> -3 -7 -7) #f)
   (test-cp0-expansion eqv? '(fx> -3 -2 0) #f)
   (test-cp0-expansion eqv? '(fx> 0 -2 -3) #t)
   (test-cp0-expansion eqv? '(fx> -3 -3 0) #f)
   (test-cp0-expansion eqv? '(fx> 0 -3 0) #f)
   (test-cp0-expansion eqv? '(fx> 0 0 0) #f)
   (test-cp0-expansion eqv? '(fx> -3 -3 -3) #f)
   (test-cp0-expansion eqv? '(fx> 12 12 12) #f)
 )

(mat fx<=
   (fx<= 3 4)
   (not (fx<= 4 3))
   (fx<= 4 4)
   (fx<= -4 4)
   (not (fx<= 4 -4))
   (fx<= -4 -3)
   (not (fx<= -3 -4))
   (fx<= -4)
   (fx<= -4 -4)
   (fx<= -4 -4 -4)
   (error? (fx<= '(a . b)))
   (error? (fx<= (+ (most-positive-fixnum) 1) 3 2))
   (error? (fx<= (- (most-negative-fixnum) 1) 3))
   (guard (c [#t #t]) (fx<= 4 3 (error #f "oops")))
   (guard (c [#t #t]) (fx<= 4 (error #f "oops") 3))
   (guard (c [#t #t]) (fx<= (error #f "oops") 4 3))
   (guard (c [#t #t]) (not (fx<= (error #f "oops"))))
   (test-cp0-expansion eqv? '(fx<= -3 -7) #f)
   (test-cp0-expansion eqv? '(fx<= -3 0) #t)
   (test-cp0-expansion eqv? '(fx<= 0 -3) #f)
   (test-cp0-expansion eqv? '(fx<= 0 0) #t)
   (test-cp0-expansion eqv? '(fx<= -3 -3) #t)
   (test-cp0-expansion eqv? '(fx<= 12 12) #t)
   (test-cp0-expansion eqv? '(fx<= -3 -7 -7) #f)
   (test-cp0-expansion eqv? '(fx<= -3 -2 0) #t)
   (test-cp0-expansion eqv? '(fx<= 0 -2 -3) #f)
   (test-cp0-expansion eqv? '(fx<= -3 -3 0) #t)
   (test-cp0-expansion eqv? '(fx<= 0 -3 0) #f)
   (test-cp0-expansion eqv? '(fx<= 0 0 0) #t)
   (test-cp0-expansion eqv? '(fx<= -3 -3 -3) #t)
   (test-cp0-expansion eqv? '(fx<= 12 12 12) #t)
 )

(mat fx>=
   (not (fx>= 3 4))
   (fx>= 4 3)
   (fx>= 4 4)
   (not (fx>= -4 4))
   (fx>= 4 -4)
   (not (fx>= -4 -3))
   (fx>= -3 -4)
   (fx>= -4)
   (fx>= -4 -4)
   (fx>= -4 -4 -4)
   (error? (fx>= '(a . b)))
   (error? (fx>= (+ (most-positive-fixnum) 1) 3 2))
   (error? (fx>= (- (most-negative-fixnum) 1) 3))
   (guard (c [#t #t]) (fx>= 3 4 (error #f "oops")))
   (guard (c [#t #t]) (fx>= 3 (error #f "oops") 4))
   (guard (c [#t #t]) (fx>= (error #f "oops") 3 4))
   (guard (c [#t #t]) (not (fx<= (error #f "oops"))))
   (test-cp0-expansion eqv? '(fx>= -3 -7) #t)
   (test-cp0-expansion eqv? '(fx>= -3 0) #f)
   (test-cp0-expansion eqv? '(fx>= 0 -3) #t)
   (test-cp0-expansion eqv? '(fx>= 0 0) #t)
   (test-cp0-expansion eqv? '(fx>= -3 -3) #t)
   (test-cp0-expansion eqv? '(fx>= 12 12) #t)
   (test-cp0-expansion eqv? '(fx>= -3 -7 -7) #t)
   (test-cp0-expansion eqv? '(fx>= -3 -2 0) #f)
   (test-cp0-expansion eqv? '(fx>= 0 -2 -3) #t)
   (test-cp0-expansion eqv? '(fx>= -3 -3 0) #f)
   (test-cp0-expansion eqv? '(fx>= 0 -3 0) #f)
   (test-cp0-expansion eqv? '(fx>= 0 0 0) #t)
   (test-cp0-expansion eqv? '(fx>= -3 -3 -3) #t)
   (test-cp0-expansion eqv? '(fx>= 12 12 12) #t)
 )

(mat fx=?
   (not (fx=? 3 4))
   (not (fx=? 4 3))
   (fx=? 4 4)
   (not (fx=? -4 4))
   (not (fx=? 4 -4))
   (not (fx=? -4 -3))
   (not (fx=? -3 -4))
   (fx=? -4 -4)
   (fx=? -4 -4 -4)
   (error? (fx=? (list 'a) 3))
   (error? (fx=? (+ (greatest-fixnum) 1) 3 2))
   (error? (fx=? (- (least-fixnum) 1) 3))
   (error? (fx=? 1))
   (fx=? (least-fixnum) (- (expt 2 (- (fixnum-width) 1))))
   (fx=? (greatest-fixnum) (- (expt 2 (- (fixnum-width) 1)) 1))
   (guard (c [#t #t]) (fx=? 3 4 (error #f "oops")))
   (guard (c [#t #t]) (fx=? 3 (error #f "oops") 4))
   (guard (c [#t #t]) (fx=? (error #f "oops") 3 4))
   (guard (c [#t #t]) (not (fx=? (error #f "oops"))))
   (test-cp0-expansion eqv? '(fx=? -3 -7) #f)
   (test-cp0-expansion eqv? '(fx=? -3 0) #f)
   (test-cp0-expansion eqv? '(fx=? 0 -3) #f)
   (test-cp0-expansion eqv? '(fx=? 0 0) #t)
   (test-cp0-expansion eqv? '(fx=? -3 -3) #t)
   (test-cp0-expansion eqv? '(fx=? 12 12) #t)
   (test-cp0-expansion eqv? '(fx=? -3 -7 -7) #f)
   (test-cp0-expansion eqv? '(fx=? -3 -3 0) #f)
   (test-cp0-expansion eqv? '(fx=? 0 -3 0) #f)
   (test-cp0-expansion eqv? '(fx=? 0 0 0) #t)
   (test-cp0-expansion eqv? '(fx=? -3 -3 -3) #t)
   (test-cp0-expansion eqv? '(fx=? 12 12 12) #t)
 )

(mat fx<?
   (fx<? 3 4)
   (not (fx<? 4 3))
   (not (fx<? 4 4))
   (fx<? -4 4)
   (not (fx<? 4 -4))
   (fx<? -4 -3)
   (not (fx<? -3 -4))
   (not (fx<? -4 -4))
   (not (fx<? -4 -4))
   (not (fx<? -4 -4 -4))
   (error? (fx<? 'a 3))
   (error? (fx<? (+ (greatest-fixnum) 1) 3 2))
   (error? (fx<? (- (least-fixnum) 1) 3))
   (error? (fx<? 1))
   (guard (c [#t #t]) (fx<? 4 3 (error #f "oops")))
   (guard (c [#t #t]) (fx<? 4 (error #f "oops") 3))
   (guard (c [#t #t]) (fx<? (error #f "oops") 4 3))
   (guard (c [#t #t]) (not (fx<? (error #f "oops"))))
   (test-cp0-expansion eqv? '(fx<? -3 -7) #f)
   (test-cp0-expansion eqv? '(fx<? -3 0) #t)
   (test-cp0-expansion eqv? '(fx<? 0 -3) #f)
   (test-cp0-expansion eqv? '(fx<? 0 0) #f)
   (test-cp0-expansion eqv? '(fx<? -3 -3) #f)
   (test-cp0-expansion eqv? '(fx<? 12 12) #f)
   (test-cp0-expansion eqv? '(fx<? -3 -7 -7) #f)
   (test-cp0-expansion eqv? '(fx<? -3 -2 0) #t)
   (test-cp0-expansion eqv? '(fx<? 0 -2 -3) #f)
   (test-cp0-expansion eqv? '(fx<? -3 -3 0) #f)
   (test-cp0-expansion eqv? '(fx<? 0 -3 0) #f)
   (test-cp0-expansion eqv? '(fx<? 0 0 0) #f)
   (test-cp0-expansion eqv? '(fx<? -3 -3 -3) #f)
   (test-cp0-expansion eqv? '(fx<? 12 12 12) #f)
 )

(mat fx>?
   (not (fx>? 3 4))
   (fx>? 4 3)
   (not (fx>? 4 4))
   (not (fx>? -4 4))
   (fx>? 4 -4)
   (not (fx>? -4 -3))
   (fx>? -3 -4)
   (not (fx>? -4 -4))
   (not (fx>? -4 -4 -4))
   (error? (fx>? 3 "hi"))
   (error? (fx>? (+ (greatest-fixnum) 1) 3 2))
   (error? (fx>? (- (least-fixnum) 1) 3))
   (error? (fx>? 1))
   (guard (c [#t #t]) (fx>? 3 4 (error #f "oops")))
   (guard (c [#t #t]) (fx>? 3 (error #f "oops") 4))
   (guard (c [#t #t]) (fx>? (error #f "oops") 3 4))
   (guard (c [#t #t]) (not (fx>? (error #f "oops"))))
   (test-cp0-expansion eqv? '(fx>? -3 -7) #t)
   (test-cp0-expansion eqv? '(fx>? -3 0) #f)
   (test-cp0-expansion eqv? '(fx>? 0 -3) #t)
   (test-cp0-expansion eqv? '(fx>? 0 0) #f)
   (test-cp0-expansion eqv? '(fx>? -3 -3) #f)
   (test-cp0-expansion eqv? '(fx>? 12 12) #f)
   (test-cp0-expansion eqv? '(fx>? -3 -7 -7) #f)
   (test-cp0-expansion eqv? '(fx>? -3 -2 0) #f)
   (test-cp0-expansion eqv? '(fx>? 0 -2 -3) #t)
   (test-cp0-expansion eqv? '(fx>? -3 -3 0) #f)
   (test-cp0-expansion eqv? '(fx>? 0 -3 0) #f)
   (test-cp0-expansion eqv? '(fx>? 0 0 0) #f)
   (test-cp0-expansion eqv? '(fx>? -3 -3 -3) #f)
   (test-cp0-expansion eqv? '(fx>? 12 12 12) #f)
 )

(mat fx<=?
   (fx<=? 3 4)
   (not (fx<=? 4 3))
   (fx<=? 4 4)
   (fx<=? -4 4)
   (not (fx<=? 4 -4))
   (fx<=? -4 -3)
   (not (fx<=? -3 -4))
   (fx<=? -4 -4)
   (fx<=? -4 -4 -4)
   (error? (fx<=? 3 '(a . b)))
   (error? (fx<=? (+ (greatest-fixnum) 1) 3 2))
   (error? (fx<=? (- (least-fixnum) 1) 3))
   (error? (fx<=? 1))
   (guard (c [#t #t]) (fx<=? 4 3 (error #f "oops")))
   (guard (c [#t #t]) (fx<=? 4 (error #f "oops") 3))
   (guard (c [#t #t]) (fx<=? (error #f "oops") 4 3))
   (guard (c [#t #t]) (not (fx<=? (error #f "oops"))))
   (test-cp0-expansion eqv? '(fx<=? -3 -7) #f)
   (test-cp0-expansion eqv? '(fx<=? -3 0) #t)
   (test-cp0-expansion eqv? '(fx<=? 0 -3) #f)
   (test-cp0-expansion eqv? '(fx<=? 0 0) #t)
   (test-cp0-expansion eqv? '(fx<=? -3 -3) #t)
   (test-cp0-expansion eqv? '(fx<=? 12 12) #t)
   (test-cp0-expansion eqv? '(fx<=? -3 -7 -7) #f)
   (test-cp0-expansion eqv? '(fx<=? -3 -2 0) #t)
   (test-cp0-expansion eqv? '(fx<=? 0 -2 -3) #f)
   (test-cp0-expansion eqv? '(fx<=? -3 -3 0) #t)
   (test-cp0-expansion eqv? '(fx<=? 0 -3 0) #f)
   (test-cp0-expansion eqv? '(fx<=? 0 0 0) #t)
   (test-cp0-expansion eqv? '(fx<=? -3 -3 -3) #t)
   (test-cp0-expansion eqv? '(fx<=? 12 12 12) #t)
 )

(mat fx>=?
   (not (fx>=? 3 4))
   (fx>=? 4 3)
   (fx>=? 4 4)
   (not (fx>=? -4 4))
   (fx>=? 4 -4)
   (not (fx>=? -4 -3))
   (fx>=? -3 -4)
   (fx>=? -4 -4)
   (fx>=? -4 -4 -4)
   (error? (fx>=? 3 '(a . b)))
   (error? (fx>=? (+ (greatest-fixnum) 1) 3 2))
   (error? (fx>=? (- (least-fixnum) 1) 3))
   (error? (fx>=? 1))
   (guard (c [#t #t]) (fx>=? 3 4 (error #f "oops")))
   (guard (c [#t #t]) (fx>=? 3 (error #f "oops") 4))
   (guard (c [#t #t]) (fx>=? (error #f "oops") 3 4))
   (guard (c [#t #t]) (not (fx>=? (error #f "oops"))))
   (test-cp0-expansion eqv? '(fx>=? -3 -7) #t)
   (test-cp0-expansion eqv? '(fx>=? -3 0) #f)
   (test-cp0-expansion eqv? '(fx>=? 0 -3) #t)
   (test-cp0-expansion eqv? '(fx>=? 0 0) #t)
   (test-cp0-expansion eqv? '(fx>=? -3 -3) #t)
   (test-cp0-expansion eqv? '(fx>=? 12 12) #t)
   (test-cp0-expansion eqv? '(fx>=? -3 -7 -7) #t)
   (test-cp0-expansion eqv? '(fx>=? -3 -2 0) #f)
   (test-cp0-expansion eqv? '(fx>=? 0 -2 -3) #t)
   (test-cp0-expansion eqv? '(fx>=? -3 -3 0) #f)
   (test-cp0-expansion eqv? '(fx>=? 0 -3 0) #f)
   (test-cp0-expansion eqv? '(fx>=? 0 0 0) #t)
   (test-cp0-expansion eqv? '(fx>=? -3 -3 -3) #t)
   (test-cp0-expansion eqv? '(fx>=? 12 12 12) #t)
 )

(mat $fxu<
  (#%$fxu< 3 7)
  (#%$fxu< 3 -7)
  (not (#%$fxu< -3 -7))
  (not (#%$fxu< -3 7))
  (not (#%$fxu< -3 -3))
  (not (#%$fxu< 3 3))
  (not (#%$fxu< 0 0))
  (not (#%$fxu< -3 0))
  (#%$fxu< 0 -3)
  (not (#%$fxu< 3 0))
  (#%$fxu< 0 3)
  (error? (#%$fxu< 'a))
  (error? (#%$fxu< (+ (most-positive-fixnum) 1) 3 2))
  (error? (#%$fxu< (- (most-negative-fixnum) 1) 3))
  (guard (c [#t #t]) (#%$fxu< 4 3 (error #f "oops")))
  (guard (c [#t #t]) (#%$fxu< 4 (error #f "oops") 3))
  (guard (c [#t #t]) (#%$fxu< (error #f "oops") 4 3))
  (guard (c [#t #t]) (not (#%$fxu< (error #f "oops"))))
  (test-cp0-expansion eqv? '(#%$fxu< -3 -7) #f)
  (test-cp0-expansion eqv? '(#%$fxu< -3 0) #f)
  (test-cp0-expansion eqv? '(#%$fxu< 0 -3) #t)
 )

(mat fx-compare-value-position-select
  ; selects between immediates whose condition is a fixnum compare,
  ; materialized as a value: on machines with a conditional-select
  ; instruction, these compile to a compare and select instead of a
  ; branch, and must produce the same values the branchy form would.  All five
  ; signed relops in tail position, both argument orders, equal
  ; operands included.
  (let ([sel< (lambda (x y) (if (fx< x y) 1 2))]
        [sel<= (lambda (x y) (if (fx<= x y) 11 22))]
        [sel= (lambda (x y) (if (fx= x y) 111 222))]
        [sel> (lambda (x y) (if (fx> x y) 1111 2222))]
        [sel>= (lambda (x y) (if (fx>= x y) 11111 22222))])
    (and (eqv? (sel< 1 2) 1) (eqv? (sel< 2 1) 2) (eqv? (sel< 2 2) 2)
         (eqv? (sel<= 1 2) 11) (eqv? (sel<= 2 2) 11) (eqv? (sel<= 2 1) 22)
         (eqv? (sel= 2 2) 111) (eqv? (sel= 1 2) 222) (eqv? (sel= 2 1) 222)
         (eqv? (sel> 2 1) 1111) (eqv? (sel> 1 2) 2222) (eqv? (sel> 2 2) 2222)
         (eqv? (sel>= 2 1) 11111) (eqv? (sel>= 2 2) 11111) (eqv? (sel>= 1 2) 22222)))
  ; least/greatest immediates, and negative immediates
  (let ([sel (lambda (x y) (if (fx< x y) (most-negative-fixnum) (most-positive-fixnum)))])
    (and (eqv? (sel 1 2) (most-negative-fixnum))
         (eqv? (sel 2 1) (most-positive-fixnum))
         (eqv? (sel 2 2) (most-positive-fixnum))))
  (let ([sel (lambda (x y) (if (fx< x y) -1 0))])
    (and (eqv? (sel 1 2) -1) (eqv? (sel 2 1) 0) (eqv? (sel 2 2) 0)))
  ; same-destination set! in both branches (effect position), with the
  ; destination itself one of the compare operands: the select must
  ; still compare the original operand values
  (let ([f (lambda (x y) (if (fx< x y) (set! x 10) (set! x 20)) x)])
    (and (eqv? (f 1 2) 10) (eqv? (f 2 1) 20) (eqv? (f 2 2) 20)))
  (let ([f (lambda (x y) (if (fx< x y) (set! y 10) (set! y 20)) (fx+ x y))])
    (and (eqv? (f 1 2) 11) (eqv? (f 2 1) 22) (eqv? (f 2 2) 22)))
  (let ([f (lambda (x y) (if (fx<= x y) (set! x 10) (set! x 20)) x)])
    (and (eqv? (f 1 2) 10) (eqv? (f 2 2) 10) (eqv? (f 2 1) 20)))
  ; unsigned fixnum compare, negative operands exercising the unsigned
  ; condition
  (let ([sel (lambda (x y) (if (#%$fxu< x y) 1 2))])
    (and (eqv? (sel 1 2) 1) (eqv? (sel 2 1) 2)
         (eqv? (sel -1 2) 2) (eqv? (sel 2 -1) 1)
         (eqv? (sel -2 -1) 1) (eqv? (sel -1 -2) 2)))
  ; vector materialization of select results
  (let ([v (make-vector 4 0)])
    (vector-set! v 0 (if (fx< 1 2) 7 8))
    (vector-set! v 1 (if (fx< 2 1) 7 8))
    (vector-set! v 2 (if (fx= 3 3) 7 8))
    (vector-set! v 3 (if (fx> 3 3) 7 8))
    (equal? v '#(7 8 7 8)))
  ; compare feeding a branch is unchanged (test position)
  (eq? (if (fx< 1 2) 'yes 'no) 'yes)
  (eq? (if (fx< 2 1) 'yes 'no) 'no)
  (eq? (if (fx= 2 2) 'yes 'no) 'yes)
  ; results flowing through operators
  (eqv? (fx+ (if (fx< 1 2) 10 20) 1) 11)
  (eqv? (fx+ (if (fx< 2 1) 10 20) 1) 21)
  (eq? (not (eqv? (if (fx< 1 2) 1 2) 2)) #t)
  ; a loop whose body select must survive compilation whole
  (let loop ([n 1000] [acc 0])
    (if (fx= n 0)
        (eqv? acc 1500)
        (loop (fx- n 1) (fx+ acc (if (fx< (fxmodulo n 2) 1) 1 2)))))
  ; selects between the boolean immediates keep working both ways
  (let ([sel (lambda (x y) (if (fx< x y) #t #f))])
    (and (eq? (sel 1 2) #t) (eq? (sel 2 1) #f) (eq? (sel 2 2) #f)))
  (let ([sel (lambda (x y) (if (fx< x y) #f #t))])
    (and (eq? (sel 1 2) #f) (eq? (sel 2 1) #t) (eq? (sel 2 2) #t)))
  (let ([sel (lambda (x y) (if (fx< x y) #t #f))])
    (and (eq? (vector-ref (vector (sel 1 2)) 0) #t)
         (eq? (vector-ref (vector (sel 2 1)) 0) #f)))
  ; selects between variable values, not just immediates
  (let ([sel (lambda (x y c d) (if (fx< x y) c d))])
    (and (eqv? (sel 1 2 10 20) 10) (eqv? (sel 2 1 10 20) 20) (eqv? (sel 2 2 10 20) 20)))
  ; let-bound select result
  (let ([f (lambda (x y c d) (let ([a (if (fx< x y) c d)]) (fx+ a 1)))])
    (and (eqv? (f 1 2 10 20) 11) (eqv? (f 2 1 10 20) 21)))
  ; destination-is-then-value: the register emitter takes the
  ; then-value already in the destination with the inverted condition
  (let ([f (lambda (x y) (if (fx< x y) (set! x x) (set! x 5)) x)])
    (and (eqv? (f 1 2) 1) (eqv? (f 2 1) 5) (eqv? (f 2 2) 5)))
  ; min/max shapes: both arms are the destination and the other
  ; compare operand, in both orders, on every signed condition
  (let ([f (lambda (x y) (if (fx< x y) (set! x x) (set! x y)) x)])
    (and (eqv? (f 1 2) 1) (eqv? (f 2 1) 1) (eqv? (f 2 2) 2)))
  (let ([f (lambda (x y) (if (fx< x y) (set! x y) (set! x x)) x)])
    (and (eqv? (f 1 2) 2) (eqv? (f 2 1) 2) (eqv? (f 2 2) 2)))
  (let ([f (lambda (x y) (if (fx> x y) (set! x x) (set! x y)) x)])
    (and (eqv? (f 1 2) 2) (eqv? (f 2 1) 2) (eqv? (f 2 2) 2)))
  (let ([f (lambda (x y) (if (fx<= x y) (set! x x) (set! x y)) x)])
    (and (eqv? (f 1 2) 1) (eqv? (f 2 1) 1) (eqv? (f 2 2) 2)))
  ; flonum-compare selects, NaN taking the else value like the branch
  (let ([sel (lambda (x y) (if (fl< x y) 1 2))])
    (and (eqv? (sel 1.0 2.0) 1) (eqv? (sel 2.0 1.0) 2) (eqv? (sel 2.0 2.0) 2)
         (eqv? (sel +nan.0 2.0) 2) (eqv? (sel 2.0 +nan.0) 2)))
  (let ([sel (lambda (x y) (if (fl= x y) 1 2))])
    (and (eqv? (sel 2.0 2.0) 1) (eqv? (sel 1.0 2.0) 2)
         (eqv? (sel +nan.0 +nan.0) 2)))
  (let ([sel (lambda (x y) (if (fl< x y) #t #f))])
    (and (eq? (sel 1.0 2.0) #t) (eq? (sel 2.0 1.0) #f) (eq? (sel +nan.0 2.0) #f)))
  ; boundary operands: signed zeros compare equal (else path, ZF=1),
  ; infinities sit at the value-range ends, and a NaN operand takes the
  ; else value against an infinity exactly as against a finite number
  (let ([sel (lambda (x y) (if (fl< x y) #t #f))])
    (and (eq? (sel -0.0 0.0) #f) (eq? (sel 0.0 -0.0) #f)
         (eq? (sel -inf.0 +inf.0) #t) (eq? (sel +inf.0 -inf.0) #f)
         (eq? (sel +inf.0 +inf.0) #f) (eq? (sel -inf.0 -inf.0) #f)
         (eq? (sel +nan.0 +inf.0) #f) (eq? (sel -inf.0 +nan.0) #f)))
  (let ([sel (lambda (x y) (if (fl< x y) 10 20))])
    (and (eqv? (sel -0.0 0.0) 20) (eqv? (sel 0.0 -0.0) 20)
         (eqv? (sel -inf.0 +inf.0) 10) (eqv? (sel +inf.0 -inf.0) 20)
         (eqv? (sel +nan.0 -inf.0) 20) (eqv? (sel +inf.0 +nan.0) 20)))
  ; fixnum-extreme compare operands on the select conditions
  (let ([sel (lambda (x y) (if (fx< x y) 10 20))])
    (and (eqv? (sel (most-negative-fixnum) 0) 10)
         (eqv? (sel 0 (most-negative-fixnum)) 20)
         (eqv? (sel (most-negative-fixnum) (most-positive-fixnum)) 10)
         (eqv? (sel (most-positive-fixnum) (most-negative-fixnum)) 20)
         (eqv? (sel (most-positive-fixnum) (most-positive-fixnum)) 20)))
  ; the general immediate rule select(P, A, B) = B + (A-B)*b: a
  ; power-of-two A-B takes the arithmetic form (setcc, shift, add),
  ; a negative power-of-two difference swaps the arms with the
  ; inverted condition, and any other difference keeps the general
  ; select form; the compares are type-laundered so the unsafe
  ; predicate reaches the conversion
  (let ([sel (lambda (x y) (if (fx< (fx+ x 1) (fx+ y 1)) 40 8))])
    (and (eqv? (sel 0 1) 40) (eqv? (sel 1 0) 8) (eqv? (sel 0 0) 8)))
  (let ([sel (lambda (x y) (if (fx< (fx+ x 1) (fx+ y 1)) 8 40))])
    (and (eqv? (sel 0 1) 8) (eqv? (sel 1 0) 40) (eqv? (sel 0 0) 40)))
  (let ([sel (lambda (x y) (if (fx< (fx+ x 1) (fx+ y 1)) 13 6))])
    (and (eqv? (sel 0 1) 13) (eqv? (sel 1 0) 6) (eqv? (sel 0 0) 6)))
  (let ([sel (lambda (x y) (if (fl< (fl+ x 0.0) (fl+ y 0.0)) 40 8))])
    (and (eqv? (sel 1.0 2.0) 40) (eqv? (sel 2.0 1.0) 8) (eqv? (sel 2.0 2.0) 8)
         (eqv? (sel +nan.0 2.0) 8) (eqv? (sel 2.0 +nan.0) 8)))
  (let ([sel (lambda (x y) (if (fl< (fl+ x 0.0) (fl+ y 0.0)) 8 40))])
    (and (eqv? (sel 1.0 2.0) 8) (eqv? (sel 2.0 1.0) 40) (eqv? (sel 2.0 2.0) 40)
         (eqv? (sel +nan.0 2.0) 40)))
  ; mixed variable/immediate arms; both arm orders, on both condition
  ; families
  (let ([sel (lambda (x y) (if (fx< (fx+ x 1) (fx+ y 1)) x 5))])
    (and (eqv? (sel 1 2) 1) (eqv? (sel 2 1) 5) (eqv? (sel 2 2) 5)))
  (let ([sel (lambda (x y) (if (fx< (fx+ x 1) (fx+ y 1)) 10 y))])
    (and (eqv? (sel 1 2) 10) (eqv? (sel 2 1) 1) (eqv? (sel 2 2) 2)))
  (let ([sel (lambda (x y) (if (fl< (fl+ x 0.0) (fl+ y 0.0)) x 5))])
    (and (eqv? (sel 1.0 2.0) 1.0) (eqv? (sel 2.0 1.0) 5)
         (eqv? (sel +nan.0 2.0) 5) (eqv? (sel 2.0 +nan.0) 5)))
  (let ([sel (lambda (x y) (if (fl< (fl+ x 0.0) (fl+ y 0.0)) 10 y))])
    (and (eqv? (sel 1.0 2.0) 10) (eqv? (sel 2.0 1.0) 1.0)
         (eqv? (sel +nan.0 2.0) 2.0)))
  ; reverse flonum boolean selects with NaN, compiled with cp0
  ; bypassed: the opaque (#%$value (values ...)) arms keep cp0 from
  ; normalizing the if, so the arm order reaches the setcc
  ; materialization; NaN takes the else value, exactly as the branch
  (let ([sel (parameterize ([optimize-level 3]
                            [run-cp0 (lambda (cp0 x) x)])
               (compile '(lambda (x y)
                           (let ([r (if (fl< x y)
                                        (#%$value (values #f))
                                        (#%$value (values #t)))])
                             r))))])
    (and (eq? (sel 1.0 2.0) #f) (eq? (sel 2.0 1.0) #t) (eq? (sel 2.0 2.0) #t)
         (eq? (sel +nan.0 2.0) #t) (eq? (sel 2.0 +nan.0) #t)))
  (let ([sel (parameterize ([optimize-level 3]
                            [run-cp0 (lambda (cp0 x) x)])
               (compile '(lambda (x y)
                           (let ([r (if (fl< x y)
                                        (#%$value (values #t))
                                        (#%$value (values #f)))])
                             r))))])
    (and (eq? (sel 1.0 2.0) #t) (eq? (sel 2.0 1.0) #f) (eq? (sel 2.0 2.0) #f)
         (eq? (sel +nan.0 2.0) #f) (eq? (sel 2.0 +nan.0) #f)))
  ; fp-conditioned selects between variable values exercise the fpsel
  ; register form; NaN in either operand takes the else value, as the
  ; source branch does
  (let ([sel (lambda (x y a b) (if (fl< x y) a b))])
    (and (eqv? (sel 1.0 2.0 10 20) 10) (eqv? (sel 2.0 1.0 10 20) 20)
         (eqv? (sel 1.0 1.0 10 20) 20)
         (eqv? (sel +nan.0 2.0 10 20) 20) (eqv? (sel 2.0 +nan.0 10 20) 20)
         (eqv? (sel +nan.0 +nan.0 10 20) 20)))
  (let ([sel (lambda (x y a b) (if (fl<= x y) a b))])
    (and (eqv? (sel 1.0 2.0 10 20) 10) (eqv? (sel 2.0 2.0 10 20) 10)
         (eqv? (sel 2.0 1.0 10 20) 20) (eqv? (sel +nan.0 2.0 10 20) 20)))
  ; fl> and fl>= swap onto the fp</fp<= conditions via cpprim
  (let ([sel (lambda (x y a b) (if (fl> x y) a b))])
    (and (eqv? (sel 2.0 1.0 10 20) 10) (eqv? (sel 1.0 2.0 10 20) 20)
         (eqv? (sel 2.0 2.0 10 20) 20) (eqv? (sel +nan.0 1.0 10 20) 20)))
  (let ([sel (lambda (x y a b) (if (fl>= x y) a b))])
    (and (eqv? (sel 2.0 2.0 10 20) 10) (eqv? (sel 1.0 2.0 10 20) 20)
         (eqv? (sel 1.0 +nan.0 10 20) 20)))
  ; fl= equality selects: x86_64's ucomisd sets ZF=1 on unordered as
  ; well as on ordered-equal, so NaN must be checked separately;
  ; NaN takes the else value, and -0.0 = +0.0 takes the then value
  (let ([sel (lambda (x y) (if (fl= x y) 10 20))])
    (and (eqv? (sel 2.0 2.0) 10) (eqv? (sel 1.0 2.0) 20)
         (eqv? (sel +nan.0 +nan.0) 20) (eqv? (sel +nan.0 2.0) 20)
         (eqv? (sel 2.0 +nan.0) 20)
         (eqv? (sel -0.0 0.0) 10) (eqv? (sel +inf.0 +inf.0) 10)
         (eqv? (sel -inf.0 -inf.0) 10)))
  (let ([sel (lambda (x y) (if (fl= x y) #t #f))])
    (and (eq? (sel 1.0 1.0) #t) (eq? (sel 1.0 2.0) #f)
         (eq? (sel +nan.0 1.0) #f) (eq? (sel 1.0 +nan.0) #f)))
  (let ([sel (lambda (x y) (if (fl= x y) #f #t))])
    (and (eq? (sel 1.0 1.0) #f) (eq? (sel 1.0 2.0) #t)
         (eq? (sel +nan.0 1.0) #t) (eq? (sel 1.0 +nan.0) #t)))
  (let ([sel (lambda (x y a b) (if (fl= x y) a b))])
    (and (eqv? (sel 2.0 2.0 10 20) 10) (eqv? (sel 1.0 2.0 10 20) 20)
         (eqv? (sel +nan.0 2.0 10 20) 20) (eqv? (sel 2.0 +nan.0 10 20) 20)))
  ; fl= behind a lifted effect, laundered operands
  (let ([f (lambda (x y v)
             (if (begin (vector-set! v 0 9) (fl= (fl+ x 0.0) (fl+ y 0.0)))
                 10
                 20))])
    (let ([v (make-vector 1 0)])
      (and (eqv? (f 2.0 2.0 v) 10) (eqv? (f 1.0 2.0 v) 20)
           (eqv? (f +nan.0 2.0 v) 20) (eqv? (f 2.0 +nan.0 v) 20)
           (eqv? (vector-ref v 0) 9))))
  ; fl= destination-is-then-value: ordered-unequal and NaN both reach
  ; the else value
  (let ([f (lambda (x y c) (let ([a 7]) (if (fl= x y) (set! a a) (set! a c)) (fx+ a c)))])
    (and (eqv? (f 1.0 1.0 3) 10) (eqv? (f 1.0 2.0 3) 6)
         (eqv? (f +nan.0 1.0 3) 6) (eqv? (f 1.0 +nan.0 3) 6)))
  ; reverse fl= boolean selects with NaN, compiled with cp0 bypassed:
  ; the opaque (#%$value (values ...)) arms keep cp0 from normalizing
  ; the if, so the arm order reaches the emitters; NaN takes the else
  ; value in either order, and the then=#f order exercises the arith
  ; form's negated-shift path
  (let ([sel (parameterize ([optimize-level 3]
                            [run-cp0 (lambda (cp0 x) x)])
               (compile '(lambda (x y)
                           (let ([r (if (fl= x y)
                                        (#%$value (values #f))
                                        (#%$value (values #t)))])
                             r))))])
    (and (eq? (sel 1.0 1.0) #f) (eq? (sel 1.0 2.0) #t)
         (eq? (sel +nan.0 1.0) #t) (eq? (sel 1.0 +nan.0) #t)))
  (let ([sel (parameterize ([optimize-level 3]
                            [run-cp0 (lambda (cp0 x) x)])
               (compile '(lambda (x y)
                           (let ([r (if (fl= x y)
                                        (#%$value (values #t))
                                        (#%$value (values #f)))])
                             r))))])
    (and (eq? (sel 1.0 1.0) #t) (eq? (sel 1.0 2.0) #f)
         (eq? (sel +nan.0 1.0) #f) (eq? (sel 1.0 +nan.0) #f)))
  ; same-destination set! with uvar arms on an fp condition: the
  ; register allocator may coalesce the destination with either arm
  (let ([f (lambda (x y b c) (let ([a 7]) (if (fl< x y) (set! a b) (set! a c)) (fx+ a (fx+ b c))))])
    (and (eqv? (f 1.0 2.0 10 20) 40) (eqv? (f 2.0 1.0 10 20) 50)
         (eqv? (f 2.0 2.0 10 20) 50) (eqv? (f +nan.0 2.0 10 20) 50)))
  ; destination-is-then-value: the register emitter takes the
  ; then-value already in the destination with the inverted condition
  (let ([f (lambda (x y c) (let ([a 7]) (if (fl< x y) (set! a a) (set! a c)) (fx+ a c)))])
    (and (eqv? (f 1.0 2.0 3) 10) (eqv? (f 2.0 1.0 3) 6) (eqv? (f +nan.0 1.0 3) 6)))
  ; flonum min/max shapes; NaN takes the else arm, exactly as the
  ; source branch does
  (let ([f (lambda (x y) (if (fl< x y) (set! x x) (set! x y)) x)])
    (and (eqv? (f 1.0 2.0) 1.0) (eqv? (f 2.0 1.0) 1.0) (eqv? (f +nan.0 2.0) 2.0)))
  (let ([f (lambda (x y) (if (fl< x y) (set! x y) (set! x x)) x)])
    (and (eqv? (f 1.0 2.0) 2.0) (eqv? (f 2.0 1.0) 2.0) (eqv? (f +nan.0 2.0) +nan.0)))
  ; destination-is-else-value keeps the destination on the else path
  (let ([f (lambda (x y b) (let ([a 7]) (if (fl< x y) (set! a b) (set! a a)) (fx+ a b)))])
    (and (eqv? (f 1.0 2.0 3) 6) (eqv? (f 2.0 1.0 3) 10) (eqv? (f +nan.0 1.0 3) 10)))
  ; fixnum-conditioned same-destination set! between uvar arms
  (let ([f (lambda (x y b c) (let ([a 7]) (if (fx< x y) (set! a b) (set! a c)) (fx+ a (fx+ b c))))])
    (and (eqv? (f 1 2 10 20) 40) (eqv? (f 2 1 10 20) 50) (eqv? (f 2 2 10 20) 50)))
  ; select stored straight to memory
  (let ([v (make-vector 3 0)])
    (vector-set! v 0 (if (fx< 1 2) 10 20))
    (vector-set! v 1 (if (fx< 2 1) 10 20))
    (vector-set! v 2 (if (fx< 2 2) 10 20))
    (equal? v '#(10 20 20)))
  (let ([v (make-vector 2 0)])
    (let ([a 10] [b 20])
      (vector-set! v 0 (if (fx< 1 2) a b))
      (vector-set! v 1 (if (fx< 2 1) a b)))
    (equal? v '#(10 20)))
  (let ([v (make-vector 4 0)])
    (vector-set! v 0 (if (fl< 1.0 2.0) 10 20))
    (vector-set! v 1 (if (fl< 2.0 1.0) 10 20))
    (vector-set! v 2 (if (fl< 2.0 2.0) 10 20))
    (vector-set! v 3 (if (fl< +nan.0 2.0) 10 20))
    (equal? v '#(10 20 20 20)))
  (let ([v (make-vector 2 0)])
    (let ([a 10] [b 20])
      (vector-set! v 0 (if (fl<= 1.0 2.0) a b))
      (vector-set! v 1 (if (fl<= +nan.0 2.0) a b)))
    (equal? v '#(10 20)))
  ; effects ahead of the comparison in test position lift out of the
  ; branch, exposing the compare to the select conversion; the effect
  ; must still run exactly once, before the branch
  (let ([v (make-vector 1 0)])
    (and (eqv? (if (begin (vector-set! v 0 1) (fx< 1 2)) 10 20) 10)
         (eqv? (if (begin (vector-set! v 0 2) (fx< 2 1)) 10 20) 20)
         (eqv? (vector-ref v 0) 2)))
  (let ([v (make-vector 1 0)])
    (and (eqv? (if (begin (vector-set! v 0 3) (fl< 1.0 2.0)) 10 20) 10)
         (eqv? (if (begin (vector-set! v 0 4) (fl< +nan.0 2.0)) 10 20) 20)
         (eqv? (vector-ref v 0) 4)))
  (let ([v (make-vector 1 0)] [n 0])
    (if (begin (vector-set! v 0 5) (fx< 1 2)) (set! n 10) (set! n 20))
    (and (eqv? n 10) (eqv? (vector-ref v 0) 5)))
  ; flonum compare behind a lifted effect, with laundered
  ; (known-flonum, non-foldable) operands so the unsafe fp predicate
  ; reaches the arms-swap conversion at every level: NaN takes the else
  ; value exactly as the branch does, and the effect still runs exactly
  ; once.  Tail and effect position.
  (let ([f (lambda (x y v)
             (if (begin (vector-set! v 0 6) (fl< (fl+ x 0.0) (fl+ y 0.0)))
                 10
                 20))])
    (let ([v (make-vector 1 0)])
      (and (eqv? (f 1.0 2.0 v) 10) (eqv? (f 2.0 1.0 v) 20)
           (eqv? (f 2.0 2.0 v) 20) (eqv? (f +nan.0 2.0 v) 20)
           (eqv? (f 2.0 +nan.0 v) 20)
           (eqv? (vector-ref v 0) 6))))
  (let ([f (lambda (x y v)
             (if (begin (vector-set! v 0 7) (fl<= (fl+ x 0.0) (fl+ y 0.0)))
                 10
                 20))])
    (let ([v (make-vector 1 0)])
      (and (eqv? (f 2.0 2.0 v) 10) (eqv? (f 2.0 1.0 v) 20)
           (eqv? (f +nan.0 2.0 v) 20)
           (eqv? (vector-ref v 0) 7))))
  (let ([f (lambda (x y n v)
             (if (begin (vector-set! v 0 8) (fl< (fl+ x 0.0) (fl+ y 0.0)))
                 (set! n 10)
                 (set! n 20))
             (fx+ n (vector-ref v 0)))])
    (and (eqv? (f 1.0 2.0 0 (make-vector 1 0)) 18)
         (eqv? (f 2.0 1.0 0 (make-vector 1 0)) 28)
         (eqv? (f +nan.0 2.0 0 (make-vector 1 0)) 28)))
  ; calls in test position arrive as (eq? <tmp> #f) after the single
  ; call evaluation, with the arms swapping onto the comparison
  (eqv? (let ([f (lambda () #t)]) (if (f) 10 20)) 10)
  (eqv? (let ([f (lambda () #f)]) (if (f) 10 20)) 20)
  (eqv? (let ([f (lambda () 7)]) (if (f) 10 20)) 10)
  (eqv? (let ([f (lambda () #f)] [n 0])
          (if (f) (set! n 10) (set! n 20)) n) 20)
  ; unboxed flonum arms must not be selected as integers
  (let ([f (lambda (a b x y)
             (let ([x (fl+ x 1.0)] [y (fl+ y 1.0)])
               (let ([z (if (fx< a b) x y)])
                 (fl* z 2.0))))])
    (and (eqv? (f 1 2 1.5 2.5) 5.0) (eqv? (f 2 1 1.5 2.5) 7.0)))
  ; non-fixnum constants, and a mixture of variable and constant arms
  (let ([f (lambda (a b) (if (fx< a b) 'yes "no"))]
        [g (lambda (a b c) (if (fx< a b) c 'no))]
        [h (lambda (a b c) (if (fl< a b) 17 c))])
    (and (eq? (f 1 2) 'yes) (equal? (f 2 1) "no")
         (eq? (g 1 2 'c) 'c) (eq? (g 2 1 'c) 'no)
         (eqv? (h 1.0 2.0 'c) 17) (eq? (h 2.0 1.0 'c) 'c) (eq? (h +nan.0 1.0 'c) 'c)))
  ; comparison against a constant, either side, including a wide one
  (let ([f (lambda (a) (if (fx< a 10) 'small 'big))]
        [g (lambda (a) (if (fx< 10 a) 'big 'small))]
        [h (lambda (a) (if (fx< a (most-positive-fixnum)) 1 2))])
    (and (eq? (f 9) 'small) (eq? (f 10) 'big) (eq? (g 11) 'big) (eq? (g 10) 'small)
         (eqv? (h 0) 1) (eqv? (h (most-positive-fixnum)) 2)))
  ; values stored directly to memory
  (let ([f (lambda (v a b c d)
             (vector-set! v 0 (if (fx< a b) 10 20))
             (vector-set! v 1 (if (fx< a b) c d))
             (vector-set! v 2 (fx< a b))
             (vector-set! v 3 (fl< (fixnum->flonum a) (fixnum->flonum b)))
             v)])
    (and (equal? (f (make-vector 4) 1 2 'c 'd) '#(10 c #t #t))
         (equal? (f (make-vector 4) 2 1 'c 'd) '#(20 d #f #f))))
  ; tests built from `and`, `or`, and `not`
  (let ([f (lambda (a b c) (if (and (fx< a b) (fx< b c)) 1 2))]
        [g (lambda (a b c) (if (or (fx< a b) (fx< b c)) 1 2))]
        [h (lambda (a b) (if (not (fx< a b)) 1 2))])
    (and (eqv? (f 1 2 3) 1) (eqv? (f 1 2 2) 2) (eqv? (f 2 1 3) 2)
         (eqv? (g 1 2 0) 1) (eqv? (g 2 1 3) 1) (eqv? (g 2 2 2) 2)
         (eqv? (h 1 2) 2) (eqv? (h 2 1) 1)))
  ; selected value consumed as a test
  (let ([f (lambda (a b x y) (if (if (fx< a b) x y) 'one 'two))])
    (and (eq? (f 1 2 #t #f) 'one) (eq? (f 1 2 #f #t) 'two)
         (eq? (f 2 1 #t #f) 'two) (eq? (f 2 1 #f 7) 'one)))
 )

(mat fx-compare-boxed-select
  ; source-level min/max and clamps whose destination is an assigned
  ; variable: assignment conversion boxes the destination. The arms may
  ; write an mref cell directly or produce a uvar followed by a boxed
  ; writeback; both forms must materialize branchlessly. Cover the
  ; running-min self arm, signed and unsigned relops, both arm orders,
  ; safe-mode cold paths, mixed operands, boundaries, and loops.
  ; running min on an assigned variable (mref self arm)
  (let ([f (lambda (x y)
             (let ([m x])
               (set! m (if (fx< m y) m y))
               (set! m (if (fx< m y) m y))
               m))])
    (and (eqv? (f 5 3) 3) (eqv? (f 3 5) 3) (eqv? (f 4 4) 4)
         (eqv? (f (most-positive-fixnum) 0) 0)
         (eqv? (f (most-negative-fixnum) 0) (most-negative-fixnum))))
  ; running max, compare operands in the other order
  (let ([f (lambda (x y)
             (let ([m x])
               (set! m (if (fx> y m) y m))
               m))])
    (and (eqv? (f 5 3) 5) (eqv? (f 3 5) 5) (eqv? (f 4 4) 4)))
  ; unsigned comparison with the same self-mref arm
  (let ([f (lambda (x y)
             (let ([m x])
               (set! m (if (#%$fxu< m y) m y))
               m))])
    (and (eqv? (f 3 -7) 3) (eqv? (f -3 -7) -7)
         (eqv? (f -3 0) 0) (eqv? (f 0 -3) 0)))
  ; all five signed relops writing a boxed destination
  (let ([f (lambda (x y)
             (let ([a 0])
               (set! a (if (fx< x y) 10 20))
               (let ([r1 a])
                 (set! a (if (fx<= x y) 10 20))
                 (let ([r2 a])
                   (set! a (if (fx= x y) 10 20))
                   (let ([r3 a])
                     (set! a (if (fx>= x y) 10 20))
                     (let ([r4 a])
                       (set! a (if (fx> x y) 10 20))
                       (list r1 r2 r3 r4 a)))))))])
    (and (equal? (f 1 2) '(10 10 20 20 20))
         (equal? (f 2 1) '(20 20 20 10 10))
         (equal? (f 2 2) '(20 10 10 10 20))))
  ; immediate arms, including least/greatest fixnum and negatives
  (let ([f (lambda (x)
             (let ([a 0])
               (set! a (if (fx< x 5) (most-negative-fixnum) (most-positive-fixnum)))
               a))])
    (and (eqv? (f 3) (most-negative-fixnum))
         (eqv? (f 7) (most-positive-fixnum))
         (eqv? (f 5) (most-positive-fixnum))))
  ; clamp to a range with two boxed destinations
  (let ([f (lambda (x lo hi)
             (let ([r x])
               (set! r (if (fx< r lo) lo r))
               (set! r (if (fx> r hi) hi r))
               r))])
    (and (eqv? (f 1 3 7) 3) (eqv? (f 5 3 7) 5) (eqv? (f 9 3 7) 7)
         (eqv? (f 3 3 3) 3)))
  ; safe-mode type errors retain the cold path and the old destination
  (let ([f (parameterize ([optimize-level 0])
             (compile '(lambda (x y)
                         (let ([m x])
                           (guard (c [#t m])
                             (set! m (if (fx< m y) m y))
                             m)))))])
    (and (eqv? (f 1 2) 1) (eqv? (f 2 1) 1)
         (eqv? (f 'a 2) 'a) (eqv? (f 1 'a) 1)))
  ; effects in the predicate happen once, before the self-mref read
  (let* ([calls 0]
         [f (lambda (x)
             (let ([m x])
               (set! m (if (begin (set! calls (+ calls 1)) (fx< m 0)) m 0))
               m))])
    (and (eqv? (f -1) -1) (eqv? (f 1) 0) (eqv? calls 2)))
  ; distinct destinations must not be combined into one select
  (let ([f (lambda (x y)
             (let ([a 0] [b 0])
               (if (fx< x y) (set! a 1) (set! b 2))
               (list a b)))])
    (and (equal? (f 1 2) '(1 0)) (equal? (f 2 1) '(0 2))))
  ; an mref that is not read by the predicate must stay in its arm
  (let ([f (lambda (x y v)
             (let ([a 0])
               (set! a (if (fx< x y) (vector-ref v 0) 0))
               a))])
    (and (eqv? (f 1 2 (vector 7)) 7)
         (eqv? (f 2 1 #f) 0)))
  ; boxed destination fed by an unboxed source variable
  (let ([f (lambda (x y)
             (let ([a 0])
               (do ([i 50 (fx- i 1)])
                   ((fx= i 0) a)
                 (set! a (if (fx< x y) x y)))))])
    (and (eqv? (f 2 9) 2) (eqv? (f 9 2) 2) (eqv? (f -3 -9) -9)))
  ; float compare on boxed flonum cells: NaN takes the else value, and
  ; -0.0 = +0.0 takes the then value
  (let ([f (lambda (x y)
             (let ([a 0.0])
               (set! a (if (fl< x y) x y))
               a))])
    (and (eqv? (f 1.5 2.5) 1.5) (eqv? (f 2.5 1.5) 1.5)
         (eqv? (f +nan.0 1.0) 1.0) (eqv? (f 1.0 +nan.0) +nan.0)))
  (let ([f (lambda (x y)
             (let ([a 0.0])
               (set! a (if (fl= x y) x y))
               a))])
    (and (eqv? (f 1.5 1.5) 1.5) (eqv? (f 1.5 2.5) 2.5)
         (eqv? (f +nan.0 +nan.0) +nan.0)
         (eqv? (f -0.0 0.0) -0.0) (eqv? (f 0.0 -0.0) 0.0)))
  ; long accumulation loop through a boxed destination (the shape whose
  ; branchless form pays off on unpredictable data)
  (let ([f (lambda (n)
             (let ([s 0])
               (do ([i n (fx- i 1)])
                   ((fx= i 0) s)
                 (set! s (if (fx< (fxmodulo i 17) 5) (fx+ s 1) (fx- s 1))))))])
    (eqv? (f 1000) -412)))

(mat fx-compare-store-select
  ; selects whose destination is an object field rather than an
  ; assigned variable: a store of a select-able value writes the select
  ; directly into the field when no write barrier is needed, and
  ; otherwise selects into a temporary before the barriered store
  (let ()
    (define-record-type pt (fields (mutable a) (mutable b)) (nongenerative))
    (and
     ; record field with immediate arms
     (let ([f (lambda (r x y) (pt-a-set! r (if (fx< x y) 1 2)) (pt-a r))])
       (and (eqv? (f (make-pt 0 0) 1 2) 1)
            (eqv? (f (make-pt 0 0) 2 1) 2)
            (eqv? (f (make-pt 0 0) 2 2) 2)))
     ; record field with fixnum arms
     (let ([f (lambda (r x y) (pt-b-set! r (if (fx< x y) x y)) (pt-b r))])
       (and (eqv? (f (make-pt 0 0) 3 9) 3)
            (eqv? (f (make-pt 0 0) 9 3) 3)
            (eqv? (f (make-pt 0 0) (most-negative-fixnum) 0) (most-negative-fixnum))))
     ; record field with arbitrary arms, which need a write barrier
     (let ([f (lambda (r x y a b) (pt-a-set! r (if (fx< x y) a b)) (pt-a r))])
       (and (equal? (f (make-pt 0 0) 1 2 '(a) '(b)) '(a))
            (equal? (f (make-pt 0 0) 2 1 '(a) '(b)) '(b))))
     ; running min in a record field: the arm reads the destination field
     (let ([f (lambda (r y) (pt-a-set! r (if (fx< (pt-a r) y) (pt-a r) y)) (pt-a r))])
       (and (eqv? (f (make-pt 5 0) 3) 3) (eqv? (f (make-pt 3 0) 5) 3)))
     ; only the selected field changes
     (let ([r (make-pt 7 8)])
       (pt-b-set! r (if (fx< 1 2) 10 20))
       (and (eqv? (pt-a r) 7) (eqv? (pt-b r) 10)))))
  ; vector element and pair fields
  (let ([f (lambda (v x y) (vector-set! v 1 (if (fx< x y) x y)) v)])
    (and (equal? (f (vector 0 0 0) 4 6) '#(0 4 0))
         (equal? (f (vector 0 0 0) 6 4) '#(0 4 0))))
  (let ([f (lambda (p x y) (set-car! p (if (fx> x y) x y)) (set-cdr! p (if (fx> x y) y x)) p)])
    (and (equal? (f (cons 0 0) 4 6) '(6 . 4))
         (equal? (f (cons 0 0) 6 4) '(6 . 4))))
  ; both arms store to the same cell
  (let ([f (lambda (v x y) (if (fx< x y) (vector-set! v 0 1) (vector-set! v 0 2)) v)])
    (and (equal? (f (vector 0 0) 1 2) '#(1 0))
         (equal? (f (vector 0 0) 2 1) '#(2 0))))
  ; arms storing to different elements or objects must not be combined
  (let ([f (lambda (v x y) (if (fx< x y) (vector-set! v 0 1) (vector-set! v 1 2)) v)])
    (and (equal? (f (vector 0 0) 1 2) '#(1 0))
         (equal? (f (vector 0 0) 2 1) '#(0 2))))
  (let ([f (lambda (p q x y) (if (fx< x y) (set-car! p 1) (set-car! q 1)) (list p q))])
    (and (equal? (f (cons 0 0) (cons 0 0) 1 2) '((1 . 0) (0 . 0)))
         (equal? (f (cons 0 0) (cons 0 0) 2 1) '((0 . 0) (1 . 0)))))
  ; running min and clamp in a box: arms read the destination cell
  (let ([f (lambda (b y) (set-box! b (if (fx< (unbox b) y) (unbox b) y)) (unbox b))])
    (and (eqv? (f (box 5) 3) 3) (eqv? (f (box 3) 5) 3) (eqv? (f (box 4) 4) 4)))
  (let ([f (lambda (b lo hi)
             (set-box! b (if (fx< (unbox b) lo) lo (unbox b)))
             (set-box! b (if (fx> (unbox b) hi) hi (unbox b)))
             (unbox b))])
    (and (eqv? (f (box 1) 3 7) 3) (eqv? (f (box 5) 3 7) 5) (eqv? (f (box 9) 3 7) 7)))
  ; an element read that the predicate does not perform must stay in its arm
  (let ([f (lambda (v w x y) (vector-set! v 0 (if (fx< x y) (vector-ref w 0) 0)) v)])
    (and (equal? (f (vector 1) (vector 7) 1 2) '#(7))
         (equal? (f (vector 1) #f 2 1) '#(0))))
  ; safe mode: type errors leave the field unchanged
  (let ([f (parameterize ([optimize-level 0])
             (compile '(lambda (v x y)
                         (guard (c [#t v])
                           (vector-set! v 0 (if (fx< x y) x y))
                           v))))])
    (and (equal? (f (vector 0) 1 2) '#(1))
         (equal? (f (vector 0) 2 1) '#(1))
         (equal? (f (vector 0) 'a 1) '#(0))))
  ; fxvector and flvector elements
  (let ([f (lambda (v x y) (fxvector-set! v 0 (if (fx< x y) x y)) v)])
    (and (equal? (f (fxvector 0) 4 6) (fxvector 4))
         (equal? (f (fxvector 0) 6 4) (fxvector 4))))
  (let ([f (lambda (v x y) (flvector-set! v 0 (if (fl< x y) x y)) v)])
    (and (equal? (f (flvector 0.0) 1.5 2.5) (flvector 1.5))
         (equal? (f (flvector 0.0) +nan.0 2.5) (flvector 2.5)))))

(mat fx-compare-safe-op-select
  ; selects whose condition is a safe fixnum compare on arguments of
  ; unknown type: at optimize levels below 3 the compare arrives
  ; wrapped in the fixnum-check/error-call shape (if (if check cmp
  ; cold) t1 t2), and the wrapper is flattened so the hot path is
  ; still one cmp + cmovcc; the cold path keeps raising for non-fixnum
  ; arguments (error checks are ignored at level 3, where the compare
  ; is unchecked and this reduces to the value-position cases above)
  (let ([f (lambda (x y) (if (fx< x y) (set! x 10) (set! x 20)) x)])
    (and (eqv? (f 1 2) 10) (eqv? (f 2 1) 20) (eqv? (f 2 2) 20)
         (eqv? (f (most-negative-fixnum) (most-positive-fixnum)) 10)
         (eqv? (f (most-positive-fixnum) (most-negative-fixnum)) 20)))
  (error? ((lambda (x y) (if (fx< x y) (set! x 10) (set! x 20)) x) 'a 1))
  (error? ((lambda (x y) (if (fx< x y) (set! x 10) (set! x 20)) x) 1 'b))
  (error? ((lambda (x y) (if (fx< x y) 10 20)) 'a 1))
  ; tail position
  (let ([g (lambda (x y) (if (fx< x y) 10 20))])
    (and (eqv? (g 1 2) 10) (eqv? (g 2 1) 20) (eqv? (g 2 2) 20)
         (eqv? (g (most-negative-fixnum) (most-positive-fixnum)) 10)))
  ; mixed uvar/immediate arms
  (let ([h (lambda (x y a b) (if (fx< x y) (set! a 5) (set! a b)) a)])
    (and (eqv? (h 1 2 'c 33) 5) (eqv? (h 2 1 'c 33) 33)))
  ; under an operator: value position through a temp
  (let ([k (lambda (x y) (fx+ (if (fx< x y) 1 2) 3))])
    (and (eqv? (k 1 2) 4) (eqv? (k 2 1) 5) (eqv? (k 2 2) 5)))
  ; all five signed relops through the wrapper, tail position
  (let ([sel< (lambda (x y) (if (fx< x y) 1 2))]
        [sel<= (lambda (x y) (if (fx<= x y) 11 22))]
        [sel= (lambda (x y) (if (fx= x y) 111 222))]
        [sel> (lambda (x y) (if (fx> x y) 1111 2222))]
        [sel>= (lambda (x y) (if (fx>= x y) 11111 22222))])
    (and (eqv? (sel< 1 2) 1) (eqv? (sel< 2 2) 2)
         (eqv? (sel<= 1 2) 11) (eqv? (sel<= 2 2) 11)
         (eqv? (sel= 2 2) 111) (eqv? (sel= 1 2) 222)
         (eqv? (sel> 2 1) 1111) (eqv? (sel> 2 2) 2222)
         (eqv? (sel>= 2 2) 11111) (eqv? (sel>= 1 2) 22222)))
  ; unsigned compare through the wrapper
  (let ([selu (lambda (x y) (if (#%$fxu< x y) 1 2))])
    (and (eqv? (selu 1 2) 1) (eqv? (selu 2 1) 2)
         (eqv? (selu -1 2) 2) (eqv? (selu 2 -1) 1)))
  ; flonum compare through the wrapper, effect and tail position;
  ; NaN takes the else value, exactly as the branchy form
  (let ([fl (lambda (x y) (if (fl< x y) (set! x 1.5) (set! x 2.5)) x)])
    (and (eqv? (fl 1.0 2.0) 1.5) (eqv? (fl 2.0 1.0) 2.5) (eqv? (fl 1.0 1.0) 2.5)
         (eqv? (fl +nan.0 1.0) 2.5) (eqv? (fl 1.0 +nan.0) 2.5)))
  (let ([fl (lambda (x y) (if (fl< x y) 10.5 20.5))])
    (and (eqv? (fl 1.0 2.0) 10.5) (eqv? (fl 2.0 1.0) 20.5)
         (eqv? (fl +nan.0 1.0) 20.5)))
  (error? ((lambda (x y) (if (fl< x y) 1.5 2.5)) 'a 1.0))
  ; flonum equality through the safe-operation wrapper, effect and
  ; tail position: NaN takes the else value, and non-flonum arguments
  ; still raise
  (let ([fl (lambda (x y) (if (fl= x y) (set! x 1.5) (set! x 2.5)) x)])
    (and (eqv? (fl 1.0 1.0) 1.5) (eqv? (fl 1.0 2.0) 2.5)
         (eqv? (fl +nan.0 1.0) 2.5) (eqv? (fl 1.0 +nan.0) 2.5)))
  (let ([fl (lambda (x y) (if (fl= x y) 10.5 20.5))])
    (and (eqv? (fl 2.0 2.0) 10.5) (eqv? (fl 1.0 2.0) 20.5)
         (eqv? (fl +nan.0 1.0) 20.5)))
  (error? ((lambda (x y) (if (fl= x y) 1.5 2.5)) 'a 1.0))
  (error? ((lambda (x y) (if (fl= x y) 1.5 2.5)) 1.0 'b))
  ; single evaluation: the wrapper's check and the compare share
  ; the argument values, so both uses must see the same value (the
  ; counter sits in a box because mat clauses are evaled at top
  ; level, where closures cannot capture let-bound variables)
  (let ([count (box 0)])
    (let ([bump (lambda (x) (set-box! count (fx+ (unbox count) 1)) x)])
      (let ([r ((lambda (x y) (if (fx< x y) (set! x 10) (set! x 20)) x)
                (bump 1) (bump 2))])
        (and (eqv? r 10) (eqv? (unbox count) 2)))))
  ; the flattened form must stay correct across repeated calls
  (let ([f (lambda (x y) (if (fx< x y) (set! x 10) (set! x 20)) x)])
    (let loop ([i 0] [ok #t])
      (if (fx= i 100)
          ok
          (loop (fx+ i 1)
                (and ok (eqv? (f i (fx+ i 1)) 10))))))
  )

(mat fx+
   (eqv? (fx+ 3 0) 3)
   (eqv? (fx+ 3 1) 4)
   (eqv? (fx+ 3 4) 7)
   (eqv? (fx+ -3 4) 1)
   (eqv? (fx+ 3 -4) -1)
   (eqv? (fx+ 3 -3) 0)
   (eqv? (fx+ 3 3) 6)
   (eqv? (fx+) 0)
   (eqv? (fx+ 3) 3)
   (eqv? (fx+ 3 4 5) 12)
   (error? (fx+ '(a . b)))
   (error? (fx+ (most-positive-fixnum) 1))
   (error? (fx+ (+ (most-positive-fixnum) 1) 3 2))
   (error? (fx+ (- (most-negative-fixnum) 1) 3))
  ; test for bug introduced temporarily into 4.1q
   (eqv? (let* ((f (lambda (x) x)) (g (lambda (x) (f (fx+ x 1))))) (g 2)) 3)
   (eqv? (let* ((f (lambda (x) x)) (g (lambda (x) (f (fx+ 1 x))))) (g 2)) 3)
   (eqv? (let* ((f (lambda (x) x)) (g (lambda (x) (f (fx+ x x))))) (g 2)) 4)
   (eqv? (let* ((f (lambda (x) x)) (g (lambda (x) (f (fx+ (f x) 1))))) (g 2)) 3)
   (eqv? (let* ((f (lambda (x) x)) (g (lambda (x) (f (fx+ 1 (f x)))))) (g 2)) 3)
  ; test for bug introduced into 4.1s or before & fixed in 4.1v
   (eqv?
     (let ([f (lambda (n)
                (do ((i 0 (fx+ i 1)))
                    ((fx= i n))
                  (fx+ i 1)))])
       (f 1000))
     (void))
   (error? ; oops
     (fx+ 'a 'b (error #f "oops")))
   (error? ; oops
     (fx+ 'a (error #f "oops") 'c))
   (error? ; oops
     (fx+ (error #f "oops") 'b 'c))
   (error? ; #f is not a fixnum
     (fx+ 3 #f))
   (error? ; #f is not a fixnum
     (fx+ #f 3))
   (test-cp0-expansion eqv? '(fx+ 3 0) 3)
   (test-cp0-expansion eqv? '(fx+ 3 1) 4)
   (test-cp0-expansion eqv? '(fx+ 3 4) 7)
   (test-cp0-expansion eqv? '(fx+ -3 4) 1)
   (test-cp0-expansion eqv? '(fx+ 3 -4) -1)
   (test-cp0-expansion eqv? '(fx+ 3 -3) 0)
   (test-cp0-expansion eqv? '(fx+ 3 3) 6)
   (test-cp0-expansion eqv? '(fx+) 0)
   (test-cp0-expansion eqv? '(fx+ 3) 3)
   (test-cp0-expansion eqv? '(fx+ 3 4 5) 12)
 )

(mat r6rs:fx+
   (eqv? (r6rs:fx+ 3 0) 3)
   (eqv? (r6rs:fx+ 3 1) 4)
   (eqv? (r6rs:fx+ 3 4) 7)
   (eqv? (r6rs:fx+ -3 4) 1)
   (eqv? (r6rs:fx+ 3 -4) -1)
   (eqv? (r6rs:fx+ 3 -3) 0)
   (eqv? (r6rs:fx+ 3 3) 6)
   (error? (r6rs:fx+ '(a . b) 3))
   (error? (r6rs:fx+ (greatest-fixnum) 1))
   (error? (r6rs:fx+ (+ (greatest-fixnum) 1) 3))
   (error? (r6rs:fx+ (- (least-fixnum) 1) 3))
  ; test for bug introduced temporarily into 4.1q
   (eqv? (let* ((f (lambda (x) x)) (g (lambda (x) (f (r6rs:fx+ x 1))))) (g 2)) 3)
   (eqv? (let* ((f (lambda (x) x)) (g (lambda (x) (f (r6rs:fx+ 1 x))))) (g 2)) 3)
   (eqv? (let* ((f (lambda (x) x)) (g (lambda (x) (f (r6rs:fx+ x x))))) (g 2)) 4)
   (eqv? (let* ((f (lambda (x) x)) (g (lambda (x) (f (r6rs:fx+ (f x) 1))))) (g 2)) 3)
   (eqv? (let* ((f (lambda (x) x)) (g (lambda (x) (f (r6rs:fx+ 1 (f x)))))) (g 2)) 3)
  ; test for bug introduced into 4.1s or before & fixed in 4.1v
   (eqv?
     (let ([f (lambda (n)
                (do ((i 0 (r6rs:fx+ i 1)))
                    ((fx= i n))
                  (r6rs:fx+ i 1)))])
       (f 1000))
     (void))
   (error? ; #f is not a fixnum
     (fx+ 3 #f))
   (error? ; #f is not a fixnum
     (fx+ #f 3))
   (test-cp0-expansion eqv? '(r6rs:fx+ 3 0) 3)
   (test-cp0-expansion eqv? '(r6rs:fx+ 3 1) 4)
   (test-cp0-expansion eqv? '(r6rs:fx+ 3 4) 7)
   (test-cp0-expansion eqv? '(r6rs:fx+ -3 4) 1)
   (test-cp0-expansion eqv? '(r6rs:fx+ 3 -4) -1)
   (test-cp0-expansion eqv? '(r6rs:fx+ 3 -3) 0)
   (test-cp0-expansion eqv? '(r6rs:fx+ 3 3) 6)
 )

(mat fx+/wraparound
   (eqv? (fx+/wraparound 3 0) 3)
   (eqv? (fx+/wraparound 3 1) 4)
   (eqv? (fx+/wraparound -3 4) 1)
   (error? (fx+/wraparound '(a . b) 0))
   (error? (fx+ (add1 (most-positive-fixnum)) 1))
   (error? (fx+ 1 (add1 (most-positive-fixnum))))
   (error? (fx+ (sub1 (most-negative-fixnum)) 1))
   (error? (fx+ 1 (sub1 (most-negative-fixnum))))
   (eqv? (fx+/wraparound (most-positive-fixnum) 1) (most-negative-fixnum))
   (eqv? (fx+/wraparound (most-positive-fixnum) 2) (add1 (most-negative-fixnum)))
   (eqv? (fx+/wraparound (most-negative-fixnum) -1) (most-positive-fixnum))
   (eqv? (fx+/wraparound (most-negative-fixnum) -2) (sub1 (most-positive-fixnum)))
   (eqv? (fx+/wraparound (most-positive-fixnum) (most-positive-fixnum)) -2)
   (eqv? (fx+/wraparound (most-negative-fixnum) (most-negative-fixnum)) 0)
   (eqv? (fx+/wraparound (collect-maximum-generation) 0) (collect-maximum-generation))
   (eqv? (fx+/wraparound 0 (collect-maximum-generation)) (collect-maximum-generation))
   )

(mat fx-
   (eqv? (fx- 3 0) 3)
   (eqv? (fx- 3 1) 2)
   (eqv? (fx- 3 4) -1)
   (eqv? (fx- -3 4) -7)
   (eqv? (fx- 3 -4) 7)
   (eqv? (fx- 3 -3) 6)
   (eqv? (fx- 3 3) 0)
   (eqv? (fx- 3) -3)
   (eqv? (fx- 3 4 5) -6)
   (error? (fx- '(a . b)))
   (error? (fx- (most-negative-fixnum) 1))
   (error? (fx- (+ (most-positive-fixnum) 1) 3 2))
   (error? (fx- (- (most-negative-fixnum) 1) 3))
  ; test for bug introduced temporarily into 4.1q
   (eqv? (let* ((f (lambda (x) x)) (g (lambda (x) (f (fx- x 1))))) (g 2)) 1)
   (eqv? (let* ((f (lambda (x) x)) (g (lambda (x) (f (fx- 1 x))))) (g 2)) -1)
   (eqv? (let* ((f (lambda (x) x)) (g (lambda (x) (f (fx- x x))))) (g 2)) 0)
   (eqv? (let* ((f (lambda (x) x)) (g (lambda (x) (f (fx- (f x) 1))))) (g 2)) 1)
   (eqv? (let* ((f (lambda (x) x)) (g (lambda (x) (f (fx- 1 (f x)))))) (g 2)) -1)
   (error? ; #f is not a fixnum
     (fx- 3 #f))
   (error? ; #f is not a fixnum
     (fx- #f 3))
   (test-cp0-expansion eqv? '(fx- 3 0) 3)
   (test-cp0-expansion eqv? '(fx- 3 1) 2)
   (test-cp0-expansion eqv? '(fx- 3 4) -1)
   (test-cp0-expansion eqv? '(fx- -3 4) -7)
   (test-cp0-expansion eqv? '(fx- 3 -4) 7)
   (test-cp0-expansion eqv? '(fx- 3 -3) 6)
   (test-cp0-expansion eqv? '(fx- 3 3) 0)
   (test-cp0-expansion eqv? '(fx- 3) -3)
   (test-cp0-expansion eqv? '(fx- 3 4 5) -6)
 )

(mat r6rs:fx-
   (eqv? (r6rs:fx- 3 0) 3)
   (eqv? (r6rs:fx- 3 1) 2)
   (eqv? (r6rs:fx- 3 4) -1)
   (eqv? (r6rs:fx- -3 4) -7)
   (eqv? (r6rs:fx- 3 -4) 7)
   (eqv? (r6rs:fx- 3 -3) 6)
   (eqv? (r6rs:fx- 3 3) 0)
   (eqv? (r6rs:fx- 3) -3)
   (error? (r6rs:fx- '(a . b)))
   (error? (r6rs:fx- (least-fixnum) 1))
   (error? (r6rs:fx- (+ (greatest-fixnum) 1) 3))
   (error? (r6rs:fx- (- (least-fixnum) 1) 3))
  ; test for bug introduced temporarily into 4.1q
   (eqv? (let* ((f (lambda (x) x)) (g (lambda (x) (f (r6rs:fx- x 1))))) (g 2)) 1)
   (eqv? (let* ((f (lambda (x) x)) (g (lambda (x) (f (r6rs:fx- 1 x))))) (g 2)) -1)
   (eqv? (let* ((f (lambda (x) x)) (g (lambda (x) (f (r6rs:fx- x x))))) (g 2)) 0)
   (eqv? (let* ((f (lambda (x) x)) (g (lambda (x) (f (r6rs:fx- (f x) 1))))) (g 2)) 1)
   (eqv? (let* ((f (lambda (x) x)) (g (lambda (x) (f (r6rs:fx- 1 (f x)))))) (g 2)) -1)
   (error? ; #f is not a fixnum
     (fx- 3 #f))
   (error? ; #f is not a fixnum
     (fx- #f 3))
   (test-cp0-expansion eqv? '(r6rs:fx- 3 0) 3)
   (test-cp0-expansion eqv? '(r6rs:fx- 3 1) 2)
   (test-cp0-expansion eqv? '(r6rs:fx- 3 4) -1)
   (test-cp0-expansion eqv? '(r6rs:fx- -3 4) -7)
   (test-cp0-expansion eqv? '(r6rs:fx- 3 -4) 7)
   (test-cp0-expansion eqv? '(r6rs:fx- 3 -3) 6)
   (test-cp0-expansion eqv? '(r6rs:fx- 3 3) 0)
   (test-cp0-expansion eqv? '(r6rs:fx- 3) -3)
 )

(mat fx-/wraparound
   (eqv? (fx-/wraparound 3 0) 3)
   (eqv? (fx-/wraparound 3 1) 2)
   (eqv? (fx-/wraparound 0 3) -3)
   (eqv? (fx-/wraparound -3 4) -7)
   (eqv? (fx-/wraparound 3) -3)
   (error? (fx-/wraparound '(a . b) 0))
   (error? (fx- (add1 (most-positive-fixnum)) 1))
   (error? (fx- 1 (add1 (most-positive-fixnum))))
   (error? (fx- (sub1 (most-negative-fixnum)) 1))
   (error? (fx- 1 (sub1 (most-negative-fixnum))))
   (eqv? (fx-/wraparound (most-negative-fixnum) 1) (most-positive-fixnum))
   (eqv? (fx-/wraparound (most-negative-fixnum) 2) (sub1 (most-positive-fixnum)))
   (eqv? (fx-/wraparound (most-positive-fixnum) -1) (most-negative-fixnum))
   (eqv? (fx-/wraparound (most-positive-fixnum) -2) (add1 (most-negative-fixnum)))
   (eqv? (fx-/wraparound (most-positive-fixnum) (most-negative-fixnum)) -1)
   (eqv? (fx-/wraparound (most-negative-fixnum) (most-positive-fixnum)) 1)
   (eqv? (fx-/wraparound (collect-maximum-generation) 0) (collect-maximum-generation))
   )

(mat fx*
   (eqv? (fx* 3 0) 0)
   (eqv? (fx* 3 1) 3)
   (eqv? (fx* 3 4) 12)
   (eqv? (fx* -3 4) -12)
   (eqv? (fx* 3 -4) -12)
   (eqv? (fx* 3 -3) -9)
   (eqv? (fx* 3 3) 9)
   (eqv? (fx*) 1)
   (eqv? (fx* 3) 3)
   (eqv? (fx* 3 4 5) 60)
   (error? (fx* '(a . b)))
   (error? (fx* (most-positive-fixnum) 2))
   (error? (fx* (+ (most-positive-fixnum) 1) 3 2))
   (error? (fx* (- (most-negative-fixnum) 1) 3))
   (error? ; #f is not a fixnum
     (fx* 3 #f))
   (error? ; #f is not a fixnum
     (fx* #f 3))
   (test-cp0-expansion eqv? '(fx* 3 0) 0)
   (test-cp0-expansion eqv? '(fx* 3 1) 3)
   (test-cp0-expansion eqv? '(fx* 3 4) 12)
   (test-cp0-expansion eqv? '(fx* -3 4) -12)
   (test-cp0-expansion eqv? '(fx* 3 -4) -12)
   (test-cp0-expansion eqv? '(fx* 3 -3) -9)
   (test-cp0-expansion eqv? '(fx* 3 3) 9)
   (test-cp0-expansion eqv? '(fx*) 1)
   (test-cp0-expansion eqv? '(fx* 3) 3)
   (test-cp0-expansion eqv? '(fx* 3 4 5) 60)

   ;; regression test for stack overflow checking and `raw` wrapper
   (equal? 0
           (call/cc
            (lambda (esc)
              (let loop ([i 100000])
                (if (fx= i 0)
                    (esc 0)
                    (fx* i (loop (fx- i 1))))))))

 )

(mat r6rs:fx*
   (eqv? (r6rs:fx* 3 0) 0)
   (eqv? (r6rs:fx* 3 1) 3)
   (eqv? (r6rs:fx* 3 4) 12)
   (eqv? (r6rs:fx* -3 4) -12)
   (eqv? (r6rs:fx* 3 -4) -12)
   (eqv? (r6rs:fx* 3 -3) -9)
   (eqv? (r6rs:fx* 3 3) 9)
   (error? (r6rs:fx* 3 '(a . b)))
   (error? (r6rs:fx* (greatest-fixnum) 2))
   (error? (r6rs:fx* (+ (greatest-fixnum) 1) 3))
   (error? (r6rs:fx* (- (least-fixnum) 1) 3))
   (error? ; #f is not a fixnum
     (fx* 3 #f))
   (error? ; #f is not a fixnum
     (fx* #f 3))
   (test-cp0-expansion eqv? '(r6rs:fx* 3 0) 0)
   (test-cp0-expansion eqv? '(r6rs:fx* 3 1) 3)
   (test-cp0-expansion eqv? '(r6rs:fx* 3 4) 12)
   (test-cp0-expansion eqv? '(r6rs:fx* -3 4) -12)
   (test-cp0-expansion eqv? '(r6rs:fx* 3 -4) -12)
   (test-cp0-expansion eqv? '(r6rs:fx* 3 -3) -9)
   (test-cp0-expansion eqv? '(r6rs:fx* 3 3) 9)
 )

(mat fx*/wraparound
   (eqv? (fx*/wraparound 3 0) 0)
   (eqv? (fx*/wraparound 3 1) 3)
   (eqv? (fx*/wraparound -3 4) -12)
   (error? (fx*/wraparound '(a . b) 0))
   (error? (fx* (add1 (most-positive-fixnum)) 1))
   (error? (fx* 1 (add1 (most-positive-fixnum))))
   (error? (fx* (sub1 (most-negative-fixnum)) 1))
   (error? (fx* 1 (sub1 (most-negative-fixnum))))
   (eqv? (fx*/wraparound (most-negative-fixnum) -1) (most-negative-fixnum))
   (eqv? (fx*/wraparound (most-negative-fixnum) 2) 0)
   (eqv? (fx*/wraparound (most-positive-fixnum) -1) (add1 (most-negative-fixnum)))
   (eqv? (fx*/wraparound (most-positive-fixnum) 2) -2)
   (eqv? (fx*/wraparound (most-positive-fixnum) -2) 2)
   (eqv? (fx*/wraparound (most-positive-fixnum) (most-negative-fixnum)) (most-negative-fixnum))
   (eqv? (fx*/wraparound (most-negative-fixnum) (most-positive-fixnum)) (most-negative-fixnum))
   (eqv? (fx*/wraparound (collect-maximum-generation) 1) (collect-maximum-generation))
   (eqv? (fx*/wraparound 1 (collect-maximum-generation)) (collect-maximum-generation))
   )

(mat fxquotient
  (eqv? (fxquotient 3 1) 3)
  (eqv? (fxquotient 3 4) 0)
  (eqv? (fxquotient -4 3) -1)
  (eqv? (fxquotient 4 -3) -1)
  (eqv? (fxquotient 3 -3) -1)
  (eqv? (fxquotient 3 3) 1)
  (eqv? (fxquotient 13 3) 4)
  (eqv? (fxquotient -13 3) -4)
  (eqv? (fxquotient 13 -3) -4)
  (eqv? (fxquotient -13 -3) 4)
  (eqv? (fxquotient 3) 0)
  (eqv? (fxquotient -3) 0)
  (eqv? (fxquotient 1) 1)
  (eqv? (fxquotient -1) -1)
  (eqv? (fxquotient 19 3 2) 3)
  (error? (fxquotient '(a . b)))
  (error? (fxquotient 0))
  (error? (fxquotient (+ (most-positive-fixnum) 1) 3 2))
  (error? (fxquotient (- (most-negative-fixnum) 1) 3))
  (error? (fxquotient (most-negative-fixnum) -1))
  (equal?
    (map (lambda (x) (fxquotient x 64))
      '(0 5 31 32 33 63 64 65 127 128 129))
    '(0 0 0 0 0 0 1 1 1 2 2))
  (equal?
    (map (lambda (x) (fxquotient x 64))
      '(0 -5 -31 -32 -33 -63 -64 -65 -127 -128 -129))
    '(0 0 0 0 0 0 -1 -1 -1 -2 -2))
  (test-cp0-expansion eqv? '(fxquotient 3 1) 3)
  (test-cp0-expansion eqv? '(fxquotient 3 4) 0)
  (test-cp0-expansion eqv? '(fxquotient -4 3) -1)
  (test-cp0-expansion eqv? '(fxquotient 4 -3) -1)
  (test-cp0-expansion eqv? '(fxquotient 3 -3) -1)
  (test-cp0-expansion eqv? '(fxquotient 3 3) 1)
  (test-cp0-expansion eqv? '(fxquotient 13 3) 4)
  (test-cp0-expansion eqv? '(fxquotient -13 3) -4)
  (test-cp0-expansion eqv? '(fxquotient 13 -3) -4)
  (test-cp0-expansion eqv? '(fxquotient -13 -3) 4)
  (test-cp0-expansion eqv? '(fxquotient 3) 0)
  (test-cp0-expansion eqv? '(fxquotient -3) 0)
  (test-cp0-expansion eqv? '(fxquotient 1) 1)
  (test-cp0-expansion eqv? '(fxquotient -1) -1)
  (test-cp0-expansion eqv? '(fxquotient 19 3 2) 3)
  )

(mat fx/
   (eqv? (fx/ 3 1) 3)
   (eqv? (fx/ 3 4) 0)
   (eqv? (fx/ -4 3) -1)
   (eqv? (fx/ 4 -3) -1)
   (eqv? (fx/ 3 -3) -1)
   (eqv? (fx/ 3 3) 1)
   (eqv? (fx/ 13 3) 4)
   (eqv? (fx/ -13 3) -4)
   (eqv? (fx/ 13 -3) -4)
   (eqv? (fx/ -13 -3) 4)
   (eqv? (fx/ -13 4) -3)
   (eqv? (fx/ 3) 0)
   (eqv? (fx/ -3) 0)
   (eqv? (fx/ 1) 1)
   (eqv? (fx/ -1) -1)
   (eqv? (fx/ 19 3 2) 3)
   (error? (fx/ '(a . b)))
   (error? (fx/ 0))
   (error? (fx/ (+ (most-positive-fixnum) 1) 3 2))
   (error? (fx/ (- (most-negative-fixnum) 1) 3))
   (error? (fx/ (most-negative-fixnum) -1))
   (equal?
     (map (lambda (x) (fx/ x 64))
       '(0 5 31 32 33 63 64 65 127 128 129))
     '(0 0 0 0 0 0 1 1 1 2 2))
   (equal?
     (map (lambda (x) (fx/ x 64))
       '(0 -5 -31 -32 -33 -63 -64 -65 -127 -128 -129))
     '(0 0 0 0 0 0 -1 -1 -1 -2 -2))
   (test-cp0-expansion eqv? '(fx/ 3 1) 3)
   (test-cp0-expansion eqv? '(fx/ 3 4) 0)
   (test-cp0-expansion eqv? '(fx/ -4 3) -1)
   (test-cp0-expansion eqv? '(fx/ 4 -3) -1)
   (test-cp0-expansion eqv? '(fx/ 3 -3) -1)
   (test-cp0-expansion eqv? '(fx/ 3 3) 1)
   (test-cp0-expansion eqv? '(fx/ 13 3) 4)
   (test-cp0-expansion eqv? '(fx/ -13 3) -4)
   (test-cp0-expansion eqv? '(fx/ 13 -3) -4)
   (test-cp0-expansion eqv? '(fx/ -13 -3) 4)
   (test-cp0-expansion eqv? '(fx/ -13 4) -3)
   (test-cp0-expansion eqv? '(fx/ 3) 0)
   (test-cp0-expansion eqv? '(fx/ -3) 0)
   (test-cp0-expansion eqv? '(fx/ 1) 1)
   (test-cp0-expansion eqv? '(fx/ -1) -1)
   (test-cp0-expansion eqv? '(fx/ 19 3 2) 3)
 )

(mat fxzero?
   (fxzero? 0)
   (not (fxzero? 1))
   (not (fxzero? -1))
   (not (fxzero? (most-positive-fixnum)))
   (not (fxzero? (most-negative-fixnum)))
   (error? (fxzero? 'a))
   (error? (fxzero? (+ (most-positive-fixnum) 1)))
   (error? (fxzero? (- (most-negative-fixnum) 1)))
   (test-cp0-expansion eqv? '(fxzero? 0) #t)
   (test-cp0-expansion eqv? '(not (fxzero? 1)) #t)
   (test-cp0-expansion eqv? '(not (fxzero? -1)) #t)
   (test-cp0-expansion eqv? '(not (fxzero? (most-positive-fixnum))) #t)
   (test-cp0-expansion eqv? '(not (fxzero? (most-negative-fixnum))) #t)
 )

(mat fxpositive?
   (not (fxpositive? 0))
   (fxpositive? 1)
   (not (fxpositive? -1))
   (fxpositive? (most-positive-fixnum))
   (not (fxpositive? (most-negative-fixnum)))
   (error? (fxpositive? 'a))
   (error? (fxpositive? (+ (most-positive-fixnum) 1)))
   (error? (fxpositive? (- (most-negative-fixnum) 1)))
   (test-cp0-expansion eqv? '(not (fxpositive? 0)) #t)
   (test-cp0-expansion eqv? '(fxpositive? 1) #t)
   (test-cp0-expansion eqv? '(not (fxpositive? -1)) #t)
   (test-cp0-expansion eqv? '(fxpositive? (most-positive-fixnum)) #t)
   (test-cp0-expansion eqv? '(not (fxpositive? (most-negative-fixnum))) #t)
 )

(mat fxnonpositive?
   (fxnonpositive? 0)
   (not (fxnonpositive? 1))
   (fxnonpositive? -1)
   (not (fxnonpositive? (most-positive-fixnum)))
   (fxnonpositive? (most-negative-fixnum))
   (error? (fxnonpositive? 'a))
   (error? (fxnonpositive? (+ (most-positive-fixnum) 1)))
   (error? (fxnonpositive? (- (most-negative-fixnum) 1)))
   (test-cp0-expansion eqv? '(fxnonpositive? 0) #t)
   (test-cp0-expansion eqv? '(not (fxnonpositive? 1)) #t)
   (test-cp0-expansion eqv? '(fxnonpositive? -1) #t)
   (test-cp0-expansion eqv? '(not (fxnonpositive? (most-positive-fixnum))) #t)
   (test-cp0-expansion eqv? '(fxnonpositive? (most-negative-fixnum)) #t)
 )

(mat fxnegative?
   (not (fxnegative? 0))
   (not (fxnegative? 1))
   (fxnegative? -1)
   (not (fxnegative? (most-positive-fixnum)))
   (fxnegative? (most-negative-fixnum))
   (error? (fxnegative? 'a))
   (error? (fxnegative? (+ (most-positive-fixnum) 1)))
   (error? (fxnegative? (- (most-negative-fixnum) 1)))
   (test-cp0-expansion eqv? '(not (fxnegative? 0)) #t)
   (test-cp0-expansion eqv? '(not (fxnegative? 1)) #t)
   (test-cp0-expansion eqv? '(fxnegative? -1) #t)
   (test-cp0-expansion eqv? '(not (fxnegative? (most-positive-fixnum))) #t)
   (test-cp0-expansion eqv? '(fxnegative? (most-negative-fixnum)) #t)
 )

(mat fxnonnegative?
   (fxnonnegative? 0)
   (fxnonnegative? 1)
   (not (fxnonnegative? -1))
   (fxnonnegative? (most-positive-fixnum))
   (not (fxnonnegative? (most-negative-fixnum)))
   (error? (fxnonnegative? 'a))
   (error? (fxnonnegative? (+ (most-positive-fixnum) 1)))
   (error? (fxnonnegative? (- (most-negative-fixnum) 1)))
   (test-cp0-expansion eqv? '(fxnonnegative? 0) #t)
   (test-cp0-expansion eqv? '(fxnonnegative? 1) #t)
   (test-cp0-expansion eqv? '(not (fxnonnegative? -1)) #t)
   (test-cp0-expansion eqv? '(fxnonnegative? (most-positive-fixnum)) #t)
   (test-cp0-expansion eqv? '(not (fxnonnegative? (most-negative-fixnum))) #t)
 )

(mat fxodd?
   (not (fxodd? 0))
   (fxodd? 1)
   (not (fxodd? 2))
   (fxodd? -1)
   (not (fxodd? -2))
   (fxodd? (most-positive-fixnum))
   (not (fxodd? (most-negative-fixnum)))
   (error? (fxodd? 'a))
   (error? (fxodd? (+ (most-positive-fixnum) 1)))
   (error? (fxodd? (- (most-negative-fixnum) 1)))
   (test-cp0-expansion eqv? '(not (fxodd? 0)) #t)
   (test-cp0-expansion eqv? '(fxodd? 1) #t)
   (test-cp0-expansion eqv? '(not (fxodd? 2)) #t)
   (test-cp0-expansion eqv? '(fxodd? -1) #t)
   (test-cp0-expansion eqv? '(not (fxodd? -2)) #t)
   (test-cp0-expansion eqv? '(fxodd? (most-positive-fixnum)) #t)
   (test-cp0-expansion eqv? '(not (fxodd? (most-negative-fixnum))) #t)
 )

(mat fxeven?
   (fxeven? 0)
   (not (fxeven? 1))
   (fxeven? 2)
   (not (fxeven? -1))
   (fxeven? -2)
   (not (fxeven? (most-positive-fixnum)))
   (fxeven? (most-negative-fixnum))
   (error? (fxeven? 'a))
   (error? (fxeven? (+ (most-positive-fixnum) 1)))
   (error? (fxeven? (- (most-negative-fixnum) 1)))
   (test-cp0-expansion eqv? '(fxeven? 0) #t)
   (test-cp0-expansion eqv? '(not (fxeven? 1)) #t)
   (test-cp0-expansion eqv? '(fxeven? 2) #t)
   (test-cp0-expansion eqv? '(not (fxeven? -1)) #t)
   (test-cp0-expansion eqv? '(fxeven? -2) #t)
   (test-cp0-expansion eqv? '(not (fxeven? (most-positive-fixnum))) #t)
   (test-cp0-expansion eqv? '(fxeven? (most-negative-fixnum)) #t)
 )

(mat fxabs
   (eqv? (fxabs 0) 0)
   (eqv? (fxabs -1) 1)
   (eqv? (fxabs 1) 1)
   (eqv? (fxabs (most-positive-fixnum)) (most-positive-fixnum))
   (eqv? (fxabs (+ (most-negative-fixnum) 1)) (most-positive-fixnum))
   (error? (fxabs (most-negative-fixnum)))
   (error? (fxabs (+ (most-positive-fixnum) 1)))
   (error? (fxabs (- (most-negative-fixnum) 1)))
   (error? (fxabs "hi there"))
   (error? (fxabs 1.2))
   (error? (fxabs -1.2))
   (test-cp0-expansion eqv? '(fxabs 0) 0)
   (test-cp0-expansion eqv? '(fxabs 2) 2)
   (test-cp0-expansion eqv? '(fxabs -2) 2)
 )

(mat fx1-
   (eqv? (fx1- 0) -1)
   (eqv? (fx1- 1) 0)
   (eqv? (fx1- -1) -2)
   (test-cp0-expansion eqv? '(fx1- 0) -1)
   (test-cp0-expansion eqv? '(fx1- 1) 0)
   (test-cp0-expansion eqv? '(fx1- -1) -2)
   (error? (fx1- (most-negative-fixnum)))
   (error? (fx1- (- (most-negative-fixnum) 1)))
   (error? (fx1- (+ (most-positive-fixnum) 1)))
   (error? (fx1- 'a))
 )

(mat fx1+
   (eqv? (fx1+ 0) 1)
   (eqv? (fx1+ 1) 2)
   (eqv? (fx1+ -1) 0)
   (test-cp0-expansion eqv? '(fx1+ 0) 1)
   (test-cp0-expansion eqv? '(fx1+ 1) 2)
   (test-cp0-expansion eqv? '(fx1+ -1) 0)
   (error? (fx1+ (most-positive-fixnum)))
   (error? (fx1+ (- (most-negative-fixnum) 1)))
   (error? (fx1+ (+ (most-positive-fixnum) 1)))
   (error? (fx1+ 'a))
  ; test for bug introduced into 4.1s or before & fixed in 4.1v
   (eqv?
     (let ([f (lambda (n)
                (do ((i 0 (fx+ i 1)))
                    ((fx= i n))
                  (fx1+ i)))])
       (f 1000))
     (void))
 )

(mat fxmin
   (error? (fxmin))
   (eqv? (fxmin -1) -1)
   (eqv? (fxmin -1 0) -1)
   (eqv? (fxmin 0 -1) -1)
   (eqv? (fxmin -1 1) -1)
   (eqv? (fxmin 1 -1) -1)
   (eqv? (fxmin 1 0 -1) -1)
   (eqv? (fxmin 1 (most-negative-fixnum) 0 -1) (most-negative-fixnum))
   (eqv? (fxmin 1 (most-positive-fixnum) 0 -1) -1)
   (error? (fxmin 'a 0 1))
   (error? (fxmin (+ (most-positive-fixnum) 1)))
   (error? (fxmin (- (most-negative-fixnum) 1) 0))
   (error? (fxmin 'a))
   (error? (fxmin 0 1 -2 1 'a))
   (test-cp0-expansion eqv? '(fxmin 0 1 2) 0)
   (test-cp0-expansion eqv? '(fxmin 2 1 0) 0)
   (test-cp0-expansion eqv? '(fxmin 0 2 1) 0)
 )

(mat fxmax
   (error? (fxmax))
   (eqv? (fxmax -1) -1)
   (eqv? (fxmax -1 0) 0)
   (eqv? (fxmax 0 -1) 0)
   (eqv? (fxmax -1 1) 1)
   (eqv? (fxmax 1 -1) 1)
   (eqv? (fxmax 1 0 -1) 1)
   (eqv? (fxmax 1 (most-negative-fixnum) 0 -1) 1)
   (eqv? (fxmax 1 (most-positive-fixnum) 0 -1) (most-positive-fixnum))
   (error? (fxmax 'a 0 1))
   (error? (fxmax (+ (most-positive-fixnum) 1)))
   (error? (fxmax (- (most-negative-fixnum) 1) 0))
   (error? (fxmax 'a))
   (error? (fxmax 0 1 -2 1 'a))
   (test-cp0-expansion eqv? '(fxmax 0 1 2) 2)
   (test-cp0-expansion eqv? '(fxmax 2 1 0) 2)
   (test-cp0-expansion eqv? '(fxmax 0 2 1) 2)
 )

(mat fxmodulo
   (eqv? (fxmodulo -7 2) 1)
   (eqv? (fxmodulo 5 3) 2)
   (eqv? (fxmodulo 5 -3) -1)
   (eqv? (fxmodulo -5 -3) -2)
   (error? (fxmodulo 'a 3))
   (error? (fxmodulo (+ (most-positive-fixnum) 1) 3))
   (error? (fxmodulo (- (most-negative-fixnum) 1) 3))
   (error? (fxmodulo 7 0))
  (equal?
    (map (lambda (x) (fxmodulo x 64))
      '(0 5 31 32 33 63 64 65 127 128 129))
    '(0 5 31 32 33 63 0 1 63 0 1))
  (equal?
    (map (lambda (x) (fxmodulo x 64))
      '(0 -5 -31 -32 -33 -63 -64 -65 -127 -128 -129))
    '(0 59 33 32 31 1 0 63 1 0 63))
  (equal?
    (map (lambda (x) 
           (parameterize ([optimize-level 2] [enable-cp0 #t] [#%$suppress-primitive-inlining #f])
             (expand/optimize `(fxmodulo ,x 64))))
      '(0 5 31 32 33 63 64 65 127 128 129))
    '(0 5 31 32 33 63 0 1 63 0 1))
  (equal?
    (map (lambda (x) 
           (parameterize ([optimize-level 2] [enable-cp0 #t] [#%$suppress-primitive-inlining #f])
             (expand/optimize `(fxmodulo ,x 64))))
      '(0 -5 -31 -32 -33 -63 -64 -65 -127 -128 -129))
    '(0 59 33 32 31 1 0 63 1 0 63))
 )

(mat fxremainder
   (eqv? (fxremainder -7 2) -1)
   (eqv? (fxremainder 5 3) 2)
   (eqv? (fxremainder 5 -3) 2)
   (eqv? (fxremainder -5 -3) -2)
   (error? (fxremainder 'a 3))
   (error? (fxremainder (+ (most-positive-fixnum) 1) 3))
   (error? (fxremainder (- (most-negative-fixnum) 1) 3))
   (error? (fxremainder 7 0))
  (equal?
    (map (lambda (x) (fxremainder x 64))
      '(0 5 31 32 33 63 64 65 127 128 129))
    '(0 5 31 32 33 63 0 1 63 0 1))
  (equal?
    (map (lambda (x) (fxremainder x 64))
      '(0 -5 -31 -32 -33 -63 -64 -65 -127 -128 -129))
    '(0 -5 -31 -32 -33 -63 0 -1 -63 0 -1))
  (equal?
    (map (lambda (x) 
           (parameterize ([optimize-level 2] [enable-cp0 #t] [#%$suppress-primitive-inlining #f])
             (expand/optimize `(fxremainder ,x 64))))
      '(0 5 31 32 33 63 64 65 127 128 129))
    '(0 5 31 32 33 63 0 1 63 0 1))
  (equal?
    (map (lambda (x) 
           (parameterize ([optimize-level 2] [enable-cp0 #t] [#%$suppress-primitive-inlining #f])
             (expand/optimize `(fxremainder ,x 64))))
      '(0 -5 -31 -32 -33 -63 -64 -65 -127 -128 -129))
    '(0 -5 -31 -32 -33 -63 0 -1 -63 0 -1))
 )

(mat fxlogior ; same as fxlogor
  (error? (fxlogior "hello"))
  (error? (fxlogior (+ (most-positive-fixnum) 1)))
  (error? (fxlogior (- (most-negative-fixnum) 1) 7))
  (error? (fxlogior 7 8 (- (most-negative-fixnum) 1) 8 9))
  (eqv? (fxlogior 0 0) 0)
  (eqv? (fxlogior 1 0) 1)
  (eqv? (fxlogior 1 1) 1)
  (eqv? (fxlogior 0 1) 1)
  (eqv? (fxlogior 2 1) 3)
  (eqv? (fxlogior 5 2) 7)
  (eqv? (fxlogior -1 2) -1)
  (eqv? (fxlogior) 0)
  (eqv? (fxlogior #x1212121)
        #x1212121)
  (eqv? (fxlogior #x1212121
                 #x2222222
                 #x0301030)
        #x3333333)
  (eqv? (fxlogior #b1010111
                 #b1001011
                 -1
                 #b1011110
                 #b1000111)
        -1)
  (eqv? (fxlogior #b1010111
                 #b1001011
                 0
                 #b1011110
                 #b1000111)
        #b1011111)
  (test-cp0-expansion eqv? '(fxlogior 0 0) 0)
  (test-cp0-expansion eqv? '(fxlogior 1 0) 1)
  (test-cp0-expansion eqv? '(fxlogior 1 1) 1)
  (test-cp0-expansion eqv? '(fxlogior 0 1) 1)
  (test-cp0-expansion eqv? '(fxlogior 2 1) 3)
  (test-cp0-expansion eqv? '(fxlogior 5 2) 7)
  (test-cp0-expansion eqv? '(fxlogior -1 2) -1)
  (test-cp0-expansion eqv? '(fxlogior) 0)
  (test-cp0-expansion eqv? 
    '(fxlogior #x1212121)
    #x1212121)
  (test-cp0-expansion eqv? 
    '(fxlogior #x1212121
       #x2222222
       #x0301030)
    #x3333333)
  (test-cp0-expansion eqv? 
    '(fxlogior #b1010111
       #b1001011
       -1
       #b1011110
       #b1000111)
    -1)
  (test-cp0-expansion eqv? 
    '(fxlogior #b1010111
       #b1001011
       0
       #b1011110
       #b1000111)
    #b1011111)
 )

(mat fxior ; same as fxlogor
  (error? (fxior "hello"))
  (error? (fxior (+ (most-positive-fixnum) 1)))
  (error? (fxior (- (most-negative-fixnum) 1) 7))
  (error? (fxior 7 8 (- (most-negative-fixnum) 1) 8 9))
  (eqv? (fxior 0 0) 0)
  (eqv? (fxior 1 0) 1)
  (eqv? (fxior 1 1) 1)
  (eqv? (fxior 0 1) 1)
  (eqv? (fxior 2 1) 3)
  (eqv? (fxior 5 2) 7)
  (eqv? (fxior -1 2) -1)
  (eqv? (fxior) 0)
  (eqv? (fxior #x1212121)
        #x1212121)
  (eqv? (fxior #x1212121
                 #x2222222
                 #x0301030)
        #x3333333)
  (eqv? (fxior #b1010111
                 #b1001011
                 -1
                 #b1011110
                 #b1000111)
        -1)
  (eqv? (fxior #b1010111
                 #b1001011
                 0
                 #b1011110
                 #b1000111)
        #b1011111)
  (test-cp0-expansion eqv? '(fxior 0 0) 0)
  (test-cp0-expansion eqv? '(fxior 1 0) 1)
  (test-cp0-expansion eqv? '(fxior 1 1) 1)
  (test-cp0-expansion eqv? '(fxior 0 1) 1)
  (test-cp0-expansion eqv? '(fxior 2 1) 3)
  (test-cp0-expansion eqv? '(fxior 5 2) 7)
  (test-cp0-expansion eqv? '(fxior -1 2) -1)
  (test-cp0-expansion eqv? '(fxior) 0)
  (test-cp0-expansion eqv? 
    '(fxior #x1212121)
    #x1212121)
  (test-cp0-expansion eqv? 
    '(fxior #x1212121
       #x2222222
       #x0301030)
    #x3333333)
  (test-cp0-expansion eqv? 
    '(fxior #b1010111
       #b1001011
       -1
       #b1011110
       #b1000111)
    -1)
  (test-cp0-expansion eqv? 
    '(fxior #b1010111
       #b1001011
       0
       #b1011110
       #b1000111)
    #b1011111)
 )

(mat fxlogor
  (error? (fxlogor "hello"))
  (error? (fxlogor (+ (most-positive-fixnum) 1)))
  (error? (fxlogor (- (most-negative-fixnum) 1) 7))
  (error? (fxlogor 7 8 (- (most-negative-fixnum) 1) 8 9))
  (eqv? (fxlogor 0 0) 0)
  (eqv? (fxlogor 1 0) 1)
  (eqv? (fxlogor 1 1) 1)
  (eqv? (fxlogor 0 1) 1)
  (eqv? (fxlogor 2 1) 3)
  (eqv? (fxlogor 5 2) 7)
  (eqv? (fxlogor -1 2) -1)
  (eqv? (fxlogor) 0)
  (eqv? (fxlogor #x1212121)
        #x1212121)
  (eqv? (fxlogor #x1212121
                 #x2222222
                 #x0301030)
        #x3333333)
  (eqv? (fxlogor #b1010111
                 #b1001011
                 -1
                 #b1011110
                 #b1000111)
        -1)
  (eqv? (fxlogor #b1010111
                 #b1001011
                 0
                 #b1011110
                 #b1000111)
        #b1011111)
  (test-cp0-expansion eqv? '(fxlogor 0 0) 0)
  (test-cp0-expansion eqv? '(fxlogor 1 0) 1)
  (test-cp0-expansion eqv? '(fxlogor 1 1) 1)
  (test-cp0-expansion eqv? '(fxlogor 0 1) 1)
  (test-cp0-expansion eqv? '(fxlogor 2 1) 3)
  (test-cp0-expansion eqv? '(fxlogor 5 2) 7)
  (test-cp0-expansion eqv? '(fxlogor -1 2) -1)
  (test-cp0-expansion eqv? '(fxlogor) 0)
  (test-cp0-expansion eqv? 
    '(fxlogor #x1212121)
    #x1212121)
  (test-cp0-expansion eqv? 
    '(fxlogor #x1212121
       #x2222222
       #x0301030)
    #x3333333)
  (test-cp0-expansion eqv? 
    '(fxlogor #b1010111
       #b1001011
       -1
       #b1011110
       #b1000111)
    -1)
  (test-cp0-expansion eqv? 
    '(fxlogor #b1010111
       #b1001011
       0
       #b1011110
       #b1000111)
    #b1011111)
 )

(mat fxlogand
  (error? (fxlogand "hello"))
  (error? (fxlogand (+ (most-positive-fixnum) 1)))
  (error? (fxlogand 7 (- (most-negative-fixnum) 1)))
  (error? (fxlogand 7 (- (most-negative-fixnum) 1) 8 9))
  (eqv? (fxlogand 0 0) 0)
  (eqv? (fxlogand 1 0) 0)
  (eqv? (fxlogand 0 1) 0)
  (eqv? (fxlogand 1 1) 1)
  (eqv? (fxlogand 2 1) 0)
  (eqv? (fxlogand 3 1) 1)
  (eqv? (fxlogand 12 6) 4)
  (eqv? (fxlogand) -1)
  (eqv? (fxlogand #x1212121)
        #x1212121)
  (eqv? (fxlogand #x1212121
                  #x2222222
                  #x0301030)
        #x200020)
  (eqv? (fxlogand #b1110111
                  #b1101011
                  -1
                  #b1011110
                  #b1000111)
        #b1000010)
  (eqv? (fxlogand #b1110111
                  #b1101011
                  0
                  #b1011110
                  #b1000111)
        0)
  (test-cp0-expansion eqv? '(fxlogand 0 0) 0)
  (test-cp0-expansion eqv? '(fxlogand 1 0) 0)
  (test-cp0-expansion eqv? '(fxlogand 0 1) 0)
  (test-cp0-expansion eqv? '(fxlogand 1 1) 1)
  (test-cp0-expansion eqv? '(fxlogand 2 1) 0)
  (test-cp0-expansion eqv? '(fxlogand 3 1) 1)
  (test-cp0-expansion eqv? '(fxlogand 12 6) 4)
  (test-cp0-expansion eqv? '(fxlogand) -1)
  (test-cp0-expansion eqv? 
    '(fxlogand #x1212121)
    #x1212121)
  (test-cp0-expansion eqv? 
    '(fxlogand #x1212121
       #x2222222
       #x0301030)
    #x200020)
  (test-cp0-expansion eqv? 
    '(fxlogand #b1110111
       #b1101011
       -1
       #b1011110
       #b1000111)
    #b1000010)
  (test-cp0-expansion eqv? 
    '(fxlogand #b1110111
       #b1101011
       0
       #b1011110
       #b1000111)
    0)
 )

(mat fxand
  (error? (fxand "hello"))
  (error? (fxand (+ (most-positive-fixnum) 1)))
  (error? (fxand 7 (- (most-negative-fixnum) 1)))
  (error? (fxand 7 (- (most-negative-fixnum) 1) 8 9))
  (eqv? (fxand 0 0) 0)
  (eqv? (fxand 1 0) 0)
  (eqv? (fxand 0 1) 0)
  (eqv? (fxand 1 1) 1)
  (eqv? (fxand 2 1) 0)
  (eqv? (fxand 3 1) 1)
  (eqv? (fxand 12 6) 4)
  (eqv? (fxand) -1)
  (eqv? (fxand #x1212121)
        #x1212121)
  (eqv? (fxand #x1212121
                  #x2222222
                  #x0301030)
        #x200020)
  (eqv? (fxand #b1110111
                  #b1101011
                  -1
                  #b1011110
                  #b1000111)
        #b1000010)
  (eqv? (fxand #b1110111
                  #b1101011
                  0
                  #b1011110
                  #b1000111)
        0)
  (test-cp0-expansion eqv? '(fxand 0 0) 0)
  (test-cp0-expansion eqv? '(fxand 1 0) 0)
  (test-cp0-expansion eqv? '(fxand 0 1) 0)
  (test-cp0-expansion eqv? '(fxand 1 1) 1)
  (test-cp0-expansion eqv? '(fxand 2 1) 0)
  (test-cp0-expansion eqv? '(fxand 3 1) 1)
  (test-cp0-expansion eqv? '(fxand 12 6) 4)
  (test-cp0-expansion eqv? '(fxand) -1)
  (test-cp0-expansion eqv? 
    '(fxand #x1212121)
    #x1212121)
  (test-cp0-expansion eqv? 
    '(fxand #x1212121
       #x2222222
       #x0301030)
    #x200020)
  (test-cp0-expansion eqv? 
    '(fxand #b1110111
       #b1101011
       -1
       #b1011110
       #b1000111)
    #b1000010)
  (test-cp0-expansion eqv? 
    '(fxand #b1110111
       #b1101011
       0
       #b1011110
       #b1000111)
    0)
 )

(mat fxlogxor
  (error? (fxlogxor "hello"))
  (error? (fxlogxor (+ (most-positive-fixnum) 1)))
  (error? (fxlogxor 7 (- (most-negative-fixnum) 1)))
  (error? (fxlogxor 7 (- (most-negative-fixnum) 1) 8 9))
  (eqv? (fxlogxor 0 0) 0)
  (eqv? (fxlogxor 1 0) 1)
  (eqv? (fxlogxor 1 1) 0)
  (eqv? (fxlogxor 0 1) 1)
  (eqv? (fxlogxor 2 1) 3)
  (eqv? (fxlogxor 5 2) 7)
  (eqv? (fxlogxor -1 2) -3)
  (eqv? (fxlogxor) 0)
  (eqv? (fxlogxor #x1212121)
        #x1212121)
  (eqv? (fxlogxor #x1212121
                  #x2222222
                  #x0301030)
        #x3331333)
  (eqv? (fxlogxor #b1010111
                  #b1001011
                  -1
                  #b1011110
                  #b1000111)
        -6)
  (eqv? (fxlogxor #b1010111
                  #b1001011
                  0
                  #b1011110
                  #b1000111)
        5)
  (test-cp0-expansion eqv? '(fxlogxor 0 0) 0)
  (test-cp0-expansion eqv? '(fxlogxor 1 0) 1)
  (test-cp0-expansion eqv? '(fxlogxor 1 1) 0)
  (test-cp0-expansion eqv? '(fxlogxor 0 1) 1)
  (test-cp0-expansion eqv? '(fxlogxor 2 1) 3)
  (test-cp0-expansion eqv? '(fxlogxor 5 2) 7)
  (test-cp0-expansion eqv? '(fxlogxor -1 2) -3)
  (test-cp0-expansion eqv? '(fxlogxor) 0)
  (test-cp0-expansion eqv? '(fxlogxor #x1212121) #x1212121)
  (test-cp0-expansion eqv? 
    '(fxlogxor #x1212121
       #x2222222
       #x0301030)
    #x3331333)
  (test-cp0-expansion eqv? 
    '(fxlogxor #b1010111
       #b1001011
       -1
       #b1011110
       #b1000111)
    -6)
  (test-cp0-expansion eqv? 
    '(fxlogxor #b1010111
       #b1001011
       0
       #b1011110
       #b1000111)
    5)
 )

(mat fxxor
  (error? (fxxor "hello"))
  (error? (fxxor (+ (most-positive-fixnum) 1)))
  (error? (fxxor 7 (- (most-negative-fixnum) 1)))
  (error? (fxxor 7 (- (most-negative-fixnum) 1) 8 9))
  (eqv? (fxxor 0 0) 0)
  (eqv? (fxxor 1 0) 1)
  (eqv? (fxxor 1 1) 0)
  (eqv? (fxxor 0 1) 1)
  (eqv? (fxxor 2 1) 3)
  (eqv? (fxxor 5 2) 7)
  (eqv? (fxxor -1 2) -3)
  (eqv? (fxxor) 0)
  (eqv? (fxxor #x1212121)
        #x1212121)
  (eqv? (fxxor #x1212121
                  #x2222222
                  #x0301030)
        #x3331333)
  (eqv? (fxxor #b1010111
                  #b1001011
                  -1
                  #b1011110
                  #b1000111)
        -6)
  (eqv? (fxxor #b1010111
                  #b1001011
                  0
                  #b1011110
                  #b1000111)
        5)
  (test-cp0-expansion eqv? '(fxxor 0 0) 0)
  (test-cp0-expansion eqv? '(fxxor 1 0) 1)
  (test-cp0-expansion eqv? '(fxxor 1 1) 0)
  (test-cp0-expansion eqv? '(fxxor 0 1) 1)
  (test-cp0-expansion eqv? '(fxxor 2 1) 3)
  (test-cp0-expansion eqv? '(fxxor 5 2) 7)
  (test-cp0-expansion eqv? '(fxxor -1 2) -3)
  (test-cp0-expansion eqv? '(fxxor) 0)
  (test-cp0-expansion eqv? '(fxxor #x1212121) #x1212121)
  (test-cp0-expansion eqv? 
    '(fxxor #x1212121
       #x2222222
       #x0301030)
    #x3331333)
  (test-cp0-expansion eqv? 
    '(fxxor #b1010111
       #b1001011
       -1
       #b1011110
       #b1000111)
    -6)
  (test-cp0-expansion eqv? 
    '(fxxor #b1010111
       #b1001011
       0
       #b1011110
       #b1000111)
    5)
 )

(mat fxlognot
  (error? (fxlognot "hello"))
  (error? (fxlognot (+ (most-positive-fixnum) 1)))
  (error? (fxlognot (- (most-negative-fixnum) 1)))
  (eqv? (fxlognot 0) -1)
  (eqv? (fxlognot -1) 0)
  (eqv? (fxlognot 2) -3)
  (test-cp0-expansion eqv? '(fxlognot 0) -1)
  (test-cp0-expansion eqv? '(fxlognot -1) 0)
  (test-cp0-expansion eqv? '(fxlognot 2) -3)
 )

(mat fxnot
  (error? (fxnot "hello"))
  (error? (fxnot (+ (most-positive-fixnum) 1)))
  (error? (fxnot (- (most-negative-fixnum) 1)))
  (eqv? (fxnot 0) -1)
  (eqv? (fxnot -1) 0)
  (eqv? (fxnot 2) -3)
  (test-cp0-expansion eqv? '(fxnot 0) -1)
  (test-cp0-expansion eqv? '(fxnot -1) 0)
  (test-cp0-expansion eqv? '(fxnot 2) -3)
 )

(mat fxsll
  (error? (fxsll 1 -1))
  (eqv? (fxsll 1 0) 1)
  (eqv? (fxsll 1 1) 2)
  (eqv? (fxsll 1 2) 4)
  (eqv? (fxsll 1 3) 8)
  (eqv? (fxsll 1 4) 16)
  (eqv? (fxsll 1 (/ 8 2)) 16)
  (eqv? (fxsll (fxsra (most-positive-fixnum) 1) 1) (- (most-positive-fixnum) 1))
  (eqv? (fxsll (fxsra (most-negative-fixnum) 1) 1) (most-negative-fixnum))
  (error? (fxsll 0 (+ (fixnum-width) 1)))
 ; check for overflow error when sign changes
  (error? (fxsll 1 (- (fixnum-width) 1)))
  (error? (fxsll #x1001 (- (fixnum-width) 2)))
  (error? (fxsll -1 (fixnum-width)))
  (error? (fxsll (most-positive-fixnum) 1))
  (error? (fxsll (most-positive-fixnum) 10))
  (error? (fxsll #x-1001 (- (fixnum-width) 2)))
  (error? (fxsll (most-negative-fixnum) 1))
  (eqv? (fxsll 0 (fixnum-width)) 0)
  (let ()
    (define expt2
      (lambda (i)
        (if (= i 0)
            1
            (* 2 (expt2 (- i 1))))))
    (define check ; use trace-define to debug
      (lambda (i)
        (let ([x (expt2 i)])
          (and (eqv? (fxsll 1 i) x)
               (eqv? (fxsll -1 i) (- x))))))
    (do ([i 0 (fx+ i 1)] [a #t (and a (check i))])
        ((fx= i (- (fixnum-width) 1)) a)))
  (test-cp0-expansion eqv? '(fxsll 1 0) 1)
  (test-cp0-expansion eqv? '(fxsll 1 1) 2)
  (test-cp0-expansion eqv? '(fxsll 1 2) 4)
  (test-cp0-expansion eqv? '(fxsll 1 3) 8)
  (test-cp0-expansion eqv? '(fxsll 1 4) 16)
  (test-cp0-expansion eqv? '(fxsll 1 (/ 8 2)) 16)
  )

(mat fxarithmetic-shift-left
 ; bound on shift count is one less than for fxsll
  (error? (fxarithmetic-shift-left 0 (fixnum-width)))
  (error? (fxarithmetic-shift-left 0 'a))
  (error? (fxarithmetic-shift-left 0 1e23))
  (error? (fxarithmetic-shift-left 0 (+ (most-positive-fixnum) 1)))
  (error? (fxarithmetic-shift-left 1 -1))
  (eqv? (fxarithmetic-shift-left 1 0) 1)
  (eqv? (fxarithmetic-shift-left 1 1) 2)
  (eqv? (fxarithmetic-shift-left 1 2) 4)
  (eqv? (fxarithmetic-shift-left 1 3) 8)
  (eqv? (fxarithmetic-shift-left 1 4) 16)
  (eqv? (fxarithmetic-shift-left 1 (/ 8 2)) 16)
  (eqv? (fxarithmetic-shift-left (fxsra (most-positive-fixnum) 1) 1) (- (most-positive-fixnum) 1))
  (eqv? (fxarithmetic-shift-left (fxsra (most-negative-fixnum) 1) 1) (most-negative-fixnum))
 ; check for overflow error when sign changes
  (error? (fxarithmetic-shift-left 1 (- (fixnum-width) 1)))
  (error? (fxarithmetic-shift-left #x1001 (- (fixnum-width) 2)))
  (error? (fxarithmetic-shift-left -1 (fixnum-width)))
  (error? (fxarithmetic-shift-left (most-positive-fixnum) 1))
  (error? (fxarithmetic-shift-left (most-positive-fixnum) 10))
  (error? (fxarithmetic-shift-left #x-1001 (- (fixnum-width) 2)))
  (error? (fxarithmetic-shift-left (most-negative-fixnum) 1))
  (let ()
    (define expt2
      (lambda (i)
        (if (= i 0)
            1
            (* 2 (expt2 (- i 1))))))
    (define check ; use trace-define to debug
      (lambda (i)
        (let ([x (expt2 i)])
          (and (eqv? (fxarithmetic-shift-left 1 i) x)
               (eqv? (fxarithmetic-shift-left -1 i) (- x))))))
    (do ([i 0 (fx+ i 1)] [a #t (and a (check i))])
        ((fx= i (- (fixnum-width) 1)) a)))
  (test-cp0-expansion eqv? '(fxarithmetic-shift-left 1 0) 1)
  (test-cp0-expansion eqv? '(fxarithmetic-shift-left 1 1) 2)
  (test-cp0-expansion eqv? '(fxarithmetic-shift-left 1 2) 4)
  (test-cp0-expansion eqv? '(fxarithmetic-shift-left 1 3) 8)
  (test-cp0-expansion eqv? '(fxarithmetic-shift-left 1 4) 16)
  (test-cp0-expansion eqv? '(fxarithmetic-shift-left 1 (/ 8 2)) 16)
  )

(mat fsll/wraparound
   (eqv? (fxsll/wraparound 3 0) 3)
   (eqv? (fxsll/wraparound 3 1) 6)
   (eqv? (fxsll/wraparound -3 4) -48)
   (error? (fxsll/wraparound '(a . b) 0))
   (error? (fxsll/wraparound 4 -3))
   (error? (fxsll/wraparound 4 1000))
   (error? (fxsll/wraparound 4 -1000))
   (error? (fxsll (add1 (most-positive-fixnum)) 1))
   (error? (fxsll 1 (add1 (most-positive-fixnum))))
   (error? (fxsll (sub1 (most-negative-fixnum)) 1))
   (error? (fxsll 1 (sub1 (most-negative-fixnum))))
   (eqv? (fxsll/wraparound (most-negative-fixnum) 1) 0)
   (eqv? (fxsll/wraparound (most-negative-fixnum) 30) 0)
   (eqv? (fxsll/wraparound (most-positive-fixnum) 1) -2)
   (eqv? (fxsll/wraparound (most-positive-fixnum) 5) -32)
   )

(mat fxsrl
   (error? (fxsrl 1 -1))
   (error? (fxsrl 1 (+ (integer-length (most-positive-fixnum)) 2)))
   (error? (fxsrl 1 'a))
   (error? (fxsrl 'a 17))
   (error? (fxsrl (+ (most-positive-fixnum) 1) 2))
   (eqv? (fxsrl 16 5) 0)
   (eqv? (fxsrl 16 4) 1)
   (eqv? (fxsrl 16 3) 2)
   (eqv? (fxsrl 16 2) 4)
   (eqv? (fxsrl 16 1) 8)
   (eqv? (fxsrl 16 0) 16)
   (eqv? (fxsrl -1 1) (most-positive-fixnum))
   (eqv? (fxsrl 16 (/ 8 2)) 1)
   (test-cp0-expansion eqv? '(fxsrl 16 5) 0)
   (test-cp0-expansion eqv? '(fxsrl 16 4) 1)
   (test-cp0-expansion eqv? '(fxsrl 16 3) 2)
   (test-cp0-expansion eqv? '(fxsrl 16 2) 4)
   (test-cp0-expansion eqv? '(fxsrl 16 1) 8)
   (test-cp0-expansion eqv? '(fxsrl 16 0) 16)
   (test-cp0-expansion eqv? '(fxsrl -1 1) (most-positive-fixnum))
   (test-cp0-expansion eqv? '(fxsrl 16 (/ 8 2)) 1)
)

(mat fxsra
   (error? (fxsra 1 -1))
   (error? (fxsra 1 (+ (integer-length (most-positive-fixnum)) 2)))
   (error? (fxsra 1 'a))
   (error? (fxsra 'a 17))
   (error? (fxsra (+ (most-positive-fixnum) 1) 2))
   (error? (fxsra 0 (+ (fixnum-width) 1)))
   (eqv? (fxsra 0 (fixnum-width)) 0)
   (eqv? (fxsra 16 5) 0)
   (eqv? (fxsra 16 4) 1)
   (eqv? (fxsra 16 3) 2)
   (eqv? (fxsra 16 2) 4)
   (eqv? (fxsra 16 1) 8)
   (eqv? (fxsra 16 0) 16)
   (eqv? (fxsra -1 1) -1)
   (eqv? (fxsra 16 (/ 8 2)) 1)
   (test-cp0-expansion eqv? '(fxsra 0 (fixnum-width)) 0)
   (test-cp0-expansion eqv? '(fxsra 16 5) 0)
   (test-cp0-expansion eqv? '(fxsra 16 4) 1)
   (test-cp0-expansion eqv? '(fxsra 16 3) 2)
   (test-cp0-expansion eqv? '(fxsra 16 2) 4)
   (test-cp0-expansion eqv? '(fxsra 16 1) 8)
   (test-cp0-expansion eqv? '(fxsra 16 0) 16)
   (test-cp0-expansion eqv? '(fxsra -1 1) -1)
   (test-cp0-expansion eqv? '(fxsra 16 (/ 8 2)) 1)
)

(mat fxarithmetic-shift-right
 ; bound on shift count is one less than for fxsll
   (error? (fxarithmetic-shift-right 1 -1))
   (error? (fxarithmetic-shift-right 1 (+ (integer-length (most-positive-fixnum)) 2)))
   (error? (fxarithmetic-shift-right 1 'a))
   (error? (fxarithmetic-shift-right 'a 17))
   (error? (fxarithmetic-shift-right (+ (most-positive-fixnum) 1) 2))
   (error? (fxarithmetic-shift-right 0 (fixnum-width)))
   (eqv? (fxarithmetic-shift-right 16 5) 0)
   (eqv? (fxarithmetic-shift-right 16 4) 1)
   (eqv? (fxarithmetic-shift-right 16 3) 2)
   (eqv? (fxarithmetic-shift-right 16 2) 4)
   (eqv? (fxarithmetic-shift-right 16 1) 8)
   (eqv? (fxarithmetic-shift-right 16 0) 16)
   (eqv? (fxarithmetic-shift-right -1 1) -1)
   (eqv? (fxarithmetic-shift-right 16 (/ 8 2)) 1)
   (test-cp0-expansion eqv? '(fxarithmetic-shift-right 16 5) 0)
   (test-cp0-expansion eqv? '(fxarithmetic-shift-right 16 4) 1)
   (test-cp0-expansion eqv? '(fxarithmetic-shift-right 16 3) 2)
   (test-cp0-expansion eqv? '(fxarithmetic-shift-right 16 2) 4)
   (test-cp0-expansion eqv? '(fxarithmetic-shift-right 16 1) 8)
   (test-cp0-expansion eqv? '(fxarithmetic-shift-right 16 0) 16)
   (test-cp0-expansion eqv? '(fxarithmetic-shift-right -1 1) -1)
   (test-cp0-expansion eqv? '(fxarithmetic-shift-right 16 (/ 8 2)) 1)
)

(mat fxarithmetic-shift
  (error? (fxarithmetic-shift 1 (fixnum-width)))
  (error? (fxarithmetic-shift 1 (- (fixnum-width))))
  (error? (fxarithmetic-shift 1 'a))
  (error? (fxarithmetic-shift 'a 17))
  (error? (fxarithmetic-shift (+ (most-positive-fixnum) 1) 2))
  (eqv? (fxarithmetic-shift 0 (- (fixnum-width) 1)) 0)
  (eqv? (fxarithmetic-shift 16 -5) 0)
  (eqv? (fxarithmetic-shift 16 -4) 1)
  (eqv? (fxarithmetic-shift 16 -3) 2)
  (eqv? (fxarithmetic-shift 16 -2) 4)
  (eqv? (fxarithmetic-shift 16 -1) 8)
  (eqv? (fxarithmetic-shift 16 -0) 16)
  (eqv? (fxarithmetic-shift -1 -1) -1)
  (eqv? (fxarithmetic-shift 16 (/ -8 2)) 1)
  (eqv? (fxarithmetic-shift 1 0) 1)
  (eqv? (fxarithmetic-shift 1 1) 2)
  (eqv? (fxarithmetic-shift 1 2) 4)
  (eqv? (fxarithmetic-shift 1 3) 8)
  (eqv? (fxarithmetic-shift 1 4) 16)
  (eqv? (fxarithmetic-shift 1 (/ 8 2)) 16)
  (eqv? (fxarithmetic-shift (fxsra (most-positive-fixnum) 1) 1) (- (most-positive-fixnum) 1))
  (eqv? (fxarithmetic-shift (fxsra (most-negative-fixnum) 1) 1) (most-negative-fixnum))
 ; check for overflow error when sign changes
  (error? (fxarithmetic-shift 1 (- (fixnum-width) 1)))
  (error? (fxarithmetic-shift #x1001 (- (fixnum-width) 2)))
  (error? (fxarithmetic-shift -1 (fixnum-width)))
  (error? (fxarithmetic-shift (most-positive-fixnum) 1))
  (error? (fxarithmetic-shift (most-positive-fixnum) 10))
  (error? (fxarithmetic-shift #x-1001 (- (fixnum-width) 2)))
  (error? (fxarithmetic-shift (most-negative-fixnum) 1))
  (let ()
    (define expt2
      (lambda (i)
        (if (= i 0)
            1
            (* 2 (expt2 (- i 1))))))
    (define check ; use trace-define to debug
      (lambda (i)
        (let ([x (expt2 i)])
          (and (eqv? (fxarithmetic-shift 1 i) x)
               (eqv? (fxarithmetic-shift -1 i) (- x))))))
    (do ([i 0 (fx+ i 1)] [a #t (and a (check i))])
        ((fx= i (- (fixnum-width) 1)) a)))
  (test-cp0-expansion eqv? '(fxarithmetic-shift 0 (- (fixnum-width) 1)) 0)
  (test-cp0-expansion eqv? '(fxarithmetic-shift 16 -5) 0)
  (test-cp0-expansion eqv? '(fxarithmetic-shift 16 -4) 1)
  (test-cp0-expansion eqv? '(fxarithmetic-shift 16 -3) 2)
  (test-cp0-expansion eqv? '(fxarithmetic-shift 16 -2) 4)
  (test-cp0-expansion eqv? '(fxarithmetic-shift 16 -1) 8)
  (test-cp0-expansion eqv? '(fxarithmetic-shift 16 -0) 16)
  (test-cp0-expansion eqv? '(fxarithmetic-shift -1 -1) -1)
  (test-cp0-expansion eqv? '(fxarithmetic-shift 16 (/ -8 2)) 1)
  (test-cp0-expansion eqv? '(fxarithmetic-shift 1 0) 1)
  (test-cp0-expansion eqv? '(fxarithmetic-shift 1 1) 2)
  (test-cp0-expansion eqv? '(fxarithmetic-shift 1 2) 4)
  (test-cp0-expansion eqv? '(fxarithmetic-shift 1 3) 8)
  (test-cp0-expansion eqv? '(fxarithmetic-shift 1 4) 16)
  (test-cp0-expansion eqv? '(fxarithmetic-shift 1 (/ 8 2)) 16)
 )

(mat fxbit-field
  (error? (fxbit-field))
  (error? (fxbit-field 35))
  (error? (fxbit-field 35 5))
  (error? (fxbit-field 35 5 8 15))
  (error? (fxbit-field 35.0 5 8))
  (error? (fxbit-field 35 5.0 8))
  (error? (fxbit-field 35 5 8.0))
  (error? (fxbit-field 'a 5 8))
  (error? (fxbit-field 35 '(a b) 8))
  (error? (fxbit-field 35 5 "hello"))
  (error? (fxbit-field 35 -5 8))
  (error? (fxbit-field 35 5 -8))
  (error? (fxbit-field 35 5 3))
  (error? (fxbit-field 35 (* (greatest-fixnum) 2) (+ (* (greatest-fixnum) 2) 10)))
  (error? (fxbit-field 35 10 (+ (* (greatest-fixnum) 2) 10)))
  (error? (fxbit-field 35 (fixnum-width) (fixnum-width)))
  (error? (fxbit-field 35 0 (fixnum-width)))
  (eqv? (fxbit-field #b11100100111110101011 5 5) 0)
  (eqv? (fxbit-field #b11100100111110101011 5 6) 1)
  (eqv? (fxbit-field #b11100100111110101011 0 8) #b10101011)
  (eqv? (fxbit-field #b11100100111110101011 5 15) #b1001111101)
  (eqv? (fxbit-field #b11100100111110101011 5 23) #b111001001111101)
  (eqv? (fxbit-field -1 5 23) #b111111111111111111)
  (eqv? (fxbit-field -5 0 5) #b11011)
  (eqv? (fxbit-field -5 1 5) #b1101)
  (eqv? (fxbit-field -5 2 5) #b110)
  (eqv? (fxbit-field -5 2 20) #b111111111111111110)
  (do ([n 10000 (fx- n 1)])
      ((fx= n 0) #t)
    (let ([x (random (greatest-fixnum))])
      (let ([len (fxlength x)])
        (let ([i (random len)] [j (random len)])
          (let-values ([(i j) (if (fx< i j) (values i j) (values j i))])
            (unless (= (fxior (fxarithmetic-shift-left (fxbit-field x i j) i)
                              (fxarithmetic-shift-left (fxbit-field x j len) j)
                              (fxbit-field x 0 i))
                       x)
              (errorf #f "failed for ~s, ~s, ~s" x i j)))))))
  (do ([n 10000 (fx- n 1)])
      ((fx= n 0) #t)
    (let ([x (- (random (greatest-fixnum)))])
      (let ([len (fxlength x)])
        (let ([i (random len)] [j (random len)])
          (let-values ([(i j) (if (fx< i j) (values i j) (values j i))])
            (unless (= (fxior (fxarithmetic-shift-left -1 len)
                              (fxarithmetic-shift-left (fxbit-field x i j) i)
                              (fxarithmetic-shift-left (fxbit-field x j len) j)
                              (fxbit-field x 0 i))
                       x)
              (errorf #f "failed for ~s, ~s, ~s" x i j)))))))
  (eqv? (fxbit-field 3 15 23) 0)
  (eqv? (fxbit-field -3 15 23) #b11111111)

  (test-cp0-expansion eqv? '(fxbit-field #b11100100111110101011 5 5) 0)
  (test-cp0-expansion eqv? '(fxbit-field #b11100100111110101011 5 6) 1)
  (test-cp0-expansion eqv? '(fxbit-field #b11100100111110101011 0 8) #b10101011)
  (test-cp0-expansion eqv? '(fxbit-field #b11100100111110101011 5 15) #b1001111101)
  (test-cp0-expansion eqv? '(fxbit-field #b11100100111110101011 5 23) #b111001001111101)
  (test-cp0-expansion eqv? '(fxbit-field -1 5 23) #b111111111111111111)
  (test-cp0-expansion eqv? '(fxbit-field -5 0 5) #b11011)
  (test-cp0-expansion eqv? '(fxbit-field -5 1 5) #b1101)
  (test-cp0-expansion eqv? '(fxbit-field -5 2 5) #b110)
  (test-cp0-expansion eqv? '(fxbit-field -5 2 20) #b111111111111111110)
  (test-cp0-expansion eqv? '(fxbit-field 3 15 23) 0)
  (test-cp0-expansion eqv? '(fxbit-field -3 15 23) #b11111111)
)

(mat fxlength
   (error? (fxlength))
   (error? (fxlength 1 1 1))
   (error? (fxlength .1))
   (= (fxlength 0) 0)
   (= (fxlength 1) 1)
   (= (fxlength 3) 2)
   (= (fxlength 4) 3)
   (= (fxlength 7) 3)
   (= (fxlength -1) 0)
   (= (fxlength -4) 2)
   (= (fxlength -7) 3)
   (= (fxlength -8) 3)
   (= (fxlength (most-positive-fixnum)) (- (fixnum-width) 1))
   (= (fxlength (most-negative-fixnum)) (- (fixnum-width) 1))
   (test-cp0-expansion = '(fxlength 0) 0)
   (test-cp0-expansion = '(fxlength 1) 1)
   (test-cp0-expansion = '(fxlength 3) 2)
   (test-cp0-expansion = '(fxlength 4) 3)
   (test-cp0-expansion = '(fxlength 7) 3)
   (test-cp0-expansion = '(fxlength -1) 0)
   (test-cp0-expansion = '(fxlength -4) 2)
   (test-cp0-expansion = '(fxlength -7) 3)
   (test-cp0-expansion = '(fxlength -8) 3)
   (test-cp0-expansion = '(fxlength (most-positive-fixnum)) (- (fixnum-width) 1))
   (test-cp0-expansion = '(fxlength (most-negative-fixnum)) (- (fixnum-width) 1))
   (let ()
     (define r6rs-length
       (lambda (x)
         (do ([result 0 (fx+ result 1)]
              [bits (if (fxnegative? x) (fxnot x) x)
                    (fxarithmetic-shift-right bits 1)])
             ((fxzero? bits) result))))
     (let f ([n 10000])
       (or (fx= n 0)
           (let ([x (random (greatest-fixnum))])
             (and (= (fxlength x) (r6rs-length x))
                  (= (fxlength (- x)) (r6rs-length (- x)))
                  (f (fx- n 1)))))))
)

(mat fxbit-count
  (error? (fxbit-count))
  (error? (fxbit-count 75 32))
  (error? (fxbit-count 3.0))
  (error? (fxbit-count 'a))
  (error? (fxbit-count (+ (most-positive-fixnum) 1)))
  (error? (fxbit-count (- (most-negative-fixnum) 1)))
  (eqv? (fxbit-count 0) 0)
  (eqv? (fxbit-count #xabcd) 10)
  (eqv? (fxbit-count -1) -1)
  (eqv? (fxbit-count -10) -3)
  (equal?
    (map fxbit-count '(0 1 2 3 4 5 6 7 8 9 10))
    '(0 1 1 2 1 2 2 3 1 2 2))
  (equal?
    (map fxbit-count '(-1 -2 -3 -4 -5 -6 -7 -8 -9 -10))
    '(-1 -2 -2 -3 -2 -3 -3 -4 -2 -3))
  (test-cp0-expansion eqv? '(fxbit-count 0) 0)
  (test-cp0-expansion eqv? '(fxbit-count #xabcd) 10)
  (test-cp0-expansion eqv? '(fxbit-count -1) -1)
  (test-cp0-expansion eqv? '(fxbit-count -10) -3)
  (equal?
    (map (lambda (x) 
           (parameterize ([optimize-level 2] [enable-cp0 #t] [#%$suppress-primitive-inlining #f])
             (expand/optimize `(fxbit-count ,x))))
      '(0 1 2 3 4 5 6 7 8 9 10))
    '(0 1 1 2 1 2 2 3 1 2 2))
  (equal?
    (map (lambda (x) 
           (parameterize ([optimize-level 2] [enable-cp0 #t] [#%$suppress-primitive-inlining #f])
             (expand/optimize `(fxbit-count ,x))))
      '(-1 -2 -3 -4 -5 -6 -7 -8 -9 -10))
    '(-1 -2 -2 -3 -2 -3 -3 -4 -2 -3))
  (let ([n (+ (greatest-fixnum) 1)])
    (let f ([i 2] [j 1])
      (or (= i n)
          (and (eqv? (fxbit-count i) 1)
               (eqv? (fxbit-count (+ i 1)) 2)
               (eqv? (fxbit-count (- i 1)) j)
               (f (bitwise-arithmetic-shift i 1) (+ j 1))))))
  (let ([n (+ (greatest-fixnum) 1)])
    (define slow-bit-count
      (lambda (x)
        (if (< x 0)
            (bitwise-not (slow-bit-count (bitwise-not x)))
            (let f ([x x] [c 0])
              (if (= x 0)
                  c
                  (f (bitwise-arithmetic-shift-right x 1)
                     (if (bitwise-bit-set? x 0) (+ c 1) c)))))))
    (let f ([i 10000])
      (let ([r (random n)])
        (or (fx= i 0)
            (and (= (fxbit-count r) (slow-bit-count r))
                 (= (fxbit-count (- r)) (slow-bit-count (- r)))
                 (f (fx- i 1)))))))
  (let ([n (+ (greatest-fixnum) 1)])
    (let f ([i 2] [j 1])
      (or (= i n)
          (and (eqv? (fxbit-count (fxnot i)) -2)
               (eqv? (fxbit-count (fxnot (+ i 1))) -3)
               (eqv? (fxbit-count (fxnot (- i 1))) (fxnot j))
               (f (bitwise-arithmetic-shift i 1) (+ j 1))))))
  ;; Using `black-box` ensures that these exercise generated code
  ;; instead of cp0's folding
  (let ([bc (black-box (lambda (x) (fxbit-count x)))])
    (and (eqv? (bc 0) 0)
         (eqv? (bc -1) -1)
         (eqv? (bc (greatest-fixnum)) (- (fixnum-width) 1))
         (eqv? (bc (least-fixnum)) (- (fixnum-width)))))
  ; the argument is evaluated once
  (let ([k 0])
    (and (eqv? (fxbit-count (begin (set! k (fx+ k 1)) (black-box -10))) -3)
         (eqv? (fxbit-count (begin (set! k (fx+ k 1)) (black-box 10))) 2)
         (eqv? k 2)))
)

(mat fxfirst-bit-set
  (error? (fxfirst-bit-set))
  (error? (fxfirst-bit-set 75 32))
  (error? (fxfirst-bit-set 3.0))
  (error? (fxfirst-bit-set 'a))
  (error? (fxfirst-bit-set (+ (most-positive-fixnum) 1)))
  (error? (fxfirst-bit-set (- (most-negative-fixnum) 1)))
  (eqv? (fxfirst-bit-set 0) -1)
  (eqv? (fxfirst-bit-set 1) 0)
  (eqv? (fxfirst-bit-set -1) 0)
  (eqv? (fxfirst-bit-set -4) 2)
  (eqv? (fxfirst-bit-set (least-fixnum)) (fx- (fixnum-width) 1))
  (equal?
    (map fxfirst-bit-set '(0 1 2 3 4 5 6 7 8 9 10))
    '(-1 0 1 0 2 0 1 0 3 0 1))
  (equal?
    (map fxfirst-bit-set '(-1 -2 -3 -4 -5 -6 -7 -8 -9 -10))
    '(0 1 0 2 0 1 0 3 0 1))
  (test-cp0-expansion eqv? '(fxfirst-bit-set 0) -1)
  (test-cp0-expansion eqv? '(fxfirst-bit-set 1) 0)
  (test-cp0-expansion eqv? '(fxfirst-bit-set -1) 0)
  (test-cp0-expansion eqv? '(fxfirst-bit-set -4) 2)
  (test-cp0-expansion eqv? '(fxfirst-bit-set (least-fixnum)) (fx- (fixnum-width) 1))
  (equal?
    (map (lambda (x)
           (parameterize ([optimize-level 2] [enable-cp0 #t] [#%$suppress-primitive-inlining #f])
             (expand/optimize `(fxfirst-bit-set ,x))))
      '(0 1 2 3 4 5 6 7 8 9 10))
    '(-1 0 1 0 2 0 1 0 3 0 1))
  (equal?
    (map (lambda (x)
           (parameterize ([optimize-level 2] [enable-cp0 #t] [#%$suppress-primitive-inlining #f])
             (expand/optimize `(fxfirst-bit-set ,x))))
      '(-1 -2 -3 -4 -5 -6 -7 -8 -9 -10))
    '(0 1 0 2 0 1 0 3 0 1))
  (let ([n (+ (greatest-fixnum) 1)])
    (let f ([i 2] [j 1])
      (or (= i n)
          (and (eqv? (fxfirst-bit-set i) j)
               (eqv? (fxfirst-bit-set (+ i 1)) 0)
               (eqv? (fxfirst-bit-set (- i 1)) 0)
               (f (bitwise-arithmetic-shift i 1) (fx+ j 1))))))
  (let ([n (+ (greatest-fixnum) 1)])
    (define slow-first-bit-set
      (lambda (x)
        (if (= x 0)
            0
            (let f ([x x])
              (if (fxodd? x) 0 (+ (f (fxsrl x 1)) 1))))))
    (let f ([i 10000])
      (let ([r (random n)])
        (unless (fx= i 0)
          (unless (and (= (fxfirst-bit-set r) (slow-first-bit-set r))
                       (= (fxfirst-bit-set (- r)) (slow-first-bit-set (- r))))
            (errorf #f "failed for ~s" r))
          (f (fx- i 1)))))
    #t)
)

(mat fxlogtest
  (error? (fxlogtest))
  (error? (fxlogtest 1))
  (error? (fxlogtest 1 2 3))
  (error? (fxlogtest 3.4 5))
  (error? (fxlogtest 5 "3"))
  (error? (fxlogtest (+ (most-positive-fixnum) 1) 0))
  (error? (fxlogtest 0 (+ (most-positive-fixnum) 1)))
  (error? (fxlogtest (- (most-negative-fixnum) 1) 0))
  (error? (fxlogtest 0 (- (most-negative-fixnum) 1)))
  (eqv? (fxlogtest 750 -1) #t)
  (eqv? (fxlogtest -1 -6) #t)
  (eqv? (fxlogtest 0 -1) #f)
  (eqv? (fxlogtest -1 0) #f)
  (eqv? (fxlogtest #b1000101001 #b0111010110) #f)
  (eqv? (fxlogtest #b1000101001 #b0111110110) #t)
  (eqv? (fxlogtest #b1010101001 #b0111010110) #t)
  (eqv? (fxlogtest (most-positive-fixnum) 3) #t)
  (eqv? (fxlogtest (most-negative-fixnum) 3) #f)
  (eqv? (fxlogtest (most-negative-fixnum) (most-negative-fixnum)) #t)
  (eqv? (fxlogtest (most-negative-fixnum) (most-positive-fixnum)) #f)
  (test-cp0-expansion eqv? '(fxlogtest #b1000101001 #b0111010110) #f)
  (test-cp0-expansion eqv? '(fxlogtest #b1000101001 #b0111110110) #t)
  (test-cp0-expansion eqv? '(fxlogtest #b1010101001 #b0111010110) #t)
  (test-cp0-expansion eqv? '(fxlogtest (most-positive-fixnum) 3) #t)
  (test-cp0-expansion eqv? '(fxlogtest (most-negative-fixnum) 3) #f)
  (test-cp0-expansion eqv? '(fxlogtest (most-negative-fixnum) (most-negative-fixnum)) #t)
  (test-cp0-expansion eqv? '(fxlogtest (most-negative-fixnum) (most-positive-fixnum)) #f)

 ; make sure we've properly labeled fxlogtest an arith-pred in primvars.ss
  (begin
    (define ($fxlogtest-foo x y)
      (if (fxlogtest x y)
          'yes
          'no))
    (equal?
      (list ($fxlogtest-foo 3 4) ($fxlogtest-foo 3 3))
      '(no yes)))
)

(mat fxif
  (error? (fxif))
  (error? (fxif 0))
  (error? (fxif 0 0))
  (error? (fxif 0 0 0 0))
  (error? (fxif 'a 0 0))
  (error? (fxif 0 3.4 0))
  (error? (fxif 0 0 '(a)))
  (error? (fxif (+ (most-positive-fixnum) 1) 0 0))
  (error? (fxif 0 (+ (most-positive-fixnum) 1) 0))
  (error? (fxif 0 0 (+ (most-positive-fixnum) 1)))
  (error? (fxif (- (most-negative-fixnum) 1) 0 0))
  (error? (fxif 0 (- (most-negative-fixnum) 1) 0))
  (error? (fxif 0 0 (- (most-negative-fixnum) 1)))
  (eqv? (fxif 0 0 0) 0)
  (eqv? (fxif 0 -1 0) 0)
  (eqv? (fxif 0 0 -1) -1)
  (eqv? (fxif #b10101010 0 -1) (fxnot #b10101010))
  (eqv? (fxif #b10101010 -1 0) #b10101010)
  (eqv? (fxif #b11001110001101
              #b11111110000000
              #b11001100110011)
        #b11001110110010)
  (test-cp0-expansion eqv? '(fxif 0 0 0) 0)
  (test-cp0-expansion eqv? '(fxif 0 -1 0) 0)
  (test-cp0-expansion eqv? '(fxif 0 0 -1) -1)
  (test-cp0-expansion eqv? '(fxif #b10101010 0 -1) (fxnot #b10101010))
  (test-cp0-expansion eqv? '(fxif #b10101010 -1 0) #b10101010)
  (test-cp0-expansion eqv? 
    '(fxif #b11001110001101
       #b11111110000000
       #b11001100110011)
    #b11001110110010)
  (let ([n (+ (greatest-fixnum) 1)])
    (define r6rs-fxif
      (lambda (ei1 ei2 ei3)
        (bitwise-ior (bitwise-and ei1 ei2)
                     (bitwise-and (bitwise-not ei1) ei3))))
    (let f ([i 10000])
      (unless (fx= i 0)
        (let ([x (random n)] [y (random n)] [z (random n)])
          (unless (and (= (fxif x y z) (r6rs-fxif x y z))
                       (= (fxif (fxnot x) y z) (r6rs-fxif (fxnot x) y z))
                       (= (fxif (fxnot x) y (fxnot z)) (r6rs-fxif (fxnot x) y (fxnot z)))
                       (= (fxif x (fxnot y) z) (r6rs-fxif x (fxnot y) z))
                       (= (fxif (fxnot x) (fxnot y) (fxnot z)) (r6rs-fxif (fxnot x) (fxnot y) (fxnot z))))
            (errorf #f "failed for ~s, ~s, ~s" x y z)))
        (f (fx- i 1))))
    #t)
)

(mat fxlogbit?
  (error? (fxlogbit?))
  (error? (fxlogbit? 1))
  (error? (fxlogbit? 1 2 3))
  (error? (fxlogbit? 3.4 5))
  (error? (fxlogbit? 5 "3"))
  (error? (fxlogbit? 0 (+ (most-positive-fixnum) 1)))
  (error? (fxlogbit? 0 (- (most-negative-fixnum) 1)))
  (error? (fxlogbit? -1 -1))
  (eqv? (do ([i 0 (fx+ i 1)] [a #t (and a (fxlogbit? i -1))])
            ((fx> i (integer-length (most-positive-fixnum))) a))
        #t)
  (eqv? (do ([i 0 (fx+ i 1)] [a #t (and a (fxlogbit? i (most-positive-fixnum)))])
            ((fx= i (integer-length (most-positive-fixnum))) a))
        #t)
  (eqv? (fxlogbit? (integer-length (most-positive-fixnum)) (most-positive-fixnum)) #f)
  (eqv? (fxlogbit? 0 #b0111010110) #f)
  (eqv? (fxlogbit? 4 #b0111010110) #t)
  (eqv? (fxlogbit? 8 #b0111010110) #t)
  (eqv? (fxlogbit? 9 #b0111010110) #f)
  (eqv? (fxlogbit? (integer-length (most-positive-fixnum)) #b0111010110) #f)
  (eqv? (fxlogbit? 0 -6) #f)
  (eqv? (fxlogbit? 1 -6) #t)
  (eqv? (fxlogbit? 2 -6) #f)
  (eqv? (do ([i 3 (fx+ i 1)] [a #t (and a (fxlogbit? i -6))])
            ((fx= i (integer-length (most-positive-fixnum))) a))
        #t)
 ; check to see if we can look as far to the left as we please ...
  (eqv? (fxlogbit? (+ (integer-length (most-positive-fixnum)) 1) -1) #t)
  (eqv? (fxlogbit? (expt (integer-length (most-positive-fixnum)) 2) (most-positive-fixnum)) #f)
  (eqv? (fxlogbit? (expt (integer-length (most-positive-fixnum)) 2) -1) #t)

 ; make sure we've properly labeled fxlogbit? an arith-pred in primvars.ss
  (begin
    (define ($fxlogbit?-foo x y)
      (if (fxlogbit? x y)
          'yes
          'no))
    (equal?
      (list ($fxlogbit?-foo 2 4) ($fxlogbit?-foo 3 3))
      '(yes no)))
  (test-cp0-expansion eqv? '(fxlogbit? (integer-length (most-positive-fixnum)) (most-positive-fixnum)) #f)
  (test-cp0-expansion eqv? '(fxlogbit? 0 #b0111010110) #f)
  (test-cp0-expansion eqv? '(fxlogbit? 4 #b0111010110) #t)
  (test-cp0-expansion eqv? '(fxlogbit? 8 #b0111010110) #t)
  (test-cp0-expansion eqv? '(fxlogbit? 9 #b0111010110) #f)
  (test-cp0-expansion eqv? '(fxlogbit? (integer-length (most-positive-fixnum)) #b0111010110) #f)
  (test-cp0-expansion eqv? '(fxlogbit? 0 -6) #f)
  (test-cp0-expansion eqv? '(fxlogbit? 1 -6) #t)
  (test-cp0-expansion eqv? '(fxlogbit? 2 -6) #f)
  (test-cp0-expansion eqv? '(fxlogbit? (+ (integer-length (most-positive-fixnum)) 1) -1) #t)
  (test-cp0-expansion eqv? '(fxlogbit? (expt (integer-length (most-positive-fixnum)) 2) (most-positive-fixnum)) #f)
  (test-cp0-expansion eqv? '(fxlogbit? (expt (integer-length (most-positive-fixnum)) 2) -1) #t)
)

(mat fxbit-set?
  (error? (fxbit-set?))
  (error? (fxbit-set? 1))
  (error? (fxbit-set? 1 2 3))
  (error? (fxbit-set? 3.4 5))
  (error? (fxbit-set? 5 "3"))
  (error? (fxbit-set? (+ (most-positive-fixnum) 1) 0))
  (error? (fxbit-set? (- (most-negative-fixnum) 1) 0))
  (error? (fxbit-set? -1 -1))
  (eqv? (do ([i 0 (fx+ i 1)] [a #t (and a (fxbit-set? -1 i))])
            ((fx> i (integer-length (most-positive-fixnum))) a))
        #t)
  (eqv? (do ([i 0 (fx+ i 1)] [a #t (and a (fxbit-set? (most-positive-fixnum) i))])
            ((fx= i (integer-length (most-positive-fixnum))) a))
        #t)
  (eqv? (fxbit-set? (most-positive-fixnum) (integer-length (most-positive-fixnum))) #f)
  (eqv? (fxbit-set? #b0111010110 0) #f)
  (eqv? (fxbit-set? #b0111010110 4) #t)
  (eqv? (fxbit-set? #b0111010110 8) #t)
  (eqv? (fxbit-set? #b0111010110 9) #f)
  (eqv? (fxbit-set? #b0111010110 (integer-length (most-positive-fixnum))) #f)
  (eqv? (fxbit-set? -6 0) #f)
  (eqv? (fxbit-set? -6 1) #t)
  (eqv? (fxbit-set? -6 2) #f)
  (eqv? (do ([i 3 (fx+ i 1)] [a #t (and a (fxbit-set? -6 i))])
            ((fx= i (integer-length (most-positive-fixnum))) a))
        #t)
 ; check to see if we can look as far to the left as we please ...
  (eqv? (fxbit-set? -1 (+ (integer-length (most-positive-fixnum)) 1)) #t)
  (eqv? (fxbit-set? (most-positive-fixnum) (expt (integer-length (most-positive-fixnum)) 2)) #f)
  (eqv? (fxbit-set? -1 (expt (integer-length (most-positive-fixnum)) 2)) #t)

 ; make sure we've properly labeled fxbit-set? an arith-pred in primvars.ss
  (begin
    (define ($fxbit-set?-foo x y)
      (if (fxbit-set? x y)
          'yes
          'no))
    (equal?
      (list ($fxbit-set?-foo 4 2) ($fxbit-set?-foo 3 3))
      '(yes no)))
  ;; cp0 handler tests
  (test-cp0-expansion eqv? '(fxbit-set? (most-positive-fixnum) (integer-length (most-positive-fixnum))) #f)
  (test-cp0-expansion eqv? '(fxbit-set? #b0111010110 0) #f)
  (test-cp0-expansion eqv? '(fxbit-set? #b0111010110 4) #t)
  (test-cp0-expansion eqv? '(fxbit-set? #b0111010110 8) #t)
  (test-cp0-expansion eqv? '(fxbit-set? #b0111010110 9) #f)
  (test-cp0-expansion eqv? '(fxbit-set? #b0111010110 (integer-length (most-positive-fixnum))) #f)
  (test-cp0-expansion eqv? '(fxbit-set? -6 0) #f)
  (test-cp0-expansion eqv? '(fxbit-set? -6 1) #t)
  (test-cp0-expansion eqv? '(fxbit-set? -6 2) #f)
  ; check to see if we can look as far to the left as we please ...
  (test-cp0-expansion eqv? '(fxbit-set? -1 (+ (integer-length (most-positive-fixnum)) 1)) #t)
  (test-cp0-expansion eqv? '(fxbit-set? (most-positive-fixnum) (expt (integer-length (most-positive-fixnum)) 2)) #f)
  (test-cp0-expansion eqv? '(fxbit-set? -1 (expt (integer-length (most-positive-fixnum)) 2)) #t)

 ; make sure we've properly labeled fxbit-set? an arith-pred in primvars.ss
  (begin
    (define ($fxbit-set?-foo x y)
      (if (parameterize ([optimize-level 2] [enable-cp0 #t] [#%$suppress-primitive-inlining #f])
            (expand/optimize `(fxbit-set? ,x ,y)))
          'yes
          'no))
    (equal?
      (list ($fxbit-set?-foo 4 2) ($fxbit-set?-foo 3 3))
      '(yes no)))
)

(mat fxlogbit0
  (error? (fxlogbit0))
  (error? (fxlogbit0 1))
  (error? (fxlogbit0 1 2 3))
  (error? (fxlogbit0 3.4 5))
  (error? (fxlogbit0 5 "3"))
  (error? (fxlogbit0 0 (+ (most-positive-fixnum) 1)))
  (error? (fxlogbit0 0 (- (most-negative-fixnum) 1)))
  (error? (fxlogbit0 -1 -1))
  (error? (fxlogbit0 (integer-length (most-positive-fixnum)) -1))
  (eqv? (fxlogbit0 2 0) 0)
  (eqv? (fxlogbit0 2 -1) -5)
  (eqv? (fxlogbit0 3 #b10101010) #b10100010)
  (eqv? (fxlogbit0 4 #b10101010) #b10101010)
  (andmap values
    (let ([p? (lambda (i) (fx= (fxlogbit0 i -1) (fx- -1 (expt 2 i))))])
      (let f ([i 0])
        (if (fx= i (integer-length (most-positive-fixnum)))
            '()
            (cons (p? i) (f (fx+ i 1)))))))
  (let ([p? (lambda (n i) (fx= (fxlogbit0 i n)
                               (fxlogand (lognot (fxsll 1 i)) n)))])
    (let g ([j 1000])
      (or (fx= j 0)
          (let ([n (+ (random (+ (- (most-positive-fixnum)
                                    (most-negative-fixnum))
                                 1))
                      (most-negative-fixnum))])
            (let f ([i 0])
              (if (fx= i (integer-length (most-positive-fixnum)))
                  (g (fx- j 1))
                  (and (p? n i) (f (fx+ i 1)))))))))
  (test-cp0-expansion eqv? '(fxlogbit0 2 0) 0)
  (test-cp0-expansion eqv? '(fxlogbit0 2 -1) -5)
  (test-cp0-expansion eqv? '(fxlogbit0 3 #b10101010) #b10100010)
  (test-cp0-expansion eqv? '(fxlogbit0 4 #b10101010) #b10101010)
)

(mat fxlogbit1
  (error? (fxlogbit1))
  (error? (fxlogbit1 1))
  (error? (fxlogbit1 1 2 3))
  (error? (fxlogbit1 3.4 5))
  (error? (fxlogbit1 5 "3"))
  (error? (fxlogbit1 0 (+ (most-positive-fixnum) 1)))
  (error? (fxlogbit1 0 (- (most-negative-fixnum) 1)))
  (error? (fxlogbit1 -1 -1))
  (error? (fxlogbit1 (integer-length (most-positive-fixnum)) 0))
  (eqv? (fxlogbit1 2 0) 4)
  (eqv? (fxlogbit1 2 -1) -1)
  (eqv? (fxlogbit1 3 #b10101010) #b10101010)
  (eqv? (fxlogbit1 4 #b10101010) #b10111010)
  (andmap values
    (let ([p? (lambda (i) (fx= (fxlogbit1 i 0) (ash 1 i)))])
      (let f ([i 0])
        (if (fx= i (integer-length (most-positive-fixnum)))
            '()
            (cons (p? i) (f (fx+ i 1)))))))
  (let ([p? (lambda (n i) (fx= (fxlogbit1 i n) (fxlogor (fxsll 1 i) n)))])
    (let g ([j 1000])
      (or (fx= j 0)
          (let ([n (+ (random (+ (- (most-positive-fixnum)
                                    (most-negative-fixnum))
                                 1))
                      (most-negative-fixnum))])
            (let f ([i 0])
              (if (fx= i (integer-length (most-positive-fixnum)))
                  (g (fx- j 1))
                  (and (p? n i) (f (fx+ i 1)))))))))
  (test-cp0-expansion eqv? '(fxlogbit1 2 0) 4)
  (test-cp0-expansion eqv? '(fxlogbit1 2 -1) -1)
  (test-cp0-expansion eqv? '(fxlogbit1 3 #b10101010) #b10101010)
  (test-cp0-expansion eqv? '(fxlogbit1 4 #b10101010) #b10111010)
)

(mat fxcopy-bit
  (error? (fxcopy-bit))
  (error? (fxcopy-bit 1))
  (error? (fxcopy-bit 3 1))
  (error? (fxcopy-bit 3 1 0 0))
  (error? (fxcopy-bit 5 3.4 0))
  (error? (fxcopy-bit "3" 5 0))
  (error? (fxcopy-bit (+ (most-positive-fixnum) 1) 0 0))
  (error? (fxcopy-bit (- (most-negative-fixnum) 1) 0 1))
  (error? (fxcopy-bit -1 -1 0))
  (error? (fxcopy-bit -1 -1 1))
  (error? (fxcopy-bit -1 (fx- (fixnum-width) 1) 0))
  (error? (fxcopy-bit -1 (fx- (fixnum-width) 1) 1))
  (eqv? (fxcopy-bit 0 2 0) 0)
  (eqv? (fxcopy-bit -1 2 0) -5)
  (eqv? (fxcopy-bit #b10101010 3 0) #b10100010)
  (eqv? (fxcopy-bit #b10101010 4 0) #b10101010)
  (andmap values
    (let ([p? (lambda (i) (fx= (fxcopy-bit -1 i 0) (fx- -1 (expt 2 i))))])
      (let f ([i 0])
        (if (fx= i (integer-length (most-positive-fixnum)))
            '()
            (cons (p? i) (f (fx+ i 1)))))))
  (let ([p? (lambda (n i) (fx= (fxcopy-bit n i 0)
                               (fxlogand (lognot (fxsll 1 i)) n)))])
    (let g ([j 1000])
      (or (fx= j 0)
          (let ([n (+ (random (+ (- (most-positive-fixnum)
                                    (most-negative-fixnum))
                                 1))
                      (most-negative-fixnum))])
            (let f ([i 0])
              (if (fx= i (integer-length (most-positive-fixnum)))
                  (g (fx- j 1))
                  (and (p? n i) (f (fx+ i 1)))))))))
  (eqv? (fxcopy-bit 0 2 1) 4)
  (eqv? (fxcopy-bit -1 2 1) -1)
  (eqv? (fxcopy-bit #b10101010 3 1) #b10101010)
  (eqv? (fxcopy-bit #b10101010 4 1) #b10111010)
  (andmap values
    (let ([p? (lambda (i) (fx= (fxcopy-bit 0 i 1) (ash 1 i)))])
      (let f ([i 0])
        (if (fx= i (integer-length (most-positive-fixnum)))
            '()
            (cons (p? i) (f (fx+ i 1)))))))
  (let ([p? (lambda (n i) (fx= (fxcopy-bit n i 1) (fxlogor (fxsll 1 i) n)))])
    (let g ([j 1000])
      (or (fx= j 0)
          (let ([n (+ (random (+ (- (most-positive-fixnum)
                                    (most-negative-fixnum))
                                 1))
                      (most-negative-fixnum))])
            (let f ([i 0])
              (if (fx= i (integer-length (most-positive-fixnum)))
                  (g (fx- j 1))
                  (and (p? n i) (f (fx+ i 1)))))))))
  ;; cp0 handler tests
  (test-cp0-expansion eqv? '(fxcopy-bit 0 2 1) 4)
  (test-cp0-expansion eqv? '(fxcopy-bit -1 2 1) -1)
  (test-cp0-expansion eqv? '(fxcopy-bit #b10101010 3 1) #b10101010)
  (test-cp0-expansion eqv? '(fxcopy-bit #b10101010 4 1) #b10111010)
  (andmap values
    (let ([p? (lambda (i) 
                (fx= 
                  (parameterize ([optimize-level 2] [enable-cp0 #t] [#%$suppress-primitive-inlining #f])
                    (expand/optimize `(fxcopy-bit 0 ,i 1)))
                  (ash 1 i)))])
      (let f ([i 0])
        (if (fx= i (integer-length (most-positive-fixnum)))
            '()
            (cons (p? i) (f (fx+ i 1)))))))
  (let ([p? (lambda (n i) 
              (fx= 
                (parameterize ([optimize-level 2] [enable-cp0 #t] [#%$suppress-primitive-inlining #f])
                  (expand/optimize `(fxcopy-bit ,n ,i 1)))
                (fxlogor (fxsll 1 i) n)))])
    (let g ([j 1000])
      (or (fx= j 0)
          (let ([n (+ (random (+ (- (most-positive-fixnum)
                                    (most-negative-fixnum))
                                 1))
                      (most-negative-fixnum))])
            (let f ([i 0])
              (if (fx= i (integer-length (most-positive-fixnum)))
                  (g (fx- j 1))
                  (and (p? n i) (f (fx+ i 1)))))))))
)

(mat fxcopy-bit-field
  (error? (fxcopy-bit-field))
  (error? (fxcopy-bit-field 1))
  (error? (fxcopy-bit-field 3 1))
  (error? (fxcopy-bit-field 3 1 0))
  (error? (fxcopy-bit-field 3 1 0 0 0))
  (error? (fxcopy-bit-field "3" 0 0 0))
  (error? (fxcopy-bit-field 0 3.4 0 0))
  (error? (fxcopy-bit-field 0 0 3/4 0))
  (error? (fxcopy-bit-field 0 0 0 'spam))
  (error? (fxcopy-bit-field (+ (most-positive-fixnum) 1) 0 0 0))
  (error? (fxcopy-bit-field (- (most-negative-fixnum) 1) 0 0 0))
  (error? (fxcopy-bit-field 0 (+ (most-positive-fixnum) 1) 0 0))
  (error? (fxcopy-bit-field 0 (- (most-negative-fixnum) 1) 0 0))
  (error? (fxcopy-bit-field 0 0 (+ (most-positive-fixnum) 1) 0))
  (error? (fxcopy-bit-field 0 0 (- (most-negative-fixnum) 1) 0))
  (error? (fxcopy-bit-field 0 0 0 (+ (most-positive-fixnum) 1)))
  (error? (fxcopy-bit-field 0 0 0 (+ (most-positive-fixnum) 1)))
  (error? (fxcopy-bit-field 0 -1 0 0))
  (error? (fxcopy-bit-field 0 0 -1 0))
  (error? (fxcopy-bit-field 0 (fixnum-width) (fixnum-width) 0))
  (error? (fxcopy-bit-field 0 0 (fixnum-width) 0))
  (error? (fxcopy-bit-field 0 1 0 0))
  (error? (fxcopy-bit-field 0 5 2 0))
  (error? (fxcopy-bit-field 0 (fx- (fixnum-width) 1) (fx- (fixnum-width) 2) 0))
  (eqv? (fxcopy-bit-field 0 2 3 0) 0)
  (eqv? (fxcopy-bit-field 0 2 3 -1) 4)
  (eqv? (fxcopy-bit-field -1 2 3 0) -5)
  (eqv? (fxcopy-bit-field -1 0 3 0) -8)
  (eqv? (fxcopy-bit-field 0 0 3 -1) 7)
  (eqv? (fxcopy-bit-field #b10101010 3 4 0) #b10100010)
  (eqv? (fxcopy-bit-field #b10101010 4 5 0) #b10101010)
  (eqv? (fxcopy-bit-field #b10101010 0 4 0) #b10100000)
  (eqv? (fxcopy-bit-field #b10101010 0 4 #b0101) #b10100101)
  (begin
    (define $fxbf1
      (let ([fb (fixnum-width)])
        (lambda (x v)
          (list
            (fxcopy-bit-field x 0 (- fb 1) v)
            (fxcopy-bit-field x 20 (- fb 1) v)))))
    #t)
  (equal?
    ($fxbf1 0 0)
    '(0 0))
  (equal?
    ($fxbf1 0 -1)
    (list
      (most-positive-fixnum)
      (- (most-positive-fixnum) (- (expt 2 20) 1))))
  (equal?
    ($fxbf1 -1 0)
    (list
      (most-negative-fixnum)
      (+ (most-negative-fixnum) (- (expt 2 20) 1))))

  (andmap values
    (let ([p? (lambda (i) (fx= (fxcopy-bit-field -1 i (fx+ i 1) 0) (fx- -1 (expt 2 i))))])
      (let f ([i 0])
        (if (fx= i (integer-length (most-positive-fixnum)))
            '()
            (cons (p? i) (f (fx+ i 1)))))))
  (let ([p? (lambda (n i) (fx= (fxcopy-bit-field n i (fx+ i 1) 0)
                               (fxlogand (lognot (fxsll 1 i)) n)))])
    (let g ([j 1000])
      (or (fx= j 0)
          (let ([n (+ (random (+ (- (most-positive-fixnum)
                                    (most-negative-fixnum))
                                 1))
                      (most-negative-fixnum))])
            (let f ([i 0])
              (if (fx= i (integer-length (most-positive-fixnum)))
                  (g (fx- j 1))
                  (and (p? n i) (f (fx+ i 1)))))))))
  (eqv? (fxcopy-bit-field 0 2 3 1) 4)
  (eqv? (fxcopy-bit-field -1 2 3 1) -1)
  (eqv? (fxcopy-bit-field #b10101010 3 4 1) #b10101010)
  (eqv? (fxcopy-bit-field #b10101010 4 5 1) #b10111010)
  (andmap values
    (let ([p? (lambda (i) (fx= (fxcopy-bit-field 0 i (fx+ i 1) 1) (ash 1 i)))])
      (let f ([i 0])
        (if (fx= i (integer-length (most-positive-fixnum)))
            '()
            (cons (p? i) (f (fx+ i 1)))))))
  (let ([p? (lambda (n i) (fx= (fxcopy-bit-field n i (fx+ i 1) 1) (fxlogor (fxsll 1 i) n)))])
    (let g ([j 1000])
      (or (fx= j 0)
          (let ([n (+ (random (+ (- (most-positive-fixnum)
                                    (most-negative-fixnum))
                                 1))
                      (most-negative-fixnum))])
            (let f ([i 0])
              (if (fx= i (integer-length (most-positive-fixnum)))
                  (g (fx- j 1))
                  (and (p? n i) (f (fx+ i 1)))))))))
  (let ([p? (lambda (n i) (fx= (fxcopy-bit-field n i (fx+ i 3) #b110110101)
                               (fxior (fxsll #b101 i) (fxcopy-bit n (fx+ i 1) 0))))])
    (let g ([j 1000])
      (or (fx= j 0)
          (let ([n (+ (random (+ (- (most-positive-fixnum)
                                    (most-negative-fixnum))
                                 1))
                      (most-negative-fixnum))])
            (let f ([i 0])
              (if (fx= i (fx- (integer-length (most-positive-fixnum)) 3))
                  (g (fx- j 1))
                  (and (p? n i) (f (fx+ i 1)))))))))

  (test-cp0-expansion eqv? '(fxcopy-bit-field 0 2 3 0) 0)
  (test-cp0-expansion eqv? '(fxcopy-bit-field 0 2 3 -1) 4)
  (test-cp0-expansion eqv? '(fxcopy-bit-field -1 2 3 0) -5)
  (test-cp0-expansion eqv? '(fxcopy-bit-field -1 0 3 0) -8)
  (test-cp0-expansion eqv? '(fxcopy-bit-field 0 0 3 -1) 7)
  (test-cp0-expansion eqv? '(fxcopy-bit-field #b10101010 3 4 0) #b10100010)
  (test-cp0-expansion eqv? '(fxcopy-bit-field #b10101010 4 5 0) #b10101010)
  (test-cp0-expansion eqv? '(fxcopy-bit-field #b10101010 0 4 0) #b10100000)
  (test-cp0-expansion eqv? '(fxcopy-bit-field #b10101010 0 4 #b0101) #b10100101)
  (test-cp0-expansion eqv? '(fxcopy-bit-field 0 2 3 1) 4)
  (test-cp0-expansion eqv? '(fxcopy-bit-field -1 2 3 1) -1)
  (test-cp0-expansion eqv? '(fxcopy-bit-field #b10101010 3 4 1) #b10101010)
  (test-cp0-expansion eqv? '(fxcopy-bit-field #b10101010 4 5 1) #b10111010)
)

(mat fxdiv-and-mod
 ; fxdiv-and-mod
  (error? (fxdiv-and-mod 17 3.0))
  (error? (fxdiv-and-mod 3.0 17))
  (error? (fxdiv-and-mod 'a 17))
  (error? (fxdiv-and-mod 17 '(a)))
  (error? (fxdiv-and-mod 17 0))
  (error? (fxdiv-and-mod -17 0))
  (error? (fxdiv-and-mod (most-negative-fixnum) -1))
 ; fxdiv
  (error? (fxdiv 17 3.0))
  (error? (fxdiv 3.0 17))
  (error? (fxdiv 'a 17))
  (error? (fxdiv 17 '(a)))
  (error? (fxdiv 17 0))
  (error? (fxdiv -17 0))
  (error? (fxdiv (most-negative-fixnum) -1))
 ; fxmod
  (error? (fxmod 17 3.0))
  (error? (fxmod 3.0 17))
  (error? (fxmod 'a 17))
  (error? (fxmod 17 '(a)))
  (error? (fxmod 17 0))
  (error? (fxmod -17 0))
 ; no overflow for fxmod:
  (eqv? (fxmod (most-negative-fixnum) -1) 0)
 ; fxdiv-and-mod
  (begin
    (define $d&m fxdiv-and-mod)
    (define ($dmpair x y)
      (and (not (fx= y 0)) (call-with-values (lambda () ($d&m x y)) cons)))
    (define ($dmpairs x y)
      (list ($dmpair x y) ($dmpair (- x) y) ($dmpair x (- y)) ($dmpair (- x) (- y))
            ($dmpair y x) ($dmpair (- y) x) ($dmpair y (- x)) ($dmpair (- y) (- x))))
    #t)
  (equal?
    ($dmpairs 0 5)
    '((0 . 0) (0 . 0) (0 . 0) (0 . 0) #f #f #f #f))
  (equal?
    ($dmpairs 15 37)
    '((0 . 15) (-1 . 22) (0 . 15) (1 . 22) (2 . 7) (-3 . 8) (-2 . 7) (3 . 8)))
  (equal?
    ($dmpairs 24 8)
    '((3 . 0) (-3 . 0) (-3 . 0) (3 . 0) (0 . 8) (-1 . 16) (0 . 8) (1 . 16)))
 ; fxdiv with fxmod
  (begin
    (set! $d&m (lambda (x y) (values (fxdiv x y) (fxmod x y))))
    #t)
  (equal?
    ($dmpairs 0 5)
    '((0 . 0) (0 . 0) (0 . 0) (0 . 0) #f #f #f #f))
  (equal?
    ($dmpairs 15 37)
    '((0 . 15) (-1 . 22) (0 . 15) (1 . 22) (2 . 7) (-3 . 8) (-2 . 7) (3 . 8)))
  (equal?
    ($dmpairs 24 8)
    '((3 . 0) (-3 . 0) (-3 . 0) (3 . 0) (0 . 8) (-1 . 16) (0 . 8) (1 . 16)))
  (equal?
    (map (lambda (x) (fxdiv x 64))
      '(0 5 31 32 33 63 64 65 127 128 129))
    '(0 0 0 0 0 0 1 1 1 2 2))
  (equal?
    (map (lambda (x) 
           (parameterize ([optimize-level 2] [enable-cp0 #t] [#%$suppress-primitive-inlining #f])
             (expand/optimize `(fxdiv ,x 64))))
      '(0 5 31 32 33 63 64 65 127 128 129))
    '(0 0 0 0 0 0 1 1 1 2 2))
  (equal?
    (map (lambda (x) 
           (parameterize ([optimize-level 2] [enable-cp0 #t] [#%$suppress-primitive-inlining #f])
             (expand/optimize `(fxmod ,x 64))))
      '(0 5 31 32 33 63 64 65 127 128 129))
    '(0 5 31 32 33 63 0 1 63 0 1))
  (equal?
    (map (lambda (x) (let-values ([ls (fxdiv-and-mod x 64)]) ls))
      '(0 5 31 32 33 63 64 65 127 128 129))
    '((0 0) (0 5) (0 31) (0 32) (0 33) (0 63) (1 0) (1 1) (1 63) (2 0) (2 1)))
  (equal?
    (map (lambda (x) (fxdiv x 64))
      '(0 -5 -31 -32 -33 -63 -64 -65 -127 -128 -129))
    '(0 -1 -1 -1 -1 -1 -1 -2 -2 -2 -3))
  (equal?
    (map (lambda (x) 
           (parameterize ([optimize-level 2] [enable-cp0 #t] [#%$suppress-primitive-inlining #f])
             (expand/optimize `(fxdiv ,x 64))))
      '(0 -5 -31 -32 -33 -63 -64 -65 -127 -128 -129))
    '(0 -1 -1 -1 -1 -1 -1 -2 -2 -2 -3))
  (equal?
    (map (lambda (x) (fxmod x 64))
      '(0 -5 -31 -32 -33 -63 -64 -65 -127 -128 -129))
    '(0 59 33 32 31 1 0 63 1 0 63))
  (equal?
    (map (lambda (x) 
           (parameterize ([optimize-level 2] [enable-cp0 #t] [#%$suppress-primitive-inlining #f])
             (expand/optimize `(fxmod ,x 64))))
      '(0 -5 -31 -32 -33 -63 -64 -65 -127 -128 -129))
    '(0 59 33 32 31 1 0 63 1 0 63))
  (equal?
    (map (lambda (x) (let-values ([ls (fxdiv-and-mod x 64)]) ls))
      '(0 -5 -31 -32 -33 -63 -64 -65 -127 -128 -129))
    '((0 0) (-1 59) (-1 33) (-1 32) (-1 31) (-1 1) (-1 0) (-2 63) (-2 1) (-2 0) (-3 63)))
  (test-cp0-expansion
   '(#3%fxdiv-and-mod x 1000)
   '(#3%fxdiv-and-mod x 1000))
  (test-cp0-expansion
   '(#3%fxdiv-and-mod x 1024)
   '(let ([t x]) (#3%values (#3%fxdiv t 1024) (#3%fxmod t 1024))))
)

(mat fxdiv0-and-mod0
 ; fxdiv0-and-mod0
  (error? (fxdiv0-and-mod0 17 3.0))
  (error? (fxdiv0-and-mod0 3.0 17))
  (error? (fxdiv0-and-mod0 'a 17))
  (error? (fxdiv0-and-mod0 17 '(a)))
  (error? (fxdiv0-and-mod0 17 0))
  (error? (fxdiv0-and-mod0 -17 0))
  (error? (fxdiv0-and-mod0 (most-negative-fixnum) -1))
 ; fxdiv0
  (error? (fxdiv0 17 3.0))
  (error? (fxdiv0 3.0 17))
  (error? (fxdiv0 'a 17))
  (error? (fxdiv0 17 '(a)))
  (error? (fxdiv0 17 0))
  (error? (fxdiv0 -17 0))
  (error? (fxdiv0 (most-negative-fixnum) -1))
 ; fxmod0
  (error? (fxmod0 17 3.0))
  (error? (fxmod0 3.0 17))
  (error? (fxmod0 'a 17))
  (error? (fxmod0 17 '(a)))
  (error? (fxmod0 17 0))
  (error? (fxmod0 -17 0))
 ; no overflow for fxmod0:
  (eqv? (fxmod0 (most-negative-fixnum) -1) 0)
 ; fxdiv0-and-mod0
  (begin
    (define $d&m fxdiv0-and-mod0)
    (define ($dmpair x y)
      (and (not (fx= y 0)) (call-with-values (lambda () ($d&m x y)) cons)))
    (define ($dmpairs x y)
      (list ($dmpair x y) ($dmpair (- x) y) ($dmpair x (- y)) ($dmpair (- x) (- y))
            ($dmpair y x) ($dmpair (- y) x) ($dmpair y (- x)) ($dmpair (- y) (- x))))
    #t)
  (equal?
    ($dmpairs 0 5)
    '((0 . 0) (0 . 0) (0 . 0) (0 . 0) #f #f #f #f))
  (equal?
    ($dmpairs 15 37)
    '((0 . 15) (0 . -15) (0 . 15) (0 . -15)
      (2 . 7) (-2 . -7) (-2 . 7) (2 . -7)))
 ; fxdiv0 with fxmod0
  (begin
    (set! $d&m (lambda (x y) (values (fxdiv0 x y) (fxmod0 x y))))
    #t)
  (equal?
    ($dmpairs 0 5)
    '((0 . 0) (0 . 0) (0 . 0) (0 . 0) #f #f #f #f))
  (equal?
    ($dmpairs 15 37)
    '((0 . 15) (0 . -15) (0 . 15) (0 . -15)
      (2 . 7) (-2 . -7) (-2 . 7) (2 . -7)))
  (equal?
    (map (lambda (x) (fxdiv0 x 64))
      '(0 5 31 32 33 63 64 65 127 128 129))
    '(0 0 0 1 1 1 1 1 2 2 2))
  (equal?
    (map (lambda (x) 
           (parameterize ([optimize-level 2] [enable-cp0 #t] [#%$suppress-primitive-inlining #f])
             (expand/optimize `(fxdiv0 ,x 64))))
      '(0 5 31 32 33 63 64 65 127 128 129))
    '(0 0 0 1 1 1 1 1 2 2 2))
  (equal?
    (map (lambda (x) (fxmod0 x 64))
      '(0 5 31 32 33 63 64 65 127 128 129))
    '(0 5 31 -32 -31 -1 0 1 -1 0 1))
  (equal?
    (map (lambda (x) 
           (parameterize ([optimize-level 2] [enable-cp0 #t] [#%$suppress-primitive-inlining #f])
             (expand/optimize `(fxmod0 ,x 64))))
      '(0 5 31 32 33 63 64 65 127 128 129))
    '(0 5 31 -32 -31 -1 0 1 -1 0 1))
  (equal?
    (map (lambda (x) (let-values ([ls (fxdiv0-and-mod0 x 64)]) ls))
      '(0 5 31 32 33 63 64 65 127 128 129))
    '((0 0) (0 5) (0 31) (1 -32) (1 -31) (1 -1) (1 0) (1 1) (2 -1) (2 0) (2 1)))
  (equal?
    (map (lambda (x) (fxdiv0 x 64))
      '(0 -5 -31 -32 -33 -63 -64 -65 -127 -128 -129))
    '(0 0 0 0 -1 -1 -1 -1 -2 -2 -2))
  (equal?
    (map (lambda (x) (fxmod0 x 64))
      '(0 -5 -31 -32 -33 -63 -64 -65 -127 -128 -129))
    '(0 -5 -31 -32 31 1 0 -1 1 0 -1))
  (equal?
    (map (lambda (x) (let-values ([ls (fxdiv0-and-mod0 x 64)]) ls))
      '(0 -5 -31 -32 -33 -63 -64 -65 -127 -128 -129))
    '((0 0) (0 -5) (0 -31) (0 -32) (-1 31) (-1 1) (-1 0) (-1 -1) (-2 1) (-2 0) (-2 -1)))
)

(mat fx+/carry
  (error? (fx+/carry))
  (error? (fx+/carry 1))
  (error? (fx+/carry 1 2))
  (error? (fx+/carry 1 2 3 4))
  (error? (fx+/carry 1.0 2 3))
  (error? (fx+/carry 1 2.0 3))
  (error? (fx+/carry 1 2 3.0))
  (error? (fx+/carry 1/2 2 3))
  (error? (fx+/carry 1 2/3 3))
  (error? (fx+/carry 1 2 3/4))
  (error? (fx+/carry 'a 2 3))
  (error? (fx+/carry 1 'b 3))
  (error? (fx+/carry 1 2 'c))
  (error? (fx+/carry (+ (greatest-fixnum) 1) 2 3))
  (error? (fx+/carry 1 (+ (greatest-fixnum) 1) 3))
  (error? (fx+/carry 1 2 (+ (greatest-fixnum) 1)))
  (error? (fx+/carry (- (least-fixnum) 1) 2 3))
  (error? (fx+/carry 1 (- (least-fixnum) 1) 3))
  (error? (fx+/carry 1 2 (- (least-fixnum) 1)))
  (let ()
    (define (r6rs-fx+/carry fx1 fx2 fx3)
      (let ([s (+ fx1 fx2 fx3)])
        (values
          (mod0 s (expt 2 (fixnum-width)))
          (div0 s (expt 2 (fixnum-width))))))
    (define-syntax eqv2?
      (syntax-rules ()
        [(_ x y)
         (let-values ([(x1 x2) x] [(y1 y2) y])
           (and (eqv? x1 y1) (eqv? x2 y2)))]))
    (let ([m (- (+ (greatest-fixnum) 1) (least-fixnum))])
      (define (mrandom) (- (+ (greatest-fixnum) 1) (random m)))
      (let f ([n 1000])
        (unless (fx= n 0)
          (let ([x (mrandom)] [y (mrandom)] [z (mrandom)])
            (unless (eqv2? (fx+/carry x y z) (r6rs-fx+/carry x y z))
              (errorf #f "failed for ~s, ~s, ~s" x y z)))
          (f (fx- n 1)))))
    #t)
  (let-values ([(r c) (fx+/carry 100 20 3)])
    (and (= r 123) (= c 0)))
  (equal?
    (parameterize ([optimize-level 2] [enable-cp0 #t] [#%$suppress-primitive-inlining #f])
      (expand/optimize '(fx+/carry 100 20 3)))
      '(#3%values 123 0))
)

(mat fx-/carry
  (error? (fx-/carry))
  (error? (fx-/carry 1))
  (error? (fx-/carry 1 2))
  (error? (fx-/carry 1 2 3 4))
  (error? (fx-/carry 1.0 2 3))
  (error? (fx-/carry 1 2.0 3))
  (error? (fx-/carry 1 2 3.0))
  (error? (fx-/carry 1/2 2 3))
  (error? (fx-/carry 1 2/3 3))
  (error? (fx-/carry 1 2 3/4))
  (error? (fx-/carry 'a 2 3))
  (error? (fx-/carry 1 'b 3))
  (error? (fx-/carry 1 2 'c))
  (error? (fx-/carry (+ (greatest-fixnum) 1) 2 3))
  (error? (fx-/carry 1 (+ (greatest-fixnum) 1) 3))
  (error? (fx-/carry 1 2 (+ (greatest-fixnum) 1)))
  (error? (fx-/carry (- (least-fixnum) 1) 2 3))
  (error? (fx-/carry 1 (- (least-fixnum) 1) 3))
  (error? (fx-/carry 1 2 (- (least-fixnum) 1)))
  (let ()
    (define (r6rs-fx-/carry fx1 fx2 fx3)
      (let ([s (- fx1 fx2 fx3)])
        (values
          (mod0 s (expt 2 (fixnum-width)))
          (div0 s (expt 2 (fixnum-width))))))
    (define-syntax eqv2?
      (syntax-rules ()
        [(_ x y)
         (let-values ([(x1 x2) x] [(y1 y2) y])
           (and (eqv? x1 y1) (eqv? x2 y2)))]))
    (let ([m (- (+ (greatest-fixnum) 1) (least-fixnum))])
      (define (mrandom) (- (+ (greatest-fixnum) 1) (random m)))
      (let f ([n 1000])
        (unless (fx= n 0)
          (let ([x (mrandom)] [y (mrandom)] [z (mrandom)])
            (unless (eqv2? (fx-/carry x y z) (r6rs-fx-/carry x y z))
              (errorf #f "failed for ~s, ~s, ~s" x y z)))
          (f (fx- n 1)))))
    #t)
  (let-values ([(r c) (fx-/carry 100 20 3)])
    (and (= r 77) (= c 0)))
  (equal?
    (parameterize ([optimize-level 2] [enable-cp0 #t] [#%$suppress-primitive-inlining #f])
      (expand/optimize '(fx-/carry 100 20 3)))
      '(#3%values 77 0))
)

(mat fx*/carry
  (error? (fx*/carry))
  (error? (fx*/carry 1))
  (error? (fx*/carry 1 2))
  (error? (fx*/carry 1 2 3 4))
  (error? (fx*/carry 1.0 2 3))
  (error? (fx*/carry 1 2.0 3))
  (error? (fx*/carry 1 2 3.0))
  (error? (fx*/carry 1/2 2 3))
  (error? (fx*/carry 1 2/3 3))
  (error? (fx*/carry 1 2 3/4))
  (error? (fx*/carry 'a 2 3))
  (error? (fx*/carry 1 'b 3))
  (error? (fx*/carry 1 2 'c))
  (error? (fx*/carry (+ (greatest-fixnum) 1) 2 3))
  (error? (fx*/carry 1 (+ (greatest-fixnum) 1) 3))
  (error? (fx*/carry 1 2 (+ (greatest-fixnum) 1)))
  (error? (fx*/carry (- (least-fixnum) 1) 2 3))
  (error? (fx*/carry 1 (- (least-fixnum) 1) 3))
  (error? (fx*/carry 1 2 (- (least-fixnum) 1)))
  (let ()
    (define (r6rs-fx*/carry fx1 fx2 fx3)
      (let ([s (+ (* fx1 fx2) fx3)])
        (values
          (mod0 s (expt 2 (fixnum-width)))
          (div0 s (expt 2 (fixnum-width))))))
    (define-syntax eqv2?
      (syntax-rules ()
        [(_ x y)
         (let-values ([(x1 x2) x] [(y1 y2) y])
           (and (eqv? x1 y1) (eqv? x2 y2)))]))
    (let ([m (- (+ (greatest-fixnum) 1) (least-fixnum))])
      (define (mrandom) (- (+ (greatest-fixnum) 1) (random m)))
      (let f ([n 1000])
        (unless (fx= n 0)
          (let ([x (mrandom)] [y (mrandom)] [z (mrandom)])
            (unless (eqv2? (fx*/carry x y z) (r6rs-fx*/carry x y z))
              (errorf #f "failed for ~s, ~s, ~s" x y z)))
          (f (fx- n 1)))))
    #t)
  (let-values ([(r c) (fx*/carry 100 20 3)])
    (and (= r 2003) (= c 0)))
  (equal?
    (parameterize ([optimize-level 2] [enable-cp0 #t] [#%$suppress-primitive-inlining #f])
      (expand/optimize '(fx*/carry 100 20 3)))
      '(#3%values 2003 0))
)

(mat fxrotate-bit-field
  (error? (fxrotate-bit-field))
  (error? (fxrotate-bit-field 0))
  (error? (fxrotate-bit-field 0 0))
  (error? (fxrotate-bit-field 0 0 0))
  (error? (fxrotate-bit-field 0 0 0 0 0))
  (error? (fxrotate-bit-field 'a 0 0 0))
  (error? (fxrotate-bit-field 0 0.0 0 0))
  (error? (fxrotate-bit-field 0 0 2.0 0))
  (error? (fxrotate-bit-field 0 0 0 3/4))
  (error? (fxrotate-bit-field 0 -1 0 0))
  (error? (fxrotate-bit-field 0 0 -1 0))
  (error? (fxrotate-bit-field 0 0 0 -1))
  (error? (fxrotate-bit-field 0 -10 -5 0))
  (error? (fxrotate-bit-field (+ (most-positive-fixnum) 1) 0 0 0))
  (error? (fxrotate-bit-field (- (most-negative-fixnum) 1) 0 0 0))
  (error? (fxrotate-bit-field 0 (fixnum-width) 0 0))
  (error? (fxrotate-bit-field 0 (+ (most-positive-fixnum) 1) 0 0))
  (error? (fxrotate-bit-field 0 (- (most-negative-fixnum) 1) 0 0))
  (error? (fxrotate-bit-field 0 0 (fixnum-width) 0))
  (error? (fxrotate-bit-field 0 0 (+ (most-positive-fixnum) 1) 0))
  (error? (fxrotate-bit-field 0 0 (- (most-negative-fixnum) 1) 0))
  (error? (fxrotate-bit-field 0 0 0 (+ (most-positive-fixnum) 1)))
  (error? (fxrotate-bit-field 0 0 0 (- (most-negative-fixnum) 1)))
  (error? (fxrotate-bit-field 0 7 5 0))
  (error? (fxrotate-bit-field 0 (+ (most-positive-fixnum) 1) (most-positive-fixnum) 0))
  (error? (fxrotate-bit-field 0 (+ (most-positive-fixnum) 2) (+ (most-positive-fixnum) 1) 0))
  (error? (fxrotate-bit-field 0 5 5 1))
  (eqv? (fxrotate-bit-field #b10101010 5 5 0) #b10101010)
  (eqv? (fxrotate-bit-field 0 0 1 0) 0)
  (eqv? (fxrotate-bit-field -1 0 1 0) -1)
  (eqv?
    (fxrotate-bit-field #b101101011101111 2 7 3)
    #b101101011111011)
  (eqv?
    (fxrotate-bit-field (greatest-fixnum) 0 (fx- (fixnum-width) 1) 15)
    (greatest-fixnum))
  (eqv?
    (fxrotate-bit-field (greatest-fixnum) 0 (fx- (fixnum-width) 1) (fx- (fixnum-width) 2))
    (greatest-fixnum))
  (eqv?
    (fxrotate-bit-field (least-fixnum) 0 (fx- (fixnum-width) 1) 15)
    (least-fixnum))
  (eqv?
    (fxrotate-bit-field (least-fixnum) 0 (fx- (fixnum-width) 1) (fx- (fixnum-width) 2))
    (least-fixnum))
  (eqv?
    (fxrotate-bit-field -1 0 (fx- (fixnum-width) 1) 15)
    -1)
  (eqv?
    (fxrotate-bit-field -1 0 (fx- (fixnum-width) 1) (fx- (fixnum-width) 2))
    -1)
  (let ()
    (define (r6rs-bitwise-rotate-bit-field ei1 ei2 ei3 ei4)
      (let* ([n ei1]
             [start ei2]
             [end ei3]
             [count ei4]
             [width (- end start)])
        (if (positive? width)
            (let* ([count (mod count width)]
                   [field0 (bitwise-bit-field n start end)]
                   [field1 (bitwise-arithmetic-shift-left field0 count)]
                   [field2 (bitwise-arithmetic-shift-right field0 (- width count))]
                   [field (bitwise-ior field1 field2)])
              (bitwise-copy-bit-field n start end field))
            n)))
    (do ([n 500 (fx- n 1)])
        ((fx= n 0) #t)
      (let ([x (random (+ (most-positive-fixnum) 1))])
        (let ([i (random (fixnum-width))] [j (random (fixnum-width))])
          (let-values ([(i j) (if (< i j) (values i j) (values j i))])
            (unless (fx= i j)
              (let ([k (random (fx- j i))])
                (unless (and
                          (= (fxrotate-bit-field x i j k)
                             (r6rs-bitwise-rotate-bit-field x i j k))
                          (= (fxrotate-bit-field (- x) i j k)
                             (r6rs-bitwise-rotate-bit-field (- x) i j k)))
                  (errorf #f "failed for ~s ~s ~s ~s" x i j k)))))))))
  (test-cp0-expansion eqv? '(fxrotate-bit-field #b10101010 5 5 0) #b10101010)
  (test-cp0-expansion eqv? '(fxrotate-bit-field 0 0 1 0) 0)
  (test-cp0-expansion eqv? '(fxrotate-bit-field -1 0 1 0) -1)
  (test-cp0-expansion eqv?
    '(fxrotate-bit-field #b101101011101111 2 7 3)
    #b101101011111011)
  (test-cp0-expansion eqv?
    '(fxrotate-bit-field (greatest-fixnum) 0 (fx- (fixnum-width) 1) 15)
    (greatest-fixnum))
  (test-cp0-expansion eqv?
    '(fxrotate-bit-field (greatest-fixnum) 0 (fx- (fixnum-width) 1) (fx- (fixnum-width) 2))
    (greatest-fixnum))
  (test-cp0-expansion eqv?
    '(fxrotate-bit-field (least-fixnum) 0 (fx- (fixnum-width) 1) 15)
    (least-fixnum))
  (test-cp0-expansion eqv?
    '(fxrotate-bit-field (least-fixnum) 0 (fx- (fixnum-width) 1) (fx- (fixnum-width) 2))
    (least-fixnum))
  (test-cp0-expansion eqv?
    '(fxrotate-bit-field -1 0 (fx- (fixnum-width) 1) 15)
    -1)
  (test-cp0-expansion eqv?
    '(fxrotate-bit-field -1 0 (fx- (fixnum-width) 1) (fx- (fixnum-width) 2))
    -1)
)

(mat fxreverse-bit-field
  (error? (fxreverse-bit-field))
  (error? (fxreverse-bit-field 0))
  (error? (fxreverse-bit-field 0 0))
  (error? (fxreverse-bit-field 0 0 0 0))
  (error? (fxreverse-bit-field 'a 0 0))
  (error? (fxreverse-bit-field 0 0.0 0))
  (error? (fxreverse-bit-field 0 0 2.0))
  (error? (fxreverse-bit-field 0 -1 0))
  (error? (fxreverse-bit-field 0 0 -1))
  (error? (fxreverse-bit-field 0 -10 -5))
  (error? (fxreverse-bit-field (+ (most-positive-fixnum) 1) 0 0))
  (error? (fxreverse-bit-field (- (most-negative-fixnum) 1) 0 0))
  (error? (fxreverse-bit-field 0 (fixnum-width) 0))
  (error? (fxreverse-bit-field 0 (+ (most-positive-fixnum) 1) 0))
  (error? (fxreverse-bit-field 0 (- (most-negative-fixnum) 1) 0))
  (error? (fxreverse-bit-field 0 0 (fixnum-width)))
  (error? (fxreverse-bit-field 0 0 (+ (most-positive-fixnum) 1)))
  (error? (fxreverse-bit-field 0 0 (- (most-negative-fixnum) 1)))
  (error? (fxreverse-bit-field 0 7 5))
  (eqv? (fxreverse-bit-field 0 0 10) 0)
  (eqv? (fxreverse-bit-field -1 0 10) -1)
  (eqv?
    (fxreverse-bit-field #b101101011101111 2 7)
    #b101101011101111)
  (eqv?
    (fxreverse-bit-field #b101101011101111 3 9)
    #b101101101110111)
  (eqv?
    (fxreverse-bit-field (greatest-fixnum) 0 (fx- (fixnum-width) 1))
    (greatest-fixnum))
  (eqv?
    (fxreverse-bit-field (greatest-fixnum) 0 (fx- (fixnum-width) 1))
    (greatest-fixnum))
  (eqv?
    (fxreverse-bit-field (least-fixnum) 0 (fx- (fixnum-width) 1))
    (least-fixnum))
  (eqv?
    (fxreverse-bit-field (least-fixnum) 0 (fx- (fixnum-width) 1))
    (least-fixnum))
  (eqv?
    (fxreverse-bit-field -1 0 (fx- (fixnum-width) 1))
    -1)
  (eqv?
    (fxreverse-bit-field -1 0 (fx- (fixnum-width) 1))
    -1)
  (let ()
    (define (refimpl n start end)
      (define (swap n i j)
        (fxcopy-bit
          (fxcopy-bit n i (fxbit-field n j (fx+ j 1)))
          j (fxbit-field n i (fx+ i 1))))
      (let ([end (fx- end 1)])
        (if (fx>= start end)
            n
            (refimpl (swap n start end) (fx+ start 1) end))))
    (do ([n 500 (fx- n 1)])
        ((fx= n 0) #t)
      (let ([x (random (+ (most-positive-fixnum) 1))])
        (let ([i (random (fixnum-width))] [j (random (fixnum-width))])
          (let-values ([(i j) (if (< i j) (values i j) (values j i))])
            (unless (and
                      (= (fxreverse-bit-field x i j)
                         (refimpl x i j))
                      (= (fxreverse-bit-field (- x) i j)
                         (refimpl (- x) i j)))
              (errorf #f "failed for ~s ~s ~s" x i j)))))))
  (test-cp0-expansion eqv? '(fxreverse-bit-field 0 0 10) 0)
  (test-cp0-expansion eqv? '(fxreverse-bit-field -1 0 10) -1)
  (test-cp0-expansion eqv?
    '(fxreverse-bit-field #b101101011101111 2 7)
    #b101101011101111)
  (test-cp0-expansion eqv?
    '(fxreverse-bit-field #b101101011101111 3 9)
    #b101101101110111)
  (test-cp0-expansion eqv?
    '(fxreverse-bit-field (greatest-fixnum) 0 (fx- (fixnum-width) 1))
    (greatest-fixnum))
  (test-cp0-expansion eqv?
    '(fxreverse-bit-field (greatest-fixnum) 0 (fx- (fixnum-width) 1))
    (greatest-fixnum))
  (test-cp0-expansion eqv?
    '(fxreverse-bit-field (least-fixnum) 0 (fx- (fixnum-width) 1))
    (least-fixnum))
  (test-cp0-expansion eqv?
    '(fxreverse-bit-field (least-fixnum) 0 (fx- (fixnum-width) 1))
    (least-fixnum))
  (test-cp0-expansion eqv?
    '(fxreverse-bit-field -1 0 (fx- (fixnum-width) 1))
    -1)
  (test-cp0-expansion eqv?
    '(fxreverse-bit-field -1 0 (fx- (fixnum-width) 1))
    -1)
)

(mat cp-regression-check
  (begin
    (define ($regression-go th) (th 'break))
    (define ($regression-slow v) (inexact->exact (exact->inexact v)))
    
    (let ()
      (define l '(1 2 3 4 5))
      (define expected (fxvector 1 2 3 4 5))

      (define xs (make-fxvector (length l)))
      
      (define (list->fxvector vs)
        (let ([n 5])
          ($regression-go
           (lambda (break)
             (let loop ([i 0] [vs vs])
               (unless (null? vs)
                 (let ([v (car vs)])
                   (#3%fxvector-set! xs i ($regression-slow v))
                   (loop (fx+ i 1) (cdr vs)))))))
          xs))

      (let loop ([i 1000000])
        (cond
          [(zero? i) #t]
          [else
           (fxvector-set! xs 0 0)
           (fxvector-set! xs 1 0)
           (fxvector-set! xs 2 0)
           (fxvector-set! xs 3 0)
           (fxvector-set! xs 4 0)
           (let ([v (list->fxvector l)])
             (unless (equal? v expected)
               (error 'failed "~a oops ~s\n" i v)))
           (loop (sub1 i))]))))
  )

(mat fxconstant-division
  ;; Compile each literal divisor with a runtime numerator so constant folding
  ;; cannot hide the arithmetic. The reference operations use variable divisors.
  (begin
    (define test-fxconstant-division
      (lambda (prim ref)
        (let ([inputs (append
                        (list (most-negative-fixnum) (+ (most-negative-fixnum) 1)
                              (most-positive-fixnum) (- (most-positive-fixnum) 1)
                              -101 -100 -99 -20 -19 -10 -9 -1 0 1 9 10 19 20 99 100 101)
                        (map (lambda (i) (- (random (most-positive-fixnum))
                                            (quotient (most-positive-fixnum) 2)))
                             (iota 100)))]
              [divisors (append '(1 2 3 4 7 8 10 31 63 100 127 1023
                                 -2 -3 -4 -7 -8 -10 -31 -63 -100 -127 -1023)
                               (list (most-negative-fixnum) (most-positive-fixnum)
                                     (+ (most-negative-fixnum) 1)))])
          (andmap
            (lambda (d)
              (let ([f (eval `(lambda (x) (if (fixnum? x) (,prim x ,d) #f)))])
                (andmap (lambda (n) (= (f n) (ref n d)))
                        (append inputs
                          (filter fixnum?
                            (list (- d 1) d (+ d 1) (- (* d 2) 1)
                                  (* d 2) (+ (* d 2) 1)))))))
            divisors))))
    #t)

  ;; Check literal fxquotient divisors at checked and unchecked levels.
  (andmap
    (lambda (level)
      (parameterize ([optimize-level level] [enable-cp0 #t])
        (test-fxconstant-division 'fxquotient quotient)))
    '(2 3))

  ;; Check that fx/ uses the same signed constant-division results.
  (andmap
    (lambda (level)
      (parameterize ([optimize-level level] [enable-cp0 #t])
        (test-fxconstant-division 'fx/ quotient)))
    '(2 3))

  ;; Check generic quotient specialization after the fixnum? guard.
  (andmap
    (lambda (level)
      (parameterize ([optimize-level level] [enable-cp0 #t])
        (test-fxconstant-division 'quotient quotient)))
    '(2 3))

  ;; Check signed fxremainder results for literal divisors of either sign.
  (andmap
    (lambda (level)
      (parameterize ([optimize-level level] [enable-cp0 #t])
        (test-fxconstant-division 'fxremainder remainder)))
    '(2 3))

  ;; Check generic remainder specialization after the fixnum? guard.
  (andmap
    (lambda (level)
      (parameterize ([optimize-level level] [enable-cp0 #t])
        (test-fxconstant-division 'remainder remainder)))
    '(2 3))

  ;; A variable divisor must retain the most-negative-fixnum / -1 overflow check.
  (error?
    (parameterize ([optimize-level 2] [enable-cp0 #t])
      ((eval '(lambda (x d) (fxquotient x d))) (most-negative-fixnum) -1)))

  ;; A variable zero divisor must still raise an error.
  (error?
    (parameterize ([optimize-level 2] [enable-cp0 #t])
      ((eval '(lambda (x d) (fxquotient x d))) 12 0)))

  ;; Variable-divisor fxquotient must reject a flonum numerator.
  (error?
    (parameterize ([optimize-level 2] [enable-cp0 #t])
      ((eval '(lambda (x d) (fxquotient x d))) 1.0 10)))

  ;; Variable-divisor fxquotient must reject a bignum numerator.
  (error?
    (parameterize ([optimize-level 2] [enable-cp0 #t])
      ((eval '(lambda (x d) (fxquotient x d))) (+ (most-positive-fixnum) 1) 10)))

  ;; A negative numerator must produce a quotient truncated toward zero.
  (parameterize ([optimize-level 2] [enable-cp0 #t])
    (= ((eval '(lambda (x d) (fxquotient x d))) -19 10) -1))

  ;; A negative divisor must also produce a quotient truncated toward zero.
  (parameterize ([optimize-level 2] [enable-cp0 #t])
    (= ((eval '(lambda (x d) (fxquotient x d))) 19 -10) -1))

  ;; Signed remainder must keep the sign of the numerator.
  (parameterize ([optimize-level 2] [enable-cp0 #t])
    (= ((eval '(lambda (x d) (fxremainder x d))) -19 10) -9))

  ;; Variable-divisor remainder by -1 must not raise quotient overflow.
  (parameterize ([optimize-level 2] [enable-cp0 #t])
    (= ((eval '(lambda (x d) (fxremainder x d))) (most-negative-fixnum) -1) 0))

  ;; A literal divisor must not bypass the fxquotient flonum check.
  (error?
    (parameterize ([optimize-level 2] [enable-cp0 #t])
      ((eval '(lambda (x) (fxquotient x 10))) 1.0)))

  ;; A literal divisor must not bypass the fxquotient bignum check.
  (error?
    (parameterize ([optimize-level 2] [enable-cp0 #t])
      ((eval '(lambda (x) (fxquotient x 10))) (+ (most-positive-fixnum) 1))))

  ;; A literal divisor must not bypass the fxquotient nonnumeric check.
  (error?
    (parameterize ([optimize-level 2] [enable-cp0 #t])
      ((eval '(lambda (x) (fxquotient x 10))) 'not-a-number)))

  ;; fx/ must retain its flonum check with a literal divisor.
  (error?
    (parameterize ([optimize-level 2] [enable-cp0 #t])
      ((eval '(lambda (x) (fx/ x 10))) 1.0)))

  ;; fx/ must retain its bignum check with a literal divisor.
  (error?
    (parameterize ([optimize-level 2] [enable-cp0 #t])
      ((eval '(lambda (x) (fx/ x 10))) (+ (most-positive-fixnum) 1))))

  ;; fx/ must retain its nonnumeric check with a literal divisor.
  (error?
    (parameterize ([optimize-level 2] [enable-cp0 #t])
      ((eval '(lambda (x) (fx/ x 10))) 'not-a-number)))

  ;; fxremainder must retain its flonum check with a literal divisor.
  (error?
    (parameterize ([optimize-level 2] [enable-cp0 #t])
      ((eval '(lambda (x) (fxremainder x 10))) 1.0)))

  ;; fxremainder must retain its bignum check with a literal divisor.
  (error?
    (parameterize ([optimize-level 2] [enable-cp0 #t])
      ((eval '(lambda (x) (fxremainder x 10))) (+ (most-positive-fixnum) 1))))

  ;; fxremainder must retain its nonnumeric check with a literal divisor.
  (error?
    (parameterize ([optimize-level 2] [enable-cp0 #t])
      ((eval '(lambda (x) (fxremainder x 10))) 'not-a-number)))

  ;; Literal remainder by -1 must return zero even when the quotient overflows.
  (andmap
    (lambda (level)
      (parameterize ([optimize-level level] [enable-cp0 #t])
        (= ((eval '(lambda (x) (if (fixnum? x) (fxremainder x -1) #f)))
            (most-negative-fixnum))
           0)))
    '(2 3))

  ;; Literal modulo by -1 must also return zero at the fixnum lower bound.
  (andmap
    (lambda (level)
      (parameterize ([optimize-level level] [enable-cp0 #t])
        (= ((eval '(lambda (x) (if (fixnum? x) (fxmodulo x -1) #f)))
            (most-negative-fixnum))
           0)))
    '(2 3))

  ;; Keep the numerator and twelve other arguments live across multiply-high.
  (andmap
    (lambda (level)
      (parameterize ([optimize-level level] [enable-cp0 #t])
        (andmap
          (lambda (divisor)
            (let ([f (eval `(lambda (x a b c d e f g h i j k l)
                             (if (fixnum? x)
                                 (let-values ([(q r) (values (fxquotient x ,divisor)
                                                            (fxremainder x ,divisor))])
                                   (list q r x a b c d e f g h i j k l))
                                 #f)))])
              (andmap
                (lambda (x)
                  (equal? (apply f x (iota 12))
                          (append (list (quotient x divisor) (remainder x divisor) x)
                                  (iota 12))))
                (list (most-negative-fixnum) (most-positive-fixnum) -101 101))))
          '(3 -3 7 -7 10 -10 100 -100))))
    '(2 3))

  ;; Check a shared quotient/remainder pair with quotient returned first.
  (andmap
    (lambda (level)
      (parameterize ([optimize-level level] [enable-cp0 #t])
        (andmap
          (lambda (d)
            (let ([f (eval `(lambda (x)
                             (if (fixnum? x)
                                 (values (fxquotient x ,d) (fxremainder x ,d))
                                 (values #f #f))))])
              (andmap
                (lambda (n)
                  (equal? (call-with-values (lambda () (f n)) list)
                          (list (quotient n d) (remainder n d))))
                (list (most-negative-fixnum) (most-positive-fixnum)
                      -101 -19 -1 0 1 19 101))))
          (list 3 7 10 -3 -7 -10 (most-negative-fixnum) (most-positive-fixnum)))))
    '(2 3))

  ;; Check the same pair with remainder returned first.
  (andmap
    (lambda (level)
      (parameterize ([optimize-level level] [enable-cp0 #t])
        (andmap
          (lambda (d)
            (let ([f (eval `(lambda (x)
                             (if (fixnum? x)
                                 (values (fxremainder x ,d) (fxquotient x ,d))
                                 (values #f #f))))])
              (andmap
                (lambda (n)
                  (equal? (call-with-values (lambda () (f n)) list)
                          (list (remainder n d) (quotient n d))))
                (list (most-negative-fixnum) (most-positive-fixnum)
                      -101 -19 -1 0 1 19 101))))
          (list 3 7 10 -3 -7 -10 (most-negative-fixnum) (most-positive-fixnum)))))
    '(2 3))

  ;; Effectful numerators must each run; sharing must not remove an increment.
  (andmap
    (lambda (level)
      (parameterize ([optimize-level level] [enable-cp0 #t])
        (eval
          '(equal?
            (let ([n 0])
              (let-values ([(q r)
                            (values (fxquotient (begin (set! n (+ n 1)) -19) 10)
                                    (fxremainder (begin (set! n (+ n 1)) -19) 10))])
                (list q r n)))
            '(-1 -9 2)))))
    '(2 3))

  ;; A remainder after mutation must use the new numerator, not the old quotient.
  (andmap
    (lambda (level)
      (parameterize ([optimize-level level] [enable-cp0 #t])
        (eval
          '(equal?
            ((lambda (x)
               (let ([q (fxquotient x 10)])
                 (set! x 99)
                 (list q (fxremainder x 10))))
             19)
            '(1 9)))))
    '(2 3))

  ;; Pair sharing must not hide checked quotient overflow for divisor -1.
  (error?
    (parameterize ([optimize-level 2] [enable-cp0 #t])
      ((eval '(lambda (x) (values (fxquotient x -1) (fxremainder x -1))))
       (most-negative-fixnum))))

  ;; Power-of-two modulo masking must work for negative numerators too.
  (andmap
    (lambda (level)
      (parameterize ([optimize-level level] [enable-cp0 #t])
        (let ([f (eval '(lambda (x) (if (fixnum? x) (fxmodulo x 8) #f)))])
          (andmap (lambda (n) (= (f n) (modulo n 8)))
                  (list (most-negative-fixnum) (most-positive-fixnum)
                        -101 -19 -1 0 1 19 101)))))
    '(2 3))

  ;; Signed remainder must not be replaced by the modulo mask.
  (andmap
    (lambda (level)
      (parameterize ([optimize-level level] [enable-cp0 #t])
        (let ([f (eval '(lambda (x) (if (fixnum? x) (fxremainder x 8) #f)))])
          (andmap (lambda (n) (= (f n) (remainder n 8)))
                  (list (most-negative-fixnum) (most-positive-fixnum)
                        -101 -19 -1 0 1 19 101)))))
    '(2 3))

  ;; Check nested quotient folding for both signs and out-of-range products.
  (andmap
    (lambda (level)
      (parameterize ([optimize-level level] [enable-cp0 #t])
        (andmap
          (lambda (ds)
            (let ([d1 (car ds)] [d2 (cadr ds)])
              (let ([f (eval `(lambda (x)
                               (if (fixnum? x)
                                   (fxquotient (fxquotient x ,d1) ,d2)
                                   #f)))])
                (andmap (lambda (n) (= (f n) (quotient (quotient n d1) d2)))
                        (list (most-negative-fixnum) (most-positive-fixnum)
                              -101 -19 -1 0 1 19 101)))))
          (list '(3 5) '(-3 5) '(3 -5) '(-3 -5) '(3 -1)
                (list (most-positive-fixnum) 2)
                (list (most-negative-fixnum) 2)))))
    '(2 3))

  ;; Nested folding must evaluate an effectful numerator exactly once.
  (andmap
    (lambda (level)
      (parameterize ([optimize-level level] [enable-cp0 #t])
        (eval
          '(equal?
            (let ([n 0])
              (let ([q (fxquotient (fxquotient (begin (set! n (+ n 1)) 91) 3) 5)])
                (list q n)))
            '(6 1)))))
    '(2 3))

  ;; Nested folding must retain the inner zero-divisor error.
  (error?
    (parameterize ([optimize-level 2] [enable-cp0 #t])
      ((eval '(lambda (x) (fxquotient (fxquotient x 0) 3)))
       (most-negative-fixnum))))

  ;; Nested folding must retain inner overflow even when the final result fits.
  (error?
    (parameterize ([optimize-level 2] [enable-cp0 #t])
      ((eval '(lambda (x) (fxquotient (fxquotient x -1) 3)))
       (most-negative-fixnum)))))
