module Glados.Lisp.RunSpec (spec) where

import Glados.Common.Output (collectOutput)
import Glados.Lisp.Run (runLisp)
import System.Exit (ExitCode (..))
import Test.Hspec
import Test.QuickCheck

-- | Standard output, error output and status of a program.
lisp :: String -> (String, String, ExitCode)
lisp = collectOutput . runLisp

prints :: String -> String -> Expectation
prints program out = lisp program `shouldBe` (out, "", ExitSuccess)

-- | What it printed before failing, then the error.
failsAfter :: String -> String -> String -> Expectation
failsAfter program out err = lisp program `shouldBe` (out, err <> "\n", ExitFailure 84)

fails :: String -> String -> Expectation
fails program = failsAfter program ""

spec :: Spec
spec = do
  describe "the subject's examples" $ do
    it "foo.scm" $ "(define foo 21)\n(* foo 2)\n" `prints` "42\n"
    it "error.scm" $ "(* foo 2)\n" `fails` "*** ERROR : variable foo is not bound."
    it "call.scm" $ "(div 10 2)\n" `prints` "5\n"
    it "lambda1.scm" $ "(lambda (a b) (+ a b))\n" `prints` "#<procedure>\n"
    it "lambda2.scm" $ "((lambda (a b) (+ a b)) 1 2)\n" `prints` "3\n"
    it "lambda3.scm" $ "(define add\n   (lambda (a b)\n      (+ a b)))\n(add 3 4)\n" `prints` "7\n"
    it "function1.scm" $ "(define (add a b)\n   (+ a b))\n(add 3 4)\n" `prints` "7\n"
    it "if1.scm" $ "(if #t 1 2)\n" `prints` "1\n"
    it "if2.scm" $ "(if #f 1 2)\n" `prints` "2\n"
    it "if3.scm" $ "(define foo 42)\n(if (< foo 10)\n   (* foo 3)\n   (div foo 2))\n" `prints` "21\n"
    it "builtins1.scm" $ "(+ (* 2 3) (div 10 2))\n" `prints` "11\n"
    it "builtins2.scm" $ "(eq? (* 2 5) (- 11 1))\n" `prints` "#t\n"
    it "builtins3.scm" $ "(< 1 (mod 10 3))\n" `prints` "#f\n"
    it "superior.scm" $
      "(define (> a b)\n   (if (eq? a b)\n      #f\n      (if (< a b)\n           #f\n           #t)))\n(> 10 -2)\n" `prints` "#t\n"
    it "factorial.scm" $
      "(define (fact x)\n  (if (eq? x 1)\n      1\n      (* x (fact (- x 1)))))\n(fact 10)\n" `prints` "3628800\n"
  describe "values and printing" $ do
    it "prints every value but void, as Chez writes it" $
      "1 #t '() '(1 . 2) '(a (b \"c\")) \"x\\ny\" car (define (f) 1) f (if #f #f)" `prints` "1\n#t\n()\n(1 . 2)\n(a (b \"c\"))\n\"x\\ny\"\n#<procedure car>\n#<procedure f>\n"
    it "does not abbreviate (quote a)" $ "''a" `prints` "(quote a)\n"
    it "escapes the first character of a symbol that would read as a number" $ "'1+ '+a '..." `prints` "\\x31;+\n\\x2B;a\n...\n"
    it "names a procedure after the variable bound to it, through if, let and begin" $
      "(define g (if #t (lambda (x) x) 1)) g (define h (let ((n 1)) (begin (lambda () n)))) h (let ((k (lambda () 1))) k) (let loop ((i 0)) loop)"
        `prints` "#<procedure g>\n#<procedure h>\n#<procedure k>\n#<procedure loop>\n"
    it "keeps integers exact at any size" $ "(* 99999999999 99999999999) (- 0 9223372036854775808)" `prints` "9999999999800000000001\n-9223372036854775808\n"
  describe "special forms" $ do
    it "evaluates one-armed if, cond with else and =>, and, or, begin" $
      "(if #f 1) (cond (#f 1) (else 2)) (cond ((car '(5)) => (lambda (x) (* x 2)))) (cond (#f 1)) (and) (and 1 2) (or) (or #f 3) (begin 1 2)"
        `prints` "2\n10\n#t\n2\n#f\n3\n2\n"
    it "binds with let and loops with a named let" $
      "(let ((x 1) (y 2)) (+ x y)) (let loop ((i 0) (acc '())) (if (eq? i 3) acc (loop (+ i 1) (cons i acc))))" `prints` "3\n(2 1 0)\n"
    it "supports variadic lambdas" $ "((lambda args args) 1 2) ((lambda (a . b) b) 1 2 3) ((lambda args args))" `prints` "(1 2)\n(2 3)\n()\n"
    it "runs internal definitions as letrec*" $ do
      "(define (f) (define a 1) (define (b) a) (b)) (f)" `prints` "1\n"
      "(define (even n) (define (e? n) (if (eq? n 0) #t (o? (- n 1)))) (define (o? n) (if (eq? n 0) #f (e? (- n 1)))) (e? n)) (even 10)" `prints` "#t\n"
      "(define (f) (define a b) (define b 1) a) (f)" `fails` "*** ERROR : attempt to reference undefined variable b."
      "(define (f) (define (g) x) (define x (g)) x) (f)" `fails` "*** ERROR : attempt to reference undefined variable x."
      "(define (f) (define (g) x) (define x 5) (g)) (f)" `prints` "5\n"
    it "lets a definition shadow a parameter" $ "(define (f a) (define a 2) a) (f 1)" `prints` "2\n"
    it "keeps globals looked up when called, so functions can be defined in any order" $
      "(define (f) (g)) (define (g) 5) (f)" `prints` "5\n"
  describe "the builtins" $ do
    it "compute like Chez, variadic where Chez is" $
      "(+) (*) (+ 1 2 3) (- 5) (- 10 1 2) (< 1 2 3) (< 1 3 2) (<= 1 1) (> 2 1) (>= 1 2) (= 1 1 2) (not 1) (not #f)"
        `prints` "0\n1\n6\n-5\n7\n#t\n#f\n#t\n#t\n#f\n#f\n#f\n#t\n"
    it "divide as R6RS does: the remainder is never negative" $
      "(div 7 2) (div -7 2) (div 7 -2) (div -7 -2) (mod 7 2) (mod -7 2) (mod 7 -2) (mod -7 -2)" `prints` "3\n-4\n-3\n4\n1\n1\n1\n1\n"
    it "handle pairs and lists" $
      "(cons 1 2) (car '(1 2)) (cdr '(1 2)) (list 1 2) (null? '()) (pair? '(1)) (list? '(1 . 2)) (length '(1 2 3))" `prints` "(1 . 2)\n1\n(2)\n(1 2)\n#t\n#t\n#f\n3\n"
    it "display and write" $ "(display \"a\") (write \"a\") (display '(1 \"b\")) (newline)" `prints` "a\"a\"(1 b)\n"
  describe "eq?, with Chez's identities" $ do
    it "compares pairs, strings and procedures as objects" $
      "(eq? '(1) '(1)) (define l '(1)) (eq? l l) (eq? \"\" \"\") (eq? \"a\" \"a\") (eq? (cons 1 2) (cons 1 2)) (eq? car car)" `prints` "#f\n#t\n#t\n#f\n#f\n#t\n"
    it "gives the same object for a literal evaluated twice" $
      "(define (f) '(1 2)) (eq? (f) (f)) (define (s) \"x\") (eq? (s) (s))" `prints` "#t\n#t\n"
    it "allocates a closure once when it has no free local variable" $
      "(define (f) (lambda (x) x)) (eq? (f) (f)) (define (g y) (lambda () y)) (eq? (g 1) (g 1))" `prints` "#t\n#f\n"
  describe "errors, in Chez's words, after what was printed" $ do
    it "stops at the first error with status 84" $ "1 (car 1) 2" `failsAfter` "1\n" $ "*** ERROR in car : 1 is not a pair."
    it "reports type errors with who raised them" $ do
      "(+ 'a 1)" `fails` "*** ERROR in + : a is not a number."
      "(< 1 'a)" `fails` "*** ERROR in < : a is not a real number."
      "(= 1 'a)" `fails` "*** ERROR in = : a is not a number."
      "(div 1 0)" `fails` "*** ERROR in div : undefined for 0."
      "(mod 'a 'b)" `fails` "*** ERROR in mod : undefined for b."
      "(cdr '())" `fails` "*** ERROR in cdr : () is not a pair."
      "(length 5)" `fails` "*** ERROR in length : 5 is not a proper list."
      "(display 1 2)" `fails` "*** ERROR in display : 2 is not a textual output port."
    it "quotes the call when the procedure is known, and names it otherwise" $ do
      "(car 1 2)" `fails` "*** ERROR : incorrect argument count in call (car 1 2)."
      "((lambda (x) x))" `fails` "*** ERROR : incorrect argument count in call ((lambda (x) x))."
      "(let ((k (lambda (x) x))) (k))" `fails` "*** ERROR : incorrect argument count in call (k)."
      "((if #t car cdr) 1 2)" `fails` "*** ERROR : incorrect argument count in call ((if #t car cdr) 1 2)."
      "(define (f x) x) (f)" `fails` "*** ERROR : incorrect number of arguments 0 to #<procedure f>."
      "(define h car) (h 1 2)" `fails` "*** ERROR : incorrect number of arguments 2 to #<procedure car>."
      "(define car (lambda (x y) x)) (car 1 2)" `prints` "1\n"
    it "reports applying what is not a procedure" $ "(1 2)" `fails` "*** ERROR : attempt to apply non-procedure 1."
    it "checks a whole top-level form before running any of it" $
      "(begin (display 1) (if))" `fails` "*** ERROR : invalid syntax (if)."
    it "reports syntax errors with the form, as Chez does" $ do
      "()" `fails` "*** ERROR : invalid syntax ()."
      "(lambda (x x) x)" `fails` "*** ERROR : invalid parameter list in (lambda (x x) x)."
      "(define (f x x) x)" `fails` "*** ERROR : invalid syntax (define (f x x) x)."
      "(let ((x 1) (x 2)) x)" `fails` "*** ERROR : duplicate bound variable x in (let ((x 1) (x 2)) x)."
      "(let ((1 2)) 3)" `fails` "*** ERROR : invalid bound variable 1 in (let ((1 2)) 3)."
      "(+ 1 (define x 2))" `fails` "*** ERROR : invalid context for definition (define x 2)."
      "(lambda (x) (define y 1))" `fails` "*** ERROR : no expressions in body (lambda (x) (define y 1))."
      "(define (f) (define a 1) (define a 2) a)" `fails` "*** ERROR : multiple definitions for a in body (lambda () (define a 1) (define a 2) a)."
      "(cond (else 1) (#t 2))" `fails` "*** ERROR : misplaced aux keyword else."
      "else" `fails` "*** ERROR : misplaced aux keyword else."
      "if" `fails` "*** ERROR : invalid syntax if."
      "(set! x 1)" `fails` "*** ERROR : set! is not supported by GLaDOS."
    it "reports a reader error after the values before it" $ "1 (2" `failsAfter` "1\n" $ "*** ERROR in read : unexpected end-of-file reading list."
  describe "tail calls and deep recursion" $ do
    it "runs a loop of a million tail calls" $
      "(define (loop n) (if (eq? n 0) 'done (loop (- n 1)))) (loop 1000000)" `prints` "done\n"
    it "runs a recursion 100,000 calls deep" $
      "(define (f n) (if (eq? n 0) 0 (+ 1 (f (- n 1))))) (f 100000)" `prints` "100000\n"
    it "stops a runaway recursion with an error" $
      "(define (f n) (+ 1 (f n))) (f 1)" `fails` "*** ERROR : recursion too deep: more than 1000000 evaluations pending."
  describe "laws" $ do
    it "+ and * commute" $ property $ \(a :: Integer) (b :: Integer) ->
      lisp ("(eq? (+ " <> show a <> " " <> show b <> ") (+ " <> show b <> " " <> show a <> "))") === ("#t\n", "", ExitSuccess)
    it "div and mod satisfy n = d * q + r with 0 <= r < |d|" $ property $ \(n :: Integer) (d :: Integer) ->
      d /= 0 ==>
        let program = "(define n " <> show n <> ") (define d " <> show d <> ") (and (= n (+ (* d (div n d)) (mod n d))) (<= 0 (mod n d)) (< (mod n d) (if (< d 0) (- d) d)))"
         in lisp program === ("#t\n", "", ExitSuccess)
    it "subtraction undoes addition" $ property $ \(a :: Integer) (b :: Integer) ->
      lisp ("(- (+ " <> show a <> " " <> show b <> ") " <> show b <> ")") === (show a <> "\n", "", ExitSuccess)
    it "if chooses by #f alone" $ property $ \(a :: Integer) ->
      lisp ("(if " <> show a <> " 'yes 'no) (if #f 'yes 'no)") === ("yes\nno\n", "", ExitSuccess)
    it "applying the identity lambda gives the argument" $ property $ \(a :: Integer) ->
      lisp ("((lambda (x) x) " <> show a <> ")") === (show a <> "\n", "", ExitSuccess)
    it "< agrees with integer order" $ property $ \(a :: Integer) (b :: Integer) ->
      lisp ("(< " <> show a <> " " <> show b <> ")") === ((if a < b then "#t" else "#f") <> "\n", "", ExitSuccess)
