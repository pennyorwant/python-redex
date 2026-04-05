#lang racket
(require redex)
(require "Python.rkt")

;; Module example
(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (global x (obj %str "something" ()))
               (let (global my_file (construct-module (module (obj %list (list (sym "my_file") (sym "add1")) ())
                                                        (assign add1 (fun (n) (no-var)
                                                                          (return (builtin-prim "num+" (n (obj %int 1 ())))))))))
                 (app (get-field my_file (obj %str "add1")) ((obj %int 2 ())))))))))))
 (term (obj %int 3 ())))

#;(traces -->CESC (load-CESC
                   (term (let (global x (obj %str "something" ()))
                           (let (global my_file (construct-module (module (obj %list (list (sym "my_file") (sym "add1")) ())
                                                                    (assign add1 (fun (n) (no-var)
                                                                                      (return (builtin-prim "num+" (n (obj %int 1 ())))))))))
                             (app (get-field my_file (obj %str "add1")) ((obj %int 2 ()))))))))

;; Loop examle
(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (global x (obj %int 1 ()))
               (while (builtin-prim "num<" (x (obj %int 3 ())))
                      (assign x (builtin-prim "num+" (x (obj %int 1 ()))))
                      x))))))))
 (term (obj %int 3 ())))

#;(traces -->CESC (load-CESC
                 (term (let (global x (obj %int 1 ()))
                         (while (builtin-prim "num<" (x (obj %int 3 ())))
                                (assign x (builtin-prim "num+" (x (obj %int 1 ()))))
                                x)))))


; ;     ;                                                            
; ;     ;    ;;    ;;;;;   ;    ;;    ;;;;;   ;       ;;;;;;   ;;;;  
; ;     ;   ;  ;   ;    ;  ;   ;  ;   ;    ;  ;       ;       ;      
; ;     ;  ;    ;  ;    ;  ;  ;    ;  ;;;;;   ;       ;;;;;    ;;;;  
;  ;   ;   ;;;;;;  ;;;;;   ;  ;;;;;;  ;    ;  ;       ;            ; 
;   ; ;    ;    ;  ;   ;   ;  ;    ;  ;    ;  ;       ;       ;    ; 
;    ;     ;    ;  ;    ;  ;  ;    ;  ;;;;;   ;;;;;;  ;;;;;;   ;;;;  


;; ---------------------- LetLocal ----------------------

#;(traces -->CESC
          (load-CESC
           (term (let (local x (obj %str "hi" ()))
                   (let (local x (obj %str "bye" ()))
                     x)))))


(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local x (obj %str "hi" ())) (let (local y (obj %str "bye" ())) y))))))))
 (term (obj %str "bye" ())))

#;(traces -->CESC (load-CESC (term (let (local x (obj %str "hi" ())) (let (local y (obj %str "bye" ())) y)))))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local x (obj %int 1 ())) x)))))))
 (term (obj %int 1 ())))

#;(traces -->CESC (load-CESC (term (let (local z (obj %int 1 ())) z))))

;; ---------------------- LetGlobal ----------------------

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (global x (obj %int 1 ()))
               x)))))))
 (term (obj %int 1 ())))

#;(traces -->CESC (load-CESC
                   (term (let (global x (obj %int 1 ()))
                           x))))

;; -------------------- Assignment -------------------

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (global x (obj %int 1 ()))
               (seq (let (local x (obj %int 2 ()))
                      (assign x (obj %int 3 ())))
                    x))))))))
 (term (obj %int 1 ())))

#;(traces -->CESC (load-CESC
                   (term (let (global x (obj %int 1 ()))
                           (seq (let (local x (obj %int 2 ()))
                                  (assign x (obj %int 3 ())))
                                x)))))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (global x (obj %int 1 ()))
               (seq (assign x (obj %int 3 ()))
                    x))))))))
 (term (obj %int 3 ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local x (obj %int 1 ()))
               (seq (assign x (obj %int 3 ()))
                    x))))))))
 (term (obj %int 3 ())))

;; -------------------- Deletion -------------------

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (global x (obj %int 1 ()))
               (let (global z x)
                 (seq (delete x)
                      z)))))))))
 (term (obj %int 1 ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (global x (obj %int 1 ()))
               (let (local z x)
                 (seq (assign x (obj %int 2 ()))
                      (seq
                       (delete x)
                       z))))))))))
 (term (obj %int 1 ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local x (obj %int 1 ()))
               (let (global z x)
                 (seq (delete z)
                      x)))))))))
 (term (obj %int 1 ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local x (obj %int 1 ()))
               (let (global z x)
                 (seq (delete x)
                      z)))))))))
 (term (obj %int 1 ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (global x (obj %int 1 ()))
               (let (local z x)
                 (seq (assign x (obj %int 2 ()))
                      z)))))))))
 (term (obj %int 1 ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local x (obj %int 1 ()))
               (let (local z x)
                 (seq (delete x)
                      z)))))))))
 (term (obj %int 1 ())))

#;(traces -->CESC (load-CESC
                   (term (let (local x (obj %int 1 ()))
                           (let (local z x)
                             (seq (delete x)
                                  z))))))

;;;;;;;                                                
;     ;  ;;;;;        ;  ;;;;;;   ;;;;   ;;;;;   ;;;;  
;     ;  ;    ;       ;  ;       ;    ;    ;    ;      
;     ;  ;;;;;        ;  ;;;;;   ;         ;     ;;;;  
;     ;  ;    ;       ;  ;       ;         ;         ; 
;     ;  ;    ;  ;    ;  ;       ;    ;    ;    ;    ; 
;;;;;;;  ;;;;;    ;;;;   ;;;;;;   ;;;;     ;     ;;;;


;; ---------------------- Lists ----------------------

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local x (list %list
                                 ((obj %str "a" ())
                                  (obj %str "b" ())
                                  (obj %str "c" ()))))
               (builtin-prim "list-getitem" ((fetch x) (fetch (obj %int 0)))))))))))
 (term (obj %str "a" ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local x (list %list
                                 ((obj %str "a" ())
                                  (obj %str "b" ())
                                  (obj %str "c" ()))))
               (builtin-prim "list-getitem" ((fetch x) (fetch (obj %int 1)))))))))))
 (term (obj %str "b" ())))

#;(traces -->CESC (load-CESC (term (let (local x (list %list
                                                       ((obj %str "a" ())
                                                        (obj %str "b" ())
                                                        (obj %str "c" ()))))
                                     (builtin-prim "list-getitem" ((fetch x) (fetch (obj %int 1))))))))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local x (list %list
                                 ((obj %str "a" ())
                                  (obj %str "b" ())
                                  (obj %str "c" ()))))
               (builtin-prim "list-getitem" ((fetch x) (fetch (obj %int 2)))))))))))
 (term (obj %str "c" ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local x (list %list
                                 ((obj %str "a")
                                  (obj %str "b")
                                  (obj %str "c"))))
               (fetch (builtin-prim "list-getitem" ((fetch x) (fetch (obj %int 2))))))))))))
 (term (obj %str "c" ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local x (list %list
                                 ((obj %str "a" ())
                                  (obj %str "b" ())
                                  (obj %str "c" ()))))
               (builtin-prim "list-getitem" ((fetch x) (fetch (obj %int 3)))))))))))
 (term (obj %none meta-none ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local x (list %list
                                 ((obj %str "a" ())
                                  (obj %str "b" ())
                                  (obj %str "c" ()))))
               (builtin-prim "list-getitem" ((fetch x) (fetch (obj %int -1)))))))))))
 (term (obj %none meta-none ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local x (list %list
                                 ((obj %str "a" ())
                                  (obj %str "b" ())
                                  (obj %str "c" ()))))
               (builtin-prim "list-setitem" ((fetch x) (obj y 1 ()) (fetch (obj %str "d")) %list)))))))))
 (term (obj %list (list
                   (obj %str "a" ())
                   (obj %str "d" ())
                   (obj %str "c" ())) ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local x (list %list
                                 ((obj %str "a" ())
                                  (obj %str "b" ())
                                  (obj %str "c" ()))))
               (seq (set! x (builtin-prim "list-setitem" ((fetch x) (obj %int 1 ()) (fetch (obj %str "d")) %list)))
                    (fetch x)))))))))
 (term (obj %list (list
                   (obj %str "a" ())
                   (obj %str "d" ())
                   (obj %str "c" ())) ())))

;    ;                                                                         
;   ; ;    ;;;;;   ;;;;;   ;       ;   ;;;;     ;;    ;;;;;  ;   ;;;;   ;    ; 
;  ;   ;   ;    ;  ;    ;  ;       ;  ;    ;   ;  ;     ;    ;  ;    ;  ;;   ; 
; ;     ;  ;    ;  ;    ;  ;       ;  ;       ;    ;    ;    ;  ;    ;  ; ;  ; 
; ;;;;;;;  ;;;;;   ;;;;;   ;       ;  ;       ;;;;;;    ;    ;  ;    ;  ;  ; ; 
; ;     ;  ;       ;       ;       ;  ;    ;  ;    ;    ;    ;  ;    ;  ;   ;; 
; ;     ;  ;       ;       ;;;;;;  ;   ;;;;   ;    ;    ;    ;   ;;;;   ;    ;


;; --------------------- Functions ---------------------

#;(traces -->CESC (load-CESC
                   (term (let (local f (fun (x y) (no-var)
                                            (return (builtin-prim "num+" ((fetch x) (fetch y))))))
                           (let (local g (fun (x) (no-var)
                                              (return x)))
                             (app f ((obj %int 1) (obj %int 2))))))))

#;(traces -->CESC (load-CESC
                   (term (let (local x (obj %int 2))
                           (let (local g (fun (x) (no-var)
                                              (return x)))
                             (app g ((obj %int 1))))))))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local x (obj %int 2))
               (let (local g (fun (x) (no-var)
                                  (return x)))
                 (app g ((obj %int 1 ())))))))))))
 (term (obj %int 1 ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local f (fun (x y) (no-var)
                                (return (builtin-prim "num+" ((fetch x) (fetch y))))))
               (let (local g (fun (x) (no-var)
                                  (return x)))
                 (app f ((obj %int 1) (obj %int 2)))))))))))
 (term (obj %int 3 ())))

#;(traces -->CESC (load-CESC
                   (term (let (local f (fun (x y) (no-var)
                                            (return (builtin-prim "num+" ((fetch x) (fetch y))))))
                           (app f ((obj %int 1) (obj %int 2)))))))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local f (fun (x y) (no-var)
                                (let (local z (builtin-prim "num+" ((fetch x) (fetch y))))
                                  (return z))))
               (app f ((obj %int 1) (obj %int 2))))))))))
 (term (obj %int 3 ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local f (fun (x y) (no-var)
                                (let (local z (builtin-prim "num+" ((fetch x) (fetch y))))
                                  (seq (assign z (builtin-prim "num+" ((fetch (obj %int 1)) z)))
                                       (return z)))))
               (app f ((obj %int 1) (obj %int 2))))))))))
 (term (obj %int 4 ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local f (fun (x y) (no-var)
                                (seq (assign x (builtin-prim "num+" ((fetch x) (fetch y))))
                                     (return x))))
               (app f ((obj %int 1) (obj %int 2))))))))))
 (term (obj %int 3 ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local f (fun (y) (no-var)
                                (let (local x ☠)
                                  (seq (if (builtin-prim "num>" ((fetch y) (fetch (obj %int 1))))
                                           (assign x (obj %str "big" ()))
                                           (assign x (obj %str "small" ())))
                                       (return x)))))
               (app f ((obj %int 2))))))))))
 (term (obj %str "big" ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local f ☠)
               (seq (assign f (fun (y) (no-var)
                                   (let (local x ☠)
                                     (seq (if (builtin-prim "num>" ((fetch y) (fetch (obj %int 1))))
                                              (assign x (obj %str "big" ()))
                                              (assign x (obj %str "small" ())))
                                          (return x)))))
                    (app f ((obj %int 2)))))))))))
 (term (obj %str "big" ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local f ☠)
               (seq (assign f (fun (y) (no-var)
                                   (let (local x ☠)
                                     (seq (if (builtin-prim "num>" ((fetch y) (fetch (obj %int 1))))
                                              (assign x (obj %str "big" ()))
                                              (obj %none meta-none ()))
                                          (return x)))))
                    (app f ((obj %int 2)))))))))))
 (term (obj %str "big" ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local f ☠)
               (seq (assign f (fun (y) (no-var)
                                   (let (local x ☠)
                                     (seq (if (builtin-prim "num>" ((fetch y) (fetch (obj %int 1))))
                                              (assign x (obj %str "big" ()))
                                              (obj %none meta-none ()))
                                          (return x)))))
                    (app f ((obj %int 0)))))))))))
 (term (obj %str "Uninitialized local" ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (app (fun (x y) (no-var)
                       (seq (assign x (builtin-prim "num+" ((fetch x) (fetch y))))
                            (return x)))
                  ((obj %int 1) (obj %int 2)))))))))
 (term (obj %int 3 ())))


#;(traces -->CESC (load-CESC
                   (term (let (local f (fun (x y) (no-var)
                                            (let (local z (builtin-prim "num+" ((fetch x) (fetch y))))
                                              (seq (assign z (builtin-prim "num+" ((fetch (obj %int 1)) z)))
                                                   (return z)))))
                           (app f ((obj %int 1) (obj %int 2)))))))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (app (fun (x y) (no-var)
                       (seq (assign x (builtin-prim "num+" ((fetch x) (fetch x))))
                            (return x)))
                  ((obj %int 1)))))))))
 (term (obj %str "arity-mismatch" ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (app (fun (x y) (no-var)
                       (seq (assign x (builtin-prim "num+" ((fetch x) (fetch x))))
                            (return x)))
                  ((obj %int 1)))))))))
 (term (obj %str "arity-mismatch" ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local f (fun (x) (no-var)
                                (let (local z (builtin-prim "num+" ((fetch x) (fetch x))))
                                  (return z))))
               (app f ((obj %int 1) (obj %int 2))))))))))
 (term (obj %str "arity-mismatch" ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local f (fun (x y) (z)
                                (let (local z (builtin-prim "num+" ((fetch x) (fetch x))))
                                  (return z))))
               (app f ((obj %int 1))))))))))
 (term (obj %str "arity-mismatch-vargs" ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local f (fun (x y) (z)
                                (let (local w (builtin-prim "num+" ((fetch x) (fetch y))))
                                  (return (fetch z)))))
               (app f ((obj %int 1) (obj %int 2) (obj %int 3 ()) (obj %int 4 ()) (obj %int 5 ()))))))))))
 (term (obj %tuple (tuple (obj %int 3 ()) (obj %int 4 ()) (obj %int 5 ())) ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local f (fun (x y) (z)
                                (let (local w (builtin-prim "num+" ((fetch x) (fetch y))))
                                  (return (fetch z)))))
               (app f ((obj %int 1)) (tuple %tuple ((obj %int 2) (obj %int 3 ()) (obj %int 4 ()) (obj %int 5 ())))))))))))
 (term (obj %tuple (tuple (obj %int 3 ()) (obj %int 4 ()) (obj %int 5 ())) ())))

#;(traces -->CESC (load-CESC
                   (term (let (local f (fun (x y) (z)
                                            (let (local w (builtin-prim "num+" ((fetch x) (fetch y))))
                                              (return (fetch z)))))
                           (app f ((obj %int 1)) (tuple %tuple ((obj %int 2) (tuple %tuple ((obj %int 3 ()) (obj %int 4 ()) (obj %int 5 ()))))))))))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local f (fun () (z)
                                (return (fetch z))))
               (app f ((obj %int 3 ()) (obj %int 4 ()) (obj %int 5 ()))))))))))
 (term (obj %tuple (tuple (obj %int 3 ()) (obj %int 4 ()) (obj %int 5 ())) ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local f (fun () (z)
                                (return (fetch z))))
               (app f ((fetch (obj %int 3)) (fetch (obj %int 4)) (fetch (obj %int 5)))))))))))
 (term (obj %tuple (tuple (obj %int 3 ()) (obj %int 4 ()) (obj %int 5 ())) ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local f (fun () (no-var)
                                (return (obj %int 1 ()))))
               (app f () (tuple %tuple ())))))))))
 (term (obj %int 1 ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local f (fun () (no-var)
                                (return (obj %int 1 ()))))
               (app f ()))))))))
 (term (obj %int 1 ())))

#;(test-equal
   (term
    (unload-CESC
     ,(first
       (apply-reduction-relation*
        -->CESC 
        (load-CESC
         (term (let (local f (fun () (x)
                                  (return (obj %int 1 ()))))
                 (app f ()))))))))
   (term (obj %int 1 ())))

#;(traces -->CESC (load-CESC
                   (term (let (local f (fun () (x)
                                            (return (obj %int 1 ()))))
                           (app f ())))))

;; Why R context is needed:

#;(traces -->CESC (load-CESC
                   (term (let (local f (fun () (x)
                                            (return (return (obj %int 1 ())))))
                           (let (local g (fun () (no-var)
                                              (app f ())))
                             (app g ()))))))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local fib ☠)
               (seq (assign fib (fun (x prev acc) (no-var)
                                     (if (builtin-prim "num=" (x (obj %int 0 ())))
                                         (return acc)
                                         (return (app fib ((builtin-prim "num+" (x (obj %int -1 ())))
                                                           acc
                                                           (builtin-prim "num+" (prev acc))))))))
                    (app fib ((obj %int 4 ()) (obj %int 1 ()) (obj %int 1 ())))))))))))
 (term (obj %int 8 ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (global fib ☠)
               (seq (assign fib (fun (x prev acc) (no-var)
                                     (if (builtin-prim "num=" (x (obj %int 0 ())))
                                         (return acc)
                                         (return (app fib ((builtin-prim "num+" (x (obj %int -1 ())))
                                                           acc
                                                           (builtin-prim "num+" (prev acc))))))))
                    (app fib ((obj %int 4 ()) (obj %int 1 ()) (obj %int 1 ())))))))))))
 (term (obj %int 8 ())))

#;(traces -->CESC (load-CESC
                   (term (let (global fib (fun (x prev acc) (no-var)
                                               (if (builtin-prim "num=" (x (obj %int 0 ())))
                                                   (return acc)
                                                   (return (app fib ((builtin-prim "num+" (x (obj %int -1 ())))
                                                                     acc
                                                                     (builtin-prim "num+" (prev acc))))))))
                           (app fib ((obj %int 4 ()) (obj %int 1 ()) (obj %int 1 ())))))))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (global fib ☠)
               (seq (assign fib (fun (x prev acc) (no-var)
                                     (if (builtin-prim "num=" (x (obj %int 0 ())))
                                         (return acc)
                                         (return (app fib ((builtin-prim "num+" (x (obj %int -1 ())))
                                                           acc
                                                           (builtin-prim "num+" (prev acc))))))))
                    (app fib ((obj %int 4 ()) (obj %int 1 ()) (obj %int 1 ())))))))))))
 (term (obj %int 8 ())))

;;;;;;                                 
;     ;  ;;;;;;  ;       ;;;;;    ;;   
;     ;  ;       ;         ;     ;  ;  
;     ;  ;;;;;   ;         ;    ;    ; 
;     ;  ;       ;         ;    ;;;;;; 
;     ;  ;       ;         ;    ;    ; 
;;;;;;   ;;;;;;  ;;;;;;    ;    ;    ; 


(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (fetch (alloc (builtin-prim "num+" ((fetch (obj %int 1)) (fetch (obj %int 2))))))))))))
 (term (obj %int 3 ())))

#;(traces -->CESC (load-CESC (term (builtin-prim "num+" ((fetch (obj %int 1)) (fetch (obj %int 2)))))))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local x (alloc (builtin-prim "num+" ((fetch (obj %int 1)) (fetch (obj %int 2))))))
               (fetch x))))))))
 (term (obj %int 3 ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local x (alloc (builtin-prim "num=" ((fetch (obj %int 1)) (fetch (obj %int 1))))))
               (fetch x))))))))
 (term (obj %bool 1 ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local x (alloc (builtin-prim "num=" ((fetch (obj %int 0)) (fetch (obj %int 1))))))
               (fetch x))))))))
 (term (obj %bool 0 ())))



;;;;;;                                                                          
;     ;  ;;;;;;  ;;;;;;  ;;;;;;  ;;;;;   ;;;;;;  ;    ;   ;;;;   ;;;;;;   ;;;;  
;     ;  ;       ;       ;       ;    ;  ;       ;;   ;  ;    ;  ;       ;      
;;;;;;   ;;;;;   ;;;;;   ;;;;;   ;    ;  ;;;;;   ; ;  ;  ;       ;;;;;    ;;;;  
;   ;    ;       ;       ;       ;;;;;   ;       ;  ; ;  ;       ;            ; 
;    ;   ;       ;       ;       ;   ;   ;       ;   ;;  ;    ;  ;       ;    ; 
;     ;  ;;;;;;  ;       ;;;;;;  ;    ;  ;;;;;;  ;    ;   ;;;;   ;;;;;;   ;;;; 



;; ----------------------- Set! -----------------------

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (set! (list %list
                         ((obj %str "a" ())
                          (obj %str "b" ())
                          (obj %str "c" ())))
                   (obj %int 1 ()))))))))
 (term (obj %int 1 ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local x (list %list
                                 ((obj %str "a" ())
                                  (obj %str "b" ())
                                  (obj %str "c" ()))))
               (set! x (obj %int 1 ())))))))))
 (term (obj %int 1 ())))

#;(traces -->CESC (load-CESC (term (let (local x (list %list
                                                       ((obj %str "a" ())
                                                        (obj %str "b" ())
                                                        (obj %str "c" ()))))
                                     (set! x (obj %int 1 ()))))))

;; ----------------------- Alloc -----------------------

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (fetch (alloc (obj %str "a" ())))))))))
 (term (obj %str "a" ())))

#;(traces -->CESC (load-CESC (term (fetch (alloc (obj %str "a" ()))))))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (fetch (let (local x (obj %str "a" ()))
                      (alloc (obj %str "b" ()))))))))))
 (term (obj %str "b" ())))



;;;;;;;                                    
;        ;  ;;;;;;  ;       ;;;;;    ;;;;  
;        ;  ;       ;       ;    ;  ;      
;;;;;    ;  ;;;;;   ;       ;    ;   ;;;;  
;        ;  ;       ;       ;    ;       ; 
;        ;  ;       ;       ;    ;  ;    ; 
;        ;  ;;;;;;  ;;;;;;  ;;;;;    ;;;;

;; ----------------------- SetFieldAdd -----------------------

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local Person (obj %object (no-meta)))
               (seq (set-field Person (obj %str "coolness")
                               (obj %int 100 ()))
                    (let (local Christos (obj Person (no-meta)))
                      (get-field Christos (obj %str "coolness")))))))))))
 (term (obj %int 100 ())))

#;(traces -->CESC (load-CESC
                   (term (let (local Person (obj %object (no-meta)))
                           (seq (set-field Person (obj %str "coolness")
                                           (obj %int 100 ()))
                                (let (local Christos (obj Person (no-meta)))
                                  (get-field Christos (obj %str "coolness"))))))))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (set-field (obj (obj person (no-meta) ()) (no-meta))
                        (obj %str "name")
                        (obj %str "Christos" ()))))))))
 (term (obj %str "Christos" ())))

#;(traces -->CESC (load-CESC
                   (term (set-field (obj (obj person (no-meta) ()) (no-meta))
                                    (obj %str "name")
                                    (obj %str "Christos" ())))))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local x (obj (obj person (no-meta) ()) (no-meta)))
               (set-field x
                          (obj %str "name")
                          (obj %str "Christos" ())))))))))
 (term (obj %str "Christos" ())))

;; ----------------------- GetField -----------------------

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local x (obj (obj person (no-meta) ()) (no-meta)))
               (seq (set-field x
                               (obj %str "name")
                               (obj %str "Christos" ()))
                    (get-field x (obj %str "name"))))))))))
 (term (obj %str "Christos" ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local x (obj (obj person (no-meta) ()) (no-meta)))
               (let (local name (obj %str "name"))
                 (seq (set-field x
                                 name
                                 (obj %str "Christos" ()))
                      (get-field x name))))))))))
 (term (obj %str "Christos" ())))

;; ----------------------- SetFieldUpdate -----------------------

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local x (obj (obj person (no-meta) ()) (no-meta)))
               (seq (set-field x
                               (obj %str "name")
                               (obj %str "Christos" ()))
                    (set-field x
                               (obj %str "name")
                               (obj %str "Dimoulas" ()))))))))))
 (term (obj %str "Dimoulas" ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local name (obj %str "name"))
               (let (local x (obj (obj person (no-meta) ()) (no-meta)))
                 (seq (set-field x
                                 name
                                 (obj %str "Christos" ()))
                      (set-field x
                                 name
                                 (obj %str "Dimoulas" ())))))))))))
 (term (obj %str "Dimoulas" ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local x (obj (obj person (no-meta) ()) (no-meta)))
               (let (local name (obj %str "name"))
                 (seq (set-field x
                                 name
                                 (obj %str "Christos" ()))
                      (let (local z (get-field x name))
                        (seq (set-field x
                                        name
                                        (obj %str "Dimoulas" ()))
                             z)))))))))))
 (term (obj %str "Christos" ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local x (obj (obj person (no-meta) ()) (no-meta)))
               (let (local name (obj %str "name"))
                 (seq (set-field x
                                 name
                                 (obj %str "Christos" ()))
                      (let (local z (get-field x name))
                        (seq (set-field x
                                        name
                                        (obj %str "Dimoulas" ()))
                             (get-field x name))))))))))))
 (term (obj %str "Dimoulas" ())))

#;(traces -->CESC (load-CESC
                   (term (let (local x (obj (obj person (no-meta) ()) (no-meta)))
                           (let (local name (obj %str "name"))
                             (seq (set-field x
                                             name
                                             (obj %str "Christos" ()))
                                  (let (local z (get-field x name))
                                    (seq (set-field x
                                                    name
                                                    (obj %str "Dimoulas" ()))
                                         z))))))))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local x (obj (obj person (no-meta) ()) (no-meta)))
               (seq (set-field x
                               (obj %str "name")
                               (obj %str "Christos" ()))
                    (seq (set-field x
                                    (obj %str "eye color")
                                    (obj %str "brown" ()))
                         (get-field x (obj %str "eye color")))))))))))
 (term (obj %str "brown" ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local x (obj (obj person (no-meta) ()) (no-meta)))
               (seq (set-field x
                               (obj %str "name")
                               (obj %str "Christos" ()))
                    (seq (set-field x
                                    (obj %str "eye color")
                                    (obj %str "brown" ()))
                         (seq (set-field x
                                         (obj %str "eye color")
                                         (obj %str "gray" ()))
                              (get-field x (obj %str "eye color"))))))))))))
 (term (obj %str "gray" ())))

#;(traces -->CESC (load-CESC
                   (term (let (local x (obj (obj person (no-meta) ()) (no-meta)))
                           (seq (set-field x
                                           (obj %str "name")
                                           (obj %str "Christos" ()))
                                (seq (set-field x
                                                (obj %str "eye color")
                                                (obj %str "brown" ()))
                                     (seq (set-field x
                                                     (obj %str "eye color")
                                                     (obj %str "gray" ()))
                                          (get-field x (obj %str "eye color")))))))))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (global f ☠)
               (seq (assign f (fun () (no-var)
                                   (return (get-field f (obj %str "x")))))
                    (seq (set-field f (obj %str "x") (fetch (obj %int 1)))
                         (app f ()))))))))))
 (term (obj %int 1 ())))

#;(traces -->CESC (load-CESC
                   (term (let (global f (fun () (no-var)
                                             (return (get-field f (obj %str "x")))))
                           (seq (set-field f (obj %str "x") (fetch (obj %int 1)))
                                (app f ()))))))


;  ;;;;;                                                      ;;;;;;;                         
; ;     ;   ;;;;   ;    ;  ;;;;;  ;;;;;    ;;;;   ;           ;        ;        ;;;;   ;    ; 
; ;        ;    ;  ;;   ;    ;    ;    ;  ;    ;  ;           ;        ;       ;    ;  ;    ; 
; ;        ;    ;  ; ;  ;    ;    ;    ;  ;    ;  ;           ;;;;;    ;       ;    ;  ;    ; 
; ;        ;    ;  ;  ; ;    ;    ;;;;;   ;    ;  ;           ;        ;       ;    ;  ; ;; ; 
; ;     ;  ;    ;  ;   ;;    ;    ;   ;   ;    ;  ;           ;        ;       ;    ;  ;;  ;; 
;  ;;;;;    ;;;;   ;    ;    ;    ;    ;   ;;;;   ;;;;;;      ;        ;;;;;;   ;;;;   ;    ;


;; ------------------------- If -------------------------

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (if (obj %bool 1 ())
                 (obj %int 1 ())
                 (obj %int 0 ()))))))))
 (term (obj %int 1 ())))

#;(traces -->CESC (load-CESC
                   (term (if (obj %bool 0 ())
                             (obj %int 1 ())
                             (obj %int 0 ())))))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (if (obj %bool 0 ())
                 (obj %int 1 ())
                 (obj %int 0 ()))))))))
 (term (obj %int 0 ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (if (obj %int 1 ())
                 (obj %int 1 ())
                 (obj %int 0 ()))))))))
 (term (obj %int 1 ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (if (obj %int 0 ())
                 (obj %int 1 ())
                 (obj %int 0 ()))))))))
 (term (obj %int 0 ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (if (obj %list (list) ())
                 (obj %int 1 ())
                 (obj %int 0 ()))))))))
 (term (obj %int 0 ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (if (obj %tuple (tuple) ())
                 (obj %int 1 ())
                 (obj %int 0 ()))))))))
 (term (obj %int 0 ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (if (obj %set (set) ())
                 (obj %int 1 ())
                 (obj %int 0 ()))))))))
 (term (obj %int 0 ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (if (obj %tuple (tuple (obj %int 1 ())) ())
                 (obj %int 1 ())
                 (obj %int 0 ()))))))))
 (term (obj %int 1 ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (if (obj %list (list (obj %int 1 ())) ())
                 (obj %int 1 ())
                 (obj %int 0 ()))))))))
 (term (obj %int 1 ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (if (obj %set (set (obj %int 1 ())) ())
                 (obj %int 1 ())
                 (obj %int 0 ()))))))))
 (term (obj %int 1 ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (if (obj %none meta-none ())
                 (obj %int 1 ())
                 (obj %int 0 ()))))))))
 (term (obj %int 0 ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (if (builtin-prim "num=" ((fetch (obj %int 0)) (fetch (obj %int 1))))
                 (obj %int 3 ())
                 (obj %int 4 ()))))))))
 (term (obj %int 4 ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (if (builtin-prim "num=" ((fetch (obj %int 1)) (fetch (obj %int 1))))
                 (obj %int 3 ())
                 (obj %int 4 ()))))))))
 (term (obj %int 3 ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local f (fun (x) (no-var)
                                (if (builtin-prim "num>" ((fetch x) (fetch (obj %int 1))))
                                    (return (fetch x))
                                    (return (fetch (obj %int 2))))))
               (app f ((obj %int 0))))))))))
 (term (obj %int 2 ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local f (fun (x) (no-var)
                                (if (builtin-prim "num>" ((fetch x) (fetch (obj %int 1))))
                                    (return (fetch x))
                                    (return (fetch (obj %int 2))))))
               (app f ((obj %int 3))))))))))
 (term (obj %int 3 ())))

;; ------------------------- Loops -------------------------

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (global x (obj %int 1 ()))
               (while (builtin-prim "num<" (x (fetch (obj %int 3))))
                      (assign x (builtin-prim "num+" (x (fetch (obj %int 1)))))
                      x))))))))
 (term (obj %int 3 ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local x (obj %int 0 ()))
               (let (local y (obj %int 0 ()))
                 (while (builtin-prim "num<" (y (fetch (obj %int 3))))
                        (let (local z (obj %int 0 ()))
                          (seq (while (builtin-prim "num<" (z (fetch (obj %int 2))))
                                      (seq (assign x (builtin-prim "num+" (x (fetch (obj %int 1)))))
                                           (assign z (builtin-prim "num+" (z (fetch (obj %int 1))))))
                                      (obj %none meta-none ()))
                               (assign y (builtin-prim "num+" (y (fetch (obj %int 1)))))))
                        x)))))))))
 (term (obj %int 6 ())))

;; ------------------------- Try/Except -------------------------

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (tryexcept (raise (obj %int 4 ()))
                        x
                        (builtin-prim "num+" (x (obj %int 1 ())))
                        (obj %int 3 ()))))))))
 (term (obj %int 5 ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local x (obj %int 4 ()))
               (tryexcept (raise x)
                          x
                          (builtin-prim "num+" (x (obj %int 1 ())))
                          (obj %int 3 ())))))))))
 (term (obj %int 5 ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local x (obj %int 4 ()))
               (tryexcept x
                          x
                          (builtin-prim "num+" (x (obj %int 1 ())))
                          x))))))))
 (term (obj %int 4 ())))


#;(traces -->CESC (load-CESC
                   (term (let (local x (obj %int 4 ()))
                           (tryexcept (raise x)
                                      x
                                      (builtin-prim "num+" (x (obj %int 1 ())))
                                      (obj %int 3 ()))))))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (tryexcept (let (local x ☠)
                          x)
                        x
                        x
                        (obj %int 3 ()))))))))
 (term (obj %str "Uninitialized local" ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (tryexcept (let (local x ☠)
                          x)
                        x
                        (obj %int 4 ())
                        (obj %int 3 ()))))))))
 (term (obj %int 4 ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (tryexcept (let (local x ☠)
                          (assign x (obj %int 4 ())))
                        x
                        x
                        (obj %int 3 ()))))))))
 (term (obj %int 3 ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local f
                    (fun () (no-arg)
                         (tryfinally (let (local x ☠)
                                       (seq (assign x (obj %int 4 ()))
                                            (return x)))
                                     (let (local x (obj %int 3 ()))
                                       x))))
               (app f ()))))))))
 (term (obj %int 4 ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local x (obj %int 3 ()))
               (tryexcept (tryfinally (let (local y ☠)
                                        y)
                                      (assign x (obj %int 4 ())))
                          z
                          x
                          (obj %int 5 ())))))))))
 (term (obj %int 4 ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local x (obj %int 3 ()))
               (tryexcept (tryfinally (let (local y ☠)
                                        y)
                                      (assign x (obj %int 4 ())))
                          z
                          z
                          (obj %int 5 ())))))))))
 (term (obj %str "Uninitialized local" ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (while (obj %bool 1 ())
                    (tryfinally break
                                (obj %int 3 ()))
                    (obj %int 2 ()))))))))
 (term (obj %none meta-none ())))

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (local x (obj %int 0 ()))
               (while (builtin-prim "num<" (x (obj %int 2 ())))
                      (tryfinally continue
                                  (assign x (builtin-prim "num+" (x (obj %int 1 ())))))
                      x))))))))
 (term (obj %int 2 ())))

;     ;                                                 
;;   ;;   ;;;;   ;;;;;   ;    ;  ;       ;;;;;;   ;;;;  
; ; ; ;  ;    ;  ;    ;  ;    ;  ;       ;       ;      
;  ;  ;  ;    ;  ;    ;  ;    ;  ;       ;;;;;    ;;;;  
;     ;  ;    ;  ;    ;  ;    ;  ;       ;            ; 
;     ;  ;    ;  ;    ;  ;    ;  ;       ;       ;    ; 
;     ;   ;;;;   ;;;;;    ;;;;   ;;;;;;  ;;;;;;   ;;;;

(test-equal
 (term
  (unload-CESC
   ,(first
     (apply-reduction-relation*
      -->CESC 
      (load-CESC
       (term (let (global fibo (construct-module (module (obj %list (list (sym "fibo") (sym "fib")) ())
                                                   (assign fib (fun (n) (no-var)
                                                                    (let (local a (obj %int 0 ()))
                                                                      (let (local b (obj %int 1 ()))
                                                                        (while (builtin-prim "num>" (n (obj %int 0 ())))
                                                                               (seq (assign a b)
                                                                                    (seq (assign b (builtin-prim "num+" (a b)))
                                                                                         (assign n (builtin-prim "num+" (n (obj %int -1 ()))))))
                                                                               (return b)))))))))
               (app (get-field fibo (obj %str "fib")) ((obj %int 3 ()))))))))))
 (term (obj %int 8 ())))

#;(traces -->CESC (load-CESC
                   (term (let (global fibo (construct-module (module (obj %list (list (sym "fibo") (sym "fib")) ())
                                                               (assign fib (fun (n) (no-var)
                                                                                (let (local a (obj %int 0 ()))
                                                                                  (let (local b (obj %int 1 ()))
                                                                                    (while (builtin-prim "num<" (a n))
                                                                                           (seq (assign a b)
                                                                                                (assign b (builtin-prim "num+" (a b))))
                                                                                           (return b)))))))))
                           (app (get-field fibo (obj %str "fib")) ((obj %int 3 ())))))))

(test-results)