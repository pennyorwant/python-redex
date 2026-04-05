#lang racket
(require redex)
(provide -->CESC load-CESC unload-CESC)

;; ----------------- Syntax -----------------
(define-language λπ
  (Σ ::= ((ref v+undef) ...))
  (ref ::= natural)
  
  (v val ::=
     (obj val mval ((string ref) ...))
     (obj x mval ((string ref) ...))
     (@ ref) (sym string)
     %str %int %list %bool %tuple
     %object %module %function)
  
  (v+undef ::= v ☠)
  (e+undef ::= e ☠)
  
  (t ::= global local)
  
  (mval ::= (no-meta) number string meta-none
        (list val ...) (tuple val ...) (set val ...)
        (meta-class x) (meta-code (x ...) x e)
        (λ (x ...) opt-var e))
  
  (opt-var ::= (x) (no-var))

  ;; ----------------- Expressions -----------------
  (e ::=  v ref (fetch e) (set! e e) (alloc e)
     (get-field e e) (set-field e e e)
     (if e e e) (seq e e)
     (let (t x e+undef) e)
     x (assign e e) (delete e)
     (app e (e ...)) (app e (e ...) e) (frame e) (return e)
     (while e e e) (loop e e) break continue
     (builtin-prim op (e ...))
     (fun (x ...) opt-var e)
     (obj e mval) (list e (e ...))
     (tuple e (e ...)) (set e (e ...))
     (tryexcept e x e e) (tryfinally e e)
     (raise e) (err val)
     (module e e) (construct-module e)
     (in-module e ε))

  (op ::= "list-getitem" "list-setitem"
      "tuple-getitem"
      "num+" "num=" "num>" "num<" "num*")
  
  ;; ----------------- Evaluation Contexts -----------------
  (E ::= hole
     (fetch E) (set! E e) (set! val E)
     (alloc E)
     (module E e)
     (obj E mval)
     (assign ref E) (assign x E)
     (set-field E e e) (set-field v E e) (set-field v v E)
     (seq E e)
     (if E e e)
     (let (t x E) e)
     (list E (e ...)) (list val Es)
     (tuple E (e ...)) (tuple val Es)
     (set E (e ...)) (set val Es)
     (get-field E e) (get-field val E)
     (builtin-prim op Es)
     (raise E)
     (return E)
     (tryexcept E x e e) (tryfinally E e)
     (loop E e) (frame E)
     (app  E (e ...)) (app  val Es)
     (app  E (e ...) e) (app  val Es e)
     (app  val (val ...) E)
     (construct-module E) (in-module E ε))
  (Es ::= (val ... E e ...))

  ;; ----------------- Try/Except Contexts -----------------
  (T ::= hole
     (fetch T) (set! T e) (set! val T)
     (alloc T)
     (obj T mval)
     (assign ref T) (assign x T)
     (set-field T e e) (set-field v T e) (set-field v v T)
     (seq T e)
     (if T e e)
     (let (t x T) e)
     (list T (e ...)) (list val Ts)
     (tuple T (e ...)) (tuple val Ts)
     (set T (e ...)) (set val Ts)
     (get-field T e) (get-field val T)
     (builtin-prim op Ts)
     (raise T)
     (loop T e) (frame T)
     (app  T (e ...)) (app  val Ts)
     (app  T (e ...) e) (app  val Ts e)
     (app  val (val ...) T)
     (construct-module T))
  (Ts ::= (val ... T e ...))

  ;; ----------------- Loop Contexts -----------------
  (H ::= hole
     (fetch H) (set! H e) (set! val H)
     (alloc H)
     (obj H mval)
     (assign ref H) (assign x H)
     (set-field H e e) (set-field v H e) (set-field v v H)
     (seq H e)
     (if H e e)
     (let (t x H) e)
     (list H (e ...)) (list val Hs)
     (tuple H (e ...)) (tuple val Hs)
     (set H (e ...)) (set val Hs)
     (get-field H e) (get-field val H)
     (builtin-prim op Hs)
     (raise H)
     (tryexcept H x e e)
     (app  H (e ...)) (app  val Hs)
     (app  H (e ...) e) (app  val Hs e)
     (app  val (val ...) H)
     (construct-module H))
  (Hs ::= (val ... H e ...))

  ;; ----------------- Return Contexts -----------------
  (R ::= hole
     (fetch R) (set! R e) (set! val R)
     (alloc R)
     (obj R mval)
     (assign ref R) (assign x R)
     (set-field R e e) (set-field v R e) (set-field v v R)
     (seq R e)
     (if R e e)
     (let (t x R) e)
     (list R (e ...)) (list val Rs)
     (tuple R (e ...)) (tuple val Rs)
     (set R (e ...)) (set val Rs)
     (get-field H e) (get-field val R)
     (builtin-prim op Rs)
     (raise R)
     (loop R e)
     (tryexcept R x e e)
     (app  R (e ...)) (app  val Rs)
     (app  R (e ...) e) (app  val Rs e)
     (app  val (val ...) R)
     (construct-module R))
  (Rs ::= (val ... R e ...))

  (ε ::= ((x ref) ...))
  (p ::= ((e ε Σ) E))
  
  (x ::= variable-not-otherwise-mentioned)

  ;; ----------------- Binding Forms -----------------
  #:binding-forms
  (λ (x ...) opt-var e #:refers-to (shadow x ... opt-var))
  (fun (x ...) opt-var e #:refers-to (shadow x ... opt-var))
  (tryexcept e_1 x e_2 #:refers-to x e_3)
  (let (t x e_1) e_2 #:refers-to x))

(default-language λπ)

;; ----------------- Machine -----------------

;; Metafunctions

;; Store
(define-metafunction λπ
  store-alloc : Σ v+undef -> (Σ ref)
  [(store-alloc () v+undef) (((0 v+undef)) 0)]
  [(store-alloc ((ref_1 v+undef_1) ... (ref_n v+undef_n)) v+undef)
   (((ref_1 v+undef_1) ... (ref_n v+undef_n) (,(+ (term ref_n) 1) v+undef)) ,(+ (term ref_n) 1))])

(define-metafunction λπ
  extend-store/list : Σ (v+undef ...) -> (Σ (ref ...))
  [(extend-store/list Σ (v+undef ...))
   (Σ_new (ref ...))
   (where (Σ_new () (ref ...)) (extend-store/list/helper Σ (v+undef ...) ()))])

(define-metafunction λπ
  extend-store/list/helper : Σ (v+undef ...) (ref ...) -> (Σ (v+undef ...) (ref ...))
  [(extend-store/list/helper Σ () (ref ...)) (Σ () (ref ...))]
  [(extend-store/list/helper Σ (v+undef_1 v+undef_2 ...) (ref ...))
   (extend-store/list/helper Σ_1 (v+undef_2 ...) (ref ... ref_1))
   (where (Σ_1 ref_1) (store-alloc Σ v+undef_1))])

(define-metafunction λπ
  deref : Σ ref -> val
  [(deref ((ref_1 v+undef_1) ... (ref val) (ref_n v+undef_n) ...) ref) val])

(define-metafunction λπ
  store-set : Σ ref val -> Σ
  [(store-set ((ref_1 v+undef_1) ... (ref v+undef) (ref_n v+undef_n) ...) ref val)
   ((ref_1 v+undef_1) ... (ref val) (ref_n v+undef_n) ...)])

(define-metafunction λπ
  truthy? : val Σ -> val
  [(truthy? (obj any_cls number any_dict) Σ)
   (obj %bool 1 ())
   (side-condition (not (= (term number) 0)))]
  [(truthy? (obj any_cls 0 any_dict) Σ)
   (obj %bool 0 ())]
  [(truthy? (obj any_cls string any_dict) Σ)
   (obj %bool 1 ())
   (side-condition (not (string=? (term string) "")))]
  [(truthy? (obj any_cls "" any_dict) Σ)
   (obj %bool 0 ())]
  [(truthy? (obj any_cls (tuple val_1 val_2 ...) any_dict) Σ)
   (obj %bool 1 ())]
  [(truthy? (obj any_cls (tuple) any_dict) Σ)
   (obj %bool 0 ())]
  [(truthy? (obj any_cls (list val_1 val_2 ...) any_dict) Σ)
   (obj %bool 1 ())]
  [(truthy? (obj any_cls (list) any_dict) Σ)
   (obj %bool 0 ())]
  [(truthy? (obj any_cls (set val_1 val_2 ...) any_dict) Σ)
   (obj %bool 1 ())]
  [(truthy? (obj any_cls (set) any_dict) Σ)
   (obj %bool 0 ())]
  [(truthy? (obj any_cls meta-none any_dict) Σ)
   (obj %bool 0 ())]
  [(truthy? (obj any_cls mval any_dict) Σ)
   (obj %bool 1 ())])

;; Global Environment
(define-metafunction λπ
  extend-env : ε x ref -> ε
  [(extend-env ((x_1 ref_1) ...) x ref)
   ((x_1 ref_1) ... (x ref))])

(define-metafunction λπ
  global-lookup : ε Σ x -> val
  [(global-lookup (((x_1 ref_1) ... (x ref) (x_n ref_n) ...)
                   ((ref_s1 v+undef_s1) ... (ref val) (ref_sn v+undef_sn) ...) x))
   val])

(define-metafunction λπ
  vars->fresh-env : Σ (x ...) -> (Σ ε (ref ...))
  [(vars->fresh-env Σ ()) (Σ () ())]
  [(vars->fresh-env Σ (x))
   (Σ_1 ((x ref)) (ref))
   (where (Σ_1 ref) (store-alloc Σ ☠))]
  [(vars->fresh-env Σ (x_1 x_2 ...))
   (Σ_2 ((x_1 ref) (x_rest ref_rest) ...) (ref_rest ...))
   (where (Σ_1 ref) (store-alloc Σ ☠))
   (where (Σ_2 ((x_rest ref_rest) ...) (ref_rest ...)) (vars->fresh-env Σ_1 (x_2 ...)))])

;; Delta
(define-metafunction λπ
  delta : op v ... -> v
  [(delta "list-getitem" (obj any_c1 (list val_0 ... val_1 val_2 ...) any_1) (obj any_c2 number_2 any_2))
   val_1
   (side-condition (= (length (term (val_0 ...))) (term number_2)))]
  [(delta "list-getitem" (obj any_c1 (list val_0 ...) any_1) (obj any_c2 number_2 any_2))
   (obj %none meta-none ())
   (side-condition (or (>= (term number_2) (length (term (val_0 ...))))
                       (< (term number_2) 0)))]
  [(delta "list-setitem" (obj any_c1 (list val_0 ... val_1 val_2 ...) any_1) (obj any_cls number_2 any_2) val_3 val_4)
   (obj val_4 (list val_0 ... val_3 val_2 ...) ())
   (side-condition (equal? (length (term (val_0 ...))) (term number_2)))]
  [(delta "tuple-getitem" (obj any_c1 (tuple val_0 ... val_1 val_2 ...) any_1) (obj any_c2 number_2 any_2))
   val_1
   (side-condition (= (length (term (val_0 ...))) (term number_2)))]
  [(delta "num+" (obj any_cls number_1 any_1) (obj any_cls2 number_2 any_2))
   (obj any_cls ,(+ (term number_1) (term number_2)) ())]
  [(delta "num=" (obj any_cls number_1 any_1) (obj any_cls2 number_2 any_2))
   (obj %bool ,(if (= (term number_1) (term number_2)) 1 0) ())]
  [(delta "num>" (obj any_cls number_1 any_1) (obj any_cls2 number_2 any_2))
   (obj %bool ,(if (> (term number_1) (term number_2)) 1 0) ())]
  [(delta "num<" (obj any_cls number_1 any_1) (obj any_cls2 number_2 any_2))
   (obj %bool ,(if (< (term number_1) (term number_2)) 1 0) ())]
  [(delta "num*" (obj any_cls number_1 any_1) (obj any_cls2 number_2 any_2))
   (obj any_cls ,(* (term number_1) (term number_2)) ())])


;; ----------------- Reduction Relations -----------------

;; (Control, Global Environment, Store), Context
(define -->CESC
  (reduction-relation
   λπ
   ;; ----------------- Variables -----------------
   [--> ((v+undef ε Σ) (in-hole E (let (local x hole) e)))
        (((substitute e x ref) ε Σ_1) E)
        (where (Σ_1 ref) (store-alloc Σ v+undef))
        E-LetLocal]
   [--> ((v+undef ε Σ) (in-hole E (let (global x hole) e)))
        ((e (extend-env ε x ref) Σ_1) E)
        (where (Σ_1 ref) (store-alloc Σ v+undef))
        E-LetGlobal]
   [--> (((let (t x e+undef) e) ε Σ) E)
        ((e+undef ε Σ) (in-hole E (let (t x hole) e)))
        E-LetPush]
   [--> ((ref ε (name Σ ((ref_1 v+undef_1) ... (ref val) (ref_n v+undef_n) ...))) E)
        ((val ε Σ) E)
        E-GetVar]
   [--> ((x (name ε ((x_1 ref_1) ... (x ref) (x_n ref_n) ...)) Σ) E)
        ((ref ε Σ) E)
        E-GetGlobalVar]
   [--> ((ref ε (name Σ ((ref_1 v+undef_1) ... (ref ☠) (ref_n v+undef_n) ...))) E)
        (((raise (obj %str "Uninitialized local" ())) ε Σ) E)
        E-GetVarUndef]
   [--> (((assign ref e) ε Σ) E)
        ((e ε Σ) (in-hole E (assign ref hole)))
        E-AssignLocalPush]
   [--> (((assign x e) ε Σ) E)
        ((e ε Σ) (in-hole E (assign x hole)))
        E-AssignGlobalPush]
   [--> ((val ε Σ) (in-hole E (assign ref hole)))
        ((val ε (store-set Σ ref val)) E)
        E-AssignLocal]
   [--> ((val (name ε ((x_1 ref_1) ... (x ref) (x_n ref_n) ...)) Σ) (in-hole E (assign x hole)))
        ((val ε (store-set Σ ref val)) E)
        E-AssignGlobal]
   [--> (((delete ref) ε ((ref_1 v+undef_1) ... (ref v+undef) (ref_n v+undef_n) ...)) E)
        ((v+undef ε ((ref_1 v+undef_1) ... (ref ☠) (ref_n v+undef_n) ...)) E)
        E-DeleteLocal]
   [--> (((delete x) ((x_1 ref_1) ... (x ref) (x_n ref_n) ...) Σ) E)
        ((ref ((x_1 ref_1) ... (x_n ref_n) ...) Σ) E)
        E-DeleteGlobal]
   ;; ----------------- Objects -----------------
   [--> (((obj e mval) ε Σ) E)
        ((e ε Σ) (in-hole E (obj hole mval)))
        E-ObjectPush]
   [--> ((val ε Σ) (in-hole E (obj hole mval)))
        (((@ ref) ε Σ_1) E)
        (where (Σ_1 ref) (store-alloc Σ (obj val mval ())))
        E-Object]
   [--> (((tuple e_cl (e_1 ...)) ε Σ) E)
        ((e_cl ε Σ) (in-hole E (tuple hole (e_1 ...))))
        E-TuplePushClass]
   [--> ((val ε Σ) (in-hole E (tuple hole ())))
        (((@ ref) ε Σ_1) E)
        (where (Σ_1 ref) (store-alloc Σ (obj val (tuple) ())))
        E-TupleNoEls]
   [--> ((val ε Σ) (in-hole E (tuple hole (e_1 e_2 ...))))
        ((e_1 ε Σ) (in-hole E (tuple val (hole e_2 ...))))
        E-TuplePushVal]
   [--> ((val ε Σ) (in-hole E (tuple val_cl (val_1 ... hole e_1 e_2 ...))))
        ((e_1 ε Σ) (in-hole E (tuple val_cl (val_1 ... val hole e_2 ...))))
        E-TuplePopPush]
   [--> ((val ε Σ) (in-hole E (tuple val_cl (val_1 ... hole))))
        (((@ ref) ε Σ_1) E)
        (where (Σ_1 ref) (store-alloc Σ (obj val_cl (tuple val_1 ... val) ())))
        E-Tuple]
   [--> (((set e_cl (e_1 ...)) ε Σ) E)
        ((e_cl ε Σ) (in-hole E (set hole (e_1 ...))))
        E-SetPushClass]
   [--> ((val ε Σ) (in-hole E (set hole ())))
        (((@ ref) ε Σ_1) E)
        (where (Σ_1 ref) (store-alloc Σ (obj val (set) ())))
        E-SetNoEls]
   [--> ((val ε Σ) (in-hole E (set hole (e_1 e_2 ...))))
        ((e_1 ε Σ) (in-hole E (set val (hole e_2 ...))))
        E-SetPushVal]
   [--> ((val ε Σ) (in-hole E (set val_cl (val_1 ... hole e_1 e_2 ...))))
        ((e_1 ε Σ) (in-hole E (set val_cl (val_1 ... val hole e_2 ...))))
        E-SetPopPush]
   [--> ((val ε Σ) (in-hole E (set val_cl (val_1 ... hole))))
        (((@ ref) ε Σ_1) E)
        (where (Σ_1 ref) (store-alloc Σ (obj val_cl (set val_1 ... val) ())))
        E-Set]
   [--> (((list e_cl (e_1 ...)) ε Σ) E)
        ((e_cl ε Σ) (in-hole E (list hole (e_1 ...))))
        E-ListPushClass]
   [--> ((val ε Σ) (in-hole E (list hole ())))
        (((@ ref) ε Σ_1) E)
        (where (Σ_1 ref) (store-alloc Σ (obj val (list) ())))
        E-ListNoEls]
   [--> ((val ε Σ) (in-hole E (list hole (e_1 e_2 ...))))
        ((e_1 ε Σ) (in-hole E (list val (hole e_2 ...))))
        E-ListPushVal]
   [--> ((val ε Σ) (in-hole E (list val_cl (val_1 ... hole e_1 e_2 ...))))
        ((e_1 ε Σ) (in-hole E (list val_cl (val_1 ... val hole e_2 ...))))
        E-ListPopPush]
   [--> ((val ε Σ) (in-hole E (list val_cl (val_1 ... hole))))
        (((@ ref) ε Σ_1) E)
        (where (Σ_1 ref) (store-alloc Σ (obj val_cl (list val_1 ... val) ())))
        E-List]
   [--> (((fun (x ...) opt-var e) ε Σ) E)
        (((obj %function (λ (x ...) opt-var e)) ε Σ) E)
        E-Fun]
   [--> (((module e_1 e_2) ε Σ) E)
        ((e_1 ε Σ) (in-hole E (module hole e_2)))
        E-ModulePush]
   [--> (((obj %list (list (sym string_name) (sym string_var) ...) any_dict) ε Σ) (in-hole E (module hole e)))
        (((obj %module (meta-code (x_var ...) x_name e)) ε Σ) E)
        (where (x_name x_var ...) ,(map string->symbol (term (string_name string_var ...))))
        E-Module]
   ;; ----------------- Application -----------------
   [--> (((app e_fun (e_1 ...)) ε Σ) E)
        ((e_fun ε Σ) (in-hole E (app hole (e_1 ...))))
        E-AppPushFun]
   [--> ((val ε Σ) (in-hole E (app hole (e_1 e_2 ...))))
        ((e_1 ε Σ) (in-hole E (app val (hole e_2 ...))))
        E-AppPushArg]
   [--> ((val ε Σ) (in-hole E (app val_fun (v_1 ... hole e_1 e_2 ...))))
        ((e_1 ε Σ) (in-hole E (app val_fun (v_1 ... val hole e_2 ...))))
        E-AppPopPush]
   [--> (((@ ref_fun) ε Σ) (in-hole E (app hole ())))
        (((frame e) ε Σ) E)
        (where (obj any_cls (λ () opt-var e) any_dict) (deref Σ ref_fun))
        E-AppNoArgs]
   [--> ((val ε Σ) (in-hole E (app (@ ref_fun) (val_1 ... hole))))
        (((frame (substitute e (x_1 ref_1) ...)) ε Σ_1) E)
        (where (obj any_cls (λ (x_1 ...) (no-var) e) any_dict) (deref Σ ref_fun))
        (where (Σ_1 (ref_1 ...)) (extend-store/list Σ (val_1 ... val)))
        (side-condition (= (length (term (x_1 ...))) (length (term (ref_1 ...)))))
        E-App]
   [--> ((val ε Σ) (in-hole E (app (@ ref_fun) (val_1 ... hole))))
        (((err (obj %str "arity-mismatch" ())) ε Σ_1) E)
        (where (obj any_cls (λ (x_1 ...) (no-var) e) any_dict) (deref Σ ref_fun))
        (where (Σ_1 (ref_1 ...)) (extend-store/list Σ (val_1 ... val)))
        (side-condition (not (= (length (term (x_1 ...))) (length (term (ref_1 ...))))))
        E-AppArity]
   [--> ((val ε Σ) (in-hole E (app (@ ref_fun) (val_1 ... hole))))
        (((err (obj %str "arity-mismatch-vargs" ())) ε Σ_1) E)
        (where (obj any_cls (λ (x_1 ...) (x) e) any_dict) (deref Σ ref_fun))
        (where (Σ_1 (ref_1 ...)) (extend-store/list Σ (val_1 ... val)))
        (side-condition (< (length (term (ref_1 ...))) (length (term (x_1 ...)))))
        E-AppVarArgsArity]
   [--> ((val ε Σ) (in-hole E (app (@ ref_fun) (val_1 ... hole))))
        (((frame (substitute e (x_1 ref_arg) ... (x_varg ref_tupleptr))) ε Σ_3) E)
        (where (obj any_cls (λ (x_1 ...) (x_varg) e) any_dict) (deref Σ ref_fun))
        (side-condition (>= (length (term (val_1 ... val))) (length (term (x_1 ...)))))
        (where (val_arg ...) ,(take (term (val_1 ... val)) (length (term (x_1 ...)))))
        (where (val_rest ...) ,(drop (term (val_1 ... val)) (length (term (x_1 ...)))))
        (where (Σ_1 (ref_arg ...)) (extend-store/list Σ (val_arg ...)))
        (where (Σ_2 ref_tuple) (store-alloc Σ_1 (obj %tuple (tuple val_rest ...) ())))
        (where (Σ_3 ref_tupleptr) (store-alloc Σ_2 (@ ref_tuple)))
        E-AppVarArgs1]
   [--> (((app e_fun (e_arg ...) e_varg) ε Σ) E)
        ((e_fun ε Σ) (in-hole E (app hole (e_arg ...) e_varg)))
        E-AppVarArgs2PushFun]
   [--> ((val ε Σ) (in-hole E (app hole (e_arg1 e_arg2 ...) e_varg)))
        ((e_arg1 ε Σ) (in-hole E (app val (hole e_arg2 ...) e_varg)))
        E-AppVarArgs2PushArg]
   [--> ((val ε Σ) (in-hole E (app val_fun (val_1 ... hole e_arg1 e_arg2 ...) e_varg)))
        ((e_arg1 ε Σ) (in-hole E (app val_fun (val_1 ... val hole e_arg2 ...) e_varg)))
        E-AppVarArgs2PopPush]
   [--> ((val ε Σ) (in-hole E (app val_fun (val_1 ... hole) e_varg)))
        ((e_varg ε Σ) (in-hole E (app val_fun (val_1 ... val) hole)))
        E-AppVarArgs2PushVarg]
   [--> ((val ε Σ) (in-hole E (app hole () e_varg)))
        ((e_varg ε Σ) (in-hole E (app val () hole)))
        E-AppVarArgs2PushVargNoArgs]
   [--> (((@ ref_var) ε Σ) (in-hole E (app (@ ref_fun) (val_1 ...) hole)))
        ((val_last ε Σ) (in-hole E (app (@ ref_fun) (val ... hole))))
        (where (obj any_cls (tuple val_extra ...) any_dict) (deref Σ ref_var))
        (where (val ... val_last) (val_1 ... val_extra ...))
        E-AppVarArgs2]
   [--> (((@ ref_var) ε Σ) (in-hole E (app (@ ref_fun) () hole)))
        (((@ ref_fun) ε Σ) (in-hole E (app hole ())))
        (where (obj any_cls (tuple) any_dict) (deref Σ ref_var))
        E-AppVarArgs2NoArgs]
   ;; ----------------- Delta -----------------
   ;; Primitive operations
   [--> ((val_1 ε Σ) (in-hole E (builtin-prim op (val_2 ... hole e_1 e_2 ...))))
        ((e_1 ε Σ) (in-hole E (builtin-prim op (val_2 ... val_1 hole e_2 ...))))
        E-PrimPopPush]
   [--> (((builtin-prim op (e_1 e_2 ...)) ε Σ) E)
        ((e_1 ε Σ) (in-hole E (builtin-prim op (hole e_2 ...))))
        E-PrimPush]
   ;; Delta
   [--> ((val ε Σ) (in-hole E (builtin-prim op (val_1 ... hole))))
        (((delta op val_1 ... val) ε Σ) E)
        E-δ]
   ;; ----------------- References -----------------
   [--> (((@ ref) ε Σ) (in-hole E (fetch hole)))
        ((val ε Σ) E)
        (where val (deref Σ ref))
        E-Fetch]
   [--> (((fetch e) ε Σ) E)
        ((e ε Σ) (in-hole E (fetch hole)))
        E-FetchPush]
   [--> (((set! e_1 e_2) ε Σ) E)
        ((e_1 ε Σ) (in-hole E (set! hole e_2)))
        E-Set!Push]
   [--> (((@ ref) ε Σ) (in-hole E (set! hole e)))
        ((e ε Σ) (in-hole E (set! (@ ref) hole)))
        E-Set!PopRef]
   [--> ((val ε Σ) (in-hole E (set! (@ ref) hole)))
        ((val ε Σ_1) E)
        (where Σ_1 (store-set Σ ref val))
        E-Set!]
   [--> ((val ε Σ) (in-hole E (alloc hole)))
        (((@ ref) ε Σ_1) E)
        (where (Σ_1 ref) (store-alloc Σ val))
        E-Alloc]
   [--> (((alloc e) ε Σ) E)
        ((e ε Σ) (in-hole E (alloc hole)))
        E-AllocPush]
   ;; ----------------- Fields -----------------
   [--> (((set-field e_1 e_2 e_3) ε Σ) E)
        ((e_1 ε Σ) (in-hole E (set-field hole e_2 e_3)))
        E-SetFieldPushObj]
   [--> ((val ε Σ) (in-hole E (set-field hole e_2 e_3)))
        ((e_2 ε Σ) (in-hole E (set-field val hole e_3)))
        E-SetFieldPushField]
   [--> ((val ε Σ) (in-hole E (set-field val_1 hole e_3)))
        ((e_3 ε Σ) (in-hole E (set-field val_1 val hole)))
        E-SetFieldPushVal]
   [--> ((val ε Σ) (in-hole E (set-field (@ ref_obj) (@ ref_str) hole)))
        ((val ε (store-set Σ ref val)) E)
        (where (obj any_cls1 mval ((string_1 ref_1) ... (string ref) (string_n ref_n) ...)) (deref Σ ref_obj))
        (where (obj any_cls2 string any_dict) (deref Σ ref_str))
        E-SetFieldUpdate]
   [--> ((val ε Σ) (in-hole E (set-field (@ ref_obj) (@ ref_str) hole)))
        ((val ε Σ_2) E)
        (where (obj any_cls1 mval ((string_1 ref_f1) ...)) (deref Σ ref_obj))
        (where (Σ_1 ref_new) (store-alloc Σ val))
        (where (obj any_cls2 string any_dict) (deref Σ ref_str))
        (where Σ_2 (store-set Σ_1 ref_obj (obj any_cls1 mval ((string ref_new) (string_1 ref_f1) ...))))
        (side-condition (not (member (term string) (term (string_1 ...)))))
        E-SetFieldAdd]
   [--> (((get-field e_1 e_2) ε Σ) E)
        ((e_1 ε Σ) (in-hole E (get-field hole e_2)))
        E-GetFieldPushObj]
   [--> ((val ε Σ) (in-hole E (get-field hole e)))
        ((e ε Σ) (in-hole E (get-field val hole)))
        E-GetFieldPushField]
   [--> (((@ ref_str) ε Σ) (in-hole E (get-field (@ ref_obj) hole)))
        (((deref Σ ref) ε Σ) E)
        (where (obj any_cls1 mval ((string_1 ref_1) ... (string ref) (string_n ref_n) ...)) (deref Σ ref_obj))
        (where (obj any_cls2 string any_dict) (deref Σ ref_str))
        E-GetField]
   [--> (((@ ref_str) ε Σ) (in-hole E (get-field (@ ref_obj) hole)))
        (((deref Σ ref) ε Σ) E)
        (where (obj (@ ref_clsptr)
                    mval
                    ((string_1 ref_1) ... ))
               (deref Σ ref_obj))
        (where (obj any_cls2 string any_dict) (deref Σ ref_str))
        (where (obj any_cls any_mval ((string_c1 ref_c1) ... (string ref) (string_cn ref_cn) ...)) (deref Σ ref_clsptr))
        (side-condition (not (member (term string) (term (string_1 ...)))))]
   ;; ----------------- Control Flow -----------------
   ;; If
   [--> (((if e_1 e_2 e_3) ε Σ) E)
        ((e_1 ε Σ) (in-hole E (if hole e_2 e_3)))
        E-IfPush]
   [--> ((val ε Σ) (in-hole E (if hole e_2 e_3)))
        ((e_2 ε Σ) E)
        (where (obj %bool 1 ()) (truthy? val Σ))
        E-IfTrue]
   [--> ((val ε Σ) (in-hole E (if hole e_2 e_3)))
        ((e_3 ε Σ) E)
        (where (obj %bool 0 ()) (truthy? val Σ))
        E-IfFalse]
   ;; Return
   [--> (((return e) ε Σ) E)
        ((e ε Σ) (in-hole E (return hole)))
        E-ReturnPush]
   [--> ((val ε Σ) (in-hole E (frame (in-hole R (return hole)))))
        ((val ε Σ) E)
        E-Return]
   [--> (((frame e) ε Σ) E)
        ((e ε Σ) (in-hole E (frame hole)))
        E-FramePush]
   [--> ((val ε Σ) (in-hole E (frame hole)))
        (((obj %none meta-none ()) ε Σ) E)
        E-FramePop]
   ;; Try/Catch
   [--> (((tryexcept e_try x e_catch e_else) ε Σ) E)
        ((e_try ε Σ) (in-hole E (tryexcept hole x e_catch e_else)))
        E-TryExceptPush]
   [--> ((val ε Σ) (in-hole E (tryexcept hole x e_catch e_else)))
        ((e_else ε Σ) E)
        E-TryDone]
   [--> ((val ε Σ) (in-hole E (tryexcept (in-hole T (raise hole)) x e_catch e_else)))
        (((let (local x val) e_catch) ε Σ) E)
        E-TryCatch]
   [--> (((tryfinally e_1 e_2) ε Σ) E)
        ((e_1 ε Σ) (in-hole E (tryfinally hole e_2)))
        E-TryFinallyPush]
   [--> ((val ε Σ) (in-hole E (tryfinally (in-hole R (return hole)) e)))
        (((seq e (return val)) ε Σ) E)
        E-FinallyReturn]
   [--> ((break ε Σ) (in-hole E (tryfinally (in-hole H hole) e)))
        (((seq e break) ε Σ) E)
        E-FinallyBreak]
   [--> ((val ε Σ) (in-hole E (tryfinally (in-hole T (raise hole)) e)))
        (((seq e (raise val)) ε Σ) E)
        E-FinallyRaise]
   [--> ((continue ε Σ) (in-hole E (tryfinally (in-hole H hole) e)))
        (((seq e continue) ε Σ) E)
        E-FinallyContinue]
   ;; Loops
   [--> (((while e_1 e_2 e_3) ε Σ) E)
        (((if e_1 (loop e_2 (while e_1 e_2 e_3)) e_3) ε Σ) E)
        E-While]
   [--> ((continue ε Σ) (in-hole E (loop (in-hole H hole) e)))
        ((e ε Σ) E)
        E-LoopContinue]
   [--> ((break ε Σ) (in-hole E (loop (in-hole H hole) e)))
        (((obj %none meta-none ()) ε Σ) E)
        E-LoopBreak]
   [--> (((loop e_1 e_2) ε Σ) E)
        ((e_1 ε Σ) (in-hole E (loop hole e_2)))
        E-LoopPush]
   [--> ((val ε Σ) (in-hole E (loop hole e)))
        ((e ε Σ) E)
        E-LoopNext]
   ;; Sequence
   [--> (((seq e_1 e_2) ε Σ) E)
        ((e_1 ε Σ) (in-hole E (seq hole e_2)))
        E-SeqPush]
   [--> ((val ε Σ) (in-hole E (seq hole e)))
        ((e ε Σ) E)
        E-Seq]
   ;; Raise
   [--> (((raise e) ε Σ) E)
        ((e ε Σ) (in-hole E (raise hole)))
        E-RaisePush]
   ;; Error
   [--> (((err val) ε Σ) E)
        ((val ε Σ) hole)
        E-Error]
   ;; ----------------- Modules -----------------
   [--> (((construct-module e) ε Σ) E)
        ((e ε Σ) (in-hole E (construct-module hole)))
        E-ConstructModulePush]
   [--> (((@ ref_mod) ε_old Σ) (in-hole E (construct-module hole)))
        (((seq (in-module e_body ε_old)
               (alloc (obj $module (no-meta) ((string_arg ref_new) ...))))
          ε_new Σ_1) E)
        (where (obj any_cls (meta-code (x_arg ...) x_name e_body) any_dict) (deref Σ ref_mod))
        (where (Σ_1 ε_new (ref_new ...)) (vars->fresh-env Σ (x_arg ...)))
        (where (string_arg ...) ,(map symbol->string (term (x_arg ...))))
        E-ConstructModule]
   [--> (((in-module e ε_old) ε_mod Σ) E)
        ((e ε_mod Σ) (in-hole E (in-module hole ε_old)))
        E-InModulePush]
   [--> ((val ε_mod Σ) (in-hole E (in-module hole ε_old)))
        (((obj %none meta-none ()) ε_old Σ) E)
        E-ModuleDone]))

;; ----------------- Load/Unload -----------------
(define (load-CESC p)
  (cond [(redex-match? λπ e p) (term ((,p () ()) hole))]
        [else (raise "load: expected a valid λπ program")]))

(define-metafunction λπ
  unload-CESC : p -> v
  [(unload-CESC ((v ε Σ) hole)) v]
  [(unload-CESC ((v ε Σ) (in-hole E (raise hole)))) v])