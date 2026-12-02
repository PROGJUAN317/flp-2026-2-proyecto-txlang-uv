#lang eopl
;Autores: Samuel Garcia Parra 2459476, Juan Sebastian Navarrete Rada 2459562
#|
  Chequeador de tipos (segunda entrega).
  Ambiente de tipos: liga identificadores a tipos. No consulta el almacén,
  por eso el chequeo es estático.
  Tipo comodín: lo tiene abort, que es compatible con cualquier tipo
  esperado porque de esa expresión no se regresa. Se representa como un
  registro-tipo de nombre $cualquiera.
|#

(require "sintaxis.rkt" "unparse.rkt" "registros.rkt")
(provide (all-defined-out))

;;; ----------------------------------------------------------
;;; Ambiente de tipos
;;; ----------------------------------------------------------

(define-datatype ambiente-tipos ambiente-tipos?
  (tamb-vacio)
  (tamb-extendido (ids (list-of symbol?))
                  (tipos (list-of tipo?))
                  (padre ambiente-tipos?)))

(define empty-tenv (lambda () (tamb-vacio)))

(define extend-tenv
  (lambda (ids tipos amb) (tamb-extendido ids tipos amb)))

;; buscar-tipo : symbol x lista x lista -> tipo o #f
(define buscar-tipo
  (lambda (id ids tipos)
    (cond ((null? ids) #f)
          ((eqv? id (car ids)) (car tipos))
          (else (buscar-tipo id (cdr ids) (cdr tipos))))))

;; apply-tenv : ambiente-tipos x symbol -> tipo
(define apply-tenv
  (lambda (amb id)
    (cases ambiente-tipos amb
      (tamb-vacio ()
        (eopl:error 'chequeador "variable no ligada: ~s" id))
      (tamb-extendido (ids tipos padre)
        (let ((t (buscar-tipo id ids tipos)))
          (if t t (apply-tenv padre id)))))))

;;; ----------------------------------------------------------
;;; Tipo comodín
;;; ----------------------------------------------------------

(define tipo-cualquiera (registro-tipo '$cualquiera))

(define cualquiera?
  (lambda (t)
    (cases tipo t
      (registro-tipo (nombre) (eqv? nombre '$cualquiera))
      (else #f))))

;;; ----------------------------------------------------------
;;; Igualdad de tipos
;;; ----------------------------------------------------------

;; lista-tipos=? : listaDeTipo x listaDeTipo -> boolean
(define lista-tipos=?
  (lambda (as bs)
    (cond ((null? as) (null? bs))
          ((null? bs) #f)
          (else (and (tipo=? (car as) (car bs))
                     (lista-tipos=? (cdr as) (cdr bs)))))))

;; tipo=? : tipo x tipo -> boolean   (estructural, sin comodín)
(define tipo=?
  (lambda (a b)
    (cases tipo a
      (int-tipo () (cases tipo b (int-tipo () #t) (else #f)))
      (float-tipo () (cases tipo b (float-tipo () #t) (else #f)))
      (bool-tipo () (cases tipo b (bool-tipo () #t) (else #f)))
      (string-tipo () (cases tipo b (string-tipo () #t) (else #f)))
      (char-tipo () (cases tipo b (char-tipo () #t) (else #f)))
      (unit-tipo () (cases tipo b (unit-tipo () #t) (else #f)))
      (ref-tipo (x)
        (cases tipo b
          (ref-tipo (y) (tipo=? x y))
          (else #f)))
      (proc-tipo (as r)
        (cases tipo b
          (proc-tipo (bs s) (and (lista-tipos=? as bs) (tipo=? r s)))
          (else #f)))
      (registro-tipo (n)
        (cases tipo b
          (registro-tipo (m) (eqv? n m))
          (else #f))))))

;; tipo-compatible? : tipo x tipo -> boolean   (el comodín cuadra con todo)
(define tipo-compatible?
  (lambda (a b)
    (or (cualquiera? a) (cualquiera? b) (tipo=? a b))))

;;; ----------------------------------------------------------
;;; Mensajes de error
;;; ----------------------------------------------------------

;; texto-tipo : tipo -> string
(define texto-tipo
  (lambda (t)
    (if (cualquiera? t) "cualquiera" (unparse-tipo t))))

;; texto-esperado : (tipo o string) -> string
;; El "esperado" puede ser un tipo concreto o una descripción como "ref(T)".
(define texto-esperado
  (lambda (x)
    (if (string? x) x (texto-tipo x))))

;; error-de-tipo : string x (tipo o string) x tipo -> (error)
(define error-de-tipo
  (lambda (donde esperado encontrado)
    (eopl:error 'chequeador "~a: se esperaba ~a y se encontró ~a"
                donde (texto-esperado esperado) (texto-tipo encontrado))))

;;; ----------------------------------------------------------
;;; Reglas de tipo
;;; ----------------------------------------------------------

;; numerico? : tipo -> boolean
(define numerico?
  (lambda (t)
    (cases tipo t
      (int-tipo () #t)
      (float-tipo () #t)
      (else #f))))

;; exigir-tipo : string x tipo x tipo -> tipo
;; El encontrado debe ser compatible con el esperado (el comodín cuadra).
(define exigir-tipo
  (lambda (donde esperado encontrado)
    (if (tipo-compatible? esperado encontrado)
        encontrado
        (error-de-tipo donde esperado encontrado))))

;; exigir-todos : string x tipo x listaDeTipo -> #t
(define exigir-todos
  (lambda (donde esperado tipos)
    (if (null? tipos)
        #t
        (begin
          (exigir-tipo donde esperado (car tipos))
          (exigir-todos donde esperado (cdr tipos))))))

;; unir-tipos : string x tipo x tipo -> tipo
;; Los dos deben ser el mismo tipo; el comodín toma el del otro.
(define unir-tipos
  (lambda (donde a b)
    (cond ((cualquiera? a) b)
          ((cualquiera? b) a)
          ((tipo=? a b) a)
          (else (error-de-tipo donde a b)))))

;; aridad-tipos : string x entero x listaDeTipo -> #t
(define aridad-tipos
  (lambda (donde n tipos)
    (if (= (length tipos) n)
        #t
        (eopl:error 'chequeador "~a: se esperaban ~s argumentos y llegaron ~s"
                    donde n (length tipos)))))

;; ultimo-tipo : listaDeTipo -> tipo
(define ultimo-tipo
  (lambda (tipos)
    (if (null? (cdr tipos))
        (car tipos)
        (ultimo-tipo (cdr tipos)))))

;; --- Primitivas ---

;; tipo-aritmetica : string x listaDeTipo x boolean -> tipo
;; Dos operandos del mismo tipo numérico; % solo acepta enteros.
(define tipo-aritmetica
  (lambda (donde tipos solo-enteros?)
    (begin
      (aridad-tipos donde 2 tipos)
      (let ((t (unir-tipos donde (car tipos) (cadr tipos))))
        (cond ((cualquiera? t) t)
              (solo-enteros?
               (if (tipo=? t (int-tipo))
                   t
                   (error-de-tipo donde (int-tipo) t)))
              ((numerico? t) t)
              (else (error-de-tipo donde "int o float" t)))))))

;; tipo-relacional : string x listaDeTipo x boolean -> bool
;; numerica? = #t para > < >= <=; #f para == y !=, que aceptan cualquier
;; tipo siempre que los dos sean iguales.
(define tipo-relacional
  (lambda (donde tipos numerica?)
    (begin
      (aridad-tipos donde 2 tipos)
      (let ((t (unir-tipos donde (car tipos) (cadr tipos))))
        (begin
          (if (and numerica? (not (cualquiera? t)) (not (numerico? t)))
              (error-de-tipo donde "int o float" t)
              #t)
          (bool-tipo))))))

;; tipo-de-primitiva : primitiva x listaDeTipo -> tipo
(define tipo-de-primitiva
  (lambda (prim tipos)
    (cases primitiva prim
      (suma-prim () (tipo-aritmetica "+" tipos #f))
      (resta-prim () (tipo-aritmetica "-" tipos #f))
      (mult-prim () (tipo-aritmetica "*" tipos #f))
      (div-prim () (tipo-aritmetica "/" tipos #f))
      (mod-prim () (tipo-aritmetica "%" tipos #t))
      (mayor-prim () (tipo-relacional ">" tipos #t))
      (menor-prim () (tipo-relacional "<" tipos #t))
      (mayor-igual-prim () (tipo-relacional ">=" tipos #t))
      (menor-igual-prim () (tipo-relacional "<=" tipos #t))
      (igual-prim () (tipo-relacional "==" tipos #f))
      (diferente-prim () (tipo-relacional "!=" tipos #f))
      (and-prim ()
        (begin (aridad-tipos "and" 2 tipos)
               (exigir-todos "and" (bool-tipo) tipos)
               (bool-tipo)))
      (or-prim ()
        (begin (aridad-tipos "or" 2 tipos)
               (exigir-todos "or" (bool-tipo) tipos)
               (bool-tipo)))
      (not-prim ()
        (begin (aridad-tipos "not" 1 tipos)
               (exigir-todos "not" (bool-tipo) tipos)
               (bool-tipo)))
      (concat-prim ()
        (begin (aridad-tipos "concat" 2 tipos)
               (exigir-todos "concat" (string-tipo) tipos)
               (string-tipo)))
      (length-prim ()
        (begin (aridad-tipos "length" 1 tipos)
               (exigir-todos "length" (string-tipo) tipos)
               (int-tipo)))
      (to-string-prim ()
        (begin (aridad-tipos "to-string" 1 tipos)
               (string-tipo)))
      (to-number-prim ()
        (begin (aridad-tipos "to-number" 1 tipos)
               (exigir-todos "to-number" (string-tipo) tipos)
               (int-tipo)))
      (print-prim ()
        (begin (aridad-tipos "print" 1 tipos)
               (unit-tipo))))))

;; --- Expresiones ---

;; tipos-de : listaDeExpresion x ambiente-tipos -> listaDeTipo
(define tipos-de
  (lambda (exps tenv)
    (map (lambda (e) (tipo-de e tenv)) exps)))

;; tipo-if : tipo x conds x exps x else x tenv -> tipo
;; acum es el tipo de las ramas vistas hasta ahora.
(define tipo-if
  (lambda (acum conds exps rama-else tenv)
    (if (null? conds)
        (unir-tipos "if (ramas)" acum (tipo-de rama-else tenv))
        (begin
          (exigir-tipo "elif (prueba)" (bool-tipo) (tipo-de (car conds) tenv))
          (tipo-if (unir-tipos "if (ramas)" acum (tipo-de (car exps) tenv))
                   (cdr conds) (cdr exps) rama-else tenv)))))


;; t-exigir-args : listaDeTipo x listaDeTipo -> #t
;; Cada argumento debe coincidir con el tipo de su parámetro.
(define t-exigir-args
  (lambda (params args)
    (if (null? params)
        #t
        (begin
          (exigir-tipo "apply (argumento)" (car params) (car args))
          (t-exigir-args (cdr params) (cdr args))))))

;; t-tipos-funciones : listaDeTipo x listaDeListaDeTipo -> listaDeTipo
;; El tipo (params -> ret) de cada función de un letrec.
(define t-tipos-funciones
  (lambda (rets ptipos)
    (if (null? rets)
        '()
        (cons (proc-tipo (car ptipos) (car rets))
              (t-tipos-funciones (cdr rets) (cdr ptipos))))))

;; t-chequear-funciones : chequea cada cuerpo de un letrec contra su
;; tipo de retorno declarado, en el ambiente que ya incluye a las funciones.
(define t-chequear-funciones
  (lambda (rets nombres pids ptipos cuerpos tenv2)
    (if (null? rets)
        #t
        (begin
          (exigir-tipo
           (string-append "letrec (cuerpo de " (symbol->string (car nombres)) ")")
           (car rets)
           (tipo-de (car cuerpos)
                    (extend-tenv (car pids) (car ptipos) tenv2)))
          (t-chequear-funciones (cdr rets) (cdr nombres) (cdr pids)
                                (cdr ptipos) (cdr cuerpos) tenv2)))))

;; t-exigir-campos : cada campo dado debe tener el tipo declarado.
(define t-exigir-campos
  (lambda (nombre decl ids tipos)
    (if (null? ids)
        #t
        (begin
          (exigir-tipo
           (string-append "new " (symbol->string nombre)
                          " (campo " (symbol->string (car ids)) ")")
           (cdr (reg-buscar (car ids) decl))
           (car tipos))
          (t-exigir-campos nombre decl (cdr ids) (cdr tipos))))))

;; tipo-de : expresion x ambiente-tipos -> tipo
;; Se completa en los pasos siguientes (ref, proc, letrec, atomic, registros).
(define tipo-de
  (lambda (exp tenv)
    (cases expresion exp
      (lit-exp (n) (int-tipo))
      (flotante-exp (n) (float-tipo))
      (cadena-exp (s) (string-tipo))
      (caracter-exp (c) (char-tipo))
      (true-exp () (bool-tipo))
      (false-exp () (bool-tipo))
      (unit-exp () (unit-tipo))
      (var-exp (id) (apply-tenv tenv id))
      ;; las ligaduras de un let se tipan en el ambiente exterior
      (let-exp (ids exps cuerpo)
        (tipo-de cuerpo (extend-tenv ids (tipos-de exps tenv) tenv)))
      (begin-exp (primera resto)
        (ultimo-tipo (tipos-de (cons primera resto) tenv)))
      (if-exp (c t conds exps e)
        (begin
          (exigir-tipo "if (prueba)" (bool-tipo) (tipo-de c tenv))
          (tipo-if (tipo-de t tenv) conds exps e tenv)))
      (while-exp (c cuerpo)
        (begin
          (exigir-tipo "while (condición)" (bool-tipo) (tipo-de c tenv))
          (tipo-de cuerpo tenv)
          (unit-tipo)))
      (prim-exp (prim rands)
        (tipo-de-primitiva prim (tipos-de rands tenv)))
            ;; --- referencias ---
      (ref-exp (e)
        (ref-tipo (tipo-de e tenv)))
      (deref-exp (e)
        (let ((t (tipo-de e tenv)))
          (if (cualquiera? t)
              t
              (cases tipo t
                (ref-tipo (guardado) guardado)
                (else (error-de-tipo "deref" "ref(T)" t))))))
      (set-exp (r v)
        (let ((tr (tipo-de r tenv))
              (tv (tipo-de v tenv)))
          (if (cualquiera? tr)
              (unit-tipo)
              (cases tipo tr
                (ref-tipo (guardado)
                  (begin
                    (exigir-tipo "set" guardado tv)
                    (unit-tipo)))
                (else (error-de-tipo "set" "ref(T)" tr))))))
      ;; --- procedimientos ---
      (proc-exp (ids tipos cuerpo)
        (proc-tipo tipos (tipo-de cuerpo (extend-tenv ids tipos tenv))))
      (apply-exp (rator rands)
        (let ((tf (tipo-de rator tenv))
              (targs (tipos-de rands tenv)))
          (if (cualquiera? tf)
              tf
              (cases tipo tf
                (proc-tipo (params ret)
                  (begin
                    (aridad-tipos "apply" (length params) targs)
                    (t-exigir-args params targs)
                    ret))
                (else (error-de-tipo "apply" "procedimiento" tf))))))
      (letrec-exp (rets nombres pids ptipos cuerpos cuerpo)
        (let ((tenv2 (extend-tenv nombres
                                  (t-tipos-funciones rets ptipos)
                                  tenv)))
          (begin
            (t-chequear-funciones rets nombres pids ptipos cuerpos tenv2)
            (tipo-de cuerpo tenv2))))
            ;; --- transacciones ---
      (abort-exp (e)
        (begin
          (exigir-tipo "abort" (string-tipo) (tipo-de e tenv))
          tipo-cualquiera))
      (atomic-exp (cuerpo id manejador)
        (let ((tc (tipo-de cuerpo tenv))
              (tm (tipo-de manejador
                           (extend-tenv (list id) (list (string-tipo)) tenv))))
          (unir-tipos "atomic (cuerpo y manejador)" tc tm)))
            ;; --- registros ---
      (new-exp (nombre ids exps)
        (let ((decl (reg-validar-campos nombre ids)))
          (begin
            (t-exigir-campos nombre decl ids (tipos-de exps tenv))
            (registro-tipo nombre))))
      (field-exp (e campo)
        (let ((t (tipo-de e tenv)))
          (if (cualquiera? t)
              t
              (cases tipo t
                (registro-tipo (nombre)
                  (let ((tc (reg-tipo-campo nombre campo)))
                    (if tc
                        tc
                        (eopl:error 'chequeador
                                    "field: el registro ~s no declara el campo ~s"
                                    nombre campo))))
                (else (error-de-tipo "field" "registro" t))))))
            (else
        (eopl:error 'chequeador "regla de tipo aún no implementada")))))

;;; ----------------------------------------------------------
;;; Interfaz del chequeador
;;; ----------------------------------------------------------

;; chequear-programa : programa -> programa
;; Corre antes de evaluar; si el programa está mal tipado, aborta con error.
(define chequear-programa
  (lambda (pgm)
    (cases programa pgm
      (un-programa (decls cuerpo)
        (begin
          (tipo-de cuerpo (empty-tenv))
          pgm)))))

;; Tipo del programa, escrito como texto: "int", "ref(bool)", "(int -> int)".
(define tipo-del-programa
  (lambda (texto)
    (cases programa (scan&parse texto)
      (un-programa (decls cuerpo)
        (begin
          (registrar-registros! decls)
          (texto-tipo (tipo-de cuerpo (empty-tenv))))))))