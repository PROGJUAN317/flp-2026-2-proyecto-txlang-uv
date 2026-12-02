#lang eopl
;Autores: Samuel Garcia Parra 2459476, Juan Sebastian Navarrete Rada 2459562

#|
  Tabla de registros declarados con record.
  Interfaz: registrar-registros!, campos-de-registro, reg-tipo-campo,
            reg-validar-campos, reg-buscar.
  La tabla se reinicia en cada programa. Solo requiere sintaxis.rkt, así
  el intérprete y el chequeador la comparten sin ciclos.
|#

(require "sintaxis.rkt")
(provide (all-defined-out))

;; La tabla es una lista de (nombre . listaDe(campo . tipo)).
(define reg-tabla '())

;; reg-buscar : symbol x listaDePares -> par o #f
(define reg-buscar
  (lambda (clave pares)
    (cond ((null? pares) #f)
          ((eqv? clave (car (car pares))) (car pares))
          (else (reg-buscar clave (cdr pares))))))

;; reg-pares : listaDeSymbol x listaDeTipo -> listaDe(campo . tipo)
(define reg-pares
  (lambda (ids tipos)
    (if (null? ids)
        '()
        (cons (cons (car ids) (car tipos))
              (reg-pares (cdr ids) (cdr tipos))))))

(define reg-registrar-uno
  (lambda (d)
    (cases decl-registro d
      (registro-decl (nombre ids tipos)
        (if (reg-buscar nombre reg-tabla)
            (eopl:error 'record "el registro ~s está declarado dos veces" nombre)
            (set! reg-tabla
                  (cons (cons nombre (reg-pares ids tipos)) reg-tabla)))))))

(define reg-registrar-lista
  (lambda (decls)
    (if (null? decls)
        #t
        (begin
          (reg-registrar-uno (car decls))
          (reg-registrar-lista (cdr decls))))))

;; registrar-registros! : listaDeDecl -> (efecto)
(define registrar-registros!
  (lambda (decls)
    (begin
      (set! reg-tabla '())
      (reg-registrar-lista decls))))

;; campos-de-registro : symbol -> listaDe(campo . tipo)
(define campos-de-registro
  (lambda (nombre)
    (let ((p (reg-buscar nombre reg-tabla)))
      (if p
          (cdr p)
          (eopl:error 'registro "el registro ~s no está declarado" nombre)))))

;; reg-tipo-campo : symbol x symbol -> tipo o #f
(define reg-tipo-campo
  (lambda (nombre campo)
    (let ((p (reg-buscar campo (campos-de-registro nombre))))
      (if p (cdr p) #f))))

;;; Validación de new: todos los campos, sin sobrantes ni repetidos.

(define reg-miembro?
  (lambda (x lista)
    (cond ((null? lista) #f)
          ((eqv? x (car lista)) #t)
          (else (reg-miembro? x (cdr lista))))))

(define reg-sin-repetidos
  (lambda (nombre ids)
    (cond ((null? ids) #t)
          ((reg-miembro? (car ids) (cdr ids))
           (eopl:error 'new "el campo ~s está repetido en ~s" (car ids) nombre))
          (else (reg-sin-repetidos nombre (cdr ids))))))

(define reg-sin-sobrantes
  (lambda (nombre declarados ids)
    (cond ((null? ids) #t)
          ((reg-miembro? (car ids) declarados)
           (reg-sin-sobrantes nombre declarados (cdr ids)))
          (else (eopl:error 'new "el registro ~s no declara el campo ~s"
                            nombre (car ids))))))

(define reg-sin-faltantes
  (lambda (nombre declarados ids)
    (cond ((null? declarados) #t)
          ((reg-miembro? (car declarados) ids)
           (reg-sin-faltantes nombre (cdr declarados) ids))
          (else (eopl:error 'new "falta el campo ~s del registro ~s"
                            (car declarados) nombre)))))

;; reg-validar-campos : symbol x listaDeSymbol -> listaDe(campo . tipo)
;; Devuelve las declaraciones del registro si los campos dados cuadran.
(define reg-validar-campos
  (lambda (nombre ids)
    (let ((decl (campos-de-registro nombre)))
      (begin
        (reg-sin-repetidos nombre ids)
        (reg-sin-sobrantes nombre (map car decl) ids)
        (reg-sin-faltantes nombre (map car decl) ids)
        decl))))