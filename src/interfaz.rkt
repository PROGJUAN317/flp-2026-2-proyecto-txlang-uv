#lang eopl
;Autores: Samuel Garcia Parra 2459476, Juan Sebastian Navarrete Rada 2459562

(require "sintaxis.rkt" "ambiente.rkt" "almacen.rkt" "valores.rkt"
         "registros.rkt" "tipos.rkt" "interprete.rkt")
(provide (all-defined-out))

(define interpretar
  (lambda (texto)
    (let ((pgm (scan&parse texto)))
      (cases programa pgm
        (un-programa (decls cuerpo)
          (begin
            (registrar-registros! decls)
            (chequear-programa pgm)
            (initialize-store!)
            (value-of cuerpo (empty-env))))))))

;; Lo que usan las baterías: un texto de TxLang-UV y el valor como texto.
(define correr
  (lambda (texto) (valor->texto (interpretar texto))))