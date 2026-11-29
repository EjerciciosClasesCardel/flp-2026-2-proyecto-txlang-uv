#lang eopl
;Autores: Adriana Milena Noscue Dagua 2477336, Sebastian Cucalon Astorquiza 2477344
;Santiago Torres Rojas 2380301, Nicolle Camila Hoyos Puin 2380608

(require "sintaxis.rkt"
         "ambiente.rkt"
         "almacen.rkt"
         "valores.rkt"
         "primitivas.rkt"
         "interprete.rkt")

(provide (all-defined-out))

(define valor->texto
  (lambda (v)
    (valor->texto-prim v)))

;; chequear-programa: programa -> programa
;; Pendiente: lo reemplaza la Persona 3 con el chequeador de tipos.
(define chequear-programa
  (lambda (pgm) pgm))

(define tipo-del-programa
  (lambda (texto)
    (eopl:error 'tipo-del-programa "El chequeador de tipos llega en la segunda entrega")))

;; interpretar: string -> valor
;; Propósito: parsea, chequea y evalúa. eval-program reinicia el almacén y la
;; pila de transacciones y registra los record antes de evaluar.
(define interpretar
  (lambda (texto)
    (let ((pgm (scan&parse texto)))
<<<<<<< Updated upstream
      (begin
        (inicializar-almacen!)
        (chequear-programa pgm)
        (cases programa pgm
          (un-programa (decls cuerpo)

            (registrar-declaraciones! decls)
            (value-of cuerpo (ambiente-vacio))))))))
=======
      (chequear-programa pgm)
      (eval-program pgm))))
>>>>>>> Stashed changes

(define correr
  (lambda (texto) (valor->texto (interpretar texto))))

            (value-of cuerpo (ambiente-vacio))))))))

(define correr
  (lambda (texto) (valor->texto (interpretar texto))))

