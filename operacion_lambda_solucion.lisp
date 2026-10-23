;;;; Operación Lambda — solución de referencia (SOLO DOCENTE)
;;;; Cargar:  clisp -i operacion_lambda_solucion.lisp
;;;; o bien:  clisp operacion_lambda_solucion.lisp
;;;;
;;;; Clave de preguntas abiertas
;;;; M1  a) 28  b) BETO  c) (22 1 MORELIA 45)  d) ZAMORA  e) 5  f) 2
;;;;     (car (cdr '(ana))) => NIL, no es error: un registro incompleto
;;;;     pasa desapercibido y contamina cálculos posteriores.
;;;; M2  car sin #' se evalúa como variable; #'car es (function car).
;;;; M3  TRAIDOR NIVEL CINCO FUERA DE MORELIA
;;;; M4  BETO (nivel 5 y base /= morelia descarta a FAUSTO).
;;;;     Total leales 865; promedio 147/5 (racional), (float 147/5) => 29.4
;;;; M5  S1 truena: la variable CAR no tiene valor -> #'car
;;;;     S2 truena: lista lambda debe ser lista -> (lambda (ag) ...)
;;;;     S3 truena: demasiados argumentos a la lambda (dos listas, un parámetro)
;;;;     S4 NO truena: mapcar se detiene en la lista más corta -> (130 340 50)
;;;;     S5 truena: una lista citada no es función -> quitar la comilla o #'(lambda ...)
;;;; M6  La fábrica genera cualquier filtro con un parámetro; evita una
;;;;     defun por cada umbral.

;;; ---------- expediente ----------
;;; (nombre edad nivel base puntos)
(setq *agentes*
      '((ana    28 3 morelia   120)
        (beto   35 5 uruapan   340)
        (carla  22 1 morelia    45)
        (diego  41 4 zamora    210)
        (elena  30 2 patzcuaro  90)
        (fausto 26 5 morelia   400)))

(setq *alfabeto* '(a b c d e f g h i j k l m n o p q r s t u v w x y z))

(setq *interceptado*
      '((22 20 3 11 6 17 20)
        (16 11 24 7 14)
        (5 11 16 5 17)
        (8 23 7 20 3)
        (6 7)
        (15 17 20 7 14 11 3)))

;;; ---------- Misión 1: El Expediente Desordenado ----------
(defun nombre (ag) (car ag))
(defun edad   (ag) (car (cdr ag)))
(defun nivel  (ag) (car (cdr (cdr ag))))
(defun base   (ag) (car (cdr (cdr (cdr ag)))))
(defun puntos (ag) (car (cdr (cdr (cdr (cdr ag))))))

;;; ---------- Misión 2: El Pase de Lista ----------
(defun pase-de-lista (agentes)
  (mapcar #'car agentes))

(defun nombre-y-nivel (agentes)
  (mapcar (lambda (ag) (cons (nombre ag) (nivel ag))) agentes))

(defun cumpleanios (agentes)
  (mapcar (lambda (ag) (list (nombre ag) (+ (edad ag) 1))) agentes))

(setq *bonos* '(10 0 5 20 15 0))

(defun aplicar-bonos (agentes bonos)
  (mapcar (lambda (ag b) (+ (puntos ag) b)) agentes bonos))

;;; ---------- Misión 3: El Mensaje Interceptado ----------
(defun descifrar-codigo (n)
  (nth (mod (- n 3) 26) *alfabeto*))

(defun descifrar-palabra (codigos)
  (mapcar #'descifrar-codigo codigos))

(defun descifrar-mensaje (mensaje)
  (mapcar #'descifrar-palabra mensaje))

;;; sentido inverso (útil para que el docente genere otros mensajes)
(defun cifrar-palabra (letras)
  (mapcar (lambda (l) (mod (+ (position l *alfabeto*) 3) 26)) letras))

;;; ---------- Misión 4: El Traidor ----------
(defun sospechosos (agentes)
  (remove nil
          (mapcar (lambda (ag)
                    (if (and (= (nivel ag) 5)
                             (not (eq (base ag) 'morelia)))
                        (nombre ag)
                        nil))
                  agentes)))

(defun leales (agentes traidor)
  (remove nil
          (mapcar (lambda (ag) (if (eq (nombre ag) traidor) nil ag))
                  agentes)))

(defun total-puntos (agentes)
  (reduce #'+ (mapcar #'puntos agentes)))

(defun promedio-edad (agentes)
  (/ (reduce #'+ (mapcar #'edad agentes))
     (length agentes)))

;;; ---------- Misión 6: La Fábrica de Filtros ----------
(defun filtro-nivel (minimo)
  (lambda (ag) (>= (nivel ag) minimo)))

(defun filtro-base (lugar)
  (lambda (ag) (eq (base ag) lugar)))

(defun y-filtros (f g)
  (lambda (ag) (and (funcall f ag) (funcall g ag))))

(defun aplicar-filtro (f agentes)
  (remove nil
          (mapcar (lambda (ag) (if (funcall f ag) ag nil)) agentes)))

(defun informe (agentes)
  (mapcar (lambda (ag)
            (format t "~&  ~A (~A) nivel ~A -> ~A pts~%"
                    (nombre ag) (base ag) (nivel ag) (puntos ag)))
          agentes)
  (length agentes))

;;; ---------- comprobación ----------
(format t "~%== Misión 1 ==~%")
(format t "a) ~A~%" (car (cdr (car *agentes*))))
(format t "b) ~A~%" (car (car (cdr *agentes*))))
(format t "c) ~A~%" (cdr (car (cdr (cdr *agentes*)))))
(format t "d) ~A~%" (car (cdr (cdr (cdr (car (cdr (cdr (cdr *agentes*)))))))))
(format t "e) ~A~%" (caddr (cadr *agentes*)))
(format t "f) ~A~%" (car (cdr (cdr (car (cdr (cdr (cdr (cdr *agentes*)))))))))
(format t "puntos de elena = ~A~%" (puntos (car (cdr (cdr (cdr (cdr *agentes*)))))))

(format t "~%== Misión 2 ==~%")
(format t "pase de lista   = ~A~%" (pase-de-lista *agentes*))
(format t "nombre y nivel  = ~A~%" (nombre-y-nivel *agentes*))
(format t "cumpleaños      = ~A~%" (cumpleanios *agentes*))
(format t "con bonos       = ~A~%" (aplicar-bonos *agentes* *bonos*))

(format t "~%== Misión 3 ==~%")
(format t "mensaje = ~A~%" (descifrar-mensaje *interceptado*))
(format t "recifrado = ~A~%"
        (mapcar #'cifrar-palabra (descifrar-mensaje *interceptado*)))

(format t "~%== Misión 4 ==~%")
(format t "sospechosos   = ~A~%" (sospechosos *agentes*))
(format t "leales        = ~A~%" (pase-de-lista (leales *agentes* 'beto)))
(format t "total leales  = ~A~%" (total-puntos (leales *agentes* 'beto)))
(format t "promedio edad = ~A~%" (promedio-edad (leales *agentes* 'beto)))

(format t "~%== Misión 6 ==~%")
(format t "nivel>=4          = ~A~%"
        (pase-de-lista (aplicar-filtro (filtro-nivel 4) *agentes*)))
(format t "morelia           = ~A~%"
        (pase-de-lista (aplicar-filtro (filtro-base 'morelia) *agentes*)))
(format t "morelia y nivel>=3 = ~A~%"
        (pase-de-lista (aplicar-filtro (y-filtros (filtro-base 'morelia)
                                                  (filtro-nivel 3))
                                       *agentes*)))
(format t "informe:~%")
(format t "  agentes reportados = ~A~%"
        (informe (aplicar-filtro (filtro-nivel 3) (leales *agentes* 'beto))))
