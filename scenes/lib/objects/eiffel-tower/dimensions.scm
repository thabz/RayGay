;; Metres. Plate XXXI, diagramme d'elevation. Each row terminates
;; one panel. y above grade, outer chord axis, inner chord axis,
;; pattern, number of lacing bays per diagonal. See README for estimates.
(define et-stations
  '#(#(6.40 56.3435 41.2435 shoe 0)
     #(17.40 50.8135 35.7135 star 18)
     #(28.40 45.284 30.184 star 18)
     #(39.40 39.7545 24.6545 star 18)
     #(50.40 34.225 19.125 star 18)
     #(57.40 31.4976 16.3976 belt 4)
     #(68.63 27.65 13.55 fork 17)
     #(79.63 24.225 11.075 fork 16)
     #(90.63 21.60 9.40 fork 16)
     #(100.83 19.16 7.84 fork 15)
     #(110.83 17.1316 6.386 split 10)
     #(115.73 15.852 5.44 belt 4)
     #(127.03 14.33575 4.44355 cross 14)
     #(137.73 12.90 3.50 cross 14)
     #(148.33 11.80 2.5686 cross 13)
     #(158.83 10.75 1.59672 cross 13)
     #(169.33 10.0054 .93126 cross 13)
     #(179.33 9.25 .25 cross 12)
     #(189.33 8.70 0 paired 12)
     #(198.93 8.23122 0 paired 12)
     #(207.99 7.78770 0 paired 11)
     #(216.54 7.36809 0 paired 11)
     #(224.68 6.97107 0 paired 10)
     #(232.30 6.59546 0 paired 10)
     #(239.52 6.24008 0 paired 10)
     #(246.37 5.90365 0 paired 9)
     #(252.87 5.58573 0 paired 9)
     #(259.02 5.28476 0 paired 9)
     #(264.85 5 0 paired 9)
     #(276.13 5 0 lantern 5)))
(define (et-row i) (vector-ref et-stations i))
(define (et-y i) (vector-ref (et-row i) 0))
(define (et-out i) (vector-ref (et-row i) 1))
(define (et-in i) (vector-ref (et-row i) 2))
(define et-first 57.63)
(define et-second 115.73)
(define et-third 276.13)
(define et-grade 33.50)
(define et-shoe 2.50)
;; Plate I gives 39.40 m clear under the crown. The member axis
;; is half a flange-to-flange depth above that soffit.
(define et-arch-radius (+ (- 39.40 et-shoe) .24))
(define et-arch-band 2.55)
(define et-pitch .12)
(define et-head .021)

;; Plate I, cote exterieur, versus the 16.50 m truss on XXXI.
(define et-w1 (/ 70.695 2))
(define et-w2 (/ 37.63 2))
(define et-w3 (/ 18.65 2))
(define et-upper-support (/ 16.50 2))

;; Plate XXXI, Tableau des sections, Barres de treillis. Equal-leg
;; angle size and thickness in mm, by panel. #f denotes a special truss.
(define et-angles
  '#(#f #(100 11) #(80 10) #(80 10) #(100 12) #f
     #(80 9) #(80 9) #(80 9) #(80 9) #f #f
     #(90 12) #(90 12) #(90 11) #(90 11) #(90 13) #(90 13)
     #(90 11) #(90 11) #(90 11) #(90 12) #(90 11) #(90 9) #(90 9)
     #(80 8) #(80 8) #(80 8) #(80 8) #f))
