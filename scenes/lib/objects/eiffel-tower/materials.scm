(define (et-paint rgb)
  (make-material (list 'diffuse rgb 'kd .91 'ks .09
                       'specular #(.65 .59 .51) 'specpow 26)))
(define et-iron (et-paint #(.43 .32 .246)))
(define et-edge (et-paint #(.51 .393 .304)))
(define et-shadow (et-paint #(.33 .236 .182)))
(define et-gold (et-paint #(.94 .73 .32)))
(define et-stone (et-paint #(.69 .61 .50)))
(define et-concrete (et-paint #(.45 .425 .38)))
(define et-zinc (et-paint #(.55 .55 .52)))
(define et-white (et-paint #(.87 .86 .8)))
(define et-car (et-paint #(.73 .225 .085)))
(define et-glass
  (make-material '(diffuse #(.19 .32 .36) kd .42 kt .39 eta 1.48
                   specular #(.86 .94 1) ks .19 specpow 85)))
