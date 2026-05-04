;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-advanced-reader.ss" "lang")((modname datatypebitmiş) (read-case-sensitive #t) (teachpacks ((lib "image.rkt" "teachpack" "2htdp") (lib "universe.rkt" "teachpack" "2htdp") (lib "batch-io.rkt" "teachpack" "2htdp"))) (htdp-settings #(#t constructor repeating-decimal #t #t none #f ((lib "image.rkt" "teachpack" "2htdp") (lib "universe.rkt" "teachpack" "2htdp") (lib "batch-io.rkt" "teachpack" "2htdp")) #f)))


;; Data types and examples
(define data-types '(string number boolean))
(define data-examples '((string "hello" "world" "racket")
                        (number 42 99 123)
                        (boolean #true #false)))

;; Game state: target, player position, falling items, score, scene, leaderboard file
(define-struct world (target player-pos falling-items score scene leaderboardfile))

;; Initial state
(define initial-world
  (make-world 
    'string            ;; Initial target data type
    200                ;; Initial player position
    '()                ;; No falling items initially
    0                  ;; Initial score
    "menu"            ;; Start in the menu scene
    "leaderboard.txt")) ;; Leaderboard file

;; Create a new falling item
(define (make-falling-item)
  (let* ([type (list-ref data-types (random (length data-types)))]
         [examples (rest (assoc type data-examples))]
         [value (list-ref examples (random (length examples)))] )
    (list value type (random 400) 0))) ;; New item: [value, type, x, y]

;; Move falling items down
(define (update-falling-items items)
  (filter (lambda (item) (< (fourth item) 400)) ;; Remove items below y=400
          (map (lambda (item) 
                 (list (first item) 
                       (second item) 
                       (third item) 
                       (+ (fourth item) 2))) ;; Increment y by 2 pixels
               items)))

;; Select a random target
(define (random-target current-target)
  (let loop ([new-target (list-ref data-types (random (length data-types)))] )
    (if (eq? new-target current-target)
        (loop (list-ref data-types (random (length data-types))))
        new-target)))

;; Handle collisions
(define (check-collision w)
  (let ([player-x (world-player-pos w)]
        [items (world-falling-items w)]
        [target (world-target w)])
    (foldl (lambda (item result)
             (if (and (< (abs (- (third item) player-x)) 20) ;; X-axis tolerance
                      (>= (fourth item) 370) (<= (fourth item) 390)) ;; Y-axis range
                 (if (equal? (symbol->string (second item)) (symbol->string target))
                     ;; Correct type collision
                     (cons (list (+ (world-score w) 10) #true item) result)
                     ;; Incorrect type collision, game over
                     (cons (list (world-score w) #false 'game-over) result))
                 result))
           '() items)))

;; Write score to leaderboard
(define (write-score w)
  (let ([file-content (if (file-exists? (world-leaderboardfile w))
                          (read-file (world-leaderboardfile w)) ;; Read existing content
                          "")]) ;; Empty content if file doesn't exist
    (write-file (world-leaderboardfile w)
                (string-append file-content ;; Preserve existing content
                               "Score: " (number->string (floor (world-score w))) " pts.\n"))))

;; Tick handler for the world
(define max-score 100) ;; Score required to end the game

(define (world-tick w)
  ;; If in "game-over" or "leaderboard" scenes, do nothing
  (if (or (equal? (world-scene w) "game-over")
          (equal? (world-scene w) "leaderboard")
          (equal? (world-scene w) "menu"))
      w
      (let* ([collision-result (check-collision w)]
             [score (if (not (empty? collision-result))
                        (first (first collision-result)) ;; New score
                        (world-score w))]
             ;; Check for game-over
             [game-over (or (>= score max-score)
                           (and (not (empty? collision-result))
                                (equal? (third (first collision-result)) 'game-over)))]
             [new-target (if (not (empty? collision-result))
                           (random-target (world-target w)) ;; New target
                           (world-target w))]
             ;; Remove collided item
             [updated-items
              (if (not (empty? collision-result))
                  (remove (third (first collision-result)) (world-falling-items w))
                  (world-falling-items w))]
             ;; Create new falling items
             [maybe-new-item
              (if (< (random 60) 1) 
                  (list (make-falling-item))
                  '())]
             [all-items (append updated-items maybe-new-item)]) ;; Update list
        ;; Stop the world if game-over
        (if game-over
            (begin
              (write-score w) ;; Write score
              (make-world (world-target w) (world-player-pos w) '() score "game-over" (world-leaderboardfile w)))
            ;; Otherwise, update normally
            (make-world
             new-target
             (world-player-pos w)
             (update-falling-items all-items)
             score
             "game"
             (world-leaderboardfile w))))))

;; Handle key input
(define (handle-key w key)
  (cond [(string=? key "left")
         (make-world (world-target w)
                     (max 0 (- (world-player-pos w) 10)) ;; Move left
                     (world-falling-items w)
                     (world-score w)
                     (world-scene w)
                     (world-leaderboardfile w))]
        [(string=? key "right")
         (make-world (world-target w)
                     (min 400 (+ (world-player-pos w) 10)) ;; Move right
                     (world-falling-items w)
                     (world-score w)
                     (world-scene w)
                     (world-leaderboardfile w))]
        [(string=? key "r")
         (make-world 'string 200 '() 0 "menu" (world-leaderboardfile w))]
        [else w]))

;; Handle mouse input
(define (handle-mouse w x y event)
  (cond
    ;; Handle menu buttons
    [(and (string=? event "button-down")
          (equal? (world-scene w) "menu"))
     (cond [(and (<= 150 x 250) (<= 100 y 140)) ;; Start button
            (make-world (world-target w) (world-player-pos w) '() 0 "game" (world-leaderboardfile w))]
           [(and (<= 150 x 250) (<= 160 y 200)) ;; Leaderboard button
            (make-world (world-target w) (world-player-pos w) '() (world-score w) "leaderboard" (world-leaderboardfile w))]
           [else w])]
    ;; Handle "Leaderboard" screen
    [(and (string=? event "button-down")
          (equal? (world-scene w) "leaderboard"))
     (make-world (world-target w) (world-player-pos w) '() (world-score w) "menu" (world-leaderboardfile w))]
    ;; Handle "Game Over" screen
    [(and (string=? event "button-down")
          (equal? (world-scene w) "game-over")
          (<= 150 x 250) (<= 230 y 270)) ;; Return to menu button
     (make-world (world-target w) (world-player-pos w) '() (world-score w) "menu" (world-leaderboardfile w))]
    [else w]))

;; Draw the world
(define (draw-world w)
  (cond
    ;; Menu scene
    [(equal? (world-scene w) "menu")
     (place-image
      (text "Welcome to the Game!" 20 "blue")
      200 50
      (place-image
       (rectangle 120 55 "solid" "green") ;; Start button
       200 130
       (place-image
        (text "Start" 18 "blue")
        200 90
        (place-image
         (rectangle 120 55 "solid" "green") ;; Leaderboard button
         200 220
         (place-image
          (text "Leaderboard" 18 "blue")
          200 180
          (empty-scene 400 400))))))]
    ;; Leaderboard scene
    [(equal? (world-scene w) "leaderboard")
     (place-image
      (text "Leaderboard" 20 "red")
      200 20
      (place-image
       (text (read-file (world-leaderboardfile w)) 14 "black")
       200 200
       (empty-scene 400 400))) ]
    ;; Game-over scene
    [(equal? (world-scene w) "game-over")
     (place-image
      (text (string-append "Game Over! Your Score: " (number->string (world-score w))) 20 "red")
      200 150
      (place-image
       (rectangle 100 40 "solid" "blue") ;; Return to menu button background
       200 250
       (place-image
        (text "Return Menu" 18 "blue") ;; Button text
        200 220
        (empty-scene 400 400))))]
    ;; Game scene
    [else
     (place-image
      (text (string-append "Target: " (symbol->string (world-target w))) 14 "red")
      200 20
      (place-image
       (text (string-append "Score: " (number->string (world-score w))) 14 "green")
       50 20
       (place-image
        (circle 20 "solid" "blue") ;; Player
        (world-player-pos w) 380
        (foldl (lambda (item img)
                 (place-image (cond
                                ((symbol? (first item)) (text (symbol->string (first item)) 12 "black"))
                                ((number? (first item)) (text (number->string (first item)) 12 "black"))
                                ((boolean? (first item)) (text (boolean->string (first item)) 12 "black"))
                                (else (text (first item) 12 "black")))
                           (third item) (fourth item) img))
               (empty-scene 400 400) (world-falling-items w)))))]))

;; Start the game
(big-bang initial-world
          (on-tick world-tick)
          (on-key handle-key)
          (on-mouse handle-mouse)
          (to-draw draw-world))
