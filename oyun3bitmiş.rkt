;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-advanced-reader.ss" "lang")((modname oyun3bitmiş) (read-case-sensitive #t) (teachpacks ((lib "image.rkt" "teachpack" "2htdp") (lib "universe.rkt" "teachpack" "2htdp") (lib "batch-io.rkt" "teachpack" "2htdp"))) (htdp-settings #(#t constructor repeating-decimal #t #t none #f ((lib "image.rkt" "teachpack" "2htdp") (lib "universe.rkt" "teachpack" "2htdp") (lib "batch-io.rkt" "teachpack" "2htdp")) #f)))


;; Sabitler
(define WIDTH 500)
(define HEIGHT 500)
(define PLAYER-SIZE 20)
(define TARGET-SIZE 30)
(define INITIAL-SCORE 0)
(define LEADERBOARD-FILE "leaderboard2.txt")

;; Dünya yapısı
(define-struct world (player-x player-y targets current-answer sequence score remaining-questions game-over? show-leaderboard?))

;; Rastgele işlem oluşturma
(define (generate-question)
  (let* ([operators '(+ - * /)] ; Desteklenen işlemler
         [random-op (list-ref operators (random (length operators)))] ; Rastgele bir işlem seç
         [num1 (random 1 10)] ; Rastgele 1-10 arasında birinci sayı
         [num2 (random 1 10)]) ; Rastgele 1-10 arasında ikinci sayı
    (list "(" random-op num1 num2 ")" )))

;; Rastgele hedeflerin oluşturulması
(define (generate-targets question)
  ;; Soru içeriğini hedefler olarak kullan
  (map (lambda (item)
         (list item (random 50 (- WIDTH 50)) (random 50 (- HEIGHT 50))))
       question))


;; Oyuncunun bir hedefe temas edip etmediğini kontrol etme
(define (check-collision player-x player-y target)
  (and (list? target) ;; Hedefin bir liste olduğundan emin olun
       (= (length target) 3) ;; Hedefin tam olarak 3 eleman içerdiğinden emin olun
       (< (distance player-x player-y (second target) (third target)) (+ PLAYER-SIZE (/ TARGET-SIZE 2)))))

;; İki nokta arasındaki mesafe
(define (distance x1 y1 x2 y2)
  (sqrt (+ (sqr (- x1 x2)) (sqr (- y1 y2)))))

;; Listedeki ilk çarpışan hedefi bulma
(define (find-hit-target player-x player-y targets)
  (cond
    [(null? targets) #f] ; Liste boşsa hedef yok
    [(and (list? (first targets)) (check-collision player-x player-y (first targets))) (first targets)] ; Çarpışan hedef bulundu
    [else (find-hit-target player-x player-y (rest targets))])) ; Geri kalan hedeflerde arama

;; Skoru liderlik tablosuna yaz
(define (write-leaderboard score)
  (let ([current-content (if (file-exists? LEADERBOARD-FILE)
                              (read-file LEADERBOARD-FILE)
                              "")])
    (write-file LEADERBOARD-FILE
                (string-append current-content "Score: " (number->string score) "\n"))))


;; Dünya her tikte güncellenir
(define max-score 5) ;; Maksimum skor limiti

(define (world-tick w)
  (if (world-game-over? w)
      w ; Eğer oyun bitmişse dünya aynı kalır
      (let* ([player-x (world-player-x w)]
             [player-y (world-player-y w)]
             [targets (world-targets w)]
             [current-answer (world-current-answer w)]
             [sequence (world-sequence w)]
             [score (world-score w)]
             [remaining-questions (world-remaining-questions w)]
             [hit-target (find-hit-target player-x player-y targets)])
        (cond
          ;; Eğer bir hedefe temas edildiyse
          [(and (not (false? hit-target)) (list? hit-target))
           (if (equal? (first hit-target) (list-ref current-answer (length sequence))) ;; Doğru hedef
               (let ([next-sequence (append sequence (list (first hit-target)))])
                 (if (equal? next-sequence current-answer) ;; Tüm işlem tamamlandı mı?
                     (if (>= (+ score 1) max-score) ;; Maksimum skora ulaşıldı mı?
                         (begin
                           (write-leaderboard (+ score 1)) ;; Skoru yaz
                           (make-world player-x player-y '() '() '() (+ score 1) remaining-questions #t #f))
                         (if (null? remaining-questions) ;; Sorular bitti mi?
                             (begin
                               (write-leaderboard (+ score 1))
                               (make-world player-x player-y '() '() '() (+ score 1) remaining-questions #t #f))
                             ;; Sıradaki soruya geç
                             (make-world player-x player-y (generate-targets (car remaining-questions))
                                         (car remaining-questions) '() (+ score 1) (cdr remaining-questions) #f #f)))
                     (make-world player-x player-y (remove hit-target targets)
                                 current-answer next-sequence score remaining-questions #f #f)))
               ;; Yanlış hedefe temas edilirse oyun biter
               (begin
                 (write-leaderboard score)
                 (make-world player-x player-y targets current-answer sequence score remaining-questions #t #f)))]
          ;; Eğer çarpışma yoksa
          [else w]))))


;; Klavye girdilerini işleme
(define (handle-key w key)
  (let* ([player-x (world-player-x w)]
         [question (generate-question)])
             
  (if (world-game-over? w)
      (if (equal? key "r")
          ;; Oyunu yeniden başlat
          (make-world (/ WIDTH 2) (/ HEIGHT 2) (generate-targets question) question '() 0 (list (generate-question) (generate-question)) #f #f)
          w)
      (let ([player-x (world-player-x w)]
            [player-y (world-player-y w)])
        (cond
          [(equal? key "left") (make-world (max 0 (- player-x 10)) player-y (world-targets w) (world-current-answer w) (world-sequence w) (world-score w) (world-remaining-questions w) #f #f)]
          [(equal? key "right") (make-world (min WIDTH (+ player-x 10)) player-y (world-targets w) (world-current-answer w) (world-sequence w) (world-score w) (world-remaining-questions w) #f #f)]
          [(equal? key "up") (make-world player-x (max 0 (- player-y 10)) (world-targets w) (world-current-answer w) (world-sequence w) (world-score w) (world-remaining-questions w) #f #f)]
          [(equal? key "down") (make-world player-x (min HEIGHT (+ player-y 10)) (world-targets w) (world-current-answer w) (world-sequence w) (world-score w) (world-remaining-questions w) #f #f)]
          [else w])))))

;; Fare olaylarını işleme
(define (handle-mouse w x y event)
  (cond
    ;; Eğer "game-over" sahnesindeyse ve "Leaderboard" butonuna tıklandıysa
    [(and (equal? event "button-down")
          (world-game-over? w)
          (<= 150 x 350) ;; Butonun X koordinatları
          (<= 350 y 390)) ;; Butonun Y koordinatları
     (make-world (world-player-x w) (world-player-y w) (world-targets w) (world-current-answer w) (world-sequence w) (world-score w) (world-remaining-questions w) #t #t)]
    [else w]))

;; Dünya çizimi
(define (render-world w)
  (let* ([player (circle PLAYER-SIZE "solid" "red")]
         [scene (empty-scene WIDTH HEIGHT)]
         [question-text 
          (text (string-append "Soru: "
                               (apply string-append 
                                      (map (lambda (item) (format "~a " item)) (world-current-answer w))))
                18 "black")]
         [score-text (text (string-append "Score: " (number->string (world-score w))) 18 "green")]
         [game-over-text (if (world-game-over? w)
                             (text "GAME OVER! Press R to Restart." 24 "red")
                             empty-image)]
         [leaderboard-button (if (world-game-over? w)
                                 (place-image (text "Leaderboard" 16 "white")
                                              250 370
                                              (place-image (rectangle 200 40 "solid" "blue")
                                                           250 370
                                                           scene))
                                 scene)])
    (if (world-show-leaderboard? w)
        (place-image
         (text (read-file LEADERBOARD-FILE) 16 "black")
         (/ WIDTH 2) (/ HEIGHT 2) scene)
        (foldl (lambda (target img)
                 (let ([target-circle (circle TARGET-SIZE "solid" "blue")]
                       [target-text (text (format "~a" (first target)) 14 "white")])
                   (place-image target-text (second target) (third target)
                                (place-image target-circle (second target) (third target) img))))
               (place-image game-over-text (/ WIDTH 2) (/ HEIGHT 2)
                            (place-image question-text 150 20
                                         (place-image score-text 50 20
                                                      (place-image player (world-player-x w) (world-player-y w) leaderboard-button))))
               (world-targets w))))) 

;; Başlangıç dünyası
(define initial-world
  (let ([question (generate-question)])
    (make-world (/ WIDTH 2) (/ HEIGHT 2) (generate-targets question) question '() INITIAL-SCORE (list (generate-question) (generate-question)) #f #f)))

;; Oyunu başlat
(big-bang initial-world
          (on-tick world-tick)
          (on-key handle-key)
          (on-mouse handle-mouse)
          (to-draw render-world))




;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;               TESTS                   ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(check-expect (generate-question)
              (list "(" "+ 1 2" ")"))

(check-expect (generate-targets '(+ 1 2 3))
              (list (list '+ (random 50 (- WIDTH 50)) (random 50 (- HEIGHT 50)))
                    (list 1 (random 50 (- WIDTH 50)) (random 50 (- HEIGHT 50)))
                    (list 2 (random 50 (- WIDTH 50)) (random 50 (- HEIGHT 50)))
                    (list 3 (random 50 (- WIDTH 50)) (random 50 (- HEIGHT 50)))))

(define test-target '(+ 100 100))
(check-expect (check-collision 100 100 test-target) #true)

(check-expect (distance 0 0 3 4) 5)
(check-expect (distance 10 10 10 10)0)


(define game-over-world (make-world 100 100 '() '() '() 0 '() #true #false))


(check-expect (render-world (make-world 
                             250 250 
                             (list (list '+ 100 200) 
                                   (list '- 300 400)) 
                             '(+ 1 2) 
                             '() 
                             0 
                             '(+ 3 4) 
                             #false 
                             #false))
              (foldl (lambda (target img)
                       (let ([target-circle (circle TARGET-SIZE "solid" "blue")]
                             [target-text (text (format "~a" (first target)) 14 "white")])
                         (place-image target-text 
                                      (second target) 
                                      (third target) 
                                      (place-image target-circle 
                                                   (second target) 
                                                   (third target) 
                                                   img))))
                     (place-image 
                      (text "Soru: (+ 1 2)" 18 "black") 
                      150 20 
                      (place-image (text "Score: 0" 18 "green") 
                                   50 20 
                                   (place-image (circle PLAYER-SIZE "solid" "red") 
                                                250 250 
                                                (empty-scene WIDTH HEIGHT))))
                     (list (list '+ 100 200) 
                           (list '- 300 400))))
(check-expect (handle-mouse 
               (make-world 
                250 250 
                (list (list '+ 100 200) 
                      (list '- 300 400)) 
                '(+ 1 2) 
                '() 
                0 
                '(+ 3 4) 
                #true 
                #false) 
               200 360 
               "button-down")
              (make-world 
               250 250 
               (list (list '+ 100 200) 
                     (list '- 300 400)) 
               '(+ 1 2) 
               '() 
               0 
               '(+ 3 4) 
               #true 
               #true)) 


(check-expect (handle-key 
               (make-world 
                250 250 
                (list (list '+ 100 200) 
                      (list '- 300 400)) 
                '(+ 1 2) 
                '() 
                0 
                '(+ 3 4) 
                #false 
                #false) 
               "left")
              (make-world 
               240 250 
               (list (list '+ 100 200) 
                     (list '- 300 400)) 
               '(+ 1 2) 
               '() 
               0 
               '(+ 3 4) 
               #false 
               #false))

(check-expect (handle-key 
               (make-world 
                250 250 
                (list (list '+ 100 200) 
                      (list '- 300 400)) 
                '(+ 1 2) 
                '() 
                0 
                '(+ 3 4) 
                #true
                #false) 
               "r")
              (make-world 
               (/ WIDTH 2) (/ HEIGHT 2) 
               (generate-targets (generate-question)) 
               (generate-question) 
               '() 
               0 
               (list (generate-question) (generate-question)) 
               #false 
               #false))

(check-expect (world-tick 
               (make-world 
                250 250 
                (list (list '+ 100 200) 
                      (list '- 300 400)) 
                '(+ 1 2) 
                '() 
                0 
                '(+ 3 4) 
                #false 
                #false)) 
              (make-world 
               250 250 
               (list (list '+ 100 200) 
                     (list '- 300 400)) 
               '(+ 1 2) 
               '() 
               (/ 1 28) 
               '(+ 3 4) 
               #false 
               #false))