#lang racket/gui

;; 五子棋游戏 - 现代化界面版本

(require racket/class racket/draw racket/gui/base)

;; 游戏常量
(define BOARD-SIZE 15)
(define CELL-SIZE 40)
(define BOARD-WIDTH (* BOARD-SIZE CELL-SIZE))
(define BOARD-HEIGHT (* BOARD-SIZE CELL-SIZE))
(define STONE-RADIUS 16)

;; 颜色定义
(define BOARD-COLOR (make-color 222 184 135))
(define LINE-COLOR (make-color 139 69 19))
(define BLACK-STONE (make-color 30 30 30))
(define WHITE-STONE (make-color 245 245 245))
(define HIGHLIGHT-COLOR (make-color 255 215 0))

;; 游戏状态
(define current-player 'black)
(define game-board (make-vector (* BOARD-SIZE BOARD-SIZE) 'empty))
(define game-over? #f)
(define winner 'none)
(define last-move #f)

;; 辅助函数
(define (pos->index row col)
  (+ (* row BOARD-SIZE) col))

(define (get-stone row col)
  (if (and (>= row 0) (< row BOARD-SIZE) (>= col 0) (< col BOARD-SIZE))
      (vector-ref game-board (pos->index row col))
      'out-of-bounds))

(define (set-stone! row col player)
  (when (and (>= row 0) (< row BOARD-SIZE) (>= col 0) (< col BOARD-SIZE))
    (vector-set! game-board (pos->index row col) player)))

;; 检查获胜
(define (check-win row col player)
  (define directions '((0 1) (1 0) (1 1) (1 -1)))
  
  (define (count-direction dr dc)
    (define (count-stones r c dr dc)
      (if (eq? (get-stone r c) player)
          (+ 1 (count-stones (+ r dr) (+ c dc) dr dc))
          0))
    (+ (count-stones (+ row dr) (+ col dc) dr dc)
       (count-stones (- row dr) (- col dc) (- dr) (- dc))))
  
  (ormap (lambda (dir)
           (>= (+ 1 (count-direction (car dir) (cadr dir))) 5))
         directions))

;; 重置游戏
(define (reset-game!)
  (set! current-player 'black)
  (set! game-over? #f)
  (set! winner 'none)
  (set! last-move #f)
  (vector-fill! game-board 'empty))

;; 下棋
(define (make-move row col)
  (cond
    [game-over? #f]
    [(not (eq? (get-stone row col) 'empty)) #f]
    [else
     (set-stone! row col current-player)
     (set! last-move (cons row col))
     (when (check-win row col current-player)
       (set! game-over? #t)
       (set! winner current-player))
     (set! current-player (if (eq? current-player 'black) 'white 'black))
     #t]))

;; 前向声明
(define canvas #f)
(define status-bar #f)

;; 画布类
(define gomoku-canvas%
  (class canvas%
    (super-new)
    
    (define/private (draw-board dc)
      (send dc set-brush (new brush% [color BOARD-COLOR]))
      (send dc draw-rectangle 0 0 BOARD-WIDTH BOARD-HEIGHT)
      
      (send dc set-pen (new pen% [color LINE-COLOR] [width 2]))
      (for ([i (in-range BOARD-SIZE)])
        (define pos (* i CELL-SIZE))
        (send dc draw-line pos 0 pos BOARD-HEIGHT)
        (send dc draw-line 0 pos BOARD-WIDTH pos))
      
      (send dc set-brush (new brush% [color LINE-COLOR]))
      (define stars '((3 3) (3 11) (7 7) (11 3) (11 11)))
      (for ([pos stars])
        (define x (* (cadr pos) CELL-SIZE))
        (define y (* (car pos) CELL-SIZE))
        (send dc draw-ellipse (- x 3) (- y 3) 6 6)))
    
    (define/private (draw-stones dc)
      (for ([i (in-range BOARD-SIZE)])
        (for ([j (in-range BOARD-SIZE)])
          (define stone (get-stone i j))
          (unless (eq? stone 'empty)
            (define x (* j CELL-SIZE))
            (define y (* i CELL-SIZE))
            (define color (if (eq? stone 'black) BLACK-STONE WHITE-STONE))
            
            (send dc set-brush (new brush% [color color]))
            (send dc set-pen (new pen% [color (make-color 100 100 100)] [width 1]))
            (send dc draw-ellipse (- x STONE-RADIUS) (- y STONE-RADIUS) 
                  (* 2 STONE-RADIUS) (* 2 STONE-RADIUS))
            
            (when (and last-move (= i (car last-move)) (= j (cdr last-move)))
              (send dc set-pen (new pen% [color HIGHLIGHT-COLOR] [width 3]))
              (send dc draw-ellipse (- x STONE-RADIUS -3) (- y STONE-RADIUS -3) 
                    (* 2 (- STONE-RADIUS 3)) (* 2 (- STONE-RADIUS 3))))))))
    
    (define/override (on-paint)
      (define dc (send this get-dc))
      (draw-board dc)
      (draw-stones dc))
    
    (define/override (on-event event)
      (when (send event button-down? 'left)
        (define x (send event get-x))
        (define y (send event get-y))
        (define col (round (/ x CELL-SIZE)))
        (define row (round (/ y CELL-SIZE)))
        (when (and (>= row 0) (< row BOARD-SIZE) (>= col 0) (< col BOARD-SIZE))
          (when (make-move row col)
            (send this refresh)
            (when status-bar
              (send status-bar set-label 
                    (cond
                      [game-over? (format "游戏结束！~a获胜！" 
                                        (if (eq? winner 'black) "黑方" "白方"))]
                      [else (format "当前玩家：~a" 
                                  (if (eq? current-player 'black) "黑方" "白方"))])))))))))

;; 创建界面
(define frame (new frame% 
                   [label "五子棋游戏 - Racket版"]
                   [width (+ BOARD-WIDTH 50)]
                   [height (+ BOARD-HEIGHT 120)]))

(define main-panel (new vertical-panel% [parent frame]))

(define toolbar (new horizontal-panel% 
                     [parent main-panel]
                     [stretchable-height #f]))

(set! canvas (new gomoku-canvas% 
                  [parent main-panel]
                  [min-width BOARD-WIDTH]
                  [min-height BOARD-HEIGHT]))

(set! status-bar (new message% 
                      [label "当前玩家：黑方"]
                      [parent main-panel]
                      [stretchable-height #f]))

;; 按钮
(define new-game-button 
  (new button% 
       [label "新游戏"]
       [parent toolbar]
       [callback (lambda (button event)
                   (reset-game!)
                   (send canvas refresh)
                   (send status-bar set-label "当前玩家：黑方"))]))

(define undo-button 
  (new button% 
       [label "悔棋"]
       [parent toolbar]
       [callback (lambda (button event)
                   (when (and last-move (not game-over?))
                     (set-stone! (car last-move) (cdr last-move) 'empty)
                     (set! current-player (if (eq? current-player 'black) 'white 'black))
                     (set! last-move #f)
                     (send canvas refresh)
                     (send status-bar set-label 
                           (format "当前玩家：~a" 
                                 (if (eq? current-player 'black) "黑方" "白方")))))]))

;; AI功能
(define (ai-move)
  (define empty-positions 
    (for*/list ([i (in-range BOARD-SIZE)]
                [j (in-range BOARD-SIZE)]
                #:when (eq? (get-stone i j) 'empty))
      (cons i j)))
  
  (when (and (not (null? empty-positions)) (not game-over?))
    (define pos (list-ref empty-positions (random (length empty-positions))))
    (make-move (car pos) (cdr pos))
    (send canvas refresh)
    (send status-bar set-label 
          (cond
            [game-over? (format "游戏结束！~a获胜！" 
                              (if (eq? winner 'black) "黑方" "白方"))]
            [else (format "当前玩家：~a" 
                        (if (eq? current-player 'black) "黑方" "白方"))]))))

(define ai-button 
  (new button% 
       [label "AI下棋"]
       [parent toolbar]
       [callback (lambda (button event) (ai-move))]))

;; 显示窗口
(send frame show #t)

;; 初始化
(reset-game!)