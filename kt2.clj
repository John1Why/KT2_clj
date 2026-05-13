;; Пространство имён:
(require '[clojure.math :as math])





;; Проверки типов:
(defn point? [x]
  (and (fn? x)
       (try
         (let [result (x identity)]  
           (number? result))
         (catch Exception _ false))))

(defn angle? [x]
  (and (fn? x)
       (try
         (let [result (x identity)]
           (number? result))
         (catch Exception _ false))))

(defn position? [x]
  (and (fn? x)
       (try
         (let [result (x identity)]
           (and (vector? result)
                (= (count result) 2)
                (point? (first result))
                (point? (second result))))
         (catch Exception _ false))))

(defn carriage-state? [x]
  (and (fn? x)
       (try
         (let [result (x identity)]
           (or (= result "UP") (= result "DOWN")))
         (catch Exception _ false))))


(defn line-color? [x]
  (and (fn? x)
       (try
         (let [result (x identity)]
           (or (= result "BLACK") (= result "RED") (= result "GREEN")))
         (catch Exception _ false))))






;; ___ТИПЫ___

(defn point [number] 
    (if (number? number)
        (fn [message] (message number))
        (throw (Exception. "!!!Данный тип ожидает число!!!"))
))
;; Пример ввода переменной типа point: (def p1 (point 10))

(defn Distance [number] 
    (if (number? number)
        (fn [message] (message number))
        (throw (Exception. "!!!Данный тип ожидает число!!!"))
))

(defn Angle [number] 
    (if (number? number)
        (fn [message] (message number))
        (throw (Exception. "!!!Данный тип ожидает число!!!"))
))

(defn Position [x y] 
    (if (and (point? x) (point? y))
    (fn [message] (message [x y]))
    (throw (Exception. "!!!Данный тип ожидает 2 значения типа point!!!"))
))


(defn CarriageState [str]
    (if (or (= str "UP") (= str "DOWN"))
        (fn [message] (message str))
        (throw (Exception. "!!!Данный тип ожидает ЛИБО ''UP'', ЛИБО ''DOWN''!!!"))
))

(defn LineColor [str]
    (if (or (= str "BLACK") (= str "RED") (= str "GREEN"))
        (fn [message] (message str))
        (throw (Exception. "!!!Данный тип ожидает ЛИБО ''BLACK'', ЛИБО ''RED'', ЛИБО ''GREEN'' !!!"))
))

(defn PlotterState [position-a angle-a color-a carriageState-a]
    (if (and (position? position-a) (angle? angle-a) (line-color? color-a) (carriage-state? carriageState-a))
        (fn [message] (message [position-a angle-a color-a carriageState-a]))
        (throw (Exception. "!!!Данный тип ожидает типы: position, angle, line-color, carriage-state !!!"))
    )

)





;; ___Получение данных из типов___

(defn get-point [a-point] (a-point (fn [number] number)))
;; Пример получения данных из переменной: (get-point p1) 
(defn get-Distance [a-Distance] (a-Distance (fn [number] number)))
(defn get-Angle [a-Angle] (a-Angle (fn [number] number)))
(defn get-Position-x [a-Position] ((first (a-Position identity)) identity))
(defn get-Position-y [a-Position] ((second (a-Position identity)) identity))
(defn get-Position [a-Position] (list (get-Position-x a-Position) (get-Position-y a-Position)))
(defn get-CarriageState [a-CarriageState] (a-CarriageState (fn [str] str)))
(defn get-LineColor [a-LineColor] (a-LineColor (fn [str] str)))
(defn get-PlotterState-position [a-PlotterState] (first (a-PlotterState identity)))
(defn get-PlotterState-angle [a-PlotterState] (second (a-PlotterState identity)))
(defn get-PlotterState-color [a-PlotterState] (nth (a-PlotterState identity) 2))
(defn get-PlotterState-carriageState [a-PlotterState] (nth (a-PlotterState identity) 3))
(defn get-PlotterState [a-PlotterState]
  (list (get-Position (get-PlotterState-position a-PlotterState))
        (get-Angle (get-PlotterState-angle a-PlotterState))
        (get-LineColor (get-PlotterState-color a-PlotterState))
        (get-CarriageState (get-PlotterState-carriageState a-PlotterState))))





;; Функции плотера:
(defn drawLine [from to color] (str "...Чертим линию из (" (get-Position-x from) "," (get-Position-y from) ") в (" (get-Position-x to) "," (get-Position-y to) ") используя " (get-LineColor color) "цвет."))


(defn calcNewPosition [distance angle current]
  (let [angle_in_rads (* (get-Angle angle) (/ math/PI 180.0) 1.0)
        x (+ (get-Position-x current) (* (get-Distance distance) (Math/cos angle_in_rads)))
        y (+ (get-Position-y current) (* (get-Distance distance) (Math/sin angle_in_rads)))]
    (Position (point x) (point y))))


;; (defn move [distance state] (
;;   let [newPosition (calcNewPosition (get-Distance distance) (get-PlotterState-angle state) (get-PlotterState-position state))]
;;   (if (and (= (get-CarriageState state) "DOWN") (carriage-state? state))
;;     (drawLine (get-PlotterState-position state) newPosition (get-PlotterState-color state))
;;     (str "Передвигаем на " (get-Distance distance) "от точки"(get-PlotterState-position state) )
;;   )
;; ))


(defn move [distance state]
  (let [new-position (calcNewPosition distance (get-PlotterState-angle state) (get-PlotterState-position state))]
    (if (= (get-CarriageState (get-PlotterState-carriageState state)) "DOWN")
      (do
        (println (drawLine (get-PlotterState-position state) new-position (get-PlotterState-color state)))
        (PlotterState new-position (get-PlotterState-angle state) (get-PlotterState-color state) (get-PlotterState-carriageState state)))
      (do
        (println (str "Передвигаем на " (get-Distance distance) " от точки (" (get-Position-x (get-PlotterState-position state)) "," (get-Position-y (get-PlotterState-position state)) ")"))
        (PlotterState new-position (get-PlotterState-angle state) (get-PlotterState-color state) (get-PlotterState-carriageState state))))))


(defn turn [angle state]
  (let [new-angle (mod (+ (get-Angle (get-PlotterState-angle state)) (get-Angle angle)) 360.0)]
    (println (str "Поворачиваем на " (get-Angle angle) " градусов"))
    (PlotterState (get-PlotterState-position state) (Angle new-angle) (get-PlotterState-color state) (get-PlotterState-carriageState state))))


(defn carriageUp [state]
  (println "Поднимаем каретку")
  (PlotterState (get-PlotterState-position state) (get-PlotterState-angle state) (get-PlotterState-color state) (CarriageState "UP")))


(defn carriageDown [state]
  (println "Опускаем каретку")
  (PlotterState (get-PlotterState-position state) (get-PlotterState-angle state) (get-PlotterState-color state) (CarriageState "DOWN")))


(defn setColor [color state]
  (println (str "Устанавливаем " (get-LineColor color) " цвет линии."))
  (PlotterState (get-PlotterState-position state) (get-PlotterState-angle state) color (get-PlotterState-carriageState state)))


(defn setPosition [position state]
  (println (str "Устанавливаем позицию каретки в (" (get-Position-x position) "," (get-Position-y position) ")."))
  (PlotterState position (get-PlotterState-angle state) (get-PlotterState-color state) (get-PlotterState-carriageState state)))


(defn drawTriangle [size state]
  (let [state (carriageDown state)]
    (loop [i 0 state state]
      (if (< i 3)
        (recur (inc i) (turn (Angle 120.0) (move (Distance size) state)))
        (carriageUp state)))))


(defn drawSquare [size state]
  (let [state (carriageDown state)]
    (loop [i 0 state state]
      (if (< i 4)
        (recur (inc i) (turn (Angle 90.0) (move (Distance size) state)))
        (carriageUp state)))))


(defn initializePlotterState [position angle color carriage-state]
  (PlotterState position angle color carriage-state))

;; Итог:
(def init-position (Position (point 0.0) (point 0.0)))
(def init-angle (Angle 0.0))
(def init-color (LineColor "BLACK"))
(def init-carriage-state (CarriageState "UP"))

(def plotter-state (initializePlotterState init-position init-angle init-color init-carriage-state))
(def plotter-state (drawTriangle 100.0 plotter-state))
(println (get-PlotterState plotter-state))
(def new-position (Position (point 10.0) (point 10.0)))
(def plotter-state (setPosition new-position plotter-state))
(println (get-PlotterState plotter-state))
(def plotter-state (setColor (LineColor "RED") plotter-state))
(println (get-PlotterState plotter-state))
(def plotter-state (drawSquare 80.0 plotter-state))
(println (get-PlotterState plotter-state))


;; ___Для тестов___
;; Для быстрого ввода данных:
;; (def point-test-1 (point 10))
;; (def point-test-2 (point 10))
;; (def distance-test (Distance 20))
;; (def angle-test (Angle 30))
;; (def position-test (Position point-test-1 point-test-2))
;; (def carriageState-test (CarriageState "UP"))
;; (def LineColor-test (LineColor "BLACK"))
;; (def PlotterState-test (PlotterState position-test angle-test LineColor-test carriageState-test))


;; ;; для проверки функции drawLine
;; (def from-x (point 10))
;; (def from-y (point 10))
;; (def to-x (point 10))
;; (def to-y (point 10))


;; (def from (Position from-x from-y))
;; (def to (Position to-x to-y))

;; (def color (LineColor "BLACK"))



;; ;; для проверки функции calcNewPosition
;; (def distance (Distance 50))
;; (def angle (Angle 45) )
;; (def Position-x (point 100))
;; (def Position-y (point 200))
;; (def current (Position Position-x Position-y) )

;; (calcNewPosition distance angle current)




;;Для проверки move состоянии UP:
;; (def Position-x-move (point 0))
;; (def Position-y-move (point 0))
;; (def Position-move (Position Position-x-move Position-y-move))
;; (def angle-move (Angle 0))
;; (def line-color-move (LineColor "BLACK"))
;; (def carriage-state-move (CarriageState "UP"))
;; (def state-move (PlotterState Position-move angle-move line-color-move carriage-state-move))
;; (def distance-move (Distance 100))

;; (def new-state-move (move distance-move state-move))
;; (println "Новое состояние:" (get-PlotterState new-state-move))


;; для проверки move состояние Down
;; (def Position-x-down (point 0))
;; (def Position-y-down (point 0))
;; (def Position-down (Position Position-x-down Position-y-down))
;; (def angle-down (Angle 0))
;; (def line-color-down (LineColor "BLACK"))
;; (def carriage-state-down (CarriageState "UP"))
;; (def state-down (PlotterState Position-down angle-down line-color-down carriage-state-down))


;; (def new-state-down (carriageDown state-down))
;; (println "Новое состояние:" (get-PlotterState new-state-down))




;; для проверки setColor
;; (def Position-x-color (point 0))
;; (def Position-y-color (point 0))
;; (def Position-color (Position Position-x-color Position-y-color))
;; (def angle-color (Angle 0))
;; (def line-color-color (LineColor "BLACK"))
;; (def carriage-state-color (CarriageState "UP"))
;; (def state-color (PlotterState Position-color angle-color line-color-color carriage-state-color))
;; (def new-color (LineColor "RED"))


;; (def new-state-color (setColor new-color state-color))
;; (println "Новое состояние:" (get-PlotterState new-state-color))


;; для проверки setPosition
;; (def Position-x-pos (point 0))
;; (def Position-y-pos (point 0))
;; (def Position-pos (Position Position-x-pos Position-y-pos))
;; (def angle-pos (Angle 0))
;; (def line-color-pos (LineColor "BLACK"))
;; (def carriage-state-pos (CarriageState "UP"))
;; (def state-pos (PlotterState Position-pos angle-pos line-color-pos carriage-state-pos))
;; (def new-position (Position (point 50) (point 50)))

;; (def new-state-pos (setPosition new-position state-pos))
;; (println "Новое состояние:" (get-PlotterState new-state-pos))


;; для проверки drawTriangle
;; (def Position-x-triangle (point 0))
;; (def Position-y-triangle (point 0))
;; (def Position-triangle (Position Position-x-triangle Position-y-triangle))
;; (def angle-triangle (Angle 0))
;; (def line-color-triangle (LineColor "BLACK"))
;; (def carriage-state-triangle (CarriageState "UP"))
;; (def state-triangle (PlotterState Position-triangle angle-triangle line-color-triangle carriage-state-triangle))


;; (def new-state-triangle (drawTriangle 100 state-triangle))


;; для проверки drawSquare
;; (def Position-x-square (point 0))
;; (def Position-y-square (point 0))
;; (def Position-square (Position Position-x-square Position-y-square))
;; (def angle-square (Angle 0))
;; (def line-color-square (LineColor "RED"))
;; (def carriage-state-square (CarriageState "UP"))
;; (def state-square (PlotterState Position-square angle-square line-color-square carriage-state-square))

;; (def new-state-square (drawSquare 80 state-square))
