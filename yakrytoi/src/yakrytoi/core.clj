;; Project: yakrytoi
;; Лабораторная работа по функциональному программированию (Clojure)
;; Темы: рекурсия, хвостовая рекурсия, ленивые последовательности, факториал, простые числа
;;
;; Инструкция:
;; 1) Создай проект: lein new app yakrytoi
;; 2) Замени содержимое src/yakrytoi/core.clj этим файлом
;; 3) Запусти: lein run

(ns yakrytoi.core
  (:gen-class)
  (:require [clojure.test :refer :all]))

;; ------------------------------------------------------------
;; ВСПОМОГАТЕЛЬНЫЕ ФУНКЦИИ
;; ------------------------------------------------------------

(defn digits
  "Возвращает последовательность цифр числа n (поддерживает любые типы: Long, BigInt, BigInteger)."
  [n]
  (->> (str n)
       (map #(Character/digit ^char % 10))))

;; ------------------------------------------------------------
;; ПРОБЛЕМА 10 — Сумма простых чисел ниже N
;; ------------------------------------------------------------

(defn is-prime?
  "Проверка на простоту (наивный способ, деление до sqrt(n))."
  [n]
  (cond
    (< n 2) false
    (= n 2) true
    (even? n) false
    :else
    (let [limit (long (Math/floor (Math/sqrt n)))]
      (loop [d 3]
        (cond
          (> d limit) true
          (zero? (mod n d)) false
          :else (recur (+ d 2)))))))

(defn sum-primes-below-tailrec
  "Сумма простых чисел ниже limit (через хвостовую рекурсию)."
  [limit]
  (loop [n 2 acc 0]
    (if (>= n limit)
      acc
      (recur (inc n) (if (is-prime? n) (+ acc n) acc)))))

(defn sieve-primes-up-to
  "Реализация решета Эратосфена."
  [n]
  (when (>= n 2)
    (let [limit (int n)
          sieve (boolean-array (inc limit))]
      (dorun
       (for [p (range 2 (inc (Math/floor (Math/sqrt limit))))]
         (when (not (aget sieve p))
           (let [step p]
             (loop [m (* p p)]
               (when (<= m limit)
                 (aset sieve m true)
                 (recur (+ m step))))))))
      (->> (range 2 (inc limit))
           (filter (fn [i] (not (aget sieve i))))
           vec))))

(defn sum-primes-below-sieve
  "Сумма простых чисел ниже limit с помощью решета Эратосфена."
  [limit]
  (if (< limit 2)
    0
    (reduce + (sieve-primes-up-to (dec limit)))))

;; ------------------------------------------------------------
;; ПРОБЛЕМА 20 — Сумма цифр факториала N
;; ------------------------------------------------------------

(defn factorial-tailrec
  "Факториал с хвостовой рекурсией."
  [n]
  (loop [i n acc 1N]
    (if (<= i 1)
      acc
      (recur (dec i) (* acc i)))))

(defn sum-digits-factorial-tailrec
  "Сумма цифр факториала числа n."
  [n]
  (->> (factorial-tailrec n)
       digits
       (reduce +)))

;; ------------------------------------------------------------
;; ТЕСТЫ
;; ------------------------------------------------------------

(deftest problem-10-basic
  (is (= 17 (sum-primes-below-tailrec 10)))
  (is (= 17 (sum-primes-below-sieve 10))))

(deftest problem-10-known-answer
  (is (= 142913828922 (sum-primes-below-sieve 2000000))))

(deftest problem-20-basic
  (is (= 27 (sum-digits-factorial-tailrec 10)))
  (is (= 648 (sum-digits-factorial-tailrec 100))))

;; ------------------------------------------------------------
;; ТОЧКА ВХОДА
;; ------------------------------------------------------------

(defn -main [& args]
  (println "---- Лабораторная работа: Функциональное программирование (Clojure) ----")
  (println "Problem 10: Sum of primes below 10 =" (sum-primes-below-tailrec 10))
  (println "Problem 10: Sum of primes below 2_000_000 =" (sum-primes-below-sieve 2000000))
  (println "Problem 20: Sum of digits of 100! =" (sum-digits-factorial-tailrec 100))
  (println "---- Done ----"))
