; A named let is a loop: calls in tail position run in constant space.
(let loop ((i 0) (sum 0))
  (if (eq? i 1000000)
      sum
      (loop (+ i 1) (+ sum i))))
