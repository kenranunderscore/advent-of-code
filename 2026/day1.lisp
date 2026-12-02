(let* ((input (uiop:read-file-lines "inputs/01"))
       (ids (mapcar #'parse-integer input))
       (groups (sort (group-by:group-by ids :key #'identity :value #'identity)
                     (lambda (g1 g2) (> (length g1) (length g2)))))
       (groups-reversed (reverse groups)))
  (format t "first part: ~S~%"
          (* (caar groups)
             (caadr groups)
             (caaddr groups)))
  (format t "second part: ~S~%"
          (* (caar groups-reversed)
             (caadr groups-reversed)
             (caaddr groups-reversed))))
