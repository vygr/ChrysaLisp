;;;;;;;;;;;;
; map object
;;;;;;;;;;;;

(defclass Map () :nil
	; (Map) -> map
	(defabstractmethod :find (key))
	; (. map :find key) -> :nil | val
	(defabstractmethod :insert (key val))
	; (. map :insert key val) -> map
	(defabstractmethod :erase (key))
	; (. map :erase key) -> map
	(defabstractmethod :each (fnc))
	; (. map :each lambda) -> map
	(defabstractmethod :some (fnc))
	; (. map :some lambda) -> :nil | val
	(defabstractmethod :tolist ())
	; (. map :tolist) -> list
	(defabstractmethod :copy ())
	; (. map :copy) -> map
	(defabstractmethod :deep_copy ())
	; (. map :deep_copy) -> map
	(defabstractmethod :empty (&optional count))
	; (. map :empty [count]) -> map | :t | :nil
	(defabstractmethod :move ())
	; (. map :move) -> map
	(defabstractmethod :resize (num_buckets))
	; (. map :resize num_buckets) -> map
	(defabstractmethod :empty? ())
	; (. map :empty?) -> :t | :nil
	(defabstractmethod :size ())
	; (. map :size) -> size
	(defabstractmethod :update (key func))
	; (. map :update key lambda) -> val
	(defabstractmethod :memoize (key func))
	; (. map :memoize key lambda) -> val

	(defmethod :drop (fnc)
		; (. map :drop lambda) -> (key ...)
		;every entry (lambda key val) is not :nil of let go of, and their keys
		(defq dropped (list))
		(. this :each (# (if (fnc %0 %1) (push dropped %0))))
		(each (# (. this :erase %0)) dropped)
		dropped)
)
