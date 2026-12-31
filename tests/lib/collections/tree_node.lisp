(report-header "System: Tree-node, a tree of objects")

(import "lib/collections/tree_node.inc")

(defun tn-name (node) (if node (. node :get_name)))
(defun tn-names (nodes) (map (const tn-name) nodes))
(defq tn_top (Tree-node "top") tn_a (Tree-node "a") tn_b (Tree-node "b") tn_c (Tree-node "a2"))
(.-> tn_top (:add_node tn_a) (:add_node tn_b))
(. tn_a :add_node tn_c)
(assert-list-eq "children in the order added, a child's parent, the root of a grandchild and of the root" '(("a" "b") "top" "top" "top")
	(list (tn-names (. tn_top :children)) (tn-name (. tn_a :get_parent)) (tn-name (. tn_c :root)) (tn-name (. tn_top :root))))
(assert-list-eq "found by the start of a name, in walk order" '("a" "a2") (tn-names (. tn_top :find_nodes "a")))

;the walk goes in to each node and out of it, in and out balanced
(defq tn_said (list))
(. tn_top :walk_nodes
	(lambda (node children) (push tn_said (cat "+" (. node :get_name))) :nil)
	(lambda (node children) (push tn_said (cat "-" (. node :get_name)))))
(assert-list-eq "a walk in and out" '("+top" "+a" "+a2" "-a2" "-a" "+b" "-b" "-top") tn_said)
;one that says :t is not stepped into
(setq tn_said (list))
(. tn_top :walk_nodes
	(lambda (node children) (push tn_said (. node :get_name)) (eql (. node :get_name) "a"))
	(lambda (node children)))
(assert-list-eq "not stepped into" '("top" "a" "b") tn_said)
;each node, a parent before its children, they in order. The function is
;called back in the caller's environment: a name of the caller's it uses is
;the caller's, not one of the walk's own, node say
(defun tn-tag-all (top node)
	(defq tags (list))
	(. top :each_node (lambda (n) (push tags (list (. n :get_name) node))))
	tags)
(assert-list-eq "each node in walk order, the caller's names seen" '(("top" :mine) ("a" :mine) ("a2" :mine) ("b" :mine)) (tn-tag-all tn_top :mine))

;added to another, it leaves the one it was in
(. tn_b :add_node tn_c)
(assert-list-eq "moved, out of the old parent and in the new" '(() ("a2") "b")
	(list (tn-names (. tn_a :children)) (tn-names (. tn_b :children)) (tn-name (. tn_c :get_parent))))
(. tn_c :sub_node)
(assert-list-eq "taken out, no parent and not a child, and again does nothing" '(:nil () "a2")
	(list (. tn_c :get_parent) (. tn_b :children) (tn-name (. tn_c :sub_node))))

;its children set whole, each given this as its parent, those it had let go
(. tn_top :set_children (list tn_c))
(assert-list-eq "set, the new, its parent, and those it had have none" '(("a2") "top" :nil)
	(list (tn-names (. tn_top :children)) (tn-name (. tn_c :get_parent)) (. tn_a :get_parent)))
