(report-header "Docs: going from document to document, back and forward, by a link and the tree, with no page drawn")
;ui.inc is a part of the app: the window its widgets are of, and what draws
;a page, here one that keeps which it was asked for
(import "usr/env.inc")
(import "gui/lisp.inc")
(import "apps/desktop/docs/widgets.inc")
(defq +doc_root "docs" +doc_types ''(".md") du_drawn (list))
(defun populate-page (file) (push du_drawn file))
(import "apps/desktop/docs/ui.inc")

;a tree of four documents, and a user who is on the first
(each (# (. *file_selector* :add_route %0)) '("docs/a.md" "docs/b.md" "docs/more/c.md" "docs/d.md"))
(defq *current_file* "docs/a.md" *history* (list "docs/a.md") *history_idx* 0 *running* :t *msg* :nil)
(defun du-went (action)
	; (du-went action) -> file
	(action)
	*current_file*)

(assert-list-eq "nowhere to go back to, nor on, at the start" '("docs/a.md" "docs/a.md")
	(map (# (du-went %0)) (list action-back action-forward)))
(each (const show-file) '("docs/b.md" "docs/more/c.md"))
(assert-list-eq "back the way it came, and no further than the start, and on again" '("docs/b.md" "docs/a.md" "docs/a.md" "docs/b.md")
	(map (# (du-went %0)) (list action-back action-back action-back action-forward)))
(show-file "docs/b.md")
(assert-eq "going to the one it is on is no move, what is ahead is still there" "docs/more/c.md" (du-went action-forward))
(action-back)
(show-file "docs/d.md")
(assert-list-eq "going elsewhere forgets what was ahead, where it has been is the way there, the page drawn is of where it is, and the tree shows that one"
	'("docs/d.md" ("docs/a.md" "docs/b.md" "docs/d.md") "docs/d.md" "docs/d.md")
	(list (du-went action-forward) *history* (last du_drawn) (. *file_selector* :get_route (get :selected_node *file_selector*))))

;an action of a view of the window: a link of the page, a name of the tree
(defun du-press (event view)
	; (du-press event view) -> file
	(setq *msg* (action-msg event (. view :get_id)))
	(if (= event +event_link) (action-link) (action-file-leaf-action))
	*current_file*)
;the window has the one child, so the link goes in the flow of it
(. *doc_flow* :add_child (defq du_link (Link)))
(defun du-link (target)
	(def du_link :link target)
	(du-press +event_link du_link))
(assert-list-eq "a link is from the folder of the document it is in, and up out of it, with a place in the page" '("docs/more/c.md" "docs/b.md")
	(map (const du-link) '("more/c.md" "../b.md#a-heading")))
(defq du_n (length du_drawn))
(assert-list-eq "one to the web, a picture or no document there is, is not followed, nor one to this page drawn again, and none of those drew a page" (list "docs/b.md" "docs/b.md" "docs/b.md" "docs/b.md" du_n)
	(push (map (const du-link) '("https://a.org/a.md" "a.png" "gone.md" "b.md")) (length du_drawn)))
(assert-eq "a name of the tree goes to it" "docs/more/c.md"
	(du-press +event_file_leaf_action (. *file_selector* :find_node "docs/more/c.md")))

;bigger and smaller, to a most and a least, each drawn again
(def *window* :zoom 1.25)
(defq du_n (length du_drawn))
(times 5 (action-scale-up))
(defq du_big (list (get :zoom *window*) (- (length du_drawn) du_n)))
(times 9 (action-scale-down))
(assert-list-eq "half as big again at the most, drawn as often as it grew, and three quarters at the least" '((1.5 2) 0.75) (list du_big (get :zoom *window*)))
(action-close)
(assert-eq "closed, it runs no more" :nil *running*)
