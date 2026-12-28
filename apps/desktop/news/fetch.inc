;the stories and what is said of them, as a mirror of Hacker News gives them

(import "lib/net/json_get.inc")

(defq +news_site "http://node-hnapi.herokuapp.com/")

(defun news-feed (category)
	; (news-feed category) -> :nil | (:feed category ((id title points user time_ago comments_count url domain) ...))
	(when (defq json (json-get (cat +news_site
			(if (find category '("newest" "show" "ask" "jobs")) category "news"))))
		(list :feed category (map (lambda (item)
				(list (ifn (pfind item :id) 0) (ifn (pfind item :title) "Untitled")
					(ifn (pfind item :points) 0) (ifn (pfind item :user) "anon")
					(ifn (pfind item :time_ago) "") (ifn (pfind item :comments_count) 0)
					(ifn (pfind item :url) "") (ifn (pfind item :domain) ""))) json))))

(defun news-item (item_id)
	; (news-item item_id) -> :nil | (:item item_id content ((user time_ago content) ...))
	(when (defq json (json-get (cat +news_site "item/" (str item_id))))
		(list :item item_id (ifn (pfind json :content) "") (map (lambda (c)
				(list (ifn (pfind c :user) "anon") (ifn (pfind c :time_ago) "") (ifn (pfind c :content) "")))
			(ifn (pfind json :comments) (list))))))
