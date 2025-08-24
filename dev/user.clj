(ns user
  (:require
   [portal.api :as p]))

(p/start {:port 4444})

(.addShutdownHook (Runtime/getRuntime) (Thread. p/close))

(comment
  (p/open {:launcher :auto})
  (add-tap #'p/submit)
  (remove-tap #'p/submit)

  comment)