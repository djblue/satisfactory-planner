(ns portal.user
  (:require [satisfactory-planner.core :as core]
            [portal.ui.api :as p]))

(p/register-viewer! core/viewer)