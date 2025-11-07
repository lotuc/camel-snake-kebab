(ns lotuc.camel-snake-kebab.test-runner
  (:require [cljs.test :as test]
            [doo.runner :refer-macros [doo-all-tests doo-tests]]
            [lotuc.camel-snake-kebab.core-test]
            [lotuc.camel-snake-kebab.extras-test]
            [lotuc.camel-snake-kebab.internals.string-separator-test]))

(doo-tests 'lotuc.camel-snake-kebab.core-test
           'lotuc.camel-snake-kebab.extras-test
           'lotuc.camel-snake-kebab.internals.string-separator-test)
