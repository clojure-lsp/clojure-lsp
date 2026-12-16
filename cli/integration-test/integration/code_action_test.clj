(ns integration.code-action-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [integration.fixture :as fixture]
   [integration.helper :as h]
   [integration.lsp :as lsp]))

(def sample-file-name "code_action/a.clj")

(lsp/clean-after-test)

(deftest view-and-execute-code-action
  (lsp/start-process!)
  (lsp/request! (fixture/initialize-request
                  {:initializationOptions fixture/default-init-options
                   :capabilities          {:window    {:showDocument {:support true}}
                                           :workspace {:workspaceEdit {:documentChanges true}}}}))
  (lsp/notify! (fixture/initialized-notification))
  (lsp/notify! (fixture/did-open-source-path-notification sample-file-name))

  (testing "When a code action is available"
    (h/assert-submaps
      [{:title "Move to let"
        :kind "refactor.extract"}
       {:title "Extract function"
        :kind "refactor.extract"}
       {:title "Cycle privacy"
        :kind "refactor.rewrite"}
       {:title "Extract to def"
        :kind "refactor.extract"}
       {:title "Sort map"
        :kind "refactor.rewrite"}
       {:title "Drag backward"
        :kind "refactor.rewrite"
        :command {:title "Drag backward"
                  :command "drag-backward"
                  :arguments [(h/source-path->uri sample-file-name)
                              5
                              4]}}
       {:title "Drag forward"
        :kind "refactor.rewrite"
        :command {:title "Drag forward"
                  :command "drag-forward"
                  :arguments [(h/source-path->uri sample-file-name)
                              5
                              4]}}
       {:title "Introduce let"
        :kind "refactor.extract"}
       {:title "Clean namespace"
        :kind "source.organizeImports"}]
      (lsp/request! (fixture/code-action-request sample-file-name 5 4)))

    (lsp/mock-response :workspace/applyEdit {:applied true})
    (lsp/mock-response :window/showDocument {:success true})

    (lsp/request! (fixture/execute-command-request "drag-forward"
                                                   (h/source-path->uri sample-file-name)
                                                   5 4))

    (testing "the code action edit is applied asynchronously"
      (h/assert-submaps
        [{:edits [{:range {:start {:line 4, :character 3}
                           :end {:line 5, :character 20}}
                   :newText ":c 3"}
                  {:range {:start {:line 6, :character 3}
                           :end {:line 6, :character 7}}
                   :newText ";; b comment\n   :b 2 ;; 2 comment"}]}]
        (:documentChanges (:edit (lsp/client-awaits-server-request :workspace/applyEdit)))))
    (testing "the cursor is repositioned"
      (h/assert-submap
        {:takeFocus true
         ;; the cursor starts at :b and moves down one line
         :selection {:start {:line      6
                             :character 4}
                     :end   {:line      6
                             :character 4}}}
        (lsp/client-awaits-server-request :window/showDocument)))))

(def ^:private apply-edit-timeout-ms
  "How long the server waits for the client to answer workspace/applyEdit."
  10000)

(defn ^:private initialize-and-open-sample! [workspace-capabilities]
  (lsp/start-process!)
  (lsp/request! (fixture/initialize-request
                  {:initializationOptions fixture/default-init-options
                   :capabilities          {:window    {:showDocument {:support true}}
                                           :workspace (merge {:workspaceEdit {:documentChanges true}}
                                                             workspace-capabilities)}}))
  (lsp/notify! (fixture/initialized-notification))
  (lsp/notify! (fixture/did-open-source-path-notification sample-file-name)))

(defn ^:private drag-forward! []
  (lsp/request! (fixture/execute-command-request "drag-forward"
                                                 (h/source-path->uri sample-file-name)
                                                 5 4)))

(deftest execute-command-for-client-that-cannot-apply-edits
  (initialize-and-open-sample! {:applyEdit false})
  ;; No response is mocked for workspace/applyEdit, so a server that sent it
  ;; anyway would answer the command only after giving up on the client.
  (let [start-ns (System/nanoTime)
        result (drag-forward!)
        elapsed-ms (/ (- (System/nanoTime) start-ns) 1e6)]
    (testing "the edit is the result of the command"
      (h/assert-submaps
        [{:edits [{:range {:start {:line 4, :character 3}
                           :end {:line 5, :character 20}}
                   :newText ":c 3"}
                  {:range {:start {:line 6, :character 3}
                           :end {:line 6, :character 7}}
                   :newText ";; b comment\n   :b 2 ;; 2 comment"}]}]
        (:documentChanges result)))
    (testing "the server does not wait for the client to apply the edit"
      (is (< elapsed-ms apply-edit-timeout-ms)))
    (testing "the client is not asked to apply the edit"
      (is (not (lsp/client-received-server-request? :workspace/applyEdit))))
    (testing "the cursor is not repositioned for an edit the client did not apply"
      (is (not (lsp/client-received-server-request? :window/showDocument))))))

(deftest execute-command-for-client-that-declares-apply-edit
  (initialize-and-open-sample! {:applyEdit true})
  (lsp/mock-response :workspace/applyEdit {:applied true})
  (lsp/mock-response :window/showDocument {:success true})
  (let [result (drag-forward!)]
    (testing "the client is asked to apply the edit the command returns"
      (is (some? (:documentChanges result)))
      (is (= result (:edit (lsp/client-awaits-server-request :workspace/applyEdit)))))
    (testing "the cursor is repositioned"
      (is (some? (lsp/client-awaits-server-request :window/showDocument))))))
