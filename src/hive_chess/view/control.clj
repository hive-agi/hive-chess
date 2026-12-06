(ns hive-chess.view.control
  "Client of the control socket of the Nibbler fork. JVM boundary.

  The fork (github.com/BuddhiLW/nibbler, branch control-socket) listens on a
  Unix domain socket when NIBBLER_CONTROL_SOCKET names a path, and takes one
  JSON object per line: {\"id\" 1 \"fn\" \"load_pgn\" \"args\" [pgn ply]}. It
  answers {\"id\" 1 \"ok\" true} once the call is handed to the window. The
  names it accepts are a closed table on its side: load_pgn, load_fen,
  goto_ply, goto_root, goto_end, next, prev, return_to_main_line, move,
  new_game, go, halt, flip.

  A stock Nibbler has no such socket; then every call here answers
  :chess/view-unreachable and the caller opens a window the old way."
  (:require [clojure.data.json :as json])
  (:import (java.io BufferedReader InputStreamReader)
           (java.net StandardProtocolFamily UnixDomainSocketAddress)
           (java.nio.channels Channels SocketChannel)))

(def reply-timeout-ms 3000)

(defn- exchange
  "Connect, send one request line, read one reply line."
  [^String socket-path request]
  (with-open [channel (SocketChannel/open StandardProtocolFamily/UNIX)]
    (.connect channel (UnixDomainSocketAddress/of socket-path))
    (let [out (Channels/newOutputStream channel)
          in  (BufferedReader. (InputStreamReader. (Channels/newInputStream channel) "UTF-8"))]
      (.write out (.getBytes (str (json/write-str request) "\n") "UTF-8"))
      (.flush out)
      (.readLine in))))

(defn call!
  "Ask the window behind `socket-path` to run `fn-name` with `args`.
  {:ok reply} when the window took the call; {:error :chess/view-unreachable}
  when nothing listens there or it does not answer in time;
  {:error :chess/view-refused} when it answered with a refusal."
  [socket-path fn-name args]
  (let [answer (future
                 (try
                   {:line (exchange (str socket-path)
                                    {:id 1 :fn fn-name :args (vec args)})}
                   (catch Exception why-the-socket-failed
                     {:problem (ex-message why-the-socket-failed)})))
        result (deref answer reply-timeout-ms {:problem "no reply in time"})]
    (when-not (realized? answer) (future-cancel answer))
    (if-let [line (:line result)]
      (let [reply (json/read-str line :key-fn keyword)]
        (if (:ok reply)
          {:ok reply}
          {:error :chess/view-refused :socket (str socket-path) :fn fn-name
           :problem (str (:error reply))}))
      {:error :chess/view-unreachable :socket (str socket-path) :fn fn-name
       :problem (str (:problem result))})))

(defn await-window
  "Wait until a window listens at `socket-path`, at most `timeout-ms`. True
  when it does. `flip` twice would be a visible probe, so the probe is a call
  the fork refuses by name: a refusal is an answer, and an answer is a window."
  [socket-path timeout-ms]
  (let [deadline (+ (System/currentTimeMillis) timeout-ms)]
    (loop []
      (let [probe (call! socket-path "hive-chess-probe" [])]
        (cond
          (= :chess/view-refused (:error probe)) true
          (:ok probe) true
          (> (System/currentTimeMillis) deadline) false
          :else (do (Thread/sleep 250) (recur)))))))
