;; Tests the TouchDesigner OSC show against a built Beat Link Trigger jar.
;;
;; Usage: java -Djava.awt.headless=true -cp beat-link-trigger.jar clojure.main \
;;          .github/scripts/test_touchdesigner_osc.clj doc/modules/ROOT/attachments/TouchDesignerOSC.bls
;;
;; Loads the show file's expressions with BLT's own expression compiler (as
;; opening the show does), runs its Global Setup and Shutdown, then feeds it
;; simulated player status and beats and checks the OSC messages that arrive
;; at a local OSC server. No players or network are needed.

(ns test-touchdesigner-osc
  (:require [beat-link-trigger.core]  ; Loads BLT's namespaces in the order the app does.
            [beat-link-trigger.editors :as editors]
            [beat-link-trigger.expressions :as expressions]
            [beat-link-trigger.util :as util]
            [clojure.edn :as edn]
            [overtone.osc :as osc]))

(def failures (atom 0))

(defn check [description ok?]
  (println (if ok? "PASS" "FAIL") description)
  (when-not ok? (swap! failures inc)))

(defn read-show-contents [path]
  (with-open [zip (java.util.zip.ZipFile. ^String path)]
    (edn/read-string (slurp (.getInputStream zip (.getEntry zip "contents.edn"))))))

(defn song-structure
  "Builds a parsed rekordbox song structure (PSSI) tag, unmasked, with the
  given mood (1 high, 2 mid, 3 low), bank, phrases as [start-beat kind k1]
  and end beat, laid out as Crate Digger's rekordbox_anlz.ksy describes."
  [bank mood phrases end-beat]
  (let [buffer (java.nio.ByteBuffer/allocate (+ 6 14 (* 24 (count phrases))))]
    (.putInt buffer 24)                              ; len_entry_bytes
    (.putShort buffer (short (count phrases)))       ; len_entries
    (.putShort buffer (short mood))                  ; body: mood
    (.position buffer (+ (.position buffer) 6))
    (.putShort buffer (short end-beat))              ; end_beat
    (.position buffer (+ (.position buffer) 2))
    (.put buffer (byte bank))                        ; raw_bank
    (.position buffer (+ (.position buffer) 1))
    (doseq [[index [beat kind k1]] (map-indexed vector phrases)]
      (let [start (.position buffer)]
        (.putShort buffer (short (inc index)))       ; index
        (.putShort buffer (short beat))              ; beat
        (.putShort buffer (short kind))              ; kind id
        (.position buffer (+ (.position buffer) 1))
        (.put buffer (byte k1))                      ; k1
        (.position buffer (+ start 24))))
    (org.deepsymmetry.cratedigger.pdb.RekordboxAnlz$SongStructureTag.
     (io.kaitai.struct.ByteBufferKaitaiStream. (.array buffer)))))

(defn free-udp-port []
  (with-open [socket (java.net.DatagramSocket. 0)]
    (.getLocalPort socket)))

(let [path     (first *command-line-args*)
      contents (read-show-contents path)
      show     {:namespace "touchdesigner-osc-test" :file (java.io.File. ^String path)}
      editors  @editors/global-show-editors
      compile  (fn [kind]
                 (expressions/build-user-expression
                  (get-in contents [:expressions kind]) (get-in editors [kind :bindings])
                  {:description (name kind) :fn-sym (symbol (name kind)) :show show :no-locals? true}))
      _        (expressions/define-shared-functions (get-in contents [:expressions :shared]) "Shared Functions" show)
      setup    (compile :setup)
      shutdown (compile :shutdown)
      show-ns  (the-ns (expressions/expressions-namespace show))
      sym      (fn [s] (var-get (ns-resolve show-ns s)))
      globals  (sym 'globals)
      port     (free-udp-port)
      server   (osc/osc-server port)
      received (atom [])
      take!    (fn []
                 (Thread/sleep 300)
                 (let [messages @received]
                   (reset! received [])
                   (into {} (map (juxt :path :args) messages))))]
  (osc/osc-listen server #(swap! received conj (select-keys % [:path :args])) :test)

  (check "Global Setup runs and opens the OSC connection"
         (do (setup nil {:show show}) (some? (:td-client @globals))))
  (check "Global Shutdown closes it and removes the listeners"
         (do (shutdown nil {:show show})
             (every? nil? ((juxt :td-client :td-beat-listener :td-tag-listener) @globals))))

  ((sym 'td-start) "127.0.0.1" port 30)
  (take!)  ; Nothing is online, so the poll loop sends nothing; clear anything stray.

  (let [send-deck (sym 'td-send-deck)
        status    (fn [flags] (util/simulate-player-status {:device-number 2 :bpm 12800 :beat 42 :bb 2 :f (unchecked-byte flags)}))
        on-master (+ 0x84 0x40 0x20 0x08)  ; Playing, tempo master and on air.
        _         (send-deck (status on-master))
        messages  (take!)]
    (check "deck state is sent for the player"
           (= {"/blt/deck/2/playing"        [1]
               "/blt/deck/2/onair"          [1]
               "/blt/deck/2/master"         [1]
               "/blt/deck/2/synced"         [0]
               "/blt/deck/2/bpm"            [(float 128.0)]
               "/blt/deck/2/pitch"          [(float 0.0)]
               "/blt/deck/2/beat"           [42]
               "/blt/deck/2/time"           [(float -1.0)]
               "/blt/deck/2/progress"       [(float 0.0)]
               "/blt/deck/2/duration"       [(float 0.0)]
               "/blt/deck/2/track"          ["" ""]
               "/blt/deck/2/phrase"         [""]
               "/blt/deck/2/phraseprogress" [(float 0.0)]
               "/blt/deck/2/mood"           [""]
               "/blt/deck/2/bank"           [""]}
              messages))
    (check "numbers arrive as OSC int32 and float32"
           (and (instance? Integer (first (get messages "/blt/deck/2/playing")))
                (instance? Float (first (get messages "/blt/deck/2/bpm")))))

    (send-deck (status on-master))
    (check "an unchanged status sends nothing" (empty? (take!)))

    (send-deck (status (+ 0x84 0x20 0x08)))  ; Stopped.
    (check "only the value that changed is sent" (= {"/blt/deck/2/playing" [0]} (take!)))

    (swap! globals assoc :td-last {})
    (send-deck (status (+ 0x84 0x20 0x08)))
    (check "everything is sent again after the periodic reset" (= 15 (count (take!)))))

  (let [beat (sym 'td-beat)]
    (beat 3 3 true)
    (check "a beat from the tempo master is sent for the deck and the master"
           (= {"/blt/deck/3/barbeat" [3] "/blt/deck/3/beatcount" [1]
               "/blt/master/barbeat" [3] "/blt/master/beatcount" [1]}
              (take!)))
    ;; Through the registered listener, as beat-link delivers beats. Offline,
    ;; no player is tempo master, so this beat is not repeated under /blt/master.
    (.newBeat ^org.deepsymmetry.beatlink.BeatListener (:td-beat-listener @globals)
              (util/simulate-beat {:device-number 3 :beat 3}))
    (check "beat counts go up even when the beat in the bar repeats"
           (= {"/blt/deck/3/barbeat" [3] "/blt/deck/3/beatcount" [2]} (take!))))

  (let [structure (song-structure 3 1 [[1 1 1] [33 5 1]] 65)  ; High mood, Hot bank: intro, chorus.
        send      (sym 'td-send-phrase)]
    (send 4 40 structure)
    (check "the phrase, progress through it, mood and bank are sent from phrase analysis"
           (= {"/blt/deck/4/phrase"         ["high-chorus-1"]
               "/blt/deck/4/phraseprogress" [(float (/ 7 32))]
               "/blt/deck/4/mood"           ["High"]
               "/blt/deck/4/bank"           ["Hot"]}
              (take!)))
    (send 4 5 structure)
    (check "moving into another phrase sends only what changed"
           (= {"/blt/deck/4/phrase" ["high-intro-1"] "/blt/deck/4/phraseprogress" [(float (/ 4 32))]}
              (take!)))
    (send 4 65 structure)
    (check "a beat past the last phrase sends an empty phrase"
           (= {"/blt/deck/4/phrase" [""] "/blt/deck/4/phraseprogress" [(float 0)]} (take!))))

  ((sym 'td-stop))
  (osc/osc-close server)
  (println (if (zero? @failures) "All TouchDesigner OSC checks passed" (str @failures " check(s) failed")))
  (shutdown-agents)
  (System/exit (if (zero? @failures) 0 1)))
