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

(defn captured-packets
  "Reads the status packets captured from a real CDJ-3000X, as byte arrays."
  []
  (update-vals (edn/read-string (slurp (java.io.File. (.getParentFile (java.io.File. ^String *file*))
                                                      "cdj3000x_reverse_packets.edn")))
               (fn [hex] (byte-array (map (fn [[a b]] (unchecked-byte (Integer/parseInt (str a b) 16)))
                                          (partition 2 hex))))))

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
  (check "Global Setup asks the mixer for its controls by announcing as the PRO DJ LINK Bridge"
         (and (some? (:td-mixer-listener @globals))
              (contains? (.getMixerLevelsListeners (org.deepsymmetry.beatlink.VirtualCdj/getInstance))
                         (:td-levels-listener @globals))
              (.isRequestingMixerState (org.deepsymmetry.beatlink.VirtualCdj/getInstance))))
  (check "Global Shutdown closes it, removes the listeners and stops announcing as the bridge"
         (do (shutdown nil {:show show})
             (and (every? nil? ((juxt :td-client :td-beat-listener :td-tag-listener :td-mixer-listener
                                      :td-levels-listener) @globals))
                  (empty? (.getMixerLevelsListeners (org.deepsymmetry.beatlink.VirtualCdj/getInstance)))
                  (not (.isRequestingMixerState (org.deepsymmetry.beatlink.VirtualCdj/getInstance))))))

  ((sym 'td-start) "127.0.0.1" port 30)
  (take!)  ; Nothing is online, so the poll loop sends nothing; clear anything stray.

  (let [send-deck (sym 'td-send-deck)
        status    (fn [flags] (util/simulate-player-status {:device-number 2 :bpm 12800 :beat 42 :bb 2 :f (unchecked-byte flags)}))
        on-master (+ 0x84 0x40 0x20 0x08)  ; Playing, tempo master and on air.
        _         (send-deck (status on-master))
        messages  (take!)]
    (check "deck state is sent for the player"
           (= {"/blt/deck/2/playing"        [1]
               "/blt/deck/2/reverse"        [0]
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
    (check "everything is sent again after the periodic reset" (= 16 (count (take!)))))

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

  (let [send-deck (sym 'td-send-deck)]
    (send-deck (util/simulate-player-status {:device-number 1 :bpm 65535 :f (unchecked-byte 0x84)}))
    (check "a deck with no track sends 0 BPM, not the 655.35 placeholder"
           (= [(float 0.0)] (get (take!) "/blt/deck/1/bpm"))))

  ;; High mood: intro 1-16, up 17-32, chorus 33-48 and 49-64, down 65-80, chorus 81-96.
  (let [structure (song-structure 3 1 [[1 1 1] [17 2 1] [33 5 1] [49 5 1] [65 3 0] [81 5 1]] 97)
        update    (sym 'td-update-deck)
        playing   (+ 0x84 0x40)
        master    (+ playing 0x20)         ; Tempo master, fader down.
        on-air    (+ playing 0x08)         ; Fader up, not master.
        status    (fn [player flags track & {:keys [bpm] :or {bpm 12800}}]
                    (util/simulate-player-status {:device-number player :f (unchecked-byte flags)
                                                  :rekordbox track :bpm bpm}))
        deck      (fn [player flags track beat] (update (status player flags track) beat structure false (pos? (bit-and flags 0x20))))
        at        (fn [beat] (deck 3 master 1358 beat) (take!))
        triggers  (fn [messages] (into {} (filter #(re-find #"/trigger/|/sectionstart" (key %)) messages)))]
    (let [messages (at 30)]
      (check "the master's section, the next section and beats to it are sent"
             (= {"/blt/master/section"      ["buildup"]
                 "/blt/master/sectioncode"  [3]
                 "/blt/master/nextsection"  ["drop"]
                 "/blt/master/beatstonext"  [3]
                 "/blt/master/in/buildup"   [1]
                 "/blt/master/in/drop"      [0]
                 "/blt/master/phrase"       ["high-up-1"]
                 "/blt/master/mood"         ["High"]
                 "/blt/master/bpm"          [(float 128.0)]
                 "/blt/master/playing"      [1]
                 "/blt/master/beat"         [30]}
                (select-keys messages ["/blt/master/section" "/blt/master/sectioncode" "/blt/master/nextsection"
                                       "/blt/master/beatstonext" "/blt/master/in/buildup" "/blt/master/in/drop"
                                       "/blt/master/phrase" "/blt/master/mood" "/blt/master/bpm"
                                       "/blt/master/playing" "/blt/master/beat"])))
      (check "arriving in a section by loading or seeking fires no trigger" (empty? (triggers messages))))
    (at 31)
    (check "playing within a section fires no trigger" (empty? (triggers (at 32))))
    ;; The beat packet says 33, a poll a moment later still sees 32, then 33 again:
    ;; sent back to back, as such a wobble arrives within milliseconds.
    (deck 3 master 1358 33)
    (deck 3 master 1358 32)
    (deck 3 master 1358 33)
    (let [messages (take!)]
      (check "the master playing onto the first beat of a drop fires the drop and phrase triggers once"
             (= {"/blt/master/sectionstart" ["drop" 3] "/blt/master/trigger/drop" [1] "/blt/master/trigger/phrase" [1]}
                (triggers messages)))
      (check "the drop's flags and progress change with it, and don't flick back with the wobble"
             (= {"/blt/master/in/buildup" [0] "/blt/master/in/drop" [1] "/blt/master/sectionprogress" [(float 0)]
                 "/blt/master/section" ["drop"]}
                (select-keys messages ["/blt/master/in/buildup" "/blt/master/in/drop" "/blt/master/sectionprogress"
                                       "/blt/master/section"]))))
    (at 47) (at 48)
    (let [messages (at 49)]
      (check "a new phrase inside the same section fires only the phrase trigger"
             (= {"/blt/master/trigger/phrase" [2]} (triggers messages)))
      (check "the drop counts as one section across its two chorus phrases"
             (= {"/blt/master/sectionprogress" [(float 0.5)] "/blt/master/beatstonext" [16]}
                (select-keys messages ["/blt/master/sectionprogress" "/blt/master/beatstonext"]))))
    (at 64)
    (check "playing into a breakdown fires its trigger"
           (= {"/blt/master/sectionstart" ["breakdown" 3] "/blt/master/trigger/breakdown" [1]
               "/blt/master/trigger/phrase" [3]}
              (triggers (at 65))))
    (at 80)
    (check "playing out of the breakdown fires the second drop" (= [2] (get (triggers (at 81)) "/blt/master/trigger/drop")))
    (at 77) (at 78) (at 79) (at 80)
    (check "looping back over a drop fires it again" (= [3] (get (triggers (at 81)) "/blt/master/trigger/drop")))
    (at 77) (at 78) (at 79) (at 80)
    (deck 3 (- master 0x40) 1358 81)
    (check "moving onto a section while paused (jogging or holding CUE) fires no trigger" (empty? (triggers (take!))))

    (deck 2 playing 99 31) (deck 2 playing 99 32) (deck 2 playing 99 33)
    (check "a deck that is neither master nor on air fires nothing when it reaches a drop" (empty? (triggers (take!))))
    (deck 2 on-air 99 34)
    (check "bringing its fader up soon after the drop fires the drop then, without a phrase trigger"
           (= {"/blt/master/sectionstart" ["drop" 2] "/blt/master/trigger/drop" [4]} (triggers (take!))))
    (deck 4 playing 98 32) (deck 4 playing 98 33) (take!)
    (deck 4 (+ master 0x08) 98 37)
    (check "handing master to a deck just after its drop fires the drop"
           (= ["drop" 4] (get (triggers (take!)) "/blt/master/sectionstart")))
    (deck 5 playing 97 32) (deck 5 playing 97 33) (take!)
    (deck 5 on-air 97 42)
    (check "going on air more than two bars after the drop fires nothing" (empty? (triggers (take!))))
    (deck 1 on-air 96 32) (deck 6 on-air 95 32) (take!)
    (deck 1 on-air 96 33) (deck 6 on-air 95 33)
    (check "two decks reaching their drops together fire one drop"
           (= [6] (get (triggers (take!)) "/blt/master/trigger/drop")))

    (let [messages (do (deck 3 master 2000 81) (take!))]
      (check "a master that arrives already in a drop sends the drop but no trigger"
             (and (= ["drop"] (get messages "/blt/master/section")) (empty? (triggers messages))))
      (check "the last section has no next section"
             (= {"/blt/master/nextsection" [""] "/blt/master/beatstonext" [0]}
                (select-keys messages ["/blt/master/nextsection" "/blt/master/beatstonext"]))))
    (update (status 3 master 0 :bpm 65535) 0 nil false true)
    (check "a master deck with no track sends 0 BPM" (= [(float 0.0)] (get (take!) "/blt/master/bpm")))
    ((sym 'td-send-no-master))
    (check "with no master, the master values empty"
           (= {"/blt/master/playing" [0]} (select-keys (take!) ["/blt/master/playing"]))))

  (let [structure (song-structure 2 2 [[1 1 1] [17 2 1] [33 8 1] [49 9 1]] 65)  ; Mid mood: intro, verse, bridge, chorus.
        update    (sym 'td-update-deck)]
    (update (util/simulate-player-status {:device-number 2 :f (unchecked-byte (+ 0x84 0x40 0x20)) :rekordbox 7})
            40 structure false true)
    (check "a Mid mood bridge counts as a breakdown and its chorus as a drop"
           (= {"/blt/master/section" ["breakdown"] "/blt/master/nextsection" ["drop"]}
              (select-keys (take!) ["/blt/master/section" "/blt/master/nextsection"]))))

  ;; A CDJ-3000X status packet (1152 bytes) with hot cues A and C and a loop.
  (let [send-cues (sym 'td-send-cues)
        cue-jump  (sym 'td-cue-jump)
        base      (.getPacketBytes ^org.deepsymmetry.beatlink.CdjStatus
                                   (util/simulate-player-status {:device-number 1 :rekordbox 2 :f (unchecked-byte 0x84)}))
        bytes     (java.util.Arrays/copyOf ^bytes base 1152)
        slot      (fn [offset [r g b] start end]
                    (aset-byte bytes offset 1)
                    (doseq [[i v] (map-indexed vector [r g b])] (aset-byte bytes (+ offset 1 i) (unchecked-byte v)))
                    (org.deepsymmetry.beatlink.Util/numberToBytes start bytes (+ offset 8) 4)
                    (org.deepsymmetry.beatlink.Util/numberToBytes end bytes (+ offset 0x10) 4))
        _         (org.deepsymmetry.beatlink.Util/numberToBytes 1116 bytes 0x22 2)
        _         (slot 0x1f0 [0xff 0x00 0x17] 1000 0)              ; Hot cue A
        _         (slot 0x270 [0x33 0xff 0x00] 102788406 0)         ; Hot cue C
        _         (slot 0x1b0 [0xff 0x8c 0x00] 7870468 9837677)     ; Active loop
        _         (aset-byte bytes 0x158 1)                         ; Master tempo on
        _         (org.deepsymmetry.beatlink.Util/numberToBytes -200 bytes 0x168 4)  ; Key shift -200 cents
        _         (aset-byte bytes 0x113 (unchecked-byte 0x15))     ; Jog wheel held (bit 0x10)
        status    (org.deepsymmetry.beatlink.CdjStatus.
                   (java.net.DatagramPacket. bytes 1152 (java.net.InetAddress/getLoopbackAddress) 50002))]
    (send-cues status 1 "/blt/deck/1")
    (let [messages (take!)]
      (check "a CDJ-3000X's hot cues are sent as positions in seconds, -1 when not set"
             (= {"/blt/deck/1/hotcue/A" [(float 0.001)] "/blt/deck/1/hotcue/B" [(float -1)]
                 "/blt/deck/1/hotcue/C" [(float 102.788406)] "/blt/deck/1/hotcue/H" [(float -1)]}
                (select-keys messages ["/blt/deck/1/hotcue/A" "/blt/deck/1/hotcue/B" "/blt/deck/1/hotcue/C"
                                       "/blt/deck/1/hotcue/H"])))
      (check "an active loop is sent with its in and out points"
             (= {"/blt/deck/1/loop" [1] "/blt/deck/1/loopin" [(float 7.870468)] "/blt/deck/1/loopout" [(float 9.837677)]}
                (select-keys messages ["/blt/deck/1/loop" "/blt/deck/1/loopin" "/blt/deck/1/loopout"])))
      (check "master tempo, key shift in semitones and jog touch are sent"
             (= {"/blt/deck/1/mastertempo" [1] "/blt/deck/1/keyshift" [(float -2)] "/blt/deck/1/jogtouch" [1]}
                (select-keys messages ["/blt/deck/1/mastertempo" "/blt/deck/1/keyshift" "/blt/deck/1/jogtouch"]))))
    (let [cues (.getHotCues status)
          at   (fn [millis now] (some-> ^org.deepsymmetry.beatlink.CdjStatus$CueSlot
                                        (cue-jump 9 [1 2] millis 1.0 cues now) .letter str))]
      (at 50000 1000)
      (check "playing on at its pitch is not a jump" (nil? (at 50100 1100)))
      (check "jumping onto a hot cue names it" (= "C" (at 102850 1130)))
      (check "jumping onto the same hot cue again names it again" (do (at 103850 2130) (= "C" (at 102800 2160))))
      (check "a jump somewhere without a hot cue names none" (nil? (at 200000 2190)))
      (check "a jump right after loading another track is not a hot cue hit"
             (nil? (some-> (cue-jump 9 [1 3] 102800 1.0 cues 2220) .letter)))))

  ;; Which way a deck plays, from status packets a real CDJ-3000X sent.
  (let [reverse     (sym 'td-reverse)
        send-deck   (sym 'td-send-deck)
        update      (sym 'td-update-deck)
        packets     (captured-packets)
        status      (fn [kind]
                      (org.deepsymmetry.beatlink.CdjStatus.
                       (java.net.DatagramPacket. (get packets kind) 1152 (java.net.InetAddress/getLoopbackAddress) 50002)))
        sent        (fn [kind]
                      (let [status (status kind)]
                        (send-deck status)
                        (update status 1 nil false true)
                        (select-keys (take!) ["/blt/deck/2/playing" "/blt/deck/2/reverse" "/blt/master/reverse"])))
        rev         (:rev packets)
        resized     (fn [length] (java.util.Arrays/copyOf ^bytes rev (int length)))]
    (doseq [[kind expected description] [[:forward               0 "playing forward is 0"]
                                         [:forward-slip-armed    0 "playing forward with slip on is 0"]
                                         [:rev                   1 "REV is 1"]
                                         [:slip-rev              2 "SLIP REV is 2"]
                                         [:paused                0 "paused is 0"]
                                         [:slip-rev-first-packet 1 "a SLIP REV whose first packet says REV starts as 1"]
                                         [:slip-rev-early        2 "a SLIP REV is 2 as soon as slip is active"]
                                         [:slip-rev-released     0 "a SLIP REV just released is 0"]]]
      (check (str "from a real CDJ-3000X packet, " description) (= expected (reverse (get packets kind)))))
    (check "a packet too short to say which way the deck plays is 0"
           (= [0 0 1] (map (comp reverse resized) [0xd4 0x11f 0x120])))
    (check "a deck stopped while its direction says reverse is 0"
           (= 0 (reverse (doto (resized 1152) (aset-byte 0x89 (unchecked-byte 0xac))))))
    (check "REV is sent for the deck and the master, which are still playing"
           (= {"/blt/deck/2/playing" [1] "/blt/deck/2/reverse" [1] "/blt/master/reverse" [1]}
              (do (swap! globals assoc :td-last {}) (sent :rev))))
    (check "SLIP REV is sent for the deck and the master"
           (= {"/blt/deck/2/reverse" [2] "/blt/master/reverse" [2]}
              (select-keys (sent :slip-rev) ["/blt/deck/2/reverse" "/blt/master/reverse"])))
    (check "reverse is sent as an int32" (instance? Integer (reverse rev)))
    (check "releasing it sends 0"
           (= {"/blt/deck/2/reverse" [0] "/blt/master/reverse" [0]}
              (select-keys (sent :slip-rev-released) ["/blt/deck/2/reverse" "/blt/master/reverse"])))
    (sent :rev)
    ((sym 'td-send-no-master))
    (check "with no master, the master's reverse ends" (= [0] (get (take!) "/blt/master/reverse"))))

  ;; Stop the poll loop: its two-second resend would make "unchanged sends nothing" flaky.
  (reset! (:td-running @globals) false)
  (Thread/sleep 100)

  (let [send-mixer (sym 'td-send-mixer)
        bytes      (byte-array 248)
        put        (fn [offset value] (aset-byte bytes offset (unchecked-byte value)))
        _          (doseq [[i b] (map-indexed vector (.getBytes "DJM-A9"))] (aset-byte bytes (+ 0x0b i) b))
        _          (doseq [[offset value] {0x02f 255 0x025 128 0x03f 64 0x05d 1 0x0b4 51 0x0b7 255
                                           0x0c9 6 0x0cb 204 0x0cc 1}]
                     (put offset value))
        packet     (java.net.DatagramPacket. bytes 248 (java.net.InetAddress/getLoopbackAddress) 50002)
        state      (org.deepsymmetry.beatlink.MixerState. packet)]
    (send-mixer state)
    (let [messages (take!)]
      (check "the mixer's controls are sent under /blt/mixer, levels as 0 to 1"
             (= {"/blt/mixer/ch1/fader"     [(float 1.0)]
                 "/blt/mixer/ch1/trim"      [(float (/ 128 255.0))]
                 "/blt/mixer/ch2/eqhi"      [(float (/ 64 255.0))]
                 "/blt/mixer/ch3/cue"       [1]
                 "/blt/mixer/ch4/fader"     [(float 0)]
                 "/blt/mixer/crossfader"    [(float 0.2)]
                 "/blt/mixer/master"        [(float 1.0)]
                 "/blt/mixer/beatfx/on"     [1]
                 "/blt/mixer/beatfx/level"  [(float 0.8)]
                 "/blt/mixer/beatfx/select" [6]}
                (select-keys messages ["/blt/mixer/ch1/fader" "/blt/mixer/ch1/trim" "/blt/mixer/ch2/eqhi"
                                       "/blt/mixer/ch3/cue" "/blt/mixer/ch4/fader" "/blt/mixer/crossfader"
                                       "/blt/mixer/master" "/blt/mixer/beatfx/on" "/blt/mixer/beatfx/level"
                                       "/blt/mixer/beatfx/select"])))
      (check "a four-channel mixer sends four channels"
             (and (contains? messages "/blt/mixer/ch4/fader") (not (contains? messages "/blt/mixer/ch5/fader")))))
    (send-mixer state)
    (check "an unchanged mixer sends nothing" (empty? (take!))))

  (let [send-levels (sym 'td-send-levels)
        bytes       (byte-array 524)
        put16       (fn [offset value] (aset-byte bytes offset (unchecked-byte (bit-shift-right value 8)))
                      (aset-byte bytes (inc offset) (unchecked-byte value)))
        _           (doseq [[i b] (map-indexed vector (.getBytes "DJM-A9"))] (aset-byte bytes (+ 0x0b i) b))
        ;; Channel 1 peaks at full scale in its third segment, channel 3 at a quarter; master L/R at a half.
        _           (doseq [[offset value] {0x030 32767 0x02c 1000 0x0a4 8192 0x11c 16384 0x158 16384}]
                      (put16 offset value))
        packet      (java.net.DatagramPacket. bytes 524 (java.net.InetAddress/getLoopbackAddress) 50001)
        levels      (org.deepsymmetry.beatlink.MixerLevels. packet)]
    (send-levels levels)
    (let [messages (take!)]
      (check "the level meters are sent as each channel's and the master's peak, 0 to 1"
             (= {"/blt/mixer/ch1/level"      [(float 1.0)]
                 "/blt/mixer/ch2/level"      [(float 0)]
                 "/blt/mixer/ch3/level"      [(float 0.25)]
                 "/blt/mixer/masterlevel/l"  [(float 0.5)]
                 "/blt/mixer/masterlevel/r"  [(float 0.5)]}
                (select-keys messages ["/blt/mixer/ch1/level" "/blt/mixer/ch2/level" "/blt/mixer/ch3/level"
                                       "/blt/mixer/masterlevel/l" "/blt/mixer/masterlevel/r"])))
      (check "a four-channel mixer sends four channel meters"
             (and (contains? messages "/blt/mixer/ch4/level") (not (contains? messages "/blt/mixer/ch5/level")))))
    (send-levels levels)
    (check "unchanged levels send nothing" (empty? (take!))))

  (let [packet-beat (sym 'td-packet-beat)
        grid        (org.deepsymmetry.beatlink.data.BeatGrid.
                     nil (int-array [1 2 3 4 1 2 3 4]) (int-array (repeat 8 12800)) (long-array (map #(* 469 %) (range 8))))
        position    (fn [n] (org.deepsymmetry.beatlink.data.TrackPositionUpdate. 0 0 n true true 1.0 false grid))
        packet      (fn [bar] (util/simulate-beat {:device-number 1 :beat bar}))]
    (check "a beat packet's beat is taken from beat-link when it agrees with the packet"
           (= 5 (packet-beat (packet 1) (position 5))))
    (check "when beat-link repeats the previous beat, the packet's place in the bar moves it on"
           (= 5 (packet-beat (packet 1) (position 4))))
    (check "a roll on one beat keeps that beat"
           (= 4 (packet-beat (packet 4) (position 4)))))

  ((sym 'td-stop))
  (check "stopping removes the position listeners and the master's state"
         (every? nil? ((juxt :td-position-listeners :td-places :td-section-index) @globals)))
  (osc/osc-close server)
  (println (if (zero? @failures) "All TouchDesigner OSC checks passed" (str @failures " check(s) failed")))
  (shutdown-agents)
  (System/exit (if (zero? @failures) 0 1)))
