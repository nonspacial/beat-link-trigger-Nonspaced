;; TouchDesigner OSC: sends what every player is doing to TouchDesigner
;; (or any other OSC receiver). The user guide page "TouchDesigner OSC"
;; lists every address. Values that change are sent as they change, and
;; everything is sent again every couple of seconds so that a receiver
;; started later catches up.

(defn td-send
  "Sends one OSC message to TouchDesigner, if the connection is open."
  [address & args]
  (when-let [client (:td-client @globals)]
    (try
      (apply osc/osc-send client address args)
      (catch Exception e
        (when-not (:td-send-failed @globals)  ; Log the first failure, not one per message.
          (swap! globals assoc :td-send-failed true)
          (timbre/warn e "Unable to send OSC to TouchDesigner, address" address))))))

(defn td-send-changed
  "Sends an OSC message only when its arguments differ from the ones last
  sent to the same address, so steady values don't flood the receiver."
  [address & args]
  (let [args (vec args)]
    (when (not= args (get-in @globals [:td-last address]))
      (swap! globals assoc-in [:td-last address] args)
      (apply td-send address args))))

(defn td-flag
  "OSC has no portable boolean, so flags are sent as the integers 1 and 0."
  [value]
  (int (if value 1 0)))

(defn td-beat
  "Sends the messages for one beat played on a player: the beat within the
  bar, and a count that goes up on every beat (so that TouchDesigner sees a
  change even when a loop repeats the same beat). Beats from the tempo
  master are repeated under /blt/master."
  [player bar-beat master?]
  (let [counts (:td-beat-counts (swap! globals update-in [:td-beat-counts player] (fnil inc 0)))]
    (td-send (str "/blt/deck/" player "/barbeat") (int bar-beat))
    (td-send (str "/blt/deck/" player "/beatcount") (int (get counts player)))
    (when master?
      (let [master-count (:td-master-beat-count (swap! globals update :td-master-beat-count (fnil inc 0)))]
        (td-send "/blt/master/barbeat" (int bar-beat))
        (td-send "/blt/master/beatcount" (int master-count))))))

(defn td-phrase-index
  "Builds a lookup of the phrases in a track's song structure (rekordbox
  phrase analysis): a vector of [phrase start-beat end-beat], sorted by
  start beat. Cached per track, because it is asked for many times a second."
  [player ^org.deepsymmetry.cratedigger.pdb.RekordboxAnlz$SongStructureTag structure]
  (let [[cached-structure index] (get-in @globals [:td-phrase-index player])]
    (if (identical? cached-structure structure)
      index
      (let [body    (.body structure)
            entries (sort-by #(.beat ^org.deepsymmetry.cratedigger.pdb.RekordboxAnlz$SongStructureEntry %)
                             (.entries body))
            ends    (concat (map #(.beat ^org.deepsymmetry.cratedigger.pdb.RekordboxAnlz$SongStructureEntry %)
                                 (rest entries))
                            [(.endBeat body)])
            index   (mapv (fn [^org.deepsymmetry.cratedigger.pdb.RekordboxAnlz$SongStructureEntry entry end]
                            [entry (.beat entry) end])
                          entries ends)]
        (swap! globals assoc-in [:td-phrase-index player] [structure index])
        index))))

(defn td-phrase-at
  "Finds the entry in a phrase index (from td-phrase-index) that contains
  the beat, or nil if no phrase does."
  [index beat]
  (some (fn [[_ start end :as phrase]] (when (and (<= start beat) (< beat end)) phrase))
        index))

(defn td-send-phrase
  "Sends the phrase that the beat falls in and how far through that phrase
  the beat is (0 to 1), from the track's song structure, along with the
  track's mood and bank. Sends empty values when there is no phrase analysis."
  [player beat structure]
  (let [prefix  (str "/blt/deck/" player)
        current (when (and structure (pos? beat))
                  (td-phrase-at (td-phrase-index player structure) beat))]
    (if-let [[entry start end] current]
      (do
        (td-send-changed (str prefix "/phrase") (if-let [kind (util/phrase-type-keyword entry)]
                                                  (name kind)
                                                  "unknown"))
        (td-send-changed (str prefix "/phraseprogress") (float (/ (- beat start) (max 1 (- end start))))))
      (do
        (td-send-changed (str prefix "/phrase") "")
        (td-send-changed (str prefix "/phraseprogress") (float 0))))
    (td-send-changed (str prefix "/mood") (if structure (util/track-mood-name structure) ""))
    (td-send-changed (str prefix "/bank") (if structure (util/track-bank-name structure) ""))))

(defn td-song-structure
  "Returns the song structure (phrase analysis) of the track loaded on a
  player, or nil if there is none."
  [player]
  (let [finder (org.deepsymmetry.beatlink.data.AnalysisTagFinder/getInstance)]
    (when (.isRunning finder)
      (when-let [tag (.getLatestTrackAnalysisFor finder (int player) ".EXT" "PSSI")]
        (.body tag)))))

(defn td-bpm
  "The tempo a player is playing at, pitch included. Players with no track
  loaded report a placeholder tempo of 655.35 BPM; this returns 0 for them."
  [^CdjStatus status]
  (if (= 65535 (.getBpm status)) 0 (.getEffectiveTempo status)))

(defn td-send-deck
  "Sends the state of one player, from its latest status update."
  [^CdjStatus status]
  (let [player   (.getDeviceNumber status)
        prefix   (str "/blt/deck/" player)
        beat     (.getBeatNumber status)
        millis   (if (.isRunning time-finder) (.getTimeFor time-finder player) -1)
        ^TrackMetadata metadata (when (.isRunning metadata-finder)
                                  (.getLatestMetadataFor metadata-finder (int player)))
        duration (if metadata (.getDuration metadata) 0)]
    (td-send-changed (str prefix "/playing") (td-flag (.isPlaying status)))
    (td-send-changed (str prefix "/onair") (td-flag (.isOnAir status)))
    (td-send-changed (str prefix "/master") (td-flag (.isTempoMaster status)))
    (td-send-changed (str prefix "/synced") (td-flag (.isSynced status)))
    (td-send-changed (str prefix "/bpm") (float (td-bpm status)))
    (td-send-changed (str prefix "/pitch") (float (Util/pitchToPercentage (.getPitch status))))
    (td-send-changed (str prefix "/beat") (int beat))
    (td-send-changed (str prefix "/time") (float (if (neg? millis) -1 (/ millis 1000.0))))
    (td-send-changed (str prefix "/progress") (float (if (and (pos? duration) (not (neg? millis)))
                                                       (min 1.0 (/ millis 1000.0 duration))
                                                       0)))
    (td-send-changed (str prefix "/duration") (float duration))
    (td-send-changed (str prefix "/track")
                     (or (when metadata (.getTitle metadata)) "")
                     (or (when-let [^org.deepsymmetry.beatlink.data.SearchableItem artist
                                    (when metadata (.getArtist metadata))]
                           (.label artist))
                         ""))
    (td-send-phrase player beat (td-song-structure player))

    ;; The Opus Quad sends no beat packets, so its beats are spotted when the
    ;; beat number in its status changes. These arrive up to about 200 ms late.
    (when (.inOpusQuadCompatibilityMode virtual-cdj)
      (let [last-beat (get-in @globals [:td-status-beats player])]
        (swap! globals assoc-in [:td-status-beats player] beat)
        (when (and (.isPlaying status) last-beat (pos? beat) (not= beat last-beat))
          (td-beat player (.getBeatWithinBar status) (.isTempoMaster status)))))))

;; The master deck: everything under /blt/master follows whichever player
;; is tempo master, and switches to the new one when the master changes.

(def td-sections
  "The sections sent for the master deck, and the number sent for each in
  /blt/master/sectioncode. 0 means there is no phrase analysis."
  ["intro" "verse" "buildup" "drop" "breakdown" "outro"])

(def td-phrase-sections
  "Which section each kind of rekordbox phrase counts as. The kind is the
  phrase type without its mood and number, so high-up-2 is \"up\". High mood
  tracks use intro, up, down, chorus and outro; Mid and Low mood tracks use
  intro, verse, bridge, chorus and outro. Change these to taste."
  {"intro"  "intro"
   "up"     "buildup"
   "down"   "breakdown"
   "chorus" "drop"
   "verse"  "verse"
   "bridge" "breakdown"
   "outro"  "outro"})

(defn td-phrase-section
  "Returns the section (from td-phrase-sections) that a phrase counts as."
  [entry]
  (when-let [kind (util/phrase-type-keyword entry)]
    (get td-phrase-sections (second (re-matches #"[a-z]+-([a-z]+)(?:-\d+)?" (name kind))))))

(defn td-section-index
  "Builds the sections of a track: a vector of [section start-beat end-beat],
  joining neighbouring phrases that count as the same section, so a drop
  made of four chorus phrases is one drop. Cached per player like the
  phrase index it is built from."
  [player structure]
  (let [phrases                   (td-phrase-index player structure)
        [cached-phrases sections] (get-in @globals [:td-section-index player])]
    (if (identical? cached-phrases phrases)
      sections
      (let [sections (reduce (fn [sections [entry start end]]
                               (let [section             (or (td-phrase-section entry) "unknown")
                                     [last-section last-start] (peek sections)]
                                 (if (= section last-section)
                                   (conj (pop sections) [section last-start end])
                                   (conj sections [section start end]))))
                             [] phrases)]
        (swap! globals assoc-in [:td-section-index player] [phrases sections])
        sections))))

(defn td-trigger
  "Sends a trigger: a count under the address that goes up by one each
  time, so that a CHOP Execute DAT sees every one, even two in a row."
  [address]
  (let [counts (:td-trigger-counts (swap! globals update-in [:td-trigger-counts address] (fnil inc 0)))]
    (td-send address (int (get counts address)))))

(defn td-send-master-place
  "Sends where the master deck is in its track: its beat, phrase and section,
  the section coming next and how many beats away it is. `track` identifies
  the loaded track. When playing carries the deck onto the first beat of a
  section or phrase, sends its triggers. Moves by seeking, loading or a
  change of master send the new place but no triggers."
  [player track beat structure]
  (let [phrases  (when structure (td-phrase-index player structure))
        sections (when structure (td-section-index player structure))
        here     (fn [index] (when (pos? beat) (first (keep-indexed (fn [i [_ start end]]
                                                                    (when (and (<= start beat) (< beat end)) i))
                                                                  index))))
        p        (when phrases (here phrases))
        s        (when sections (here sections))
        [phrase phrase-start phrase-end]    (when p (nth phrases p))
        [section section-start section-end] (when s (nth sections s))
        [next-section]                      (when s (get sections (inc s)))
        [before after] (swap-vals! globals update :td-follow
                                   (fn [{:keys [fired] :as follow}]
                                     (let [same?   (and (= player (:deck follow)) (= track (:track follow)))
                                           ;; Forget triggers we have moved back before, so a loop fires them again.
                                           ;; One beat back is the position estimate wobbling, not a move.
                                           fired   (when same? (into {} (remove (fn [[_ start]] (< beat (dec start))) fired)))
                                           played? (and same? (:beat follow) (< (:beat follow) beat (+ (:beat follow) 3)))
                                           fire?   (fn [kind start] (and played? start (< (:beat follow) start)
                                                                         (<= start beat) (not= start (get fired kind))))]
                                       {:deck  player :track track :beat beat
                                        :fired (cond-> fired
                                                 (fire? :section section-start) (assoc :section section-start)
                                                 (fire? :phrase phrase-start)   (assoc :phrase phrase-start))})))
        fired?   (fn [kind] (and (get-in after [:td-follow :fired kind])
                                 (not= (get-in after [:td-follow :fired kind]) (get-in before [:td-follow :fired kind]))))]
    (td-send-changed "/blt/master/beat" (int beat))
    (td-send-changed "/blt/master/phrase" (if phrase (some-> (util/phrase-type-keyword phrase) name) ""))
    (td-send-changed "/blt/master/phraseprogress"
                     (float (if p (/ (- beat phrase-start) (max 1 (- phrase-end phrase-start))) 0)))
    (td-send-changed "/blt/master/mood" (if structure (util/track-mood-name structure) ""))
    (td-send-changed "/blt/master/section" (or section ""))
    (td-send-changed "/blt/master/sectioncode" (int (inc (.indexOf ^java.util.List td-sections (or section "")))))
    (td-send-changed "/blt/master/sectionprogress"
                     (float (if s (/ (- beat section-start) (max 1 (- section-end section-start))) 0)))
    (td-send-changed "/blt/master/nextsection" (or next-section ""))
    (td-send-changed "/blt/master/beatstonext" (int (if next-section (- section-end beat) 0)))
    (doseq [section-name td-sections]
      (td-send-changed (str "/blt/master/in/" section-name) (td-flag (= section-name section))))
    (when (fired? :phrase)
      (td-trigger "/blt/master/trigger/phrase"))
    (when (fired? :section)
      (td-send "/blt/master/sectionstart" section)
      (td-trigger (str "/blt/master/trigger/" section)))))

(defn td-master-deck
  "Returns the player number of the tempo master, or nil when there is no
  master or the master is not a player (rekordbox, or a mixer)."
  []
  (let [^DeviceUpdate master (.getTempoMaster virtual-cdj)]
    (when (instance? CdjStatus master)
      (.getDeviceNumber master))))

(defn td-beat-now
  "Works out which beat a player is on from its position in the track, which
  is more up to date than the beat number in its status updates. Falls back
  to that beat number when the position or beat grid is unknown."
  [player ^CdjStatus status]
  (or (when (.isRunning time-finder)
        (when-let [^org.deepsymmetry.beatlink.data.TrackPositionUpdate position
                   (.getLatestPositionFor time-finder (int player))]
          (when-let [grid (.beatGrid position)]
            (let [millis (.getTimeFor time-finder (int player))]
              (when-not (neg? millis)
                (max 0 (.findBeatAtTime grid millis)))))))
      (max 0 (.getBeatNumber status))))

(defn td-follow-master
  "Sends the state of the master deck under /blt/master. `beat` is the beat
  it is on, or nil to work it out."
  ([player]
   (td-follow-master player nil))
  ([player beat]
   (let [^CdjStatus status (when player (.getLatestStatusFor virtual-cdj (int player)))]
     (if (instance? CdjStatus status)
       (let [^TrackMetadata metadata (when (.isRunning metadata-finder)
                                       (.getLatestMetadataFor metadata-finder (int player)))]
         (td-send-changed "/blt/master/track"
                          (or (when metadata (.getTitle metadata)) "")
                          (or (when-let [^org.deepsymmetry.beatlink.data.SearchableItem artist
                                         (when metadata (.getArtist metadata))]
                                (.label artist))
                              ""))
         (td-send-changed "/blt/master/playing" (td-flag (.isPlaying status)))
         (td-send-master-place player
                               [(.getTrackSourcePlayer status) (str (.getTrackSourceSlot status)) (.getRekordboxId status)]
                               (or beat (td-beat-now player status))
                               (td-song-structure player)))
       (do
         (td-send-changed "/blt/master/track" "" "")
         (td-send-changed "/blt/master/playing" (int 0))
         (td-send-master-place 0 nil 0 nil))))))

(defn td-send-master
  "Sends which player is tempo master, the master tempo, and what the master
  deck is doing."
  []
  (let [player (td-master-deck)]
    (td-send-changed "/blt/master/deck" (int (or player 0)))
    (td-send-changed "/blt/master/bpm" (float (.getMasterTempo virtual-cdj)))
    (td-follow-master player)))

(defn td-tick
  "Sends everything that has changed since the last tick."
  []
  (when (.isRunning virtual-cdj)
    (doseq [update (.getLatestStatus virtual-cdj)]
      (when (instance? CdjStatus update)
        (td-send-deck update)))
    (td-send-master)))

(defn td-stop
  "Stops sending to TouchDesigner and removes everything td-start set up."
  []
  (let [{:keys [td-running td-beat-listener td-tag-listener td-position-listeners td-client]} @globals]
    (when td-running (reset! td-running false))
    (when td-beat-listener
      (.removeBeatListener (org.deepsymmetry.beatlink.BeatFinder/getInstance) td-beat-listener))
    (when td-tag-listener
      (.removeAnalysisTagListener (org.deepsymmetry.beatlink.data.AnalysisTagFinder/getInstance)
                                  td-tag-listener ".EXT" "PSSI"))
    (doseq [listener td-position-listeners]
      (.removeTrackPositionListener time-finder listener))
    (when td-client (osc/osc-close td-client))
    (swap! globals dissoc :td-running :td-beat-listener :td-tag-listener :td-client :td-last
           :td-send-failed :td-tick-failed :td-beat-counts :td-master-beat-count :td-status-beats
           :td-phrase-index :td-section-index :td-follow :td-trigger-counts :td-position-listeners)))

(defn td-start
  "Starts sending to an OSC receiver at host and port, checking for changes
  `rate` times a second. Stops any earlier connection first."
  [host port rate]
  (td-stop)
  (let [running       (atom true)
        beat-listener (reify org.deepsymmetry.beatlink.BeatListener
                        (newBeat [_ beat]
                          (let [^Beat beat beat]
                            ;; isTempoMaster asks the VirtualCdj, which throws if it has just stopped.
                            (td-beat (.getDeviceNumber beat) (.getBeatWithinBar beat)
                                     (and (.isRunning virtual-cdj) (.isTempoMaster beat))))))
        ;; beat-link only fetches phrase analysis that something has asked
        ;; for, so we register interest even though we read it when polling.
        tag-listener  (reify org.deepsymmetry.beatlink.data.AnalysisTagListener
                        (analysisChanged [_ _update]))
        ;; Beats with the master deck's place in its track, so section and
        ;; phrase triggers go out on the beat rather than at the next check.
        ;; Each listener follows one player, so there is one per player number.
        position-listeners
        (vec (for [player (range 1 7)]
               (reify org.deepsymmetry.beatlink.data.TrackPositionBeatListener
                 (movementChanged [_ _update])
                 (newBeat [_ _beat update]
                   (when (and (.isRunning virtual-cdj) (= player (td-master-deck)))
                     (td-follow-master player (.beatNumber ^org.deepsymmetry.beatlink.data.TrackPositionUpdate update)))))))
        resend-ticks  (* 2 rate)]  ; Send everything again every two seconds.
    (swap! globals assoc :td-client (osc/osc-client host port) :td-last {} :td-running running
           :td-beat-listener beat-listener :td-tag-listener tag-listener
           :td-position-listeners position-listeners)
    (doseq [[player listener] (map vector (range 1 7) position-listeners)]
      (.addTrackPositionListener time-finder (int player) listener))
    (.addBeatListener (org.deepsymmetry.beatlink.BeatFinder/getInstance) beat-listener)
    (.addAnalysisTagListener (org.deepsymmetry.beatlink.data.AnalysisTagFinder/getInstance)
                             tag-listener ".EXT" "PSSI")
    (future
      (loop [tick 1]
        (when @running
          (when (zero? (mod tick resend-ticks))
            (swap! globals assoc :td-last {}))
          (try
            (td-tick)
            (swap! globals dissoc :td-tick-failed)
            (catch Throwable t
              (when-not (:td-tick-failed @globals)  ; Log once, not 30 times a second.
                (swap! globals assoc :td-tick-failed true)
                (timbre/error t "Problem sending state to TouchDesigner"))))
          (Thread/sleep (long (/ 1000 rate)))
          (recur (inc tick)))))))
