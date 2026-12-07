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
    (td-send-changed (str prefix "/bpm") (float (.getEffectiveTempo status)))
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

(defn td-send-master
  "Sends which player is tempo master and the master tempo."
  []
  (let [^DeviceUpdate master (.getTempoMaster virtual-cdj)]
    (td-send-changed "/blt/master/deck" (int (if master (.getDeviceNumber master) 0)))
    (td-send-changed "/blt/master/bpm" (float (.getMasterTempo virtual-cdj)))))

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
  (let [{:keys [td-running td-beat-listener td-tag-listener td-client]} @globals]
    (when td-running (reset! td-running false))
    (when td-beat-listener
      (.removeBeatListener (org.deepsymmetry.beatlink.BeatFinder/getInstance) td-beat-listener))
    (when td-tag-listener
      (.removeAnalysisTagListener (org.deepsymmetry.beatlink.data.AnalysisTagFinder/getInstance)
                                  td-tag-listener ".EXT" "PSSI"))
    (when td-client (osc/osc-close td-client))
    (swap! globals dissoc :td-running :td-beat-listener :td-tag-listener :td-client :td-last
           :td-send-failed :td-tick-failed :td-beat-counts :td-master-beat-count :td-status-beats
           :td-phrase-index)))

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
        resend-ticks  (* 2 rate)]  ; Send everything again every two seconds.
    (swap! globals assoc :td-client (osc/osc-client host port) :td-last {} :td-running running
           :td-beat-listener beat-listener :td-tag-listener tag-listener)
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
