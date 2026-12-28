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
  (let [args     (vec args)
        [before] (swap-vals! globals assoc-in [:td-last address] args)]
    ;; Only the thread that changed the value sends it.
    (when (not= args (get-in before [:td-last address]))
      (apply td-send address args))))

(defn td-flag
  "OSC has no portable boolean, so flags are sent as the integers 1 and 0."
  [value]
  (int (if value 1 0)))

(defn td-trigger
  "Sends a trigger: a count under the address that goes up by one each
  time, so that a CHOP Execute DAT sees every one, even two in a row."
  [address]
  (let [counts (:td-trigger-counts (swap! globals update-in [:td-trigger-counts address] (fnil inc 0)))]
    (td-send address (int (get counts address)))))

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

(defn td-phrase-name
  "The name sent for a phrase, like high-up-2."
  [entry]
  (if-let [kind (util/phrase-type-keyword entry)] (name kind) "unknown"))

(defn td-progress
  "How far the beat is through the span from start to end, 0 to 1."
  [beat start end]
  (float (/ (- beat start) (max 1 (- end start)))))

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
        (td-send-changed (str prefix "/phrase") (td-phrase-name entry))
        (td-send-changed (str prefix "/phraseprogress") (td-progress beat start end)))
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

;; Where a CDJ-3000X's status packet says which way the track is playing,
;; from the start of the packet.
(def td-status-flags 0x89)      ; Bit 0x40 is set while playing, in reverse too.
(def td-status-play-mode 0x9d)  ; Bit 0x02 is set while slip is active.
(def td-status-direction 0x11f) ; 0x80 in reverse, 0x00 otherwise.

(defn td-reverse
  "Which way a player is playing, from the bytes of its status packet: 0
  forward (or stopped), 1 in reverse (REV), 2 in slip reverse (SLIP REV, or
  REV with slip on). Players whose packets are too short to say send 0.

  The first packet of a slip reverse can still say plain reverse, so a 1
  may be sent about 60 ms before the 2. It is not held back, because that
  would make every reverse start late."
  [^bytes packet]
  (let [value (fn [offset] (bit-and 0xff (aget packet (int offset))))]
    (int (cond
           (<= (alength packet) td-status-direction)          0
           (zero? (bit-and 0x40 (value td-status-flags)))     0
           (not= 0x80 (value td-status-direction))            0
           (zero? (bit-and 0x02 (value td-status-play-mode))) 1
           :else                                              2))))

(defn td-seconds
  "Microseconds as seconds, for OSC."
  [micros]
  (float (/ micros 1000000.0)))

(defn td-cue-start
  "Where a CDJ-3000X cue slot starts, in seconds."
  [^org.deepsymmetry.beatlink.CdjStatus$CueSlot cue]
  (td-seconds (.startMicros cue)))

(defn td-cue-end
  "Where a CDJ-3000X loop slot ends, in seconds."
  [^org.deepsymmetry.beatlink.CdjStatus$CueSlot cue]
  (td-seconds (.endMicros cue)))

(defn td-cue-jump
  "Works out whether a player just jumped (hot cue, memory cue, needle
  search), from where it is now (`millis` into the track) and where it was
  at the last check: a jump is a move of more than a quarter of a second
  from where playing at its pitch would have taken it. Returns the hot cue
  it landed on, if any (a start within 200 ms before the new position).
  `hot-cues` are the player's CdjStatus$CueSlot hot cues."
  [player track millis pitch hot-cues now]
  (let [{:keys [last-track last-millis last-time]} (get-in @globals [:td-jumps player])]
    (swap! globals assoc-in [:td-jumps player] {:last-track track :last-millis millis :last-time now})
    (when (and (= track last-track) last-millis (not (neg? millis)))
      (let [expected (+ last-millis (* pitch (- now last-time)))]
        (when (> (Math/abs (double (- millis expected))) 250)
          (first (filter (fn [^org.deepsymmetry.beatlink.CdjStatus$CueSlot cue]
                           (<= 0 (- millis (/ (.startMicros cue) 1000)) 200))
                         hot-cues)))))))

(defn td-send-cues
  "Sends a CDJ-3000X's hot cues and loop, which only its extended status
  carries (needs Beat Link Trigger's nonspaced build): each hot cue's
  position in seconds (-1 when not set), whether a loop is playing and its
  in and out points, master tempo, key shift in semitones, whether the jog
  wheel is held, and a trigger when the player jumps to a hot cue."
  [^CdjStatus status player prefix]
  (when (.hasCueSlots status)
    (let [hot-cues  (.getHotCues status)
          by-letter (into {} (map (fn [^org.deepsymmetry.beatlink.CdjStatus$CueSlot cue] [(.letter cue) cue]))
                          hot-cues)
          loop      (.getActiveLoop status)]
      (doseq [letter "ABCDEFGH"]
        (let [cue (get by-letter letter)]
          (td-send-changed (str prefix "/hotcue/" letter) (if cue (td-cue-start cue) (float -1)))))
      (td-send-changed (str prefix "/loop") (td-flag loop))
      (td-send-changed (str prefix "/loopin") (if loop (td-cue-start loop) (float -1)))
      (td-send-changed (str prefix "/loopout") (if loop (td-cue-end loop) (float -1)))
      (td-send-changed (str prefix "/mastertempo") (td-flag (.isMasterTempo status)))
      (td-send-changed (str prefix "/keyshift") (float (/ (.getKeyShift status) 100.0)))
      (td-send-changed (str prefix "/jogtouch") (td-flag (.isJogTouched status)))
      (when (.isRunning time-finder)
        (let [pitch (if (.isPlaying status) (Util/pitchToMultiplier (.getPitch status)) 0.0)
              ^org.deepsymmetry.beatlink.CdjStatus$CueSlot hit
              (td-cue-jump player [(.getTrackSourcePlayer status) (.getRekordboxId status)]
                           (.getTimeFor time-finder (int player)) pitch hot-cues (System/currentTimeMillis))]
          (when hit
            (td-send (str prefix "/hotcuehit") (str (.letter hit)))
            (td-trigger (str prefix "/trigger/hotcue"))))))))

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
    (td-send-changed (str prefix "/reverse") (td-reverse (.getPacketBytes status)))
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
    (td-send-cues status player prefix)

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
  "Returns the section (from td-phrase-sections) that a phrase counts as,
  or an empty string for a phrase type we don't recognize."
  [entry]
  (or (when-let [kind (util/phrase-type-keyword entry)]
        (get td-phrase-sections (second (re-matches #"[a-z]+-([a-z]+)(?:-\d+)?" (name kind)))))
      ""))

(defn td-section-index
  "Builds the sections of a track: a vector of [section start-beat end-beat],
  joining neighboring phrases that count as the same section, so a drop
  made of four chorus phrases is one drop. Cached per player like the
  phrase index it is built from."
  [player structure]
  (let [phrases                   (td-phrase-index player structure)
        [cached-phrases sections] (get-in @globals [:td-section-index player])]
    (if (identical? cached-phrases phrases)
      sections
      (let [join     (fn [sections [entry start end]]
                       (let [section                    (td-phrase-section entry)
                             [last-section last-start] (peek sections)]
                         (if (= section last-section)
                           (conj (pop sections) [section last-start end])
                           (conj sections [section start end]))))
            sections (reduce join [] phrases)]
        (swap! globals assoc-in [:td-section-index player] [phrases sections])
        sections))))

(defn td-index-at
  "Finds the position in a phrase or section index of the entry that
  contains the beat, or nil if none does."
  [index beat]
  (first (keep-indexed (fn [i [_ start end]] (when (<= start beat (dec end)) i)) index)))

(def td-late-beats
  "How many beats after a section starts on a deck it can still fire, if
  the deck only becomes master or goes on air then: a fader brought up or
  master handed over just after the drop still drops the visuals."
  8)

(defn td-step
  "Works out the new place of a deck from its old one, given where it is
  now. `starts` maps :section and :phrase to the first beat of the section
  and phrase it is in. A trigger kind is added to :fire when playing (not
  seeking, loading or jogging while paused) carried the deck onto that
  first beat. Each start fires once until the deck moves back before it,
  so a loop fires it again.

  The beat estimate can wobble back by one beat for a moment when beat
  packets and position updates arrive out of order, so a step back of one
  beat within a quarter of a second of moving forward is ignored."
  [place track beat playing? starts now]
  (let [same?   (= track (:track place))
        last    (:beat place)
        wobble? (and same? last (= beat (dec last)) (< (- now (:moved place 0)) 250))
        beat    (if wobble? last beat)
        played? (and same? playing? last (< last beat (+ last 3)))
        fired   (when same? (into {} (remove (fn [[_ start]] (< beat start)) (:fired place))))
        fire    (filter (fn [kind] (let [start (get starts kind)]
                                     (and played? start (< last start) (<= start beat)
                                          (not= start (get fired kind)))))
                        [:section :phrase])]
    {:track   track
     :beat    beat
     :moved   (if (and same? last (= beat last)) (:moved place) now)
     :fired   (merge fired (select-keys starts fire))
     :fire    (set fire)
     ;; A section start not yet sent because the deck was neither master nor on air.
     :pending (when same? (:pending place))}))

(defn td-section-start
  "Sends a section trigger, unless the same section was triggered in the
  last half second: two synced decks reaching their drops together, or a
  deck going on air just after another, make one drop, not two."
  [section player now]
  (let [[before] (swap-vals! globals (fn [g]
                                       (if (< (- now (get-in g [:td-last-section section] 0)) 500)
                                         g
                                         (assoc-in g [:td-last-section section] now))))]
    (when-not (< (- now (get-in before [:td-last-section section] 0)) 500)
      (td-send "/blt/master/sectionstart" section (int player))
      (td-trigger (str "/blt/master/trigger/" section)))))

(defn td-send-master-place
  "Sends where the master deck is in its track: its beat, phrase and section,
  the section coming next and how many beats away it is."
  [player beat structure]
  (let [phrases  (when structure (td-phrase-index player structure))
        sections (when structure (td-section-index player structure))
        p        (when (and phrases (pos? beat)) (td-index-at phrases beat))
        s        (when (and sections (pos? beat)) (td-index-at sections beat))
        [phrase phrase-start phrase-end]    (when p (nth phrases p))
        [section section-start section-end] (when s (nth sections s))
        [next-section]                      (when s (get sections (inc s)))
        section  (or section "")]
    (td-send-changed "/blt/master/beat" (int beat))
    (td-send-changed "/blt/master/phrase" (if phrase (td-phrase-name phrase) ""))
    (td-send-changed "/blt/master/phraseprogress" (if p (td-progress beat phrase-start phrase-end) (float 0)))
    (td-send-changed "/blt/master/mood" (if structure (util/track-mood-name structure) ""))
    (td-send-changed "/blt/master/section" section)
    (td-send-changed "/blt/master/sectioncode" (int (inc (.indexOf ^java.util.List td-sections section))))
    (td-send-changed "/blt/master/sectionprogress"
                     (if s (td-progress beat section-start section-end) (float 0)))
    (td-send-changed "/blt/master/nextsection" (or next-section ""))
    (td-send-changed "/blt/master/beatstonext" (int (if next-section (- section-end beat) 0)))
    (doseq [section-name td-sections]
      (td-send-changed (str "/blt/master/in/" section-name) (td-flag (= section-name section))))))

(defn td-send-master-info
  "Sends the master deck's tempo, track, whether it is playing and which way."
  [^CdjStatus status]
  (let [player                  (.getDeviceNumber status)
        ^TrackMetadata metadata (when (.isRunning metadata-finder)
                                  (.getLatestMetadataFor metadata-finder (int player)))
        artist                  (when metadata (.getArtist metadata))]
    (td-send-changed "/blt/master/bpm" (float (td-bpm status)))
    (td-send-changed "/blt/master/track"
                     (or (when metadata (.getTitle metadata)) "")
                     (or (when artist (.label ^org.deepsymmetry.beatlink.data.SearchableItem artist)) ""))
    (td-send-changed "/blt/master/playing" (td-flag (.isPlaying status)))
    (td-send-changed "/blt/master/reverse" (td-reverse (.getPacketBytes status)))))

(defn td-send-no-master
  "Sends empty master values for when no player is tempo master."
  []
  (td-send-changed "/blt/master/bpm" (float 0))
  (td-send-changed "/blt/master/track" "" "")
  (td-send-changed "/blt/master/playing" (int 0))
  (td-send-changed "/blt/master/reverse" (int 0))
  (td-send-master-place 0 0 nil))

(defn td-update-deck
  "Follows where one deck is in its track, from its latest status. `beat`
  is the beat it is on, `structure` its phrase analysis, `packet?` true
  when a beat packet just started that beat (so the deck is playing), and
  `master?` whether it is the tempo master.

  Section triggers fire for a deck that is master or on air. A section
  that starts while the deck is neither fires later if the deck becomes
  master or goes on air within td-late-beats of its start. Phrase
  triggers fire for the master only. When the deck is master, everything
  under /blt/master is sent from it."
  [^CdjStatus status beat structure packet? master?]
  (let [player   (.getDeviceNumber status)
        track    [(.getTrackSourcePlayer status) (str (.getTrackSourceSlot status)) (.getRekordboxId status)]
        live?    (or master? (.isOnAir status))
        phrases  (when structure (td-phrase-index player structure))
        sections (when structure (td-section-index player structure))
        at       (fn [index beat] (when-let [i (when (and index (pos? beat)) (td-index-at index beat))]
                                    (nth index i)))
        raw-beat beat
        starts   {:phrase  (second (at phrases raw-beat))
                  :section (second (at sections raw-beat))}
        now      (System/currentTimeMillis)
        playing? (or packet? (.isPlaying status))
        step     (fn [place]
                   (let [place (td-step place track raw-beat playing? starts now)
                         [section start] (at sections (:beat place))]
                     (cond
                       ;; Became master or went on air soon after a section it passed: send it now.
                       (and live? (:pending place) (= start (get-in place [:pending :start]))
                            (<= (:beat place) (+ start td-late-beats)))
                       (assoc place :late (:pending place) :pending nil)

                       ;; Passed a section start while not live: hold on to it for a while.
                       (and (not live?) ((:fire place) :section) (seq section))
                       (assoc place :pending {:start start :section section})

                       (and (:pending place) (not= start (get-in place [:pending :start])))
                       (assoc place :pending nil)

                       :else place)))
        place    (get-in (swap! globals update-in [:td-places player] step) [:td-places player])
        [section start] (at sections (:beat place))]
    (when (and live? ((:fire place) :section) (seq section))
      (td-section-start section player now))
    (when-let [{:keys [section]} (:late place)]
      (td-section-start section player now))
    (when master?
      (td-send-master-info status)
      (td-send-master-place player (:beat place) structure)
      (when (and ((:fire place) :phrase) (= (:phrase starts) (second (at phrases (:beat place)))))
        (td-trigger "/blt/master/trigger/phrase")))
    place))

(defn td-master-deck
  "Returns the player number of the tempo master, or nil when there is no
  master or the master is not a player (rekordbox, or a mixer)."
  []
  (let [^DeviceUpdate master (.getTempoMaster virtual-cdj)]
    (when (instance? CdjStatus master)
      (.getDeviceNumber master))))

(defn td-packet-beat
  "The beat a beat packet starts. beat-link works it out from the last
  position it knew, and when no status update came between two beats it
  gives the previous beat again. The packet's own beat within the bar
  comes from the player's grid, so when it matches the next beat in the
  grid but not the one beat-link gave, the next beat is the right one.
  A roll on one beat repeats that beat's place in the bar, so it is left
  alone."
  [^Beat beat ^org.deepsymmetry.beatlink.data.TrackPositionUpdate update]
  (let [n    (.beatNumber update)
        grid (.beatGrid update)
        bar  (.getBeatWithinBar beat)]
    (if (and grid (pos? n) (< n (.beatCount grid))
             (not= bar (.getBeatWithinBar grid n))
             (= bar (.getBeatWithinBar grid (inc n))))
      (inc n)
      n)))

(defn td-follow
  "Follows one player from its latest status: where it is in its track, its
  section triggers, and the master values if it is master. `beat` is the
  beat a beat packet from it just started, or nil when polling, which uses
  the beat number the player reports. (beat-link's interpolated position
  can run a whole beat behind on some tracks; the player's own count
  catches up within about 150 ms of each beat packet, which the wobble
  allowance in td-step covers.) The master is the one VirtualCdj names,
  so two players both claiming it during a handoff don't fight."
  [player beat]
  (let [status (.getLatestStatusFor virtual-cdj (int player))]
    (when (instance? CdjStatus status)
      (td-update-deck status (or beat (max 0 (.getBeatNumber ^CdjStatus status))) (td-song-structure player)
                      (some? beat) (= player (td-master-deck))))))

(defn td-tick
  "Sends everything that has changed since the last tick."
  []
  (when (.isRunning virtual-cdj)
    (doseq [update (.getLatestStatus virtual-cdj)]
      (when (instance? CdjStatus update)
        (td-send-deck update)
        (td-follow (.getDeviceNumber ^CdjStatus update) nil)))
    (let [master (td-master-deck)]
      (td-send-changed "/blt/master/deck" (int (or master 0)))
      (when-not master
        (td-send-no-master)))))

(defn td-mixer-level
  "A mixer control's value, 0 to 255, as 0 to 1. Knobs with a center detent
  (trim, EQ, color) read 0.5 at the center."
  [value]
  (float (/ value 255.0)))

(defn td-send-mixer
  "Sends the state of a DJM's controls under /blt/mixer: every channel's
  fader, trim, EQ, color, CUE buttons and crossfader assignment, the
  crossfader, master and booth levels, and Beat FX. The mixer sends this to
  Pioneer's PRO DJ LINK Bridge; our beat-link announces as the bridge too
  while td-start is running."
  [^org.deepsymmetry.beatlink.MixerState state]
  (doseq [ch (range 1 (inc (.getChannelCount state)))]
    (let [prefix (str "/blt/mixer/ch" ch "/")]
      (td-send-changed (str prefix "fader") (td-mixer-level (.getFader state (int ch))))
      (td-send-changed (str prefix "trim") (td-mixer-level (.getTrim state (int ch))))
      (td-send-changed (str prefix "eqhi") (td-mixer-level (.getEqHigh state (int ch))))
      (td-send-changed (str prefix "eqmid") (td-mixer-level (.getEqMid state (int ch))))
      (td-send-changed (str prefix "eqlow") (td-mixer-level (.getEqLow state (int ch))))
      (td-send-changed (str prefix "color") (td-mixer-level (.getColor state (int ch))))
      (td-send-changed (str prefix "cue") (td-flag (.isCueOn state (int ch))))
      (td-send-changed (str prefix "cueb") (td-flag (.isCueBOn state (int ch))))
      (td-send-changed (str prefix "xfassign") (int (.getCrossfaderAssign state (int ch))))))
  (td-send-changed "/blt/mixer/crossfader" (td-mixer-level (.getCrossfader state)))
  (td-send-changed "/blt/mixer/master" (td-mixer-level (.getMaster state)))
  (td-send-changed "/blt/mixer/booth" (td-mixer-level (.getBooth state)))
  (td-send-changed "/blt/mixer/beatfx/on" (td-flag (.isBeatFxOn state)))
  (td-send-changed "/blt/mixer/beatfx/level" (td-mixer-level (.getBeatFxLevel state)))
  (td-send-changed "/blt/mixer/beatfx/select" (int (.getBeatFxSelect state)))
  (td-send-changed "/blt/mixer/beatfx/assign" (int (.getBeatFxAssign state))))

(defn td-meter-level
  "A level meter reading, 0 to MixerLevels/MAX_LEVEL (clip), as 0 to 1,
  rounded so that silence and steady levels do not resend."
  [value]
  (float (/ (Math/round (* 1000.0 (/ value (double org.deepsymmetry.beatlink.MixerLevels/MAX_LEVEL)))) 1000.0)))

(defn td-send-levels
  "Sends a DJM's level meters under /blt/mixer: each channel's peak level
  as chN/level, and the master's as masterlevel/l and masterlevel/r, from
  0 (silence) to 1 (clip). The mixer sends these about 34 times a second
  to the PRO DJ LINK Bridge once it asks for them."
  [^org.deepsymmetry.beatlink.MixerLevels levels]
  (doseq [ch (range 1 (inc (.getChannelCount levels)))]
    (td-send-changed (str "/blt/mixer/ch" ch "/level") (td-meter-level (.getChannelLevel levels (int ch)))))
  (td-send-changed "/blt/mixer/masterlevel/l" (td-meter-level (.getMasterLevel levels false)))
  (td-send-changed "/blt/mixer/masterlevel/r" (td-meter-level (.getMasterLevel levels true))))

(defn td-stop
  "Stops sending to TouchDesigner and removes everything td-start set up."
  []
  (let [{:keys [td-running td-beat-listener td-tag-listener td-position-listeners td-client
                td-mixer-listener td-mixer-requested td-levels-listener]} @globals]
    (when td-running (reset! td-running false))
    (when td-beat-listener
      (.removeBeatListener (org.deepsymmetry.beatlink.BeatFinder/getInstance) td-beat-listener))
    (when td-tag-listener
      (.removeAnalysisTagListener (org.deepsymmetry.beatlink.data.AnalysisTagFinder/getInstance)
                                  td-tag-listener ".EXT" "PSSI"))
    (doseq [listener td-position-listeners]
      (.removeTrackPositionListener time-finder listener))
    (when td-mixer-listener
      (.removeMixerStateListener virtual-cdj td-mixer-listener)
      (.setRequestingMixerState virtual-cdj (boolean td-mixer-requested)))
    (when td-levels-listener
      (.removeMixerLevelsListener virtual-cdj td-levels-listener))
    (when td-client (osc/osc-close td-client))
    (swap! globals dissoc :td-running :td-beat-listener :td-tag-listener :td-client :td-last
           :td-send-failed :td-tick-failed :td-beat-counts :td-master-beat-count :td-status-beats
           :td-phrase-index :td-section-index :td-places :td-last-section :td-trigger-counts
           :td-position-listeners :td-mixer-listener :td-mixer-requested :td-mixer-failed :td-jumps
           :td-levels-listener)))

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
        ;; Beats with each deck's place in its track, so section and phrase
        ;; triggers go out on the beat rather than at the next check.
        ;; Each listener follows one player, so there is one per player number.
        position-listeners
        (vec (for [player (range 1 7)]
               (reify org.deepsymmetry.beatlink.data.TrackPositionBeatListener
                 (movementChanged [_ _update])
                 (newBeat [_ beat update]
                   (when (.isRunning virtual-cdj)
                     (td-follow player (td-packet-beat beat update)))))))
        resend-ticks  (* 2 rate)]  ; Send everything again every two seconds.
    (swap! globals assoc :td-client (osc/osc-client host port) :td-last {} :td-running running
           :td-beat-listener beat-listener :td-tag-listener tag-listener
           :td-position-listeners position-listeners)
    ;; The mixer's controls: ask the DJM for them by announcing as the PRO DJ
    ;; LINK Bridge too, and pass each update on as it arrives.
    (let [mixer-listener (reify org.deepsymmetry.beatlink.MixerStateListener
                           (mixerStateReceived [_ state]
                             (try
                               (td-send-mixer state)
                               (catch Throwable t
                                 (when-not (:td-mixer-failed @globals)  ; Log once, not ten times a second.
                                   (swap! globals assoc :td-mixer-failed true)
                                   (timbre/error t "Problem sending mixer state to TouchDesigner"))))))]
      (swap! globals assoc :td-mixer-listener mixer-listener
             :td-mixer-requested (.isRequestingMixerState virtual-cdj))
      (.setRequestingMixerState virtual-cdj true)
      (.addMixerStateListener virtual-cdj mixer-listener))
    ;; Its level meters, which the bridge identity also asks for. They arrive
    ;; on the beat port about 34 times a second; failures are logged with the
    ;; mixer state's, once.
    (let [levels-listener (reify org.deepsymmetry.beatlink.MixerLevelsListener
                            (mixerLevelsReceived [_ levels]
                              (try
                                (td-send-levels levels)
                                (catch Throwable t
                                  (when-not (:td-mixer-failed @globals)
                                    (swap! globals assoc :td-mixer-failed true)
                                    (timbre/error t "Problem sending mixer levels to TouchDesigner"))))))]
      (swap! globals assoc :td-levels-listener levels-listener)
      (.addMixerLevelsListener virtual-cdj levels-listener))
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
