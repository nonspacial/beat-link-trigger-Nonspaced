# BLT callbacks. Edit these, or set the BLT component's Callbacks parameter
# to your own DAT with the same functions, so updating the .tox keeps them.

def onSectionStart(section, deck):
	"""A section started on the beat, on the master or an on-air deck.
	section is 'intro', 'verse', 'buildup', 'drop', 'breakdown' or 'outro';
	deck is the player it started on."""
	return

def onPhraseStart():
	"""A new phrase started on the master deck."""
	return

def onHotCue(deck, letter):
	"""A deck jumped to one of its hot cues ('A' to 'H'), by a hot cue
	press or otherwise. CDJ-3000X only."""
	return

def onMasterChange(deck):
	"""The tempo master moved to another player (0: no master)."""
	return
