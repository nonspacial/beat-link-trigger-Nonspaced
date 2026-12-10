# Builds the test view in BLT_tests.toe: a 1280x720 picture of what the BLT
# component receives. Text: BPM, master deck, section, next section and
# beats to it, track, last trigger. Background flash: white on a drop, blue
# on a breakdown, orange on a buildup, magenta on a hot cue hit, a faint
# pulse on each beat.
# Run inside TouchDesigner after build_blt_tox.py.

VIEW_TEXT = '''
def onFrameStart(frame):
	master = op('BLT/master')
	info = op('BLT/info')
	def chan(name):
		c = master[name]
		return float(c) if c is not None else 0.0
	mixer = op('BLT/mixer')
	def mix(name):
		c = mixer[name]
		return float(c) if c is not None else 0.0
	def cell(key):
		c = info[key, 1]
		return c.val if c is not None else ''
	op('view_text').par.text = (
		'BPM {:.2f}    master deck {}\\n'
		'{}  ->  {} in {} beats\\n'
		'{}  -  {}\\n'
		'last trigger: {} (deck {})   hot cue {} (deck {})\\n'
		'faders {:.2f} {:.2f} {:.2f} {:.2f}   xf {:.2f}   fx {}'
	).format(chan('bpm'), int(chan('deck')),
	         cell('section') or '-', cell('nextsection') or '-', int(chan('beatstonext')),
	         cell('track') or '-', cell('artist') or '-',
	         cell('lastsection') or '-', cell('lastdeck') or '-',
	         cell('lasthotcue') or '-', cell('lasthotcuedeck') or '-',
	         mix('ch1/fader'), mix('ch2/fader'), mix('ch3/fader'), mix('ch4/fader'), mix('crossfader'),
	         'on' if mix('beatfx/on') else 'off')
	return
'''


TEST_CALLBACKS = '''
# Test callbacks for BLT_tests.toe: the BLT component's Callbacks parameter
# points here, and every event lands in trigger_log with its time.

def _log(event, detail=''):
	log = op('trigger_log')
	log.appendRow(['{:.3f}'.format(absTime.seconds), event, detail])
	while log.numRows > 200:
		log.deleteRow(1)

def onSectionStart(section, deck):
	_log('section', '{} deck {}'.format(section, deck))

def onPhraseStart():
	_log('phrase')

def onHotCue(deck, letter):
	_log('hotcue', '{} deck {}'.format(letter, deck))

def onMasterChange(deck):
	_log('master', deck)
'''


def build(where):
	for name in ['view_flash', 'view_text', 'view_over', 'out_view', 'view_update', 'view', 'test_callbacks', 'trigger_log']:
		old = where.op(name)
		if old is not None:
			old.destroy()
	t = "op('BLT/triggers')"
	flash = where.create(constantTOP, 'view_flash')
	flash.nodeX, flash.nodeY = 300, 200
	flash.par.outputresolution = 'custom'
	flash.par.resolutionw, flash.par.resolutionh = 1280, 720
	flash.par.colorr.expr = f"min(1, {t}['drop'] + {t}['buildup'] + {t}['hotcue'] + 0.15 * {t}['beat'])"
	flash.par.colorg.expr = f"min(1, {t}['drop'] + 0.5 * {t}['buildup'] + 0.15 * {t}['beat'])"
	flash.par.colorb.expr = f"min(1, {t}['drop'] + {t}['breakdown'] + {t}['hotcue'] + 0.15 * {t}['beat'])"
	text = where.create(textTOP, 'view_text')
	text.nodeX, text.nodeY = 300, 50
	text.par.outputresolution = 'custom'
	text.par.resolutionw, text.par.resolutionh = 1280, 720
	text.par.fontsizex = 44
	text.par.bgalpha = 0
	over = where.create(overTOP, 'view_over')
	over.nodeX, over.nodeY = 500, 120
	text.outputConnectors[0].connect(over.inputConnectors[0])
	flash.outputConnectors[0].connect(over.inputConnectors[1])
	out = where.create(nullTOP, 'out_view')
	out.nodeX, out.nodeY = 700, 120
	over.outputConnectors[0].connect(out)
	update = where.create(executeDAT, 'view_update')
	update.nodeX, update.nodeY = 300, -100
	update.text = VIEW_TEXT
	update.par.framestart = True
	# A container showing the view, for a Panel pane (TouchDesigner shows a
	# pane's owner, which has to be a COMP).
	box = where.create(containerCOMP, 'view')
	box.nodeX, box.nodeY = 900, 120
	box.par.w, box.par.h = 1280, 720
	box.par.top = out.name  # Relative to the container's parent network.
	log = where.create(tableDAT, 'trigger_log')
	log.nodeX, log.nodeY = 500, -250
	log.clear()
	log.appendRow(['time', 'event', 'detail'])
	callbacks = where.create(textDAT, 'test_callbacks')
	callbacks.nodeX, callbacks.nodeY = 300, -250
	callbacks.text = TEST_CALLBACKS
	where.op('BLT').par.Callbacks = callbacks.name  # Relative to BLT's parent network.
	return out


out = build(op('/project1'))
result = {'view': out.path, 'errors': {o.name: o.errors() for o in op('/project1').children if o.errors()}}
