# Builds the BLT component (BLT.tox) inside a running TouchDesigner.
#
# Run it in TouchDesigner (Textport: run this file, or paste it), with
# SRC set to this folder. It makes /project1/BLT from scratch and saves it
# as doc/modules/ROOT/attachments/BLT.tox. The component listens for the Beat Link
# Trigger "TouchDesigner OSC" show (see the user guide page of that name).

import os

SRC = globals().get('SRC') or os.path.dirname(os.path.abspath(__file__))
# The user guide offers it for download, beside the show file.
TOX = os.path.join(os.path.dirname(os.path.dirname(SRC)), 'doc', 'modules', 'ROOT', 'attachments', 'BLT.tox')


def read(name):
	with open(os.path.join(SRC, name), encoding='utf-8') as f:
		return f.read()


def place(o, x, y):
	o.nodeX, o.nodeY = x, y
	return o


def wire(a, b):
	a.outputConnectors[0].connect(b)


def create_with_callbacks(c, op_type, name, callbacks):
	"""Creates an operator that has a callbacks DAT, points it at ours and
	removes the default callbacks DAT TouchDesigner makes alongside it."""
	before = set(c.children)
	o = c.create(op_type, name)
	o.par.callbacks = callbacks.name
	for extra in set(c.children) - before - {o}:
		extra.destroy()
	return o


def build(where):
	old = where.op('BLT')
	if old is not None:
		old.destroy()
	c = where.create(baseCOMP, 'BLT')
	c.color = (0.2, 0.45, 0.6)
	c.comment = 'Beat Link Trigger: master deck, sections and drop/breakdown triggers over OSC.'

	page = c.appendCustomPage('BLT')
	p = page.appendInt('Port', label='OSC Port')[0]
	p.default, p.val, p.normMin, p.normMax = 10000, 10000, 1024, 65535
	p.clampMin, p.min, p.clampMax, p.max = True, 1, True, 65535
	p = page.appendToggle('Active', label='Active')[0]
	p.default, p.val = True, True
	p = page.appendFloat('Decay', label='Trigger Decay (s)')[0]
	p.default, p.val, p.normMin, p.normMax, p.clampMin, p.min = 1.0, 1.0, 0, 8, True, 0
	p = page.appendDAT('Callbacks', label='Callbacks DAT')[0]
	p.help = ('A DAT with onSectionStart(section, deck), onPhraseStart(), onHotCue(deck, letter) and '
	          'onMasterChange(deck). Empty: the callbacks DAT inside.')

	# Numbers: one OSC In CHOP. Text and events: an OSC In DAT on the same port.
	osc = place(c.create(oscinCHOP, 'oscin'), -600, 200)
	osc.par.port.expr = 'parent().par.Port'
	osc.par.active.expr = 'parent().par.Active'
	handler = place(c.create(textDAT, 'osc_callbacks'), -400, -200)
	handler.text = read('blt_osc_callbacks.py')
	osc_dat = place(create_with_callbacks(c, oscinDAT, 'oscin_dat', handler), -600, -200)
	osc_dat.par.port.expr = 'parent().par.Port'
	osc_dat.par.active.expr = 'parent().par.Active'
	osc_dat.par.shared = True
	osc_dat.par.clamp = True
	osc_dat.par.maxlines = 50
	user = place(c.create(textDAT, 'callbacks'), -400, -350)
	user.text = read('blt_callbacks.py')

	# Master deck channels: bpm, deck, beat, sectioncode, in/drop, ...
	sel = place(c.create(selectCHOP, 'select_master'), -400, 300)
	sel.par.chops = osc.name
	sel.par.channames = 'blt/master/*'
	drop = place(c.create(deleteCHOP, 'delete_sectionstart'), -250, 300)
	drop.par.delchannels = 'on'
	drop.par.delscope = 'blt/master/sectionstart'  # Its deck number; the event itself comes through the DAT.
	ren = place(c.create(renameCHOP, 'rename_master'), -100, 300)
	ren.par.renamefrom = 'blt/master/*'
	ren.par.renameto = '*'
	master = place(c.create(nullCHOP, 'master'), 50, 300)
	wire(sel, drop)
	wire(drop, ren)
	wire(ren, master)

	# Every deck's channels: deck1/bpm, deck1/onair, ...
	sel = place(c.create(selectCHOP, 'select_decks'), -400, 150)
	sel.par.chops = osc.name
	sel.par.channames = 'blt/deck/*'
	ren = place(c.create(renameCHOP, 'rename_decks'), -250, 150)
	ren.par.renamefrom = 'blt/deck/*'
	ren.par.renameto = 'deck*'
	decks = place(c.create(nullCHOP, 'decks'), -100, 150)
	wire(sel, ren)
	wire(ren, decks)

	# The DJM's controls: ch1/fader, ch1/eqhi, crossfader, beatfx/on, ...
	# (0 to 1, from the mixer state the show asks the DJM for).
	sel = place(c.create(selectCHOP, 'select_mixer'), -400, 450)
	sel.par.chops = osc.name
	sel.par.channames = 'blt/mixer/*'
	ren = place(c.create(renameCHOP, 'rename_mixer'), -250, 450)
	ren.par.renamefrom = 'blt/mixer/*'
	ren.par.renameto = '*'
	mixer = place(c.create(nullCHOP, 'mixer'), -100, 450)
	wire(sel, ren)
	wire(ren, mixer)

	# Triggers: an envelope per section, phrase, beat and bar, jumping to 1
	# when the trigger arrives and falling to 0 over Decay seconds. Worked out
	# from the trigger times on every frame, so none is missed.
	envelopes = place(c.create(textDAT, 'triggers_callbacks'), -250, -50)
	envelopes.text = read('blt_envelopes.py')
	triggers = place(create_with_callbacks(c, scriptCHOP, 'triggers', envelopes), 50, 0)

	info = place(c.create(tableDAT, 'info'), -100, -200)
	info.clear()
	for key in ['track', 'artist', 'section', 'nextsection', 'phrase', 'mood', 'masterdeck', 'lastsection', 'lastdeck',
	            'lasthotcue', 'lasthotcuedeck']:
		info.appendRow([key, ''])

	outs = [(master, 'master'), (triggers, 'triggers'), (decks, 'decks'), (mixer, 'mixer')]
	for i, (src, label) in enumerate(outs):
		o = place(c.create(outCHOP, 'out_' + label), 300, 450 - i * 150)
		o.par.label = label
		wire(src, o)
	o = place(c.create(outDAT, 'out_info'), 300, -200)
	o.par.label = 'info'
	wire(info, o)
	return c


blt = build(op('/project1'))
blt.save(TOX)
result = {'tox': TOX, 'children': len(blt.children)}
