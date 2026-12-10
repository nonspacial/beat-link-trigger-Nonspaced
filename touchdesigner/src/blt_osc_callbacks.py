# BLT component: OSC In DAT callbacks. Turns the Beat Link Trigger show's
# messages into trigger times (for the triggers CHOP), the info table and calls to the user's
# callbacks DAT. Generated into the .tox by build_blt_tox.py; edit here.

def _callbacks():
	dat = parent().par.Callbacks.eval()
	return dat if dat is not None else op('callbacks')

def _call(name, *args):
	dat = _callbacks()
	func = getattr(dat.module, name, None) if dat is not None else None
	if func is not None:
		try:
			func(*args)
		except Exception as e:
			debug('BLT callback', name, 'failed:', e)

def _set(key, value):
	table = op('info')
	if table[key, 1] is None:
		table.appendRow([key, value])
	else:
		table[key, 1] = value

def _pulse(name):
	times = parent().fetch('blt_trigger_times', {}, storeDefault=False)
	times[name] = absTime.seconds
	parent().store('blt_trigger_times', times)

def onReceiveOSC(dat, rowIndex, message, byteData, timeStamp, address, args, peer):
	if address.startswith('/blt/master/trigger/'):
		name = address.rsplit('/', 1)[1]
		_pulse(name)
		if name == 'phrase':
			_call('onPhraseStart')
	elif address == '/blt/master/sectionstart':
		section = str(args[0]) if args else ''
		deck = int(args[1]) if len(args) > 1 else 0
		_set('lastsection', section)
		_set('lastdeck', deck)
		_call('onSectionStart', section, deck)
	elif address.startswith('/blt/deck/') and address.endswith('/hotcuehit'):
		deck = int(address.split('/')[3])
		letter = str(args[0]) if args else ''
		_pulse('hotcue')
		_set('lasthotcue', letter)
		_set('lasthotcuedeck', deck)
		_call('onHotCue', deck, letter)
	elif address == '/blt/master/beatcount':
		_pulse('beat')
	elif address == '/blt/master/barbeat':
		if args and int(args[0]) == 1:
			_pulse('bar')
	elif address == '/blt/master/track':
		_set('track', args[0] if args else '')
		_set('artist', args[1] if len(args) > 1 else '')
	elif address in ('/blt/master/section', '/blt/master/nextsection', '/blt/master/phrase', '/blt/master/mood'):
		_set(address.rsplit('/', 1)[1], args[0] if args else '')
	elif address == '/blt/master/deck':
		deck = int(args[0]) if args else 0
		if op('info')['masterdeck', 1].val != str(deck):
			_set('masterdeck', deck)
			_call('onMasterChange', deck)
	return
