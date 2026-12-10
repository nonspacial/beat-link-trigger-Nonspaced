# BLT component: Script CHOP callbacks for the triggers CHOP. Each channel
# jumps to 1 when its trigger arrives and falls to 0 over Decay seconds.
# The times come from blt_osc_callbacks.py; working the envelope out from
# the time on every cook means no trigger is lost, however the CHOP is used.

NAMES = ['intro', 'verse', 'buildup', 'drop', 'breakdown', 'outro', 'phrase', 'beat', 'bar', 'hotcue']

def onSetupParameters(scriptOp):
	return

def onPulse(par):
	return

def onCook(scriptOp):
	scriptOp.clear()
	scriptOp.numSamples = 1
	times = parent().fetch('blt_trigger_times', {}, storeDefault=False)
	decay = max(parent().par.Decay.eval(), 0.000001)
	now = absTime.seconds
	for name in NAMES:
		start = times.get(name)
		value = 0.0 if start is None else max(0.0, 1.0 - (now - start) / decay)
		scriptOp.appendChan(name)[0] = value
	return

def onGetCookLevel(scriptOp):
	return CookLevel.ALWAYS
