"""Regenerate the original arcade score and effects (Python + NumPy, optional)."""
from pathlib import Path
import wave

import numpy as np


RATE = 22050
OUT = Path(__file__).resolve().parents[1] / "assets" / "audio"
OUT.mkdir(exist_ok=True)
rng = np.random.default_rng(531)


def clock(seconds):
    return np.arange(round(seconds * RATE)) / RATE


def save(name, samples):
    pcm = (np.clip(samples, -0.97, 0.97) * 32767).astype("<i2")
    with wave.open(str(OUT / (name + ".wav")), "wb") as stream:
        stream.setparams((1, 2, RATE, len(pcm), "NONE", "PCM"))
        stream.writeframes(pcm.tobytes())


def note(midi, seconds, voice):
    t = clock(seconds)
    phase = 2*np.pi * (440 * 2**((midi-69)/12)) * t
    if voice == "pluck":
        sound = np.sin(phase + 2.1*np.exp(-18*t)*np.sin(2*phase))
        decay = 4.8
    elif voice == "bass":
        sound = 0.75*np.sin(phase) + 0.25*np.sin(2*phase + np.sin(phase))
        decay = 2.2
    else:
        sound = (np.sin(phase) + 0.36*np.sin(3*phase) + 0.18*np.sin(5*phase))/1.54
        decay = 2.6
    return sound * np.minimum(t/.006, 1) * np.minimum((seconds-t)/.035, 1) * np.exp(-decay*t)


def drums(kind):
    t = clock(.22 if kind != "hat" else .072)
    if kind == "kick":
        return np.sin(2*np.pi*(48*t + 1.9*(1-np.exp(-48*t)))) * np.exp(-20*t)
    noise = rng.uniform(-1, 1, len(t))
    if kind == "hat":
        return np.diff(noise, prepend=0)*.5*np.exp(-65*t)
    return (.65*noise + .35*np.sin(2*np.pi*176*t))*np.exp(-25*t)


def score(name, tempo, roots, melody, boss=False):
    beat = 60/tempo
    mix = np.zeros(round(len(roots)*4*beat*RATE))
    kit = {k: drums(k) for k in ("kick", "snare", "hat")}

    def put(at, signal, gain):
        start = round(at*beat*RATE) % len(mix)
        n = min(len(signal), len(mix)-start)
        mix[start:start+n] += signal[:n]*gain
        if n < len(signal):
            mix[:len(signal)-n] += signal[n:]*gain

    for bar, root in enumerate(roots):
        at = bar*4
        for i in range(8):
            put(at+i/2, kit["hat"], .09 if i % 2 else .065)
        for offset in ([0, 1.5, 2.5, 3.5] if boss else [0, 2, 2.75]):
            put(at+offset, kit["kick"], .36)
        for offset in [1,3]:
            put(at+offset, kit["snare"], .25)
        for i, offset in enumerate([0,.75,1.5,2,2.75,3.5]):
            put(at+offset, note(root+[0,0,7,0,12,7][i], beat*.42, "bass"), .34)
        for i, interval in enumerate([0,7,12,7,3,7,12,15]):
            put(at+i/2, note(root+12+interval, beat*.47, "pluck"), .12)
        for offset, pitch, length in melody[bar % len(melody)]:
            phrase = note(root+24+pitch, length*beat, "lead")
            put(at+offset, phrase, .30)
            put(at+offset+.375, phrase, .065)
    save(name, np.tanh(mix*1.3))


score("strait", 145, [45,41,48,43,45,41,43,40], [
    [(0,7,.65),(.75,10,.24),(1,12,1),(2.5,7,.45),(3,3,.75)],
    [(0,12,.8),(1,10,.45),(1.5,7,1),(3,5,.4),(3.5,7,.4)],
    [(0,3,.55),(.75,7,.45),(1.5,10,.9),(2.5,12,.9)],
    [(0,7,.7),(1,5,.4),(1.5,3,.7),(2.5,2,.45),(3,7,.8)]])
score("regent", 168, [38,38,41,37,38,43,39,37], [
    [(0,0,.45),(.5,7,.45),(1,12,.8),(2.25,13,.4),(2.75,12,.4),(3.25,7,.65)],
    [(0,3,.65),(.75,2,.25),(1,0,.65),(2,7,.4),(2.5,6,.45),(3,3,.8)],
    [(0,12,.7),(1,10,.7),(2,7,.7),(3,5,.45),(3.5,3,.4)],
    [(0,7,1.15),(1.5,6,.35),(2,3,.7),(3,2,.35),(3.5,0,.45)]], boss=True)
score("hangar", 112, [48,43,45,41], [
    [(0,7,1.3),(1.75,12,.65),(3,10,.65)],
    [(0,7,1.2),(1.5,3,.7),(2.5,5,1.2)]])


def sweep(seconds, start, end, rough=0):
    t = clock(seconds)
    hz = start*(end/start)**(t/seconds)
    phase = np.cumsum(hz)*2*np.pi/RATE
    return (np.sin(phase)+rough*np.sin(3*phase))/(1+rough) * np.minimum(1,t/.003)*np.exp(-3*t/seconds)


def blast(seconds, depth):
    t = clock(seconds)
    noise = rng.uniform(-1,1,len(t))
    rumble = np.convolve(noise,np.ones(19)/19,mode="same")
    return (noise*.35 + rumble*1.4)*np.exp(-4*t/seconds) + .55*sweep(seconds,depth,30)


def chime(notes, step):
    out = np.zeros(round((step*len(notes)+.28)*RATE))
    for i,n in enumerate(notes):
        phrase = note(n,.28,"pluck")
        j = round(i*step*RATE)
        out[j:j+len(phrase)] += .65*phrase
    return out


t = clock(.8)
save("alert", .44*np.sin(2*np.pi*(405*t + 35*t*t))*np.minimum(1,t/.02)*
     np.clip((.52-t)/.07,0,1) + .12*np.sin(2*np.pi*96*t)*np.exp(-5*t))
save("gun", .56*sweep(.095,1350,310,.16))
save("rocket", .6*sweep(.31,180,740,.18)+.24*blast(.31,125))
save("detonate", .88*blast(.37,135))
save("damage", .86*blast(.65,205))
save("collect", chime([79,86],.055))
save("install", chime([72,76,79,84,91],.07))
save("cannon", .85*blast(.52,300))
t = clock(1.55)
rupture = np.zeros(len(t))
for start,duration,hz in [(0,.52,220),(.17,.59,170),(.41,1.14,115)]:
    part=blast(duration,hz)
    j=round(start*RATE)
    rupture[j:j+len(part)] += .72*part
save("rupture",np.tanh(rupture))
save("hit", .42*sweep(.038, 1950, 620, .25))
save("graze", .38*sweep(.045, 2400, 3600, .35))
save("cancel", np.tanh(.75*chime([79,84,88,91,96], .042)))
save("victory",chime([67,72,76,79,84,88,91],.15))
save("lost",chime([67,63,58,55,48],.22))
