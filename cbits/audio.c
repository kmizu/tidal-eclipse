#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <mmsystem.h>
#include <stdint.h>
#include <string.h>

enum { TRACKS = 6, FX = 11, PAUSE = 6, BLOCK = 256, BUFFERS = 4 };
typedef struct { const int16_t *pcm; DWORD length; } Clip;
typedef struct { Clip clip; DWORD cursor; int gain; } Voice;
static Clip music[TRACKS], sounds[FX];
static Voice voices[16];
static const int gains[FX] = {32,54,64,78,62,70,76,88,24,26,74};
static HWAVEOUT device;
static WAVEHDR headers[BUFFERS];
static int16_t blocks[BUFFERS][BLOCK];
static int track = -1, next_buffer, prepared;
static DWORD beat;

static DWORD le32(const BYTE *p) {
    DWORD v;
    memcpy(&v, p, sizeof v);
    return v;
}

static Clip resource_clip(int id) {
    HMODULE mod = GetModuleHandleW(NULL);
    HRSRC r = FindResourceW(mod, MAKEINTRESOURCEW(id), MAKEINTRESOURCEW(10));
    if (!r) return (Clip){0};
    const BYTE *p = LockResource(LoadResource(mod,r));
    DWORD bytes = SizeofResource(mod,r);
    for (DWORD i = 12; p && i + 8 <= bytes;) {
        DWORD n = le32(p+i+4);
        if (n > bytes-i-8) break;
        if (!memcmp(p+i,"data",4)) return (Clip){(const int16_t *)(p+i+8), n/2};
        i += 8+n+(n&1);
    }
    return (Clip){0};
}

void sound_close(void) {
    if (!device) return;
    waveOutReset(device);
    for (int i=0; i<prepared; ++i) waveOutUnprepareHeader(device,&headers[i],sizeof(WAVEHDR));
    waveOutClose(device);
    device = NULL;
    prepared = 0;
}

void sound_open(void) {
    for (int i=0; i<TRACKS; ++i) music[i] = resource_clip(201+i);
    for (int i=0; i<FX; ++i) sounds[i] = resource_clip(211+i);
    WAVEFORMATEX fmt = {WAVE_FORMAT_PCM,1,22050,44100,2,16,0};
    if (waveOutOpen(&device,WAVE_MAPPER,&fmt,0,0,CALLBACK_NULL) != MMSYSERR_NOERROR) {
        device = NULL;
        return;
    }
    for (int i=0; i<BUFFERS; ++i) {
        headers[i].lpData = (LPSTR)blocks[i];
        headers[i].dwBufferLength = sizeof blocks[i];
        if (waveOutPrepareHeader(device,&headers[i],sizeof(WAVEHDR)) != MMSYSERR_NOERROR) {
            sound_close();
            return;
        }
        ++prepared;
    }
}

static void trigger(int fx) {
    unsigned slot = 0;
    for (unsigned i=0; i<sizeof voices/sizeof *voices; ++i) {
        if (!voices[i].clip.length) { slot = i; break; }
        if (voices[i].clip.length-voices[i].cursor < voices[slot].clip.length-voices[slot].cursor)
            slot = i;
    }
    voices[slot] = (Voice){sounds[fx],0,gains[fx]};
}

static int16_t mix_sample(void) {
    Clip song = music[track];
    int sum = 0;
    if (beat < song.length) {
        sum = song.pcm[beat++] * 44 / 100;
        if (beat == song.length && track < 4) beat = 0;
    }
    for (unsigned i=0; i<sizeof voices/sizeof *voices; ++i) {
        Voice *v = &voices[i];
        if (!v->clip.length) continue;
        sum += v->clip.pcm[v->cursor++] * v->gain / 100;
        if (v->cursor == v->clip.length) v->clip.length = 0;
    }
    return (int16_t)(sum > 32767 ? 32767 : sum < -32767 ? -32767 : sum);
}

void sound_frame(int scene, int cues) {
    if (!device) return;
    if (scene != PAUSE && scene != track) {
        track = scene;
        beat = 0;
        memset(voices,0,sizeof voices);
    }
    for (int i=0; i<FX; ++i) if (cues & (1<<i)) trigger(i);
    for (int n=0; n<BUFFERS; ++n) {
        WAVEHDR *out = &headers[next_buffer];
        if (out->dwFlags & WHDR_INQUEUE) break;
        for (int i=0; i<BLOCK; ++i) blocks[next_buffer][i] = scene == PAUSE ? 0 : mix_sample();
        if (waveOutWrite(device,out,sizeof(WAVEHDR)) != MMSYSERR_NOERROR) break;
        next_buffer = (next_buffer+1)%BUFFERS;
    }
}
