// One MIDI file to a WAV through one SoundFont, with the synth and reverb that macOS has built in.
//   swift render_midi.swift cue.mid cue.wav SECONDS bank.sf2 "1:2,2:6"     channel:program to load, a pair each
import AVFoundation

let args = CommandLine.arguments
guard args.count == 6, let seconds = Double(args[3]) else { fatalError("needs MIDI WAV SECONDS BANK PROGRAMS") }
let programs = args[5].split(separator: ",").map { $0.split(separator: ":").map { UInt8($0)! } }

func set<T>(_ unit: AVAudioUnit, _ property: AudioUnitPropertyID, _ value: T) {
    var value = value
    let status = AudioUnitSetProperty(unit.audioUnit, property, kAudioUnitScope_Global, 0, &value, UInt32(MemoryLayout<T>.size))
    guard status == noErr else { fatalError("the synth refused property \(property): \(status)") }
}

let engine = AVAudioEngine(), hall = AVAudioUnitReverb()
let synth = AVAudioUnitMIDIInstrument(audioComponentDescription: AudioComponentDescription(
    componentType: kAudioUnitType_MusicDevice, componentSubType: kAudioUnitSubType_MIDISynth,
    componentManufacturer: kAudioUnitManufacturer_Apple, componentFlags: 0, componentFlagsMask: 0))
let format = AVAudioFormat(standardFormatWithSampleRate: 48000, channels: 2)!
hall.loadFactoryPreset(.largeHall2)
hall.wetDryMix = 35
engine.attach(synth)
engine.attach(hall)
engine.connect(synth, to: hall, format: format)
engine.connect(hall, to: engine.mainMixerNode, format: format)
set(synth, kMusicDeviceProperty_SoundBankURL, URL(fileURLWithPath: args[4]) as CFURL)
try engine.enableManualRenderingMode(.offline, format: format, maximumFrameCount: 4096)
try engine.start()

// The synth plays only what it was told to load beforehand.
for preload in [UInt32(1), 0] {
    set(synth, kAUMIDISynthProperty_EnablePreload, preload)
    for p in programs { synth.sendProgramChange(p[1], onChannel: p[0]) }
}
let player = AVAudioSequencer(audioEngine: engine)
try player.load(from: URL(fileURLWithPath: args[1]), options: [])
for track in player.tracks { track.destinationAudioUnit = synth }
player.prepareToPlay()
try player.start()

let file = try AVAudioFile(forWriting: URL(fileURLWithPath: args[2]), settings: format.settings)
let buffer = AVAudioPCMBuffer(pcmFormat: engine.manualRenderingFormat, frameCapacity: 4096)!
let total = AVAudioFramePosition(seconds * 48000)
var refused = 0
while engine.manualRenderingSampleTime < total {
    let count = AVAudioFrameCount(min(4096, total - engine.manualRenderingSampleTime))
    switch try engine.renderOffline(count, to: buffer) {
    case .success:
        try file.write(from: buffer)
        refused = 0
    case .cannotDoInCurrentContext:   // Apple's word for "try again"
        refused += 1
        if refused > 1000 { fatalError("the synth will not render") }
        usleep(5000)
    default: fatalError("rendering stopped early")
    }
}
