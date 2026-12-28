// Studio's tests open windows up to 1600 by 1000, and macOS shrinks a window to fit its screen.
import CoreGraphics

let display = CGMainDisplayID()
let options = [kCGDisplayShowDuplicateLowResolutionModes: true] as CFDictionary
let modes = (CGDisplayCopyAllDisplayModes(display, options) as! [CGDisplayMode]).filter { $0.isUsableForDesktopGUI() }
print("Sizes", Set(modes.map { "\($0.width)x\($0.height)" }).sorted())
let largest = modes.max { $0.width * $0.height < $1.width * $1.height }!
var change: CGDisplayConfigRef?
CGBeginDisplayConfiguration(&change)
CGConfigureDisplayWithDisplayMode(change, display, largest, nil)
let result = CGCompleteDisplayConfiguration(change, .forSession)
print("Now \(CGDisplayPixelsWide(display))x\(CGDisplayPixelsHigh(display)), result \(result.rawValue)")
