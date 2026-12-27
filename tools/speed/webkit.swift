// A small window with the engine of Safari. It opens the address of the first argument.
import Cocoa
import WebKit

let app = NSApplication.shared
app.setActivationPolicy(.accessory)
let window = NSWindow(contentRect: NSRect(x: 0, y: 0, width: 390, height: 760), styleMask: [.titled], backing: .buffered, defer: false)
let view = WKWebView(frame: window.contentView!.bounds, configuration: WKWebViewConfiguration())
window.contentView!.addSubview(view)
window.orderBack(nil)
view.load(URLRequest(url: URL(string: CommandLine.arguments[1])!))
DispatchQueue.main.asyncAfter(deadline: .now() + 55) { exit(1) }
app.run()
