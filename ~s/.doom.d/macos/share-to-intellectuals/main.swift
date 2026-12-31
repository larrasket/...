import AppKit

// The extensions pass a web URL and optional title. The helper owns the
// emacsclient connection and never reads the mailing list or sends mail.
final class ShareApp: NSObject, NSApplicationDelegate {
    private var pending = 0

    func applicationDidFinishLaunching(_ notification: Notification) {
        // A manual launch has no URL to process.
        if pending == 0 { NSApp.terminate(nil) }
    }

    func application(_ application: NSApplication, open urls: [URL]) {
        for request in urls {
            guard request.scheme == "lr0-intellectuals", request.host == "compose",
                  let components = URLComponents(url: request, resolvingAgainstBaseURL: false),
                  let value = components.queryItems?.first(where: { $0.name == "url" })?.value,
                  let url = URL(string: value),
                  ["https", "http"].contains(url.scheme?.lowercased() ?? ""),
                  url.host?.isEmpty == false else { continue }
            let title = components.queryItems?.first(where: { $0.name == "title" })?.value ?? ""
            pending += 1
            let workspace = NSWorkspace.shared
            workspace.openApplication(at: URL(fileURLWithPath: "/Applications/Emacs.app"),
                                      configuration: .init()) { app, error in
                let failure = error?.localizedDescription ?? self.compose(url, title: title)
                DispatchQueue.main.async {
                    if let failure {
                        let alert = NSAlert()
                        alert.messageText = "Couldn’t open the Intellectuals draft"
                        alert.informativeText = failure
                        NSApp.activate(ignoringOtherApps: true)
                        alert.runModal()
                    } else {
                        app?.activate(options: [])
                    }
                    self.pending -= 1
                    if self.pending == 0 { NSApp.terminate(nil) }
                }
            }
        }
    }

    private func compose(_ url: URL, title: String) -> String? {
        // Neither value can introduce Lisp syntax.
        func argument(_ text: String) -> String {
            let data = Data(text.utf8).base64EncodedString()
            return "(decode-coding-string (base64-decode-string \"\(data)\") 'utf-8)"
        }
        let form = "(salih/share-to-intellectuals \(argument(url.absoluteString)) \(argument(title)))"
        let deadline = Date().addingTimeInterval(30)
        repeat {
            let task = Process()
            task.executableURL = URL(fileURLWithPath: "/opt/homebrew/bin/emacsclient")
            task.arguments = ["--eval", form]
            task.standardOutput = FileHandle.nullDevice
            let pipe = Pipe()
            task.standardError = pipe
            do { try task.run() } catch { return error.localizedDescription }
            let data = pipe.fileHandleForReading.readDataToEndOfFile()
            task.waitUntilExit()
            if task.terminationStatus == 0 { return nil }
            let message = String(decoding: data, as: UTF8.self)
            // Only retry before connecting. A Lisp error must not create a second draft.
            guard message.contains("can't find socket") || message.contains("connect to socket") else {
                return message
            }
            Thread.sleep(forTimeInterval: 0.4)
        } while Date() < deadline
        return "Emacs did not start its server within 30 seconds."
    }
}

let delegate = ShareApp()
NSApplication.shared.delegate = delegate
NSApplication.shared.run()
