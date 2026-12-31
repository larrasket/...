import AppKit

let directory = URL(fileURLWithPath: CommandLine.arguments[1])
try FileManager.default.createDirectory(at: directory, withIntermediateDirectories: true)
for size in [16, 32, 128, 256, 512] {
    for scale in [1, 2] {
        let pixels = size * scale
        let bitmap = NSBitmapImageRep(bitmapDataPlanes: nil, pixelsWide: pixels, pixelsHigh: pixels,
            bitsPerSample: 8, samplesPerPixel: 4, hasAlpha: true, isPlanar: false,
            colorSpaceName: .deviceRGB, bytesPerRow: 0, bitsPerPixel: 0)!
        NSGraphicsContext.saveGraphicsState()
        NSGraphicsContext.current = NSGraphicsContext(bitmapImageRep: bitmap)
        let factor = CGFloat(pixels) / 100
        NSGraphicsContext.current!.cgContext.scaleBy(x: factor, y: factor)
        let tile = NSBezierPath(roundedRect: NSMakeRect(7, 7, 86, 86), xRadius: 20, yRadius: 20)
        NSGradient(starting: NSColor(srgbRed: 0.39, green: 0.32, blue: 0.93, alpha: 1),
                   ending: NSColor(srgbRed: 0.10, green: 0.22, blue: 0.67, alpha: 1))!
            .draw(in: tile, angle: -90)
        NSColor.white.setFill()
        NSBezierPath(roundedRect: NSMakeRect(20, 30, 60, 40), xRadius: 6, yRadius: 6).fill()
        let flap = NSBezierPath()
        flap.move(to: NSMakePoint(20, 65))
        flap.line(to: NSMakePoint(50, 44))
        flap.line(to: NSMakePoint(80, 65))
        flap.lineWidth = 4
        NSColor(srgbRed: 0.25, green: 0.27, blue: 0.8, alpha: 1).setStroke()
        flap.stroke()
        NSGraphicsContext.restoreGraphicsState()
        let file = "icon_\(size)x\(size)\(scale == 2 ? "@2x" : "").png"
        try bitmap.representation(using: .png, properties: [:])!.write(to: directory.appendingPathComponent(file))
    }
}
