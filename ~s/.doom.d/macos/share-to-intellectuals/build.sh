#!/bin/bash
# Build locally with Apple's Command Line Tools. No contact data in the bundle.
set -euo pipefail
cd "$(dirname "$0")"
out=${1:-$(mktemp -d)}
name="Share to Intellectuals"
app="$out/$name.app"
extension="$app/Contents/PlugIns/Intellectuals.appex"
safari="$app/Contents/PlugIns/Safari.appex"
signing=${SIGNING_IDENTITY:--}
mkdir -p "$app/Contents/"{MacOS,Resources} "$extension/Contents/"{MacOS,Resources} "$safari/Contents/"{MacOS,Resources}
export CLANG_MODULE_CACHE_PATH="$out/module-cache"

plist() {
    cat > "$1/Contents/Info.plist" <<PLIST
<?xml version="1.0" encoding="UTF-8"?>
<plist version="1.0"><dict>
<key>CFBundleIdentifier</key><string>org.lr0.Intellectuals$2</string>
<key>CFBundleExecutable</key><string>$3</string>
<key>CFBundleName</key><string>$name</string>
<key>CFBundleDisplayName</key><string>$name</string>
<key>CFBundleIconFile</key><string>Intellectuals.icns</string>
<key>CFBundleVersion</key><string>3</string>
<key>CFBundleShortVersionString</key><string>1.2</string>
<key>CFBundlePackageType</key><string>$4</string>
$5
</dict></plist>
PLIST
    plutil -lint "$1/Contents/Info.plist"
}

plist "$app" "" Intellectuals APPL '
<key>LSUIElement</key><true/>
<key>CFBundleURLTypes</key><array><dict>
    <key>CFBundleURLName</key><string>org.lr0.Intellectuals.compose</string>
    <key>CFBundleURLSchemes</key><array><string>lr0-intellectuals</string></array>
</dict></array>'
plist "$extension" .Share Share XPC! '
<key>NSExtension</key><dict>
    <key>NSExtensionPointIdentifier</key><string>com.apple.share-services</string>
    <key>NSExtensionPrincipalClass</key><string>ShareController</string>
    <key>NSExtensionAttributes</key><dict>
        <key>NSExtensionActivationRule</key><dict>
            <key>NSExtensionActivationSupportsWebURLWithMaxCount</key><integer>1</integer>
        </dict>
    </dict>
</dict>'

plist "$safari" .Safari Safari XPC! '
<key>NSExtension</key><dict>
    <key>NSExtensionPointIdentifier</key><string>com.apple.Safari.web-extension</string>
    <key>NSExtensionPrincipalClass</key><string>SafariHandler</string>
</dict>'
xcrun clang -fobjc-arc -fapplication-extension -framework AppKit -framework SafariServices \
    -e _NSExtensionMain SafariHandler.m -o "$safari/Contents/MacOS/Safari"
xcrun clang -fobjc-arc -fapplication-extension -framework AppKit -framework UniformTypeIdentifiers \
    -e _NSExtensionMain ShareController.m -o "$extension/Contents/MacOS/Share"
xcrun swiftc -module-cache-path "$out/module-cache" main.swift -o "$app/Contents/MacOS/Intellectuals"
xcrun swift -module-cache-path "$out/module-cache" icon.swift "$out/Intellectuals.iconset"
iconutil -c icns "$out/Intellectuals.iconset" -o "$app/Contents/Resources/Intellectuals.icns"
cp "$app/Contents/Resources/Intellectuals.icns" "$extension/Contents/Resources/"
cp "$app/Contents/Resources/Intellectuals.icns" safari/* "$safari/Contents/Resources/"
cp "$out/Intellectuals.iconset/icon_128x128.png" "$safari/Contents/Resources/icon.png"
for plugin in "$extension" "$safari"; do
    codesign --force --sign "$signing" --entitlements Share.entitlements "$plugin"
done
codesign --force --sign "$signing" "$app"
codesign --verify --deep --strict "$app"
echo "$app"
