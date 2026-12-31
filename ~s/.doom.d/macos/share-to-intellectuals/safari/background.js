browser.action.onClicked.addListener(async (tab) => {
  let opened = false;
  if (/^https?:\/\//i.test(tab.url)) {
    try {
      opened = await browser.runtime.sendNativeMessage("org.lr0.Intellectuals", tab.url);
    } catch {
      // Report the failure on this tab without logging its URL.
    }
  }
  await browser.action.setBadgeText({ tabId: tab.id, text: opened ? "" : "!" });
});
