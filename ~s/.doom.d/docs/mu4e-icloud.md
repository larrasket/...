# Using mu4e with Apple Mail

Keep Apple Mail running if you rely on its Mac rules. They move messages
into iCloud folders. Every five minutes while mu4e is running, mbsync
syncs those folders and mu indexes the local copies under `~/mailbox`.
Apple Mail's own database stays separate.

Use `SPC o i` for Personal plus Inbox. A message can briefly appear there
before Mail files it. Run `M-x mu4e-update-mail-and-index` to refresh now.

Threads with two or more replies start folded. The first message keeps its
normal header with a blue reply count at the far right. For example,
`1 unread  ·  5 ❯` means five hidden replies, one of them unread. Long
subjects shorten to fit. Press `Tab` to toggle that thread or `Shift-Tab` to
toggle all threads. A direct jump to a reply keeps it visible.

| Bookmark key | Folder |
| --- | --- |
| `p` | Personal |
| `i` | INBOX |
| `a` | Automated |
| `G` | Git |
| `b` | Burner |
| `o` | Old |
| `g` | Gmail |
| `r` | Archive |

For filtering while the Mac is asleep, recreate supported rules in
[iCloud Mail settings](https://support.apple.com/guide/icloud/set-up-filtering-rules-mm6b1a3f8a/icloud).
Keep the same destinations and rule order. Test each move with Mail quit,
then disable its Mac equivalent. Check rules with several alternative
recipients or senders carefully. They may need multiple iCloud rules.
Folders under On My Mac and local color changes won't appear in mu4e.

## Mailing lists

Press `SPC o I` (uppercase I) or run `M-x salih/mail-intellectuals` to open
one draft. Intellectuals uses a standard **To** field. The first address
follows **To** and the rest appear on indented continuation lines.
Everyone in **To** can see the other addresses and use Reply All.

- Press `C-c C-f C-t` to reach the end of **To**. Append a comma, a space
  and the next address. Use `M-q` in the field to wrap long lines.
- To remove a recipient in this draft, put point at the start of their name
  or address and press `C-c M-k` (`message-kill-address`). If you remove
  the last one, remove any trailing comma too.
- Press `C-c C-b` to write in the body. Keep the `--text follows this line--`
  separator intact. A check stops sending if the header ends somewhere else.

`M-x salih/edit-intellectuals` opens `~/.doom.d/mail-lists/intellectuals.txt`.
Use one address per line. Blank lines and lines starting with `#` are ignored.

```text
Ada Test <ada@example.org>
sam@example.org
```

Save the file before starting a new draft. Existing drafts keep their original
recipients. The directory is ignored by Git, so copy it separately to a new
machine. For another list, save a separate text file there and choose it with
`M-x salih/mail-broadcast`. Other lists use Bcc.

### Paste a screenshot

In a mu4e draft, press `Ctrl+V` in insert or normal mode to attach an image
from the macOS clipboard. The `pngpaste` utility (`brew install pngpaste`)
converts it to a private temporary PNG. Emacs adds its usual attachment
tag at the end of the draft using `mml-attach-file`. Keep the file until
you send. For a draft you intend to keep, save the image somewhere permanent
and attach it with `C-c C-a`. With text on the clipboard, `Ctrl+V` still
pastes in insert mode and starts block selection in normal mode.

### Share a link from macOS

In Safari, click the **Share to Intellectuals** envelope beside Share.
The button reads the current tab's title and URL on click. An exclamation mark means
the link couldn't be handed off. Only HTTP and HTTPS links are supported.
The original **Share → Share to Intellectuals** also works in other apps.

Emacs puts the list in To and uses the page title as the editable Subject.
The cursor starts above the link, ready for a note. When a source provides
only a URL, as Safari's standard Share menu can, the cursor starts in the
empty Subject field instead. Sharing never sends mail automatically.

To install on another Mac, use Apple's Command Line Tools and the same
Doom configuration. The helper expects `/Applications/Emacs.app` with the
Emacs server enabled and `/opt/homebrew/bin/emacsclient`. The app contains
no contact data. Set up the private list in Emacs before sharing.

```sh
cd ~/.doom.d
out=$(mktemp -d)
SIGNING_IDENTITY="Apple Development" macos/share-to-intellectuals/build.sh "$out"
mkdir -p ~/Applications
app="$HOME/Applications/Share to Intellectuals.app"
ditto "$out/Share to Intellectuals.app" "$app"
open -W "$app"
pluginkit -e use -i org.lr0.Intellectuals.Share
```

Enable **Share to Intellectuals** in **Safari → Settings → Extensions**.
Command-drag its envelope next to Share. The Safari button uses a local
Apple Development signing identity. For the macOS Share menu alone, omit
`SIGNING_IDENTITY` to build with an ad hoc signature.

## First connection

1. Generate an [Apple app-specific password](https://support.apple.com/en-us/102654).
   If the custom-domain login in `~/.config/isyncrc` fails, try the username
   part of the primary iCloud address, then the full address, as described
   in [Apple's IMAP settings](https://support.apple.com/en-us/102525).
2. Edit `~/.authinfo.gpg` in Emacs. Add or update the following single line
   locally, replacing both placeholders. Use the full iCloud address for
   SMTP. The existing `getmupassword.sh` helper uses the same password for IMAP.

   ```text
   machine smtp.mail.me.com login YOUR_ICLOUD_ADDRESS port 587 password APP_SPECIFIC_PASSWORD
   ```

3. Before opening mu4e, check the folder list and do a download-only first sync.
   These commands assume the Maildir and mu index have already been initialized.

   ```sh
   mbsync --config ~/.config/isyncrc --list icloud
   mbsync --config ~/.config/isyncrc --pull --new --flags --create-near icloud
   mu index
   ```

4. Restart Emacs and open `M-x mu4e`. Normal sync is bidirectional, so
   moves and read flags propagate back to iCloud. Only the local side
   automatically expunges deleted messages. Leave server cleanup to Mail.
