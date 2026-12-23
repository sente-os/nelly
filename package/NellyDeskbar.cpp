// Nelly in Deskbar's tray: its icon, and on it how many notifications are
// new. Deskbar loads this add-on into its own process and keeps the view as
// an archive, made again by Instantiate. The count is an attribute of Nelly's
// settings folder, which Nelly's server writes and the item watches.

#include <Bitmap.h>
#include <Entry.h>
#include <FindDirectory.h>
#include <Font.h>
#include <IconUtils.h>
#include <MenuItem.h>
#include <Messenger.h>
#include <Node.h>
#include <NodeMonitor.h>
#include <Path.h>
#include <PopUpMenu.h>
#include <Roster.h>
#include <String.h>
#include <View.h>
#include <Window.h>

#include <algorithm>
#include <math.h>

namespace {

const char* kSignature = "application/x-vnd.sente-nelly";
const char* kServer = "application/x-vnd.sente-nelly-server";
// What Nelly is given to open, as screens/main_window.mlx names them.
const char* kNotifications = "nelly://notifications";
const char* kNewPost = "nelly://new";
const char* kAttribute = "nelly:unread";
// The item's class, which build.sh names for the package's version: Deskbar
// keeps every add-on it ever loaded, and makes an item from the first that
// has its class, so one of the same name would be the old one until Deskbar
// starts again.
#define STRING_OF(name) #name
#define NAME_OF(name) STRING_OF(name)
const char* kClass = NAME_OF(ITEM_CLASS);
// The view's name, by which Nelly's server finds and removes the item.
const char* kName = "Nelly";

enum { kShow = 'nlsh', kNew = 'nlnw' };

}  // namespace

class _EXPORT ITEM_CLASS : public BView {
 public:
  explicit ITEM_CLASS(BRect frame) : BView(frame, kName, B_FOLLOW_NONE, B_WILL_DRAW) {}

  explicit ITEM_CLASS(BMessage* archive) : BView(archive) {}

  ~ITEM_CLASS() override { delete icon_; }

  // Out of the class, so it is in the add-on for BShelf to find by name.
  static BArchivable* Instantiate(BMessage* archive);

  status_t Archive(BMessage* archive, bool deep = true) const override {
    status_t status = BView::Archive(archive, deep);
    if (status == B_OK) status = archive->AddString("class", kClass);
    return status;
  }

  void AttachedToWindow() override {
    BView::AttachedToWindow();
    AdoptParentColors();
    ReadIcon();
    BPath path;
    node_ref folder;
    if (find_directory(B_USER_SETTINGS_DIRECTORY, &path) == B_OK &&
        path.Append(kName) == B_OK && folder_.SetTo(path.Path()) == B_OK &&
        folder_.GetNodeRef(&folder) == B_OK)
      watch_node(&folder, B_WATCH_ATTR, this);
    ReadCount();
  }

  void DetachedFromWindow() override {
    stop_watching(this);
    BView::DetachedFromWindow();
  }

  void MessageReceived(BMessage* message) override {
    if (message->what == B_NODE_MONITOR)
      ReadCount();
    else
      BView::MessageReceived(message);
  }

  void Draw(BRect) override {
    BRect bounds = Bounds();
    if (icon_ != nullptr) {
      SetDrawingMode(B_OP_ALPHA);
      SetBlendingMode(B_PIXEL_ALPHA, B_ALPHA_OVERLAY);
      DrawBitmap(icon_, BPoint(0, 0));
    }
    if (count_ <= 0) return;
    BString text;
    if (count_ > 9)
      text = "9+";
    else
      text << count_;
    // In the lower right corner, on red, as wide as it is written.
    BFont font(be_bold_font);
    float tall = roundf(bounds.Height() * 0.62f);
    font.SetSize(tall * 0.95f);
    SetFont(&font);
    float written = font.StringWidth(text.String());
    float wide = std::max(tall, ceilf(written + tall * 0.4f));
    BRect badge(bounds.right - wide, bounds.bottom - tall, bounds.right, bounds.bottom);
    SetDrawingMode(B_OP_ALPHA);
    SetHighColor(200, 30, 30);
    FillRoundRect(badge, tall / 2, tall / 2);
    SetHighColor(255, 255, 255);
    // Its digits' middle, 0.714 of Noto Sans's size tall, at the badge's.
    DrawString(text.String(),
               BPoint((badge.left + badge.right - written) / 2,
                      (badge.top + badge.bottom) / 2 + font.Size() * 0.714f / 2));
  }

  void MouseDown(BPoint where) override {
    BMessage* event = Window()->CurrentMessage();
    uint32 buttons = event->GetInt32("buttons", B_PRIMARY_MOUSE_BUTTON);
    int32 modifiers = event->GetInt32("modifiers", 0);
    if ((buttons & B_SECONDARY_MOUSE_BUTTON) == 0 && (modifiers & B_CONTROL_KEY) == 0) {
      Open(count_ > 0 ? kNotifications : nullptr);
      return;
    }
    BPopUpMenu menu(kName, false, false);
    menu.AddItem(new BMenuItem("Show Nelly", new BMessage(kShow)));
    menu.AddItem(new BMenuItem("New post" B_UTF8_ELLIPSIS, new BMessage(kNew)));
    menu.AddSeparatorItem();
    menu.AddItem(new BMenuItem("About Nelly", new BMessage(B_ABOUT_REQUESTED)));
    menu.AddItem(new BMenuItem("Quit", new BMessage(B_QUIT_REQUESTED)));
    BMenuItem* chosen = menu.Go(ConvertToScreen(where), false, true);
    if (chosen == nullptr) return;
    switch (chosen->Message()->what) {
      case kShow:
        Open(nullptr);
        break;
      case kNew:
        Open(kNewPost);
        break;
      case B_ABOUT_REQUESTED:
        BMessenger(kServer).SendMessage(B_ABOUT_REQUESTED);
        break;
      case B_QUIT_REQUESTED:
        if (be_roster->IsRunning(kSignature))
          BMessenger(kSignature).SendMessage(B_QUIT_REQUESTED);
        BMessenger(kServer).SendMessage(B_QUIT_REQUESTED);
        break;
    }
  }

 private:
  // Nelly started, or brought to the front, and given what to open, if any.
  void Open(const char* address) {
    if (address == nullptr)
      be_roster->Launch(kSignature);
    else
      be_roster->Launch(kSignature, 1, &address);
  }

  void ReadIcon() {
    entry_ref ref;
    float side = floorf(Bounds().Height());
    if (icon_ != nullptr || be_roster->FindApp(kSignature, &ref) != B_OK) return;
    BNode node(&ref);
    icon_ = new BBitmap(BRect(0, 0, side, side), B_RGBA32);
    if (BIconUtils::GetVectorIcon(&node, "BEOS:ICON", icon_) != B_OK) {
      delete icon_;
      icon_ = nullptr;
    }
  }

  void ReadCount() {
    int32 count = 0;
    if (folder_.ReadAttr(kAttribute, B_INT32_TYPE, 0, &count, sizeof(count)) !=
        (ssize_t)sizeof(count))
      count = 0;
    BString tip(kName);
    if (count == 1)
      tip = "1 new notification";
    else if (count > 1)
      (tip = "") << count << " new notifications";
    SetToolTip(tip.String());
    if (count == count_) return;
    count_ = count;
    Invalidate();
  }

  BNode folder_;
  BBitmap* icon_ = nullptr;
  int32 count_ = 0;
};

BArchivable* ITEM_CLASS::Instantiate(BMessage* archive) {
  if (!validate_instantiation(archive, kClass)) return nullptr;
  return new ITEM_CLASS(archive);
}

extern "C" _EXPORT BView* instantiate_deskbar_item(float maxWidth, float maxHeight) {
  (void)maxWidth;
  return new ITEM_CLASS(BRect(0, 0, ceilf(maxHeight * 1.25f) - 1, maxHeight - 1));
}
