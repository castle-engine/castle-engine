{
  Copyright 2001-2025 Michalis Kamburelis, Tomasz Wojtyś.

  This file is part of "Castle Game Engine".

  "Castle Game Engine" is free software; see the file COPYING.md,
  included in this distribution, for details about the copyright.

  "Castle Game Engine" is distributed in the hope that it will be useful,
  but WITHOUT ANY WARRANTY; without even the implied warranty of
  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

  ----------------------------------------------------------------------------
}

{ Types and constants to handle keys and mouse.
  They are used throughout our engine, both by CastleControl (Lazarus component)
  and by non-Lazarus CastleWindow. }
unit CastleKeysMouse;

{$I castleconf.inc}
{$ifdef FPC} {$modeswitch advancedrecords} {$endif}

interface

uses Classes, Generics.Collections,
  CastleUtils, CastleStringUtils, CastleVectors, CastleXMLConfig;

type
  { Keys on the keyboard.

    Some properties of keyXxx constants that are guaranteed:

    @unorderedList(
      @item(keyNone means "no key". It's guaranteed that it's always equal to zero.)

      @item(Letters (constants keyA .. keyZ) are guaranteed to be always equal to
        TKey('A') .. TKey('Z') and digits (constants key0 .. key9) are
        guaranteed to be always equal to TKey('0') .. TKey('9').
        That is, their ordinal values are equal to their ASCII codes,
        and they are always ordered.

        Also keyF1 .. keyF12 (function keys) are guaranteed to be always nicely ordered
        (i.e. keyF2 = keyF1 + 1, keyF3 = keyF2 + 1 and so on).

        Also keyEscape, keyBackSpace, keyTab, keyEnter are guaranteed to be always equal
        to CharEscape, CharBackSpace, CharTab, CharEnter (well, typecasted to
        TKey type).)
    )

    Do not ever use keyReserved_Xxx for any purpose, they may be used
    for something in next CGE versions.
  }
  TKey = (
    keyNone,
    keyPrintScreen,
    keyCapsLock,
    keyScrollLock,
    keyNumLock,
    keyPause,
    keyApostrophe,
    keySemicolon,
    keyBackSpace, //< = Ord(CharBackSpace) = 8
    keyTab, //< = Ord(CharTab) = 9
    keySlash,
    keyBackQuote,
    keyMinus,
    keyEnter, //< = Ord(CharEnter) = 13
    keyEqual,
    keyBackSlash,
    keyShift,
    keyCtrl,
    keyAlt,
    keyPlus,
    keyReserved_20,
    keyReserved_21,
    keyReserved_22,
    keyReserved_23,
    keyReserved_24,
    keyReserved_25,
    keyReserved_26,
    keyEscape, //< = Ord(CharEscape) = 27
    keyReserved_28,
    keyReserved_29,
    keyReserved_30,
    keyReserved_31,
    keySpace, //< = Ord(' ') = 32
    keyPageUp,
    keyPageDown,
    keyEnd,
    keyHome,
    keyArrowLeft,
    keyArrowUp,
    keyArrowRight,
    keyArrowDown,
    keyReserved_41,
    keyReserved_42,
    keyReserved_43,
    keyReserved_44,
    keyInsert,
    keyDelete,
    keyReserved_47,
    key0, //< = Ord('0') = 48
    key1, //< = Ord('1')
    key2, //< = Ord('2')
    key3, //< = Ord('3')
    key4, //< = Ord('4')
    key5, //< = Ord('5')
    key6, //< = Ord('6')
    key7, //< = Ord('7')
    key8, //< = Ord('8')
    key9, //< = Ord('9') = 57
    keyReserved_58,
    keyReserved_59,
    keyReserved_60,
    keyReserved_61,
    keyReserved_62,
    keyReserved_63,
    keyReserved_64,
    keyA, //< = Ord('A') = 65
    keyB, //< = Ord('B')
    keyC, //< = Ord('C')
    keyD, //< = Ord('D')
    keyE, //< = Ord('E')
    keyF, //< = Ord('F')
    keyG, //< = Ord('G')
    keyH, //< = Ord('H')
    keyI, //< = Ord('I')
    keyJ, //< = Ord('J')
    keyK, //< = Ord('K')
    keyL, //< = Ord('L')
    keyM, //< = Ord('M')
    keyN, //< = Ord('N')
    keyO, //< = Ord('O')
    keyP, //< = Ord('P')
    keyQ, //< = Ord('Q')
    keyR, //< = Ord('R')
    keyS, //< = Ord('S')
    keyT, //< = Ord('T')
    keyU, //< = Ord('U')
    keyV, //< = Ord('V')
    keyW, //< = Ord('W')
    keyX, //< = Ord('X')
    keyY, //< = Ord('Y')
    keyZ, //< = Ord('Z') = 90
    keyLeftBracket,
    keyReserved_92,
    keyRightBracket,
    keyReserved_94,
    keyReserved_95,
    keyReserved_96,
    keyReserved_97,
    keyReserved_98,
    keyReserved_99,
    keyReserved_100,
    keyReserved_101,
    keyReserved_102,
    keyReserved_103,
    keyReserved_104,
    keyReserved_105,
    keyReserved_106,
    keyNumpadPlus ,
    keyReserved_108,
    keyNumpadMinus,
    keyReserved_110,
    keyReserved_111,
    keyF1,
    keyF2,
    keyF3,
    keyF4,
    keyF5,
    keyF6,
    keyF7,
    keyF8,
    keyF9,
    keyF10,
    keyF11,
    keyF12,
    keyReserved_124,
    keyReserved_125,
    keyReserved_126,
    keyReserved_127,
    keyReserved_128,
    keyReserved_129,
    keyReserved_130,
    keyReserved_131,
    keyReserved_132,
    keyReserved_133,
    keyReserved_134,
    keyReserved_135,
    keyReserved_136,
    keyReserved_137,
    keyReserved_138,
    keyReserved_139,
    keyNumpad0,
    keyNumpad1,
    keyNumpad2,
    keyNumpad3,
    keyNumpad4,
    keyNumpad5,
    keyNumpad6,
    keyNumpad7,
    keyNumpad8,
    keyNumpad9,
    keyNumpadEnd,
    keyNumpadDown,
    keyNumpadPageDown,
    keyNumpadLeft,
    keyNumpadBegin,
    keyNumpadRight,
    keyNumpadHome,
    keyNumpadUp,
    keyNumpadPageUp,
    keyNumpadInsert,
    keyNumpadDelete,
    keyNumpadEnter,
    keyNumpadMultiply,
    keyNumpadDivide,
    (* Old: Buttons on Nintendo Switch pad were expressed as this enum.
       Now they are expressed as TGameControllerButton.
    // keyPadA, // new gbEast
    // keyPadB, // new gbSouth
    // keyPadX, // new gbNorth
    // keyPadY, // new gbWest
    // keyPadL, // new gbLeftBumper
    // keyPadR, // new gbRightBumper
    // keyPadZL, // new TGameConroller.AxisLeftTrigger (this is digital on Nintendo Switch pads, but analog on Xbox controllers)
    // keyPadZR, // new TGameConroller.AxisRightTrigger (this is digital on Nintendo Switch pads, but analog on Xbox controllers)
    // keyPadPlus, // new gbMenu
    // keyPadMinus, // new gbView
    // keyPadLeft, // new gbDPadLeft
    // keyPadUp, // new gbDPadUp
    // keyPadRight, // new gbDPadRight
    // keyPadDown, // new gbDPadDown
    home key on Nintendo Switch -> gbGuide, in cases we can handle it in API
    *)
    keyReserved_164,
    keyReserved_165,
    keyReserved_166,
    keyReserved_167,
    keyReserved_168,
    keyReserved_169,
    keyReserved_170,
    keyReserved_171,
    keyReserved_172,
    keyReserved_173,
    keyReserved_174,
    keyReserved_175,
    keyReserved_176,
    keyReserved_177,
    keyReserved_178,
    keyReserved_179,
    keyReserved_180,
    keyReserved_181,
    keyReserved_182,
    keyReserved_183,
    keyReserved_184,
    keyReserved_185,
    keyReserved_186,
    keyReserved_187,
    keyComma,
    keyReserved_189,
    keyPeriod,
    keyReserved_191
  );

{ Old key names (K_Xxx instead of keyXxx). }

const
  K_None                       = keyNone deprecated;
  K_PrintScreen                = keyPrintScreen deprecated;
  K_CapsLock                   = keyCapsLock deprecated;
  K_ScrollLock                 = keyScrollLock deprecated;
  K_NumLock                    = keyNumLock deprecated;
  K_Pause                      = keyPause deprecated;
  K_Apostrophe                 = keyApostrophe deprecated;
  K_Semicolon                  = keySemicolon deprecated;
  K_BackSpace                  = keyBackSpace deprecated;
  K_Tab                        = keyTab deprecated;
  K_Slash                      = keySlash deprecated;
  K_BackQuote                  = keyBackQuote deprecated;
  K_Minus                      = keyMinus deprecated;
  K_Enter                      = keyEnter deprecated;
  K_Equal                      = keyEqual deprecated;
  K_BackSlash                  = keyBackSlash deprecated;
  K_Shift                      = keyShift deprecated;
  K_Ctrl                       = keyCtrl deprecated;
  K_Alt                        = keyAlt deprecated;
  K_Plus                       = keyPlus deprecated;
  K_Escape                     = keyEscape deprecated;
  K_Space                      = keySpace deprecated;
  K_PageUp                     = keyPageUp deprecated;
  K_PageDown                   = keyPageDown deprecated;
  K_End                        = keyEnd deprecated;
  K_Home                       = keyHome deprecated;
  K_Left                       = keyArrowLeft deprecated;
  K_Up                         = keyArrowUp deprecated;
  K_Right                      = keyArrowRight deprecated;
  K_Down                       = keyArrowDown deprecated;
  K_Insert                     = keyInsert deprecated;
  K_Delete                     = keyDelete deprecated;
  K_0                          = key0 deprecated;
  K_1                          = key1 deprecated;
  K_2                          = key2 deprecated;
  K_3                          = key3 deprecated;
  K_4                          = key4 deprecated;
  K_5                          = key5 deprecated;
  K_6                          = key6 deprecated;
  K_7                          = key7 deprecated;
  K_8                          = key8 deprecated;
  K_9                          = key9 deprecated;
  K_A                          = keyA deprecated;
  K_B                          = keyB deprecated;
  K_C                          = keyC deprecated;
  K_D                          = keyD deprecated;
  K_E                          = keyE deprecated;
  K_F                          = keyF deprecated;
  K_G                          = keyG deprecated;
  K_H                          = keyH deprecated;
  K_I                          = keyI deprecated;
  K_J                          = keyJ deprecated;
  K_K                          = keyK deprecated;
  K_L                          = keyL deprecated;
  K_M                          = keyM deprecated;
  K_N                          = keyN deprecated;
  K_O                          = keyO deprecated;
  K_P                          = keyP deprecated;
  K_Q                          = keyQ deprecated;
  K_R                          = keyR deprecated;
  K_S                          = keyS deprecated;
  K_T                          = keyT deprecated;
  K_U                          = keyU deprecated;
  K_V                          = keyV deprecated;
  K_W                          = keyW deprecated;
  K_X                          = keyX deprecated;
  K_Y                          = keyY deprecated;
  K_Z                          = keyZ deprecated;
  K_LeftBracket                = keyLeftBracket deprecated;
  K_RightBracket               = keyRightBracket deprecated;
  K_Numpad_Plus                = keyNumpadPlus deprecated;
  K_Numpad_Minus               = keyNumpadMinus deprecated;
  K_F1                         = keyF1 deprecated;
  K_F2                         = keyF2 deprecated;
  K_F3                         = keyF3 deprecated;
  K_F4                         = keyF4 deprecated;
  K_F5                         = keyF5 deprecated;
  K_F6                         = keyF6 deprecated;
  K_F7                         = keyF7 deprecated;
  K_F8                         = keyF8 deprecated;
  K_F9                         = keyF9 deprecated;
  K_F10                        = keyF10 deprecated;
  K_F11                        = keyF11 deprecated;
  K_F12                        = keyF12 deprecated;
  K_Numpad_0                   = keyNumpad0 deprecated;
  K_Numpad_1                   = keyNumpad1 deprecated;
  K_Numpad_2                   = keyNumpad2 deprecated;
  K_Numpad_3                   = keyNumpad3 deprecated;
  K_Numpad_4                   = keyNumpad4 deprecated;
  K_Numpad_5                   = keyNumpad5 deprecated;
  K_Numpad_6                   = keyNumpad6 deprecated;
  K_Numpad_7                   = keyNumpad7 deprecated;
  K_Numpad_8                   = keyNumpad8 deprecated;
  K_Numpad_9                   = keyNumpad9 deprecated;
  K_Numpad_End                 = keyNumpadEnd deprecated;
  K_Numpad_Down                = keyNumpadDown deprecated;
  K_Numpad_PageDown            = keyNumpadPageDown deprecated;
  K_Numpad_Left                = keyNumpadLeft deprecated;
  K_Numpad_Begin               = keyNumpadBegin deprecated;
  K_Numpad_Right               = keyNumpadRight deprecated;
  K_Numpad_Home                = keyNumpadHome deprecated;
  K_Numpad_Up                  = keyNumpadUp deprecated;
  K_Numpad_PageUp              = keyNumpadPageUp deprecated;
  K_Numpad_Insert              = keyNumpadInsert deprecated;
  K_Numpad_Delete              = keyNumpadDelete deprecated;
  K_Numpad_Enter               = keyNumpadEnter deprecated;
  K_Numpad_Multiply            = keyNumpadMultiply deprecated;
  K_Numpad_Divide              = keyNumpadDivide deprecated;
  K_Comma                      = keyComma deprecated;
  K_Period                     = keyPeriod deprecated;

  keyLeft                      = keyArrowLeft deprecated 'Use keyArrowLeft';
  keyUp                        = keyArrowUp deprecated 'Use keyArrowUp';
  keyRight                     = keyArrowRight deprecated 'Use keyArrowRight';
  keyDown                      = keyArrowDown deprecated 'Use keyArrowDown';

type
  TKeysBooleans = array [TKey] of Boolean;
  PKeysBooleans = ^TKeysBooleans;
  TKeysBytes = array [Byte] of TKey;
  PKeysBytes = ^TKeysBytes;

  TCharactersBooleans = array [Char] of Boolean;
  PCharactersBooleans = ^TCharactersBooleans;

  TCastleMouseButton = (buttonLeft, buttonMiddle, buttonRight, buttonExtra1, buttonExtra2);
  TCastleMouseButtons = set of TCastleMouseButton;

type
  { Look of the mouse cursor.
    Used for various properties:
    TCastleUserInterface.Cursor, TCastleTransform.Cursor, TCastleWindow.Cursor.

    mcDefault, mcNone, mcForceNone have somewhat special meanings.
    The rest are some cursor images will well-defined meanings for the user,
    their exact look may depend on current window manager theme etc.  }
  TMouseCursor = (
    { Leave cursor as default, decided by a parent UI control, or by window manager. }
    mcDefault,
    { Make cursor invisible. }
    mcNone,
    { Forcefully make cursor invisible.

      If *any* UI control under the cursor
      says that the cursor is mcForceNone, it will be invisible.
      This is in contrast to mcNone, that only hides the cursor if
      the currently focused control (under the mouse cursor) sets it. }
    mcForceNone,
    { Standard arrow, indicates that user can point / click something. }
    mcStandard,
    { Indicates the program is busy and user should wait. }
    mcWait,
    { Text cursor, indicates that there's text under the cursor,
      which usually means that it can be selected,
      or that user can click to set focus to the text area. }
    mcText,
    { Indicates something active is under cursor, usually for links. }
    mcHand,

    mcResizeVertical,
    mcResizeHorizontal,
    mcResizeTopLeft,
    mcResizeTop,
    mcResizeTopRight,
    mcResizeLeft,
    mcResizeRight,
    mcResizeBottomLeft,
    mcResizeBottom,
    mcResizeBottomRight
  );
const
  MouseButtonStr: array [TCastleMouseButton] of string = (
    'left', 'middle', 'right', 'extra1', 'extra2');

type
  { Modifier keys are keys that, when pressed, modify the meaning of
    other keys. Of course, this is actually just a convention.
    The actual interpretation is left up to the final program
    -- there you have to decide when and how modifiers affect the
    meaning of other keys. }
  TModifierKey = (mkCtrl, mkShift, mkAlt);
  TModifierKeys = set of TModifierKey;

  { Tracking the "pressed" state of keys. Allows you to query is key (TKey)
    pressed, and is some character (Char type) pressed. }
  TKeysPressed = class
  private
    { Characters are updated on the basis that given
      TKey corresponds to character. PressedKeyToCharacter and
      PressedCharacterToKey arrays
      store 1-1 mapping between pressed keys and pressed characters.
      So at any given point, we consider that given character corresponds
      to only one key. So Characters may get fooled by user in some
      complicated cases, that's acceptable (since unavoidable,
      see Characters comments). If a new key corresponding to already
      pressed character is pressed, this new key replaces previous key
      in the mapping.

      PressedKeyToCharacter reverse each other, that is
        PressedCharacterToKey[PressedKeyToCharacter[Key]] = Key and
        PressedKeyToCharacter[PressedCharacterToKey[C]] = C
      for all keys and characters, assuming that
      PressedCharacterToKey[C] <> keyNone and
      PressedKeyToCharacter[Key] <> #0 (which indicate that no character
      is pressed / no character is pressed corresponding to this key).

      Storing correspondence means that if each KeyDown is paired by
      KeyUp, then each pressed Character will also be released.
      (Since each pressed Character *always* has a corresponding key
      that activated it.)

      PressedXxx arrays may seem complicated, but their programming
      is trivial and they allow me to update Characters array
      quickly and reliably. }
    PressedKeyToCharacter: array [TKey] of Char;
    PressedCharacterToKey: array [Char] of TKey;

    function GetItems(const Key: TKey): Boolean;
    function GetStrings(const KeyString: String): Boolean;
  public
    { Check is a key (TKey) pressed.

      This array is read-only from outside of this class!
      Always Keys[keyNone] = false. }
    Keys: TKeysBooleans;

    { Check is a character pressed.

      This array is read-only from outside of this class!
      Always Characters[#0] = false.

      Note that since a given character may be generated by various
      key combinations, this doesn't work as reliably as @link(Keys) array.
      For example, consider pressing a, then shift, then releasing a
      --- for a short time character 'A', and not 'a', should be pressed.

      Although we do our best (have some mapping tables to track characters),
      and in practice this works Ok. But still checking for keys
      on @link(Keys) array, when possible, is advised. }
    Characters: TCharactersBooleans;

    { Check is a key (TKey) pressed.
      Returns the same values as are in the @link(Keys) table.
      It's a default property of this class,
      so you can write e.g.
      @code(Window.Pressed[keyX]) instead of
      @code(Window.Pressed.Keys[keyX]). }
    property Items [const Key: TKey]: boolean read GetItems; default;

    { Does an UTF-8 key represented by this String is pressed.
      Note that internallly we only track 8-bit keys (Char) for now,
      but this will change some day. }
    property Strings [const KeyString: String]: Boolean read GetStrings;

    { Check which modifier keys are pressed.
      The result it based on current Keys[keyCtrl], Keys[keyShift] etc. values. }
    function Modifiers: TModifierKeys;

    { Call when key is pressed.
      Pass TKey, and corresponding character (as String, since it may be UTF-8 character).

      Pass Key = keyNone if this is not representable as TKey,
      pass KeyString = '' if this is not representable as String.
      But never pass both Key = keyNone and KeyString = ''
      (this would mean that nothing was pressed, as least nothing that can be
      represented by CGE). }
    procedure KeyDown(const Key: TKey; const KeyString: String);

    { Call when key is released.
      Never pass Key = keyNone here.

      It returns which character was released as a consequence of this
      key release. }
    procedure KeyUp(const Key: TKey; out KeyString: String);

    { Mark all keys as released. That is, this sets all @link(Keys) and
      @link(Characters) items to @false. Also resets internal arrays
      used to track @link(Characters) from KeyDown and KeyUp. }
    procedure Clear;
  end;

function KeyToStr(const Key: TKey; const Modifiers: TModifierKeys = [];
  const CtrlIsCommand: boolean = false): string;

const
  ModifierKeyToKey: array[TModifierKey]of TKey = (keyCtrl, keyShift, keyAlt);

{ Determine pressed modifier keys (ctrl, shift and so on).

  Overloaded version with TKeysPressed parameter allows the parameter to be @nil,
  and returns [] (empty set) then.

  @groupBegin }
function ModifiersDown(const KeysDown: TKeysBooleans): TModifierKeys; overload;
function ModifiersDown(const Pressed: TKeysPressed): TModifierKeys; overload;
{ @groupEnd }

function ModifierKeysToNiceStr(const MK: TModifierKeys): string;

{ Nice short description of the character.
  When Modifiers is not empty, these are the additional modifiers
  required to be pressed (although some C values, like CtrlA ... CtrlZ,
  may already indicate some modifier).

  For normal readable characters just returns them, for special
  characters returns short string like "Ctrl+C" or "Escape".

  The returned string doesn't contain any quotes around, doesn't
  contain any word merely stating "character" (for example argument 'c' just
  generates 'c', not 'character "c"').

  BackSpaceTabEnterString determines behavior on three special values:
  #8, #9, #13. These may be either described as Backspace/Tab/Enter
  (if BackSpaceTabEnterString = true)
  or as Ctrl+H, Ctrl+I, Ctrl+M (if BackSpaceTabEnterString = false). }
function CharToNiceStr(const C: char; const Modifiers: TModifierKeys = [];
  const BackSpaceTabEnterString: boolean = true;
  const CtrlIsCommand: boolean = false): string;

{ Like @link(CharToNiceStr), but accepts UTF-8 characters expressed as String.
  KeyString = '' means "none". }
function KeyStringToNiceStr(const KeyString: String;
  const Modifiers: TModifierKeys = [];
  const BackSpaceTabEnterString: boolean = true;
  const CtrlIsCommand: boolean = false): string;

type
  TMouseWheelDirection = (mwNone, mwUp, mwDown, mwLeft, mwRight);

const
  MouseWheelDirectionStr: array [TMouseWheelDirection] of string =
  ('none', 'up', 'down', 'left', 'right');

{ Convert string value back to a key name, reversing KeyToStr.
  If string does not contain any recognized key name, return DefaultKey. }
function StrToKey(const S: string; const DefaultKey: TKey): TKey;

type
  TInputPressReleaseType = (itKey, itMouseButton, itMouseWheel, itGameController);

  { Possible game controlers (gamepad, joystick) buttons. }
  TGameControllerButton = (
    { gbNorth, gbEast, gbSouth, gbWest are universal names for 4 "face buttons"
      on the "button pad".
      See @url(https://partner.steamgames.com/doc/features/steam_controller/input_source
      Steam "button pad" description).

      They can be labeled A B X Y (in a different order between
      e.g. Xbox and Nintendo Switch controllers), or square triangle circle cross
      (e.g. PlayStation controllers), or even 1 2 3 4 on some gamepads. }
    gbNorth,
    gbEast,
    gbSouth,
    gbWest,

    { Trigger buttons. Triggers are underneath the "bumpers".

      On @url(https://www.nintendo.com/en-gb/Support/Nintendo-Switch/Joy-Con-Controller-Diagram-1518877.html
      Nintendo Switch controllers, they are called ZL and ZR).

      Note that on some controllers, the triggers are analog
      (report as axis: amount of pressure),
      and on some -- digital (report only press / release).

      @unorderedList(
        @item(Nintendo Switch controllers have digital triggers.)
        @item(In contrast, Xbox Controllers have analog triggers.
          Observe them using @link(TGameController.AxisLeftTrigger) and
          @link(TGameController.AxisRightTrigger).
        )
      )

      The buttons gbLeft/RightTrigger are now commented out, this was confusing
      to expose them as both buttons and axes.
      Use only axis now:

      - TGameController.AxisLeftTrigger
      - TGameController.AxisRightTrigger

      On devices when this is digital (Nintendo Switch controller),
      the axis will be just 0.0 or 1.0.

      If you want to treat trigger axis as "digital", just add simple code on the
      application side to check when the trigger passes a certian "threshold".
      For example, when TGameController.AxisLeftTrigger > 0.5 then
      treat it as "pressed". See https://castle-engine.io/controllers
      for pointers.

      If we ever restore gbLeft/RightTrigger as buttons, we have to make it
      easy to use, so both

      - digital API (gbLeft/RightTrigger)
      - and analog API (TGameController.AxisLeft/RightTrigger)

      ... would have to work with all gamepads.
      So the type of event not really supported by the gemapd (analog or digital)
      would have to be simulated.
    }
    // gbLeftTrigger,
    // gbRightTrigger,

    { Left bumper button.
      This is often used (together with gbRightBumper) to allow user to
      cycle left / right through some choice, like a car color, weapon, UI tab. }
    gbLeftBumper,
    // Right bumper button.
    gbRightBumper,

    // Pressing down on the left stick.
    gbLeftStickClick,
    // Pressing down on the right stick.
    gbRightStickClick,

    { Directional buttons on the D-Pad (digital pad).
      Remember that the D-pad generally has hardware mechanism that
      prevents the user from pressing opposite buttons at the same time.
      So it may not be physically possible to have e.g. both
      gbDPadUp and gbDPadDown pressed at the same time. }
    gbDPadUp,
    gbDPadRight,
    gbDPadDown,
    gbDPadLeft,

    { Button in the middle-left of the gamepad.

      @unorderedList(
        @item(This is button with 2 rectangles called "View" on the
          @url(https://en.wikipedia.org/wiki/Xbox_Wireless_Controller Xbox Wireless Controller).)
        @item(This is called "Back" on the
          @url(https://en.wikipedia.org/wiki/Xbox_360_controller Xbox 360 controller).)
        @item(This is called "Minus" or "Select" on the
          @url(https://www.nintendo.com/en-gb/Support/Nintendo-Switch/Joy-Con-Controller-Diagram-1518877.html Nintendo Switch controllers).)
      )
    }
    gbView,

    { Button in the middle-right of the gamepad.

      @unorderedList(
        @item(This is button with 3 horizontal lines called "Menu" on the
          @url(https://en.wikipedia.org/wiki/Xbox_Wireless_Controller Xbox Wireless Controller).)
        @item(This is called "Start" on the
          @url(https://en.wikipedia.org/wiki/Xbox_360_controller Xbox 360 controller).)
        @item(This is called "Plus" or "Start" on the
          @url(https://www.nintendo.com/en-gb/Support/Nintendo-Switch/Joy-Con-Controller-Diagram-1518877.html Nintendo Switch controllers).)
      )
    }
    gbMenu,

    { Buton in the center of the gamepad.
      Intention is to invoke a menu with available games.

      This button is sometimes not available to reliably handle in games,
      even if the device has it. The system, like Nintendo Switch or the Xbox console,
      has a hardcoded handling of it, with which you should not conflict
      (or you may not even get report about this being pressed).
      On Windows "game mode" is activated by this by default (user can disable
      it in Windows settings). Also on Windows, Steam "big picture" handles it.

      @unorderedList(
        @item(This button shows the Xbox logo on the
          @url(https://en.wikipedia.org/wiki/Xbox_Wireless_Controller Xbox Wireless Controller)
          and
          @url(https://en.wikipedia.org/wiki/Xbox_360_controller Xbox 360 controller).)
        @item(This is called "Home" on the
          @url(https://www.nintendo.com/en-gb/Support/Nintendo-Switch/Joy-Con-Controller-Diagram-1518877.html Nintendo Switch controllers).)
      ) }
    gbGuide,

    { Share button with up arrow available on the
      @url(https://en.wikipedia.org/wiki/Xbox_Wireless_Controller 3rd revision
      of the Xbox Wireless Controller).

      Note that on Windows, this automatically takes a screenshot of the
      current window. You should probably not try to handle this button
      in your games, to not conflict with what Windows is doing. }
    gbShare
  );

  { Possible game controlers (gamepad, joystick) buttons meaning,
    that may be used in certain cases as easier way to express
    TGameControllerButton. }
  TGameControllerButtonMeaning = (
    { No meaning assigned to this button. }
    gmNone,

    { Button that is used to confirm some action, like "OK" or "Yes". }
    gmConfirm,

    { Button that is used to cancel some action, like "Cancel" or "No" or "Back". }
    gmCancel
  );

  { Used when input indicates press / release of a game controller button.
    This is used in TInputPressRelease.EventType = itGameController. }
  TGameControllerPressRelease = record
    { Button that was pressed or released. }
    Button: TGameControllerButton;

    { Meaning commonly assigned to this button, like gmConfirm or gmCancel.
      This is gmNone if the button does not have any meaning
      expressed as TGameControllerButtonMeaning. }
    Meaning: TGameControllerButtonMeaning;

    { Caption of the button, like 'A', 'B', 'X', 'Y',
      'Left Trigger', 'Right Trigger'.
      Never empty for buttons that can be generated by given game controller.
      For buttons that have different names depending on the game controller,
      like "face buttons" (A, B, X, Y, square triangle circle cross),
      this caption depends on the game controller type. }
    Caption: String;

    { Controller on which this button was pressed or released.
      This is an index to the @link(Controllers) array. }
    ControllerIndex: Integer;
  end;

  TFingerIndex = Cardinal;

  { Input press or release event.
    Depending on @link(EventType), this may represent either:

    @unorderedList(
      @item(key press/release)
      @item(mouse button press/release)
      @item(mouse wheel being used to scroll)
      @item(game controller button press/release)
    )

    This is nicely matching with TInputShortcut processing in CastleInputs,
    so it allows to easily store and check for user actions.

    In most cases, you should consider this record as read-only and use only
    the values provided by the engine, without modifying them.
    Modifying / constructing TInputPressRelease manually is possible
    for certain tricks, e.g. to simulate user input.
    Be sure in such cases to construct values using provided
    constructors in this unit: @link(InputKey), @link(InputMouseButton),
    @link(InputMouseWheel). }
  TInputPressRelease = record
  public
    EventType: TInputPressReleaseType;

    { Key that is pressed or released (when EventType = itKey).

      See @link(KeyString) for another representation of the key.
      They both represent the same action. Sometimes one,
      sometimes the other is useful.

      We guarantee that either Key or KeyString will represent the key pressed
      (when EventType = itKey) so either Key <> keyNone or KeyString <> ''.

      When EventType <> itKey, then always Key = keyNone and KeyString = ''.

      Not all key presses can be represented as TKey value.
      For example, pressing '(' (opening parenthesis), which is done on most
      keyboards by pressing shift + zero, does not have any TKey value.
      So it will generate event with Key = keyNone, but KeyString = '('.

      Likewise, not all key presses can be represented as a (Unicode) char.
      For example "up arrow" (Key = keyUp) will have KeyString = ''. }
    Key: TKey;

    { String (Unicode character) that user wants to type by this key press
      or release (when EventType = itKey).

      This value is influenced by @link(Key), but not only.
      Some character values don't have a @link(Key) at all (see @link(Key)
      for example of ')'). For some cases, modifier state matters,
      e.g. Shift+A results in 'A', not 'a'.

      Some special characters are generated for specific keys:

      @unorderedList(
        @item(CharTab)
        @item(CharEscape)
        @item(CharBackspace)
        @item(CharEnter)
        @item(CharDelete)
        @item(constants CtrlA to CtrlZ representing Ctrl+A to Ctrl+Z combinations.

          Note that they duplicate some special keys above:
          CtrlH is just equal to CharBackspace etc.
        )
      )

      This value is not a "nice name" to display for the key.
      Control characters, like F1..F12 will have empty KeyString.
    }
    KeyString: String;

    { ModifiersDown contains a set of modifier keys (i.e. Ctrl, Shift and Alt)
      which were pressed at the moment of this Event. }
    ModifiersDown: TModifierKeys;

    { Was this key already pressed before this event.
      May be @true only for key events, and only on press (not on release).

      This field allows to recognize "key repeat" events that occur when you
      keep holding the key down for some time.
      Most systems generate then "key down" events
      (with delay and frequency depending on user-specific keyboard settings),
      and we report such events with EventType = itKey.

      Sometimes such "repeated" events are useful (e.g. when adding characters
      to a text box), sometimes not (e.g. when you really need to know when
      the key "started to be held down"). Recognize them using this field. }
    KeyRepeated: boolean;

    { When EventType is itMouseButton, this is the mouse button pressed or released.
      Always buttonLeft for touch device press/release events.

      CastleWindow notes (but relevant also to other interfaces, like Lazarus
      component, although in that case it's beyond our control):
      When user presses the mouse over
      our control, mouse is automatically captured, so all further OnMotion
      following mouse release will be passed to this control (even if user moves mouse
      outside of this control), until user releases all mouse buttons.
      Note that this means that mouse positions may be outside
      of [0..Width - 1, 0..Height - 1] range. }
    MouseButton: TCastleMouseButton;

    { When EventType is itMouseButton, this is the finger index pressed or
      released on a touch device. Always 0 for normal mouse events. }
    FingerIndex: TFingerIndex;

    { The position of the current mouse/finger on the container,
      for EventType = itMouseButton (in case of mouse press/release).

      The position is relative to the whole container (rendering area
      of TCastleWindow or TCastleControl). With left-bottom being
      (0,0) and X growing to the right and Y growing up.
      The position is in final device coordinates, i.e. it ignores
      @link(TCastleContainer.UIScaling).
      Use e.g. @link(TCastleUserInterface.ContainerToLocalPosition)
      to easily convert this position into a position suitable for given UI control
      children.

      For normal backends that simply support a single mouse device,
      this is just equivalent to TCastleWindow.MousePosition
      and TCastleControl.MousePosition.

      For multi-touch devices, this describes
      the position of the current finger (corresponding to FingerIndex).

      For other EventType values (not itMouseButton),
      this is the position of main mouse/finger.
      See TCastleWindow.MousePosition documentation for what it means,
      in particular what happens on touch devices. }
    Position: TVector2;

    { When EventType is itMouseWheel, this is the mouse wheel action.
      MouseWheel is mwNone if and only if EventType <> itMouseWheel.

      Positive value of Scroll means user scrolled up or left,
      negative means user scrolled down or right. It is never zero
      (as long as EventType = itMouseWheel of course).

      Scroll units are such that 1.0 should be treated like a "one operation",
      like a one click. On most normal mouses only an integer scroll will be
      possible to make. On the other hand, on touchpads it's common to be able
      to scroll by flexible amounts.

      CastleWindow backends notes:
      GTK and Xlib cannot generate Scroll values different than 1 or -1.

      @groupBegin }
    MouseWheelScroll: Single;
    MouseWheelVertical: boolean;
    function MouseWheel: TMouseWheelDirection;
    { @groupEnd }

  public
    { When EventType is itGameController, this is the game controller
      button that was pressed or released. }
    Controller: TGameControllerPressRelease;

    { Does the event indicates pressing the given game controller
      (joystick, gamepad) button. }
    function IsController(const Button: TGameControllerButton): Boolean; overload;

    { Does the event indicates pressing the given game controller
      (joystick, gamepad) button meaning. }
    function IsController(const Meaning: TGameControllerButtonMeaning): Boolean; overload;

    { Does the event indicate pressing the given key.
      This overloaded version, without RequiredModifiers parameter,
      ignores the currently pressed modifiers.
      Always @false when AKey is keyNone. }
    function IsKey(const AKey: TKey): Boolean; overload;

    { Does the event indicate pressing the given key.
      This overloaded version, with RequiredModifiers, checks that pressed
      modifiers match exactly the RequiredModifiers.
      Always @false when AKey is keyNone. }
    function IsKey(const AKey: TKey; const RequiredModifiers: TModifierKeys): Boolean; overload;

    { Does the event indicate pressing the given key, with key given as a
      string representation.
      The AKeyString is a single Unicode character, represented as a String
      (UTF-8 string with FPC, UTF-16 string with Delphi).
      Always @false when AKeyString is ''. }
    function IsKey(AKeyString: String): Boolean; overload;

    function IsMouseButton(const AMouseButton: TCastleMouseButton): Boolean;
    function IsMouseWheel(const AMouseWheel: TMouseWheelDirection): Boolean;

    { Textual description of this event. }
    function ToString: string;

    { Character corresponding to EventType = itKey.
      Returns #0 if the event was not a keyboard event or it cannot be
      represented as a simple 8-bit character (e.g. it is a Cyrillic or Arabic
      character, or it is a special key like "up arrow"). }
    function KeyCharacter: char;

    { Design note: We considered deprecating KeyCharacter,
      since it's just an alternative and less informative version of KeyString.
      But it remains useful: for using Pascal case, or for testing whether
      character is part of the set, the "Char" representation is convenient.
    deprecated 'use KeyString'; }

    { @deprecated Deprecated name for ToString. }
    function Description: string; deprecated;
  end;

  { Motion (movement) of mouse or a finger on a touch device.

    In most cases, you should consider this record as read-only and use only
    the values provided by the engine, without modifying them.
    Modifying / constructing TInputMotion manually is possible
    for certain tricks, e.g. to simulate user input.
    Be sure in such cases to construct values using @link(InputMotion) function. }
  TInputMotion = record
    { Old and new positions of the mouse or finger.
      In the same coordinate system as @link(TInputPressRelease.Position). }
    OldPosition, Position: TVector2;

    { Change of movement, internal for web.

      Applications should use @link(Delta) instead.

      This contains now:

      On platforms other than web,
      or when the web platform is used without pointer lock,
      this is just zero.

      On the web platform, when pointer lock is used,
      this is the change in position reported by the browser pointer lock API.
      Doing @code(Event.Position - Event.OldPosition) is not useful on the
      web platform when pointer lock is used,
      as the "pointer lock API" pretends that mouse didn't move at all.

      @exclude }
    InternalWebDelta: TVector2;

    { Delta of movement, in the same coordinate system as
      @link(TInputPressRelease.Position).

      @unorderedList(
        @item(When pointer lock is not used, i.e. when
          @link(TCastleAbstractPointerLock.Active MyContainer.PointerLock.Active)
          is @false:

          This is equal to @code(Event.Position - Event.OldPosition).
        )

        @item(When pointer lock is used, i.e. when
          @link(TCastleAbstractPointerLock.Active MyContainer.PointerLock.Active)
          is @true:

          This is calculated in more complicated, and internal, way,
          using best "pointer lock" logic for the given platform.
          See @link(TCastleContainer.PointerLock)
          and @link(TCastleAbstractPointerLock) for more information.
        )
      )
    }
    Delta: TVector2;

    { Currently pressed mouse buttons.
      On touch devices, this is always just [buttonLeft]. }
    Pressed: TCastleMouseButtons;

    { Finger that is moving, on touch devices.
      If you use mouse, this is always just 0. }
    FingerIndex: TFingerIndex;

    { Textual description of this event. }
    function ToString: string;
  end;

{ Construct TInputPressRelease corresponding to given event.
  @groupBegin }
function InputKey(const Position: TVector2; const Key: TKey;
  const KeyString: string;
  const ModifiersDown: TModifierKeys): TInputPressRelease;
function InputMouseButton(const Position: TVector2;
  const MouseButton: TCastleMouseButton; const FingerIndex: TFingerIndex;
  const ModifiersDown: TModifierKeys): TInputPressRelease;
function InputMouseWheel(const Position: TVector2;
  const Scroll: Single; const Vertical: Boolean;
  const ModifiersDown: TModifierKeys): TInputPressRelease;
{ @groupEnd }

{ Construct TInputMotion. }
function InputMotion(const OldPosition, Position: TVector2;
  const Pressed: TCastleMouseButtons; const FingerIndex: TFingerIndex): TInputMotion;

type
  TCastleConfigKeysMouseHelper = class helper for TCastleConfig
    { Reading/writing key values to config file.
      Key names are expected to follow StrToKey and KeyToStr functions in CastleKeysMouse.

      @groupBegin }
    function GetKey(const APath: string;
      const ADefaultValue: TKey): TKey; overload;
    procedure SetKey(const APath: string;
      const AValue: TKey); overload;
    procedure SetDeleteKey(const APath: string;
      const AValue, ADefaultValue: TKey); overload;
    { @groupEnd }
  end;

implementation

uses SysUtils, Math, TypInfo;

const
  KeyToStrTable: array [TKey] of string = (
  'None',
  'Print Screen',
  'Caps Lock',
  'Scroll Lock',
  'Num Lock',
  'Pause',
  'Apostrophe',
  'Semicolon',
  'BackSpace',
  'Tab',
  'Slash',
  'BackQuote',
  'Minus',
  'Enter',
  'Equal',
  'BackSlash',
  'Shift',
  'Ctrl',
  'Alt',
  'Plus',
  'Reserved_20',
  'Reserved_21',
  'Reserved_22',
  'Reserved_23',
  'Reserved_24',
  'Reserved_25',
  'Reserved_26',
  'Escape',
  'Reserved_28',
  'Reserved_29',
  'Reserved_30',
  'Reserved_31',
  'Space',
  'Page Up',
  'Page Down',
  'End',
  'Home',
  'Left',
  'Up',
  'Right',
  'Down',
  'Reserved_41',
  'Reserved_42',
  'Reserved_43',
  'Reserved_44',
  'Insert',
  'Delete',
  'Reserved_47',
  '0',
  '1',
  '2',
  '3',
  '4',
  '5',
  '6',
  '7',
  '8',
  '9',
  'Reserved_58',
  'Reserved_59',
  'Reserved_60',
  'Reserved_61',
  'Reserved_62',
  'Reserved_63',
  'Reserved_64',
  'A',
  'B',
  'C',
  'D',
  'E',
  'F',
  'G',
  'H',
  'I',
  'J',
  'K',
  'L',
  'M',
  'N',
  'O',
  'P',
  'Q',
  'R',
  'S',
  'T',
  'U',
  'V',
  'W',
  'X',
  'Y',
  'Z',
  '[',
  'Reserved_92',
  ']',
  'Reserved_94',
  'Reserved_95',
  'Reserved_96',
  'Reserved_97',
  'Reserved_98',
  'Reserved_99',
  'Reserved_100',
  'Reserved_101',
  'Reserved_102',
  'Reserved_103',
  'Reserved_104',
  'Reserved_105',
  'Reserved_106',
  'Numpad Plus',
  'Reserved_108',
  'Numpad Minus',
  'Reserved_110',
  'Reserved_111',
  'F1',
  'F2',
  'F3',
  'F4',
  'F5',
  'F6',
  'F7',
  'F8',
  'F9',
  'F10',
  'F11',
  'F12',
  'Reserved_124',
  'Reserved_125',
  'Reserved_126',
  'Reserved_127',
  'Reserved_128',
  'Reserved_129',
  'Reserved_130',
  'Reserved_131',
  'Reserved_132',
  'Reserved_133',
  'Reserved_134',
  'Reserved_135',
  'Reserved_136',
  'Reserved_137',
  'Reserved_138',
  'Reserved_139',
  'Numpad 0',
  'Numpad 1',
  'Numpad 2',
  'Numpad 3',
  'Numpad 4',
  'Numpad 5',
  'Numpad 6',
  'Numpad 7',
  'Numpad 8',
  'Numpad 9',
  'Numpad End',
  'Numpad Down',
  'Numpad PageDown',
  'Numpad Left',
  'Numpad Begin',
  'Numpad Right',
  'Numpad Home',
  'Numpad Up',
  'Numpad PageUp',
  'Numpad Insert',
  'Numpad Delete',
  'Numpad Enter',
  'Numpad Multiply',
  'Numpad Divide',
  'Pad A',
  'Pad B',
  'Pad X',
  'Pad Y',
  'Pad L',
  'Pad R',
  'Pad ZL',
  'Pad ZR',
  'Pad Plus',
  'Pad Minus',
  'Pad Left',
  'Pad Up',
  'Pad Right',
  'Pad Down',
  'Reserved_178',
  'Reserved_179',
  'Reserved_180',
  'Reserved_181',
  'Reserved_182',
  'Reserved_183',
  'Reserved_184',
  'Reserved_185',
  'Reserved_186',
  'Reserved_187',
  'Comma',
  'Reserved_189',
  'Period',
  'Reserved_191'
  );

function KeyToStr(const Key: TKey; const Modifiers: TModifierKeys;
  const CtrlIsCommand: boolean): string;
begin
  { early exit, key keyNone means "no key", Modifiers are ignored }
  if Key = keyNone then Exit(KeyToStrTable[Key]);

  Result := '';

  { add modifiers description }
  if mkShift in Modifiers then
    Result := Result + 'Shift+';
  if mkAlt in Modifiers then
    Result := Result + 'Alt+';
  if mkCtrl in Modifiers then
  begin
    if CtrlIsCommand then
      Result := Result + 'Command+'
    else
      Result := Result + 'Ctrl+';
  end;

  Result := Result + KeyToStrTable[Key];
end;

function StrToKey(const S: string; const DefaultKey: TKey): TKey;
begin
  for Result := Low(Result) to High(Result) do
    if KeyToStrTable[Result] = S then
      Exit;
  Result := DefaultKey;
end;

function ModifiersDown(const KeysDown: TKeysBooleans): TModifierKeys;
var
  mk: TModifierKey;
begin
  Result := [];
  for mk := Low(TModifierKey) to High(TModifierKey) do
    if KeysDown[ModifierKeyToKey[mk]] then
      Include(Result, mk);
end;

function ModifiersDown(const Pressed: TKeysPressed): TModifierKeys;
begin
  if Pressed <> nil then
    Result := ModifiersDown(Pressed.Keys)
  else
    Result := [];
end;

function ModifierKeysToNiceStr(const MK: TModifierKeys): string;
var
  K: TModifierKey;
begin
  Result := '';
  for K in MK do
    Result := SAppendPart(Result, ', ', KeyToStr(ModifierKeyToKey[K]));
  Result := '[' + Result + ']';
end;

function KeyStringToNiceStr(const KeyString: String;
  const Modifiers: TModifierKeys = [];
  const BackSpaceTabEnterString: boolean = true;
  const CtrlIsCommand: boolean = false): string;
begin
  case Length(KeyString) of
    0: Result := 'none';
    1: Result := CharToNiceStr(KeyString[1], Modifiers, BackSpaceTabEnterString, CtrlIsCommand);
    else Result := KeyString; // UTF-8 multi-byte char, just show it
  end;
end;

function CharToNiceStr(const C: char; const Modifiers: TModifierKeys;
  const BackSpaceTabEnterString, CtrlIsCommand: boolean): string;
var
  CharactersImplicatingCtrlModifier: TSetOfChars;
begin
  { early exit, character #0 means "no key", Modifiers are ignored }
  if C = #0 then Exit('#0');

  Result := '';

  CharactersImplicatingCtrlModifier := [CtrlA .. CtrlZ];
  if BackSpaceTabEnterString then
    { do not show Tab and similar chars as Ctrl+Tab }
    CharactersImplicatingCtrlModifier := CharactersImplicatingCtrlModifier -
      [CharBackSpace, CharTab, CharEnter];

  { add modifiers description }
  if (mkShift in Modifiers) or CharInSet(C, ['A'..'Z']) then
    Result := Result + 'Shift+';
  if mkAlt in Modifiers then
    Result := Result + 'Alt+';
  if (mkCtrl in Modifiers) or
     CharInSet(C, CharactersImplicatingCtrlModifier) then
  begin
    if CtrlIsCommand then
      Result := Result + 'Command+'
    else
      Result := Result + 'Ctrl+';
  end;

  if BackSpaceTabEnterString then
  begin
    case C of
      CharBackSpace: begin Result := Result + 'BackSpace'; Exit; end;
      CharTab      : begin Result := Result + 'Tab'      ; Exit; end;
      CharEnter    : begin Result := Result + 'Enter'    ; Exit; end;
    end;
  end;

  case c of
    CharEscape: Result := Result + 'Esc';
    CharDelete: Result := Result + 'Delete';
    ' ' : Result := Result + 'Space';
    { Show lowercase letters as uppercase, this is standard for showing menu item shortcuts.
      Uppercase letters will be prefixed with Shift+. }
    'a' .. 'z': Result := Result + Chr(Ord(C) - Ord('a') + Ord('A'));
    CtrlA .. CtrlZ: Result := Result + Chr(Ord(C) - Ord(CtrlA) + Ord('A')); // we already added Ctrl+ prefix
    else Result := Result + C;
  end;
end;

{ TKeysPressed --------------------------------------------------------------- }

function TKeysPressed.GetItems(const Key: TKey): Boolean;
begin
  Result := Keys[Key];
end;

function TKeysPressed.GetStrings(const KeyString: String): Boolean;
begin
  Result := (Length(KeyString) = 1) and Characters[KeyString[1]];
end;

function TKeysPressed.Modifiers: TModifierKeys;
begin
  Result := ModifiersDown(Keys);
end;

procedure TKeysPressed.KeyDown(const Key: TKey; const KeyString: String);
var
  KeyChar: Char;
begin
  if Key <> keyNone then
    Keys[Key] := true;

  { Although the API of TKeysPressed.KeyDown accepts String,
    we can actually store only Char as being pressed for now,
    in Characters and PressedCharacterToKey. }
  if Length(KeyString) = 1 then
    KeyChar := KeyString[1]
  else
    KeyChar := #0;

  if (Key <> keyNone) and
     (KeyChar <> #0) and
     (PressedKeyToCharacter[Key] = #0) then
  begin
    { update Characters and PressedXxx mapping arrays }
    if PressedCharacterToKey[KeyChar] = keyNone then
    begin
      Assert(not Characters[KeyChar]);
      Characters[KeyChar] := true;
    end else
    begin
      { some key already recorded as generating this character }
      Assert(Characters[KeyChar]);
      Assert(PressedKeyToCharacter[PressedCharacterToKey[KeyChar]] = KeyChar);

      PressedKeyToCharacter[PressedCharacterToKey[KeyChar]] := #0;
      PressedCharacterToKey[KeyChar] := keyNone;
    end;

    PressedKeyToCharacter[Key] := KeyChar;
    PressedCharacterToKey[KeyChar] := Key;
  end;
end;

procedure TKeysPressed.KeyUp(const Key: TKey; out KeyString: String);
var
  KeyChar: Char;
begin
  KeyChar := PressedKeyToCharacter[Key];
  if KeyChar <> #0 then
  begin
    { update Characters and PressedXxx mapping arrays }
    Assert(Characters[KeyChar]);
    Characters[KeyChar] := false;
    PressedCharacterToKey[KeyChar] := keyNone;
    PressedKeyToCharacter[Key] := #0;
    KeyString := KeyChar;
  end else
    KeyString := '';

  Keys[key] := false;
end;

procedure TKeysPressed.Clear;
begin
  FillChar(Keys, SizeOf(Keys), 0);
  FillChar(Characters, SizeOf(Characters), 0);
  FillChar(PressedKeyToCharacter, SizeOf(PressedKeyToCharacter), 0);
  FillChar(PressedCharacterToKey, SizeOf(PressedCharacterToKey), 0);
end;

{ TInputPressRelease --------------------------------------------------------- }

{ Determine simple mouse wheel direction from a Scroll and Vertical
  parameters. Assumes that Scroll <> 0, like TCastleWindow guarantees
  when sending EventType = itMouseWheel. }
function MouseWheelDirection(const Scroll: Single; const Vertical: boolean): TMouseWheelDirection;
begin
  if Scroll > 0 then
  begin
    if Vertical then Result := mwUp else Result := mwLeft;
  end else
    if Vertical then Result := mwDown else Result := mwRight;
end;

function TInputPressRelease.MouseWheel: TMouseWheelDirection;
begin
  if EventType = itMouseWheel then
    Result := MouseWheelDirection(MouseWheelScroll, MouseWheelVertical)
  else
    Result := mwNone;
end;

function TInputPressRelease.IsKey(const AKey: TKey): Boolean;
begin
  Result := (AKey <> keyNone) and (EventType = itKey) and (Key = AKey);
end;

function TInputPressRelease.IsKey(const AKey: TKey; const RequiredModifiers: TModifierKeys): Boolean;
begin
  Result := IsKey(AKey) and (ModifiersDown = RequiredModifiers);
end;

function TInputPressRelease.IsKey(AKeystring: String): Boolean;
begin
  // only for backward compatibility (when this parameter was Char) convert #0 to ''
  if AKeystring = #0 then
    AKeystring := '';

  Result := (AKeystring <> '') and (EventType = itKey) and (KeyString = AKeystring);
end;

function TInputPressRelease.IsMouseButton(const AMouseButton: TCastleMouseButton): Boolean;
begin
  Result := (EventType = itMouseButton) and (MouseButton = AMouseButton);
end;

function TInputPressRelease.IsMouseWheel(const AMouseWheel: TMouseWheelDirection): Boolean;
begin
  Result := (EventType = itMouseWheel) and (MouseWheel = AMouseWheel);
end;

function TInputPressRelease.IsController(const Button: TGameControllerButton): Boolean;
begin
  Result := (EventType = itGameController) and (Controller.Button = Button);
end;

function TInputPressRelease.IsController(const Meaning: TGameControllerButtonMeaning): Boolean;
begin
  Result := (EventType = itGameController) and (Controller.Meaning = Meaning);
end;

function TInputPressRelease.ToString: string;

  { While usually for user we should show Caption,
    but we also show TGameControllerButton value for developer. }
  function ControllerButtonToStr(const Button: TGameControllerButton): String;
  begin
    Result := GetEnumName(TypeInfo(TGameControllerButton), Ord(Button));
  end;

  function ControllerButtonMeaningToStr(const Meaning: TGameControllerButtonMeaning): String;
  begin
    Result := GetEnumName(TypeInfo(TGameControllerButtonMeaning), Ord(Meaning));
  end;

begin
  case EventType of
    itKey:
      Result := Format('key %s, character %s', [
        KeyToStr(Key),
        KeyStringToNiceStr(KeyString)
      ]);
    itMouseButton:
      Result := 'mouse ' + MouseButtonStr[MouseButton];
    itMouseWheel:
      Result := Format('mouse wheel %s (amount %f, vertical: %s)', [
        MouseWheelDirectionStr[MouseWheel],
        MouseWheelScroll,
        BoolToStr(MouseWheelVertical, true)
      ]);
    itGameController:
      Result := Format('button %s "%s"%s on controller %d', [
        ControllerButtonToStr(Controller.Button),
        Controller.Caption,
        Iff(Controller.Meaning <> gmNone,
          ' (meaning: ' + ControllerButtonMeaningToStr(Controller.Meaning) + ')', ''),
        Controller.ControllerIndex
      ]);
    {$ifndef COMPILER_CASE_ANALYSIS}
    else raise EInternalError.Create('TInputPressRelease.Description: EventType?');
    {$endif}
  end;
  if KeyRepeated then
    Result := Result + ', key repeated';
  if ModifiersDown <> [] then
    Result := Result + ', modifiers pressed ' + ModifierKeysToNiceStr(ModifiersDown);
end;

function TInputPressRelease.KeyCharacter: char;
begin
  if Length(KeyString) = 1 then
    Result := KeyString[1]
  else
    Result := #0;
end;

function TInputPressRelease.Description: string;
begin
  Result := ToString;
end;

function TInputMotion.ToString: string;
begin
  Result := Format('motion from %s to %s',[
    OldPosition.ToString,
    Position.ToString
  ]);
end;

function InputKey(const Position: TVector2; const Key: TKey;
  const KeyString: string;
  const ModifiersDown: TModifierKeys): TInputPressRelease;
begin
  FillChar(Result, SizeOf(Result), 0);
  Result.Position := Position;
  Result.EventType := itKey;
  Result.Key := Key;
  Result.ModifiersDown := ModifiersDown;
  Result.KeyString := KeyString;
end;

function InputMouseButton(const Position: TVector2;
  const MouseButton: TCastleMouseButton; const FingerIndex: TFingerIndex;
  const ModifiersDown: TModifierKeys): TInputPressRelease;
begin
  FillChar(Result, SizeOf(Result), 0);
  Result.Position := Position;
  Result.EventType := itMouseButton;
  Result.MouseButton := MouseButton;
  Result.FingerIndex := FingerIndex;
  Result.ModifiersDown := ModifiersDown;
end;

function InputMouseWheel(const Position: TVector2;
  const Scroll: Single; const Vertical: boolean;
  const ModifiersDown: TModifierKeys): TInputPressRelease;
begin
  FillChar(Result, SizeOf(Result), 0);
  Result.Position := Position;
  Result.EventType := itMouseWheel;
  Result.MouseWheelScroll := Scroll;
  Result.MouseWheelVertical := Vertical;
  Result.ModifiersDown := ModifiersDown;
end;

function InputMotion(const OldPosition, Position: TVector2;
  const Pressed: TCastleMouseButtons; const FingerIndex: TFingerIndex): TInputMotion;
begin
  FillChar(Result, SizeOf(Result), 0);
  Result.OldPosition := OldPosition;
  Result.Position := Position;
  { Set Delta here to something reasonable just in case something will use this
    prematurely. In normal situation, TCastleContainer.EventMotionNoCollect
    should set Delta, accounting also for possible pointer lock. }
  Result.Delta := Position - OldPosition;
  Result.Pressed := Pressed;
  Result.FingerIndex := FingerIndex;
end;

{ TCastleConfigKeysMouseHelper ----------------------------------------------- }

function TCastleConfigKeysMouseHelper.GetKey(const APath: string;
  const ADefaultValue: TKey): TKey;
begin
  Result := StrToKey(GetValue(APath, KeyToStr(ADefaultValue)), ADefaultValue);
end;

procedure TCastleConfigKeysMouseHelper.SetKey(const APath: string;
  const AValue: TKey);
begin
  SetValue(APath, KeyToStr(AValue));
end;

procedure TCastleConfigKeysMouseHelper.SetDeleteKey(const APath: string;
  const AValue, ADefaultValue: TKey);
begin
  SetDeleteValue(APath, KeyToStr(AValue), KeyToStr(ADefaultValue));
end;

end.
