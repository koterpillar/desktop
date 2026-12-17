-- Key codes are physical positions named after QWERTY, so under Colemak-DH
-- they are not the letters they type: "u" types L, "l" types I, "e" types F

let Key =
    < a | b | c | d | e | f | g | h | i | j | k | l | m
    | n | o | p | q | r | s | t | u | v | w | x | y | z | semicolon
    >

let toQwerty = \(key: Key) -> merge {
    a = "a",
    b = "t",
    c = "c",
    d = "v",
    e = "k",
    f = "e",
    g = "g",
    h = "m",
    i = "l",
    j = "y",
    k = "n",
    l = "u",
    m = "h",
    n = "j",
    o = "semicolon",
    p = "r",
    q = "q",
    r = "s",
    s = "d",
    t = "f",
    u = "i",
    v = "b",
    w = "w",
    x = "x",
    y = "o",
    z = "z",
    semicolon = "p"
} key

let optionFold = https://prelude.dhall-lang.org/Optional/fold.dhall
let optionDefault = https://prelude.dhall-lang.org/Optional/default.dhall

let showOptional = \(t: Type) -> \(show: t -> Text) -> \(value: Optional t) -> optionFold t value Text show ""

let showOptionalText = \(value: Optional Text) -> optionDefault Text "(-)" value

let Modifiers = List Text

let concatSep = https://prelude.dhall-lang.org/Text/concatSep.dhall

let showModifiers = \(m: Modifiers) -> concatSep " " m

let showOptionalModifiers = showOptional Modifiers showModifiers

let FromModifiers = {
    mandatory: Optional Modifiers,
    optional: Optional Modifiers
}

let showFromModifiers = \(fm: FromModifiers) -> showOptionalModifiers fm.mandatory

let nullFM: FromModifiers = {
    mandatory = None Modifiers,
    optional = None Modifiers
}

let fmAnyOptional = nullFM // { optional = Some ["any"] }

let fmStrict = \(mandatory: Modifiers) -> nullFM // { mandatory = Some mandatory }

let fmLax = \(mandatory: Modifiers) -> fmAnyOptional // { mandatory = Some mandatory }

let From = {
    key_code: Optional Text,
    pointing_button: Optional Text,
    modifiers: Optional FromModifiers
}

let nullFrom = { key_code = None Text, pointing_button = None Text, modifiers = None FromModifiers }: From

let showFrom = \(f: From) -> showOptional FromModifiers showFromModifiers f.modifiers ++ " " ++ showOptionalText f.key_code ++ " " ++ showOptionalText f.pointing_button

let fromKeyCode = \(key_code: Text) -> nullFrom // { key_code = Some key_code }

let fromModifiers = \(modifiers: Modifiers) -> \(key_code: Text) -> fromKeyCode key_code // {
    modifiers = Some (fmLax modifiers)
}

let fromModifiersStrict = \(modifiers: Modifiers) -> \(key_code: Text) -> fromKeyCode key_code // {
    modifiers = Some (fmStrict modifiers)
}
let fromModifier = \(modifier: Text) -> fromModifiers [modifier]

let fromCtrl = fromModifier "control"

let fromCtrlShift = fromModifiers ["control", "shift"]

let OpenApplication = {
    bundle_identifier: Text
}

let SoftwareFunction = {
    open_application: OpenApplication
}

let showSoftwareFunction = \(sf: SoftwareFunction) -> "open " ++ sf.open_application.bundle_identifier

let To = {
    key_code: Optional Text,
    pointing_button: Optional Text,
    modifiers: Optional Modifiers,
    software_function: Optional SoftwareFunction,
    shell_command: Optional Text
}

let nullTo = { key_code = None Text, pointing_button = None Text, modifiers = None Modifiers, software_function = None SoftwareFunction, shell_command = None Text }: To

let toKeyCode = \(key_code: Text) -> nullTo // { key_code = Some key_code }: To

-- Karabiner runs this with a bare PATH: ~/.local/bin has the scripts and rbw,
-- Homebrew has the bash 5 their shebang picks up
let toShell = \(command: Text) -> nullTo // {
    shell_command = Some "PATH=\"$HOME/.local/bin:/opt/homebrew/bin:$PATH\" ${command}"
}: To

let toApp = \(bundle_identifier: Text) -> nullTo // {
    software_function = Some { open_application = { bundle_identifier = bundle_identifier } }
}: To

let showTo = \(f: To) -> optionFold Text f.shell_command Text (\(c: Text) -> "run " ++ c)
    (optionFold SoftwareFunction f.software_function Text showSoftwareFunction
    (showOptional Modifiers showModifiers f.modifiers ++ " " ++ showOptionalText f.key_code ++ " " ++ showOptionalText f.pointing_button))

let concatMapSep = https://prelude.dhall-lang.org/Text/concatMapSep.dhall

let showListTo = concatMapSep " " To showTo

let toModifiers = \(modifiers: Modifiers) -> \(key_code: Text) -> toKeyCode key_code // {
    modifiers = Some modifiers
}

let toModifier = \(modifier: Text) -> toModifiers [modifier]

let toCommand = toModifier "command"

let toOption = toModifier "option"

let Condition = {
    bundle_identifiers: List Text,
    type: Text
}

let map = https://prelude.dhall-lang.org/List/map.dhall

-- Regex matching exactly one app by its bundle identifier
let appRegex = \(bundle_identifier: Text) -> "^" ++ Text/replace "." "\\." bundle_identifier ++ "$"

-- Conditions take plain bundle identifiers
let unlessApp = \(apps: List Text) -> {
    bundle_identifiers = map Text Text appRegex apps,
    type = "frontmost_application_unless"
}

let ifApp = \(apps: List Text) -> {
    bundle_identifiers = map Text Text appRegex apps,
    type = "frontmost_application_if"
}

let concat = https://prelude.dhall-lang.org/List/concat.dhall

let terminalApps = [
    "com.apple.Terminal",
    "com.googlecode.iterm2"
]

let terminals: Condition = ifApp terminalApps

let kitty = "net.kovidgoyal.kitty"

let herdr = "dev.herdr.app"

let niceApps = [
    "com.jetbrains.intellij.ce",
    kitty,
    herdr,
    "org.virtualbox.app.VirtualBoxVM"
]

let unlessNiceApp: Condition = unlessApp niceApps

let unlessNiceAppOrTerminal: Condition = unlessApp (concat Text [terminalApps, niceApps])

let vscode = "com.microsoft.VSCode"

let ides = [
    vscode,
    "com.todesktop.230313mzl4w4u92" -- Grok Build
]

let unlessVim: Condition = unlessApp (concat Text [terminalApps, niceApps, ides])

let brave = "com.brave.Browser"

let browser: Condition = ifApp [
    brave,
    "org.mozilla.firefox",
    "com.google.Chrome",
]

let zoom = "us.zoom.xos"

let Manipulator = {
    conditions: Optional (List Condition),
    from: From,
    to: Optional (List To),
    to_if_alone: Optional (List To),
    type: Text
}

let showManip = \(m: Manipulator) -> showFrom m.from ++ " -> " ++ showOptional (List To) showListTo m.to

let manipulatorForConditions = \(conditions: Optional (List Condition)) -> \(from: From) -> \(to: List To) -> {
    type = "basic",
    conditions = conditions,
    from = from,
    to_if_alone = None (List To),
    to = Some to
}: Manipulator

let manipulatorFor = \(condition: Condition) -> manipulatorForConditions (Some [condition])

let manipulatorForAll = manipulatorForConditions (None (List Condition))

let manipulator = manipulatorFor unlessNiceAppOrTerminal

let controlToCommand = \(key_code: Text) -> manipulator (fromCtrl key_code) [toCommand key_code]

let controlToOption = \(key_code: Text) -> manipulator (fromCtrl key_code) [toOption key_code]

let Rule = {
    description: Text,
    manipulators: List Manipulator
}

let rule = \(manipulator: Manipulator) -> { description = showManip manipulator, manipulators = [manipulator] }: Rule

let SimpleModification = {
    from: From,
    to: List To
}

let manipulators1 = [
    -- Mouse
    manipulator
        (nullFrom // { pointing_button = Some "button1", modifiers = Some { mandatory = Some ["control"], optional = None (List Text) } })
        [nullTo // { pointing_button = Some "button1", modifiers = Some ["command"]}],
    -- Insert
    manipulator (fromCtrl "insert") [toCommand "c"],
    manipulator (fromModifier "shift" "insert") [toCommand "v"],
    -- Home
    manipulator (fromKeyCode "home") [toCommand "left_arrow"],  -- TODO: Exclude Firefox
    manipulator (fromCtrl "home") [toCommand "up_arrow"],
    manipulator (fromModifier "shift" "home") [toModifiers ["command", "shift"] "left_arrow"], -- TODO: above with shift
    manipulator (fromCtrlShift "home") [toModifiers ["command", "shift"] "up_arrow"], -- TODO: above with shift
    -- End
    manipulator (fromKeyCode "end") [toCommand "right_arrow"],  -- TODO: Exclude Firefox
    manipulator (fromCtrl "end") [toCommand "down_arrow"],
    manipulator (fromModifier "shift" "end") [toModifiers ["command", "shift"] "right_arrow"], -- TODO: above with shift
    manipulator (fromCtrlShift "end") [toModifiers ["command", "shift"] "down_arrow"], -- TODO: above with shift
    -- Left arrow
    manipulator (fromCtrl "left_arrow") [toOption "left_arrow"],
    manipulator (fromCtrlShift "left_arrow") [toModifiers ["option", "shift"] "left_arrow"],
    -- Right arrow
    manipulator (fromCtrl "right_arrow") [toOption "right_arrow"],
    manipulator (fromCtrlShift "right_arrow") [toModifiers ["option", "shift"] "right_arrow"],
    -- Backspace
    controlToOption "delete_or_backspace",
    -- Delete
    controlToOption "delete_forward",
    -- Page Up/Down
    manipulatorFor terminals (fromCtrl "page_up") [toCommand "left_arrow"],
    manipulatorFor terminals (fromCtrl "page_down") [toCommand "right_arrow"],
    -- Ctrl-Page Up/Down
    manipulatorFor (ifApp ides) (fromCtrl "page_up") [toModifiers ["command", "option"] "left_arrow"],
    manipulatorFor (ifApp ides) (fromCtrl "page_down") [toModifiers ["command", "option"] "right_arrow"],
    -- Ctrl-Shift-Page Up/Down. FIXME: don't do their intended action, but at
    -- least don't move windows.
    manipulatorFor (ifApp [kitty]) (fromModifiers ["left_control", "left_shift", "fn"] "up_arrow") [toModifiers ["ctrl", "shift"] "page_up"],
    manipulatorFor (ifApp [kitty]) (fromModifiers ["left_control", "left_shift", "fn"] "down_arrow") [toModifiers ["ctrl", "shift"] "comma"],
    -- F keys
    manipulatorFor browser (fromKeyCode "f5") [toCommand "r"],
    -- A-Z
    controlToCommand "a",
    controlToCommand "b",
    manipulatorFor browser (fromCtrlShift "c") [toModifiers ["command", "option"] "c"],
    manipulatorFor terminals (fromCtrlShift "c") [toCommand "c"],
    controlToCommand "c",
    controlToCommand "e",
    controlToCommand "f",
    controlToCommand "i",
    controlToCommand "j",
    controlToCommand "k",
    manipulatorFor browser (fromCtrlShift "l") [toModifiers ["command", "option"] "l"],
    controlToCommand "l",
    controlToCommand "n",
    controlToCommand "o",
    controlToCommand "p",
    controlToCommand "r",
    controlToCommand "s",
    controlToCommand "t",
    manipulatorFor terminals (fromCtrlShift "t") [toCommand "t"],
    manipulatorFor browser (fromCtrlShift "p") [toModifiers ["command", "shift"] "p"],
    manipulatorFor browser (fromCtrlShift "u") [toShell "rbw-fill"],
    controlToCommand "u",
    manipulatorFor unlessVim (fromCtrl "v") [toCommand "v"],
    manipulatorFor terminals (fromCtrlShift "v") [toCommand "v"],
    controlToCommand "w",
    controlToCommand "x",
    controlToCommand "y",
    controlToCommand "z",
    manipulatorFor unlessNiceApp (fromCtrl "hyphen") [toCommand "hyphen"],
    manipulatorFor unlessNiceApp (fromCtrl "equal_sign") [toCommand "equal_sign"],
    manipulatorFor unlessNiceApp (fromCtrl "0") [toCommand "0"],
    -- Zoom meeting shortcuts
    manipulatorFor (ifApp [zoom])
        (fromModifiersStrict ["option"] (toQwerty Key.h))
        [toModifiers ["command", "shift"] (toQwerty Key.h)],
    manipulatorFor (ifApp [zoom])
        (fromModifiersStrict ["option"] (toQwerty Key.v))
        [toModifiers ["command", "shift"] (toQwerty Key.v)],
    manipulatorFor (ifApp [zoom])
        (fromModifiersStrict ["option"] (toQwerty Key.a))
        [toModifiers ["command", "shift"] (toQwerty Key.a)],
    manipulatorFor (ifApp [zoom])
        (fromModifiersStrict ["option"] (toQwerty Key.y))
        [toOption "y"],
    -- Window manipulation
    manipulatorForAll (fromModifiersStrict ["command"] "left_arrow") [toModifiers ["control", "fn"] "left_arrow"],
    manipulatorForAll (fromModifiersStrict ["command"] "right_arrow") [toModifiers ["control", "fn"] "right_arrow"],
    manipulatorForAll (fromModifiersStrict ["command"] "up_arrow") [toModifiers ["control", "fn"] "f"],
    -- Window manipulation (Gnome defaults to Rectangle defaults)
    manipulatorForAll (fromModifiersStrict ["command", "shift"] "left_arrow") [toModifiers ["control", "option", "command"] "left_arrow"],
    manipulatorForAll (fromModifiersStrict ["command", "shift"] "right_arrow") [toModifiers ["control", "option", "command"] "right_arrow"],
    -- Generic OS and windows management
    manipulatorForAll (fromModifier "option" "f4") [toCommand "q"],
    manipulatorForAll (fromModifier "option" "grave_accent_and_tilde") [toModifier "left_command" "grave_accent_and_tilde"],
    manipulatorForAll (fromModifier "command" (toQwerty Key.l)) [toModifiers ["control", "command"] "q"]  -- Lock screen
]

let enumerate = https://prelude.dhall-lang.org/Natural/enumerate.dhall

let drop = https://prelude.dhall-lang.org/List/drop.dhall

let showNatural = https://prelude.dhall-lang.org/Natural/show.dhall

let indexed = https://prelude.dhall-lang.org/List/indexed.dhall

let IndexedText = { index: Natural, value: Text }

-- Command-<n> opens the n-th app in this list
let quickApps = [
    brave,
    herdr,
    vscode,
    "com.tinyspeck.slackmacgap",      -- Slack
    zoom
]

let quickSwitch = \(app: IndexedText) ->
    manipulatorForAll
        (fromModifiersStrict ["command"] (showNatural (app.index + 1)))
        [toApp app.value]

let manipulators2 = map IndexedText Manipulator quickSwitch (indexed Text quickApps) : List Manipulator

let tabSwitch = \(i: Natural) ->
    manipulatorFor browser
        (fromModifiersStrict ["option"] (showNatural i))
        [toModifier "command" (showNatural i)]

let manipulators3 = map Natural Manipulator tabSwitch (drop 1 Natural (enumerate 10)) : List Manipulator

let manipulators = concat Manipulator [manipulators1, manipulators2, manipulators3]

let Identifiers = {
    is_keyboard: Bool,
    product_id: Optional Natural,
    vendor_id: Optional Natural
}

let builtInKeyboard: Identifiers = {
    is_keyboard = True,
    vendor_id = None Natural,
    product_id = None Natural
}

let officeKeyboardMel: Identifiers = {
    is_keyboard = True,
    vendor_id = Some 7247,
    product_id = Some 67
}

let officeKeyboardSyd: Identifiers = {
    is_keyboard = True,
    vendor_id = Some 7247,
    product_id = Some 99
}

let DeviceRules = {
    identifiers: Identifiers,
    simple_modifications: List SimpleModification
}

let macLikeKeyboardRules = \(device: Identifiers) -> {
    identifiers = device,
    simple_modifications = [
        {
            from = fromKeyCode "left_command",
            to = [ toKeyCode "left_option" ]
        },
        {
            from = fromKeyCode "left_option",
            to = [ toKeyCode "left_command" ]
        }
    ]
}

in
{
    profiles = [
        {
            complex_modifications = {
                rules = map Manipulator Rule rule manipulators
            },
            devices = map Identifiers DeviceRules macLikeKeyboardRules [builtInKeyboard, officeKeyboardMel, officeKeyboardSyd],
            name = "Default profile",
            selected = True,
            virtual_hid_keyboard = {
                caps_lock_delay_milliseconds = 0,
                country_code = 0,
                keyboard_type = "ansi",
                keyboard_type_v2 = "ansi"
            }
        }
    ]
}
