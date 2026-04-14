-- https://nixos.org/manual/nixos/stable/#sec-option-types-basic
inductive OptionType where
  | Bool
  | Int
  | String
  | ListOf : OptionType → OptionType
  -- ...
deriving Repr, DecidableEq

instance : Repr OptionType where
  reprPrec t _ := match t with
    | OptionType.Bool => "OptionType.Bool"
    | OptionType.Int => "OptionType.Int"
    | OptionType.String => "OptionType.String"
    | OptionType.ListOf t => s!"OptionType.ListOf ({repr t})"

def OptionValue : OptionType → Type
  | OptionType.Bool => Bool
  | OptionType.Int => Int
  | OptionType.String => String
  | OptionType.ListOf t => List (OptionValue t)

def mergeValues : (t : OptionType) → OptionValue t  → OptionValue t → Option (OptionValue t)
  | OptionType.Bool, _, _ => none
  | OptionType.Int, _, _ => none
  | OptionType.String, _, _ => none
  | OptionType.ListOf _, v₁, v₂ => some $ List.append v₁  v₂

def OptionPath := List String
deriving BEq

instance : Repr OptionPath where
  reprPrec t _ := ".".intercalate t

structure ModuleOption where
  path : OptionPath
  type : OptionType
  default : Option $ OptionValue type
  merge: Option (OptionValue type → OptionValue type → OptionValue type)

instance : Repr ModuleOption where
  reprPrec t _ := s!"ModuleOption ({repr t.type}) {repr t.path}"

structure Priority where
  level : Nat

def mkDefault : Priority := ⟨1000⟩
def mkOverride (n: Nat) : Priority := ⟨n⟩
def mkForce : Priority := ⟨50⟩

structure ModuleConfig (type: OptionType) where
  path : OptionPath
  priority : Priority := ⟨100⟩
  value : OptionValue type

def reprOptionValue : (t : OptionType) → OptionValue t → Std.Format
  | OptionType.Bool, v => @repr Bool instReprBool v
  | OptionType.Int, v => @repr Int instReprInt v
  | OptionType.String, v => @repr String instReprString v
  | OptionType.ListOf t, v => Std.Format.bracket "[" (Std.Format.joinSep (v.map (reprOptionValue t ·)) ", ") "]"

instance {t : OptionType} : Repr (ModuleConfig t) where
  reprPrec c _ := s!"ModuleConfig {repr c.path} {reprOptionValue t c.value}"

structure Module where
  options : List ModuleOption
  config : List (Σ t, ModuleConfig t)

inductive EvalError where
  | undeclaredOption : OptionPath → EvalError
  | typeMismatch : OptionPath → OptionType → OptionType → EvalError
  | duplicateOption : OptionPath → EvalError
  | missingValue : OptionPath → EvalError
  | multipleDefinitions : OptionPath → EvalError
deriving Repr

-- collect all the options from the modules throwing an error in case of duplicates
def collectOptions (modules: List Module) : Except EvalError (List ModuleOption) := do
  let allOptions := modules.flatMap (·.options)
  allOptions.foldlM (fun acc o₁ =>
    if acc.any (fun o₂ => o₁.path == o₂.path)
    then throw $ EvalError.duplicateOption o₁.path
    else return (o₁ :: acc)
  ) []

-- collect all configs from the modules throwing an error in case of undeclared options
def collectConfigs (modules: List Module) : Except EvalError (List (Σ t, ModuleConfig t)) := do
  let allOptions ← collectOptions modules
  let allConfigs := modules.flatMap (·.config)
  allConfigs.forM (fun c =>
    if allOptions.any (fun o => o.path == c.snd.path)
    then return ()
    else throw $ EvalError.undeclaredOption c.snd.path
  )
  return allConfigs

-- take an option and all the configs for that option and computes the final value for that option
def resolveOption (option: ModuleOption) (configs: List (ModuleConfig option.type)) : Except EvalError (ModuleConfig option.type) := do
  if configs.isEmpty then
    match option.default with
      | some default => return {path := option.path, value := default}
      | none => throw $ EvalError.missingValue option.path
  else
    let orderedConfigs := configs.mergeSort (fun c₁ c₂ => c₁.priority.level ≤ c₂.priority.level)
    let maxPriority := match orderedConfigs with
      | [] => Priority.mk 0 -- impossible, never reached
      | first :: _ => first.priority
    let highPriorityConfigs := configs.filter (fun c => c.priority.level == maxPriority.level)

    match highPriorityConfigs with
      | [] => throw $ EvalError.missingValue option.path
      | first :: rest =>
        let merged ← rest.foldlM (fun acc c =>
          match mergeValues option.type acc c.value with
            | none => throw $ EvalError.multipleDefinitions option.path
            | some v => return v
        ) first.value
        return {path := option.path, value := merged}

def evalModules (modules: List Module) : Except EvalError (List (Σ t, ModuleConfig t)) := do
  let options ← collectOptions modules
  let configs ← collectConfigs modules
  options.mapM (fun o => do
    let configs := configs.filter (fun c => c.snd.path == o.path)
    let typedConfigs := configs.filterMap (fun c =>
      if h : c.fst = o.type
        then some (h ▸ c.snd)
        else none
    )
    let result ← resolveOption o typedConfigs
    return ⟨o.type, result⟩
  )
