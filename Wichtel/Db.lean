import Db
import Wichtel.Rules.Compile

/-!
# Storage

Through the `db` library, on SQLite. Four tables:

- `round`: a Wichtel round, with its rules and settings, and the hash of its organiser's token;
- `participant`: who takes part, with the hash of the token of their private link and their
  wish list;
- `assignment`: the draw, one row per giver. Nothing in the organiser's API reads it unless the
  round was drawn with `revealed` set (by the `reveal` rule or the organiser's setting, fixed at
  the time of the draw); a participant's link reads their own row only;
- `message`: the anonymous messages between a giver and their receiver, by the pair's giver.

Tokens are never stored, only their SHA-256: someone with the database file cannot open a
participant's page with it. They can read the draw, though; whoever runs the server is trusted
with that, as with any database.
-/

open HasModel DBMonadWithMigrations Db.Query.DSL

namespace Wichtel

initialize_database wichteldb

/-- A Wichtel round. -/
@[model (dbName := "round") (primaryKey := ["id"]) wichteldb]
structure Round where
  id : String
  /-- Rounds of one series are one history: `gave(G, R, Ago)` looks back through them. -/
  series : String
  name : String
  /-- When the presents are exchanged, as the organiser writes it (`2026-12-24`). -/
  date : String
  budget : String
  description : String
  rules : String
  /-- `de` or `en`: the language of the messages sent. -/
  locale : String
  /-- The organiser's setting: the organiser may read the draw. -/
  organiserMaySee : Bool
  organiserHash : String
  createdAt : Int
  drawnAt : Option Int
  /-- Whether the organiser may read this draw: the setting or the `reveal` rule, as they were
      when it was drawn. -/
  revealed : Bool
  /-- How often a draw of this round was undone; participants are shown it. -/
  undoneDraws : Int
  /-- When a draw of this round was last undone. -/
  undoneAt : Option Int
  deriving Repr, Inhabited

/-- A participant of a round. -/
@[model (dbName := "participant") (primaryKey := ["id"]) wichteldb]
structure Participant where
  id : String
  roundId : String
  position : Int
  /-- How the rules name them. -/
  key : String
  name : String
  /-- Empty for none. -/
  email : String
  /-- The Zulip account (its email address), empty for none. -/
  zulip : String
  household : String
  /-- One per line. -/
  groups : String
  /-- The partner's key, empty for none. -/
  partner : String
  /-- One per line. -/
  tags : String
  /-- The SHA-256 of the token of their private link; empty until a link is made. -/
  tokenHash : String
  wishlist : String
  /-- When their link first showed whom they give to in the current draw. It is kept when they
      are given a new link, so that a look through the old one stays visible. -/
  seenAt : Option Int
  /-- When their link first showed them a receiver of a draw of this round that was undone
      since. -/
  seenBefore : Option Int
  deriving Repr, Inhabited

/-- One pair of a draw. -/
@[model (dbName := "assignment") (primaryKey := ["roundId", "giver"]) wichteldb]
structure Assignment where
  roundId : String
  /-- Participant ids. -/
  giver : String
  receiver : String
  deriving Repr, Inhabited

/-- A message between a giver and their receiver. -/
@[model (dbName := "message") wichteldb]
structure Message where
  id : AutoKey
  roundId : String
  /-- The pair it belongs to, by its giver's id. -/
  pairGiver : String
  /-- Whether the giver wrote it (else the receiver did). -/
  fromGiver : Bool
  text : String
  sentAt : Int
  deriving Repr, Inhabited

def lines (s : String) : Array String :=
  (s.splitOn "\n").toArray.map (fun l => l.trimAscii.toString) |>.filter (!·.isEmpty)

def unlines (a : Array String) : String := "\n".intercalate a.toList

def Participant.person (p : Participant) : Rules.Person :=
  { key := p.key, name := p.name
    household := if p.household.isEmpty then none else some p.household
    groups := lines p.groups
    partner := if p.partner.isEmpty then none else some p.partner
    tags := lines p.tags }

namespace Store

abbrev M := Sqlite.M

def migrate : M Unit := autoUpdate (%database wichteldb)

def open_ (path : System.FilePath) : IO SQLite := do
  let conn ← SQLite.open path
  conn.exec "PRAGMA journal_mode = WAL"
  conn.exec "PRAGMA busy_timeout = 5000"
  migrate.run conn
  return conn

def round? (id : String) : M (Option Round) := do
  let rs ← fetch <| query% do
    let r ← from Round
    guard r.id = id
    select r
  return rs[0]?

def roundByOrganiser? (hash : String) : M (Option Round) := do
  if hash.isEmpty then return none
  let rs ← fetch <| query% do
    let r ← from Round
    guard r.organiserHash = hash
    select r
  return rs[0]?

def saveRound (r : Round) : M Unit := save r

def participants (roundId : String) : M (Array Participant) := do
  fetch <| query% do
    let p ← from Participant
    guard p.roundId = roundId
    select p
    order_by p.position

def participant? (id : String) : M (Option Participant) := do
  let ps ← fetch <| query% do
    let p ← from Participant
    guard p.id = id
    select p
  return ps[0]?

def participantByToken? (hash : String) : M (Option Participant) := do
  if hash.isEmpty then return none
  let ps ← fetch <| query% do
    let p ← from Participant
    guard p.tokenHash = hash
    select p
  return ps[0]?

def saveParticipant (p : Participant) : M Unit := save p

def deleteParticipant (id : String) : M Unit := do
  let _ ← HasModel.delete (α := Participant) (.eq (.var ParticipantIndex.id .text) (.text id))

def assignments (roundId : String) : M (Array Assignment) := do
  fetch <| query% do
    let a ← from Assignment
    guard a.roundId = roundId
    select a

def receiverOf? (roundId giver : String) : M (Option String) := do
  let as ← fetch <| query% do
    let a ← from Assignment
    guard a.roundId = roundId
    guard a.giver = giver
    select a
  return as[0]?.map (·.receiver)

def giverOf? (roundId receiver : String) : M (Option String) := do
  let as ← fetch <| query% do
    let a ← from Assignment
    guard a.roundId = roundId
    guard a.receiver = receiver
    select a
  return as[0]?.map (·.giver)

/-- Store a draw and mark the round drawn: all or nothing. `false`, and nothing is stored, if the
round has been drawn in the meantime. -/
def storeDraw (r : Round) (pairs : Array (String × String)) : M Bool :=
  DBMonadTransactional.withTransaction (m := Sqlite.M) do
    let some cur ← round? r.id | return false
    if cur.drawnAt.isSome then return false
    let _ ← HasModel.delete (α := Assignment) (.eq (.var AssignmentIndex.roundId .text) (.text r.id))
    for (g, rc) in pairs do
      insert ({ roundId := r.id, giver := g, receiver := rc } : Assignment)
    save r
    return true

/-- Undo a draw: the pairs and the messages go. That someone had looked stays, as
`seenBefore`, and the round counts the undo, so that a draw looked at and then replaced remains
visible to the participants. Returns the round as it is now. -/
def clearDraw (r : Round) (ps : Array Participant) (now : Int) : M Round :=
  DBMonadTransactional.withTransaction (m := Sqlite.M) do
    let _ ← HasModel.delete (α := Assignment) (.eq (.var AssignmentIndex.roundId .text) (.text r.id))
    let _ ← HasModel.delete (α := Message) (.eq (.var MessageIndex.roundId .text) (.text r.id))
    for p in ps do
      if p.seenAt.isSome then
        save { p with seenAt := none, seenBefore := p.seenBefore.orElse fun _ => p.seenAt }
    let r' := { r with drawnAt := none, revealed := false, undoneDraws := r.undoneDraws + 1
                       undoneAt := some now }
    save r'
    return r'

def messages (roundId pairGiver : String) : M (Array Message) := do
  fetch <| query% do
    let m ← from Message
    guard m.roundId = roundId
    guard m.pairGiver = pairGiver
    select m
    order_by m.id

def addMessage (m : Message) : M Unit := insert m

def countMessages (roundId pairGiver : String) : M Nat := do
  return (← messages roundId pairGiver).size

/-- The drawn rounds of a series other than `except`, the latest first. -/
def seriesRounds (series except : String) : M (Array Round) := do
  let rs ← fetch <| query% do
    let r ← from Round
    guard r.series = series
    guard r.id ≠ except
    guard r.drawnAt.isSome
    select r
    order_by_desc r.drawnAt
  return rs

/-- The pairs of the earlier rounds of the series, by key, `ago` counting back from 1 through all
drawn rounds.

Only rounds whose draw the organiser could read (`revealed`) contribute: the rules, the check and
the draw are run by the organiser, and whatever reaches them — the check's messages, whether a
draw exists, the receiver a participant of their choosing is given — must not depend on a draw
that was secret. The pairs of a secret round are left out, and the round is still counted, so
that `Ago <= 2` keeps meaning "the last two rounds". -/
def history (r : Round) : M (Array Rules.Past) := do
  let rounds ← seriesRounds r.series r.id
  let mut out := #[]
  for (past, i) in rounds.toList.zipIdx do
    if !past.revealed then continue
    let ps ← participants past.id
    let keyOf (id : String) := (ps.find? (·.id == id)).map (·.key)
    for a in ← assignments past.id do
      if let (some g, some rc) := (keyOf a.giver, keyOf a.receiver) then
        out := out.push { giver := g, receiver := rc, ago := i + 1 }
  return out

end Store

end Wichtel
