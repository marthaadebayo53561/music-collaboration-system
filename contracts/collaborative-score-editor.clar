
;; title: collaborative-score-editor
;; version: 1.0
;; summary: Real-time collaborative music score editing system
;; description: Manages real-time synchronization of musical notation edits across multiple users, handles conflict resolution and maintains edit history

;; Constants
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-SCORE-NOT-FOUND (err u101))
(define-constant ERR-SCORE-ALREADY-EXISTS (err u102))
(define-constant ERR-INVALID-OPERATION (err u103))
(define-constant ERR-INVALID-POSITION (err u104))
(define-constant ERR-INVALID-USER (err u105))

;; Principal of the contract deployer
(define-constant CONTRACT-OWNER tx-sender)

;; Data Maps and Variables

;; Store score metadata - title, creation time, owner, etc.
(define-map scores
  { score-id: (string-ascii 36) }
  {
    title: (string-utf8 100),
    owner: principal,
    created-at: uint,
    last-modified-at: uint,
    instrument-count: uint,
    current-version: uint,
    is-public: bool
  }
)

;; Track all edits made to a score with timestamps
(define-map score-edits
  { score-id: (string-ascii 36), version: uint }
  {
    editor: principal,
    timestamp: uint,
    edit-type: (string-ascii 20), ;; "add", "modify", "delete"
    position: {     ;; Position in the score where edit was made
      measure: uint,
      beat: uint,
      tick: uint,
      instrument: uint
    },
    content: (string-utf8 1000),  ;; JSON representation of musical notation
    conflict-resolution: (optional (string-ascii 20))  ;; "merged", "overwritten", etc.
  }
)

;; Track active collaborators for each score
(define-map score-collaborators
  { score-id: (string-ascii 36), user: principal }
  {
    active: bool,
    joined-at: uint,
    cursor-position: {
      measure: uint,
      beat: uint,
      tick: uint,
      instrument: uint
    },
    last-activity: uint
  }
)

;; Track permissions for each score collaborator
(define-map collaborator-permissions
  { score-id: (string-ascii 36), user: principal }
  {
    can-edit: bool,
    can-delete: bool,
    can-invite: bool,
    can-export: bool
  }
)

;; Track instrument assignments within a score
(define-map score-instruments
  { score-id: (string-ascii 36), instrument-id: uint }
  {
    name: (string-utf8 50),
    type: (string-ascii 30),  ;; "piano", "violin", "guitar", etc.
    transposition: (optional int),
    clef: (string-ascii 20),  ;; "treble", "bass", etc.
    assigned-to: (optional principal)
  }
)

;; Public Functions

;; Create a new blank score and set the creator as owner
(define-public (create-score (title (string-utf8 100)) (is-public bool))
  (let
    ((score-id "score-1234")
     (current-time u0))
    
    
    ;; Ensure score-id doesn't already exist
    (asserts! (is-none (map-get? scores { score-id: score-id })) ERR-SCORE-ALREADY-EXISTS)
    
    ;; Create the score entry
    (map-set scores
      { score-id: score-id }
      {
        title: title,
        owner: tx-sender,
        created-at: current-time,
        last-modified-at: current-time,
        instrument-count: u0,
        current-version: u1,
        is-public: is-public
      }
    )
    
    ;; Register the creator as first collaborator
    (map-set score-collaborators
      { score-id: score-id, user: tx-sender }
      {
        active: true,
        joined-at: current-time,
        cursor-position: {
          measure: u0,
          beat: u0,
          tick: u0,
          instrument: u0
        },
        last-activity: current-time
      }
    )
    
    ;; Set creator permissions
    (map-set collaborator-permissions
      { score-id: score-id, user: tx-sender }
      {
        can-edit: true,
        can-delete: true,
        can-invite: true,
        can-export: true
      }
    )
    
    (ok score-id)
  )
)

;; Add a new collaborator to a score
(define-public (invite-collaborator 
              (score-id (string-ascii 36)) 
              (new-collaborator principal) 
              (can-edit bool) 
              (can-delete bool) 
              (can-invite bool) 
              (can-export bool))
  (let
    ((score-data (map-get? scores { score-id: score-id }))
     (current-time u0))
    
    ;; Ensure the score exists
    (asserts! (is-some score-data) ERR-SCORE-NOT-FOUND)
    
    ;; Ensure the caller has permission to invite
    (asserts! (can-invite-check score-id tx-sender) ERR-UNAUTHORIZED)
    
    ;; Register the new collaborator
    (map-set score-collaborators
      { score-id: score-id, user: new-collaborator }
      {
        active: true,
        joined-at: current-time,
        cursor-position: {
          measure: u0,
          beat: u0,
          tick: u0,
          instrument: u0
        },
        last-activity: current-time
      }
    )
    
    ;; Set collaborator permissions
    (map-set collaborator-permissions
      { score-id: score-id, user: new-collaborator }
      {
        can-edit: can-edit,
        can-delete: can-delete,
        can-invite: can-invite,
        can-export: can-export
      }
    )
    
    (ok true)
  )
)

;; Record an edit to a score
(define-public (record-edit 
              (score-id (string-ascii 36)) 
              (edit-type (string-ascii 20)) 
              (measure uint) 
              (beat uint) 
              (tick uint) 
              (instrument uint) 
              (content (string-utf8 1000)))
  (let
    ((score-data (map-get? scores { score-id: score-id }))
     (current-time u0)
     (conflict-resolution none))
    
    ;; Ensure the score exists
    (asserts! (is-some score-data) ERR-SCORE-NOT-FOUND)
    
    ;; Ensure the caller has edit permission
    (asserts! (can-edit-check score-id tx-sender) ERR-UNAUTHORIZED)

    ;; Check if the instrument exists and caller has access
    (asserts! (instrument-valid score-id instrument tx-sender) ERR-INVALID-POSITION)
    
    ;; Update the current version of the score
    (let
      ((current-version (+ (get current-version (unwrap-panic score-data)) u1)))
      
      ;; Record the edit with the new version number
      (map-set score-edits
        { score-id: score-id, version: current-version }
        {
          editor: tx-sender,
          timestamp: current-time,
          edit-type: edit-type,
          position: {
            measure: measure,
            beat: beat,
            tick: tick,
            instrument: instrument
          },
          content: content,
          conflict-resolution: conflict-resolution
        }
      )
      
      ;; Update the score's last-modified timestamp and version
      (map-set scores
        { score-id: score-id }
        (merge (unwrap-panic score-data) 
          {
            last-modified-at: current-time,
            current-version: current-version
          }
        )
      )
      
      ;; Update collaborator's cursor position and activity time
      (map-set score-collaborators
        { score-id: score-id, user: tx-sender }
        (merge 
          (default-to 
            {
              active: true,
              joined-at: current-time,
              cursor-position: {
                measure: u0,
                beat: u0,
                tick: u0,
                instrument: u0
              },
              last-activity: current-time
            } 
            (map-get? score-collaborators { score-id: score-id, user: tx-sender })
          )
          {
            cursor-position: {
              measure: measure,
              beat: beat,
              tick: tick,
              instrument: instrument
            },
            last-activity: current-time
          }
        )
      )
      
      (ok current-version)
    )
  )
)

;; Update a user's cursor position without making an edit
(define-public (update-cursor 
              (score-id (string-ascii 36)) 
              (measure uint) 
              (beat uint) 
              (tick uint) 
              (instrument uint))
  (let
    ((score-data (map-get? scores { score-id: score-id }))
     (current-time u0))
    
    ;; Ensure the score exists
    (asserts! (is-some score-data) ERR-SCORE-NOT-FOUND)
    
    ;; Ensure the caller is a collaborator
    (asserts! (is-collaborator score-id tx-sender) ERR-UNAUTHORIZED)
    
    ;; Update collaborator's cursor position and activity time
    (map-set score-collaborators
      { score-id: score-id, user: tx-sender }
      (merge 
        (default-to 
          {
            active: true,
            joined-at: current-time,
            cursor-position: {
              measure: u0,
              beat: u0,
              tick: u0,
              instrument: u0
            },
            last-activity: current-time
          } 
          (map-get? score-collaborators { score-id: score-id, user: tx-sender })
        )
        {
          cursor-position: {
            measure: measure,
            beat: beat,
            tick: tick,
            instrument: instrument
          },
          last-activity: current-time
        }
      )
    )
    
    (ok true)
  )
)

;; Add a new instrument to a score
(define-public (add-instrument 
              (score-id (string-ascii 36)) 
              (name (string-utf8 50)) 
              (type (string-ascii 30)) 
              (clef (string-ascii 20)) 
              (transposition (optional int)) 
              (assigned-to (optional principal)))
  (let
    ((score-data (map-get? scores { score-id: score-id }))
     (current-time u0))
    
    ;; Ensure the score exists
    (asserts! (is-some score-data) ERR-SCORE-NOT-FOUND)
    
    ;; Ensure the caller has edit permission
    (asserts! (can-edit-check score-id tx-sender) ERR-UNAUTHORIZED)
    
    ;; Get the next instrument ID
    (let
      ((instrument-id (get instrument-count (unwrap-panic score-data))))
      
      ;; Add the instrument
      (map-set score-instruments
        { score-id: score-id, instrument-id: instrument-id }
        {
          name: name,
          type: type,
          clef: clef,
          transposition: transposition,
          assigned-to: assigned-to
        }
      )
      
      ;; Update the instrument count
      (map-set scores
        { score-id: score-id }
        (merge (unwrap-panic score-data) 
          {
            instrument-count: (+ instrument-id u1),
            last-modified-at: current-time
          }
        )
      )
      
      (ok instrument-id)
    )
  )
)

;; Read-Only Functions

;; Check if a user is a collaborator on a score
(define-read-only (is-collaborator (score-id (string-ascii 36)) (user principal))
  (is-some (map-get? score-collaborators { score-id: score-id, user: user }))
)

;; Check if a user can edit a score
(define-read-only (can-edit-check (score-id (string-ascii 36)) (user principal))
  (default-to 
    false 
    (get can-edit (map-get? collaborator-permissions { score-id: score-id, user: user }))
  )
)

;; Check if a user can invite collaborators to a score
(define-read-only (can-invite-check (score-id (string-ascii 36)) (user principal))
  (default-to 
    false 
    (get can-invite (map-get? collaborator-permissions { score-id: score-id, user: user }))
  )
)

;; Get score details
(define-read-only (get-score (score-id (string-ascii 36)))
  (map-get? scores { score-id: score-id })
)

;; Get active collaborators for a score
(define-read-only (get-active-collaborators (score-id (string-ascii 36)))
  (if (is-some (map-get? score-collaborators { score-id: score-id, user: CONTRACT-OWNER }))
    (ok true)
    (ok false)
  )
)

;; Helper function for filtering active collaborators
(define-private (active-collaborator-filter (collaborator-data (optional {
    active: bool,
    joined-at: uint,
    cursor-position: {
      measure: uint,
      beat: uint,
      tick: uint,
      instrument: uint
    },
    last-activity: uint
  })))
  (and 
    (is-some collaborator-data)
    (get active (unwrap-panic collaborator-data))
  )
)

;; Check if an instrument exists and is valid for the user
(define-private (instrument-valid (score-id (string-ascii 36)) (instrument-id uint) (user principal))
  (let
    ((instrument-data (map-get? score-instruments { score-id: score-id, instrument-id: instrument-id })))
    (and
      (is-some instrument-data)
      (match (get assigned-to (unwrap-panic instrument-data))
        assigned-user (or 
                        (is-eq assigned-user user)
                        false
                      )
        true
      )
    )
  )
)

;; Helper function to concatenate strings
(define-private (str-concat (a (string-ascii 36)) (b (string-ascii 36)))
  (unwrap-panic (as-max-len? (concat a b) u36))
)

