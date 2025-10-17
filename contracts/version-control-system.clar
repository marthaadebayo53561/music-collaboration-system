;; title: version-control-system
;; version: 1.0
;; summary: Music score version control system
;; description: Tracks all changes to musical scores with detailed history, enables branching for experimental arrangements, and supports version comparison

;; Constants
(define-constant ERR-UNAUTHORIZED (err u200))
(define-constant ERR-SCORE-NOT-FOUND (err u201))
(define-constant ERR-VERSION-NOT-FOUND (err u202))
(define-constant ERR-BRANCH-NOT-FOUND (err u203))
(define-constant ERR-BRANCH-ALREADY-EXISTS (err u204))
(define-constant ERR-INVALID-OPERATION (err u205))
(define-constant ERR-BRANCH-LIMIT-REACHED (err u206))

;; Principal of the contract deployer
(define-constant CONTRACT-OWNER tx-sender)

;; Maximum number of branches allowed per score
(define-constant MAX-BRANCHES-PER-SCORE u10)

;; Data Maps and Variables

;; Store branch information for each score
(define-map score-branches
  { score-id: (string-ascii 36), branch-name: (string-ascii 30) }
  {
    description: (string-ascii 100),  ;; Changed to string-ascii to avoid errors
    created-at: uint,
    created-by: principal,
    base-version: uint,      ;; Version number where branch was created from
    latest-version: uint,    ;; Latest version in this branch
    is-merged: bool,         ;; Has this branch been merged back
    merge-version: (optional uint),  ;; Version number where branch was merged
    parent-branch: (optional (string-ascii 30))  ;; Name of parent branch
  }
)

;; Store score version snapshots
(define-map score-versions
  { score-id: (string-ascii 36), branch-name: (string-ascii 30), version: uint }
  {
    content: (string-ascii 1000),     ;; Full score content snapshot or delta from previous version
    delta-from-version: (optional uint),  ;; If this is a delta, which version it's based on
    timestamp: uint,
    editor: principal,
    commit-message: (string-ascii 100),
    is-checkpoint: bool               ;; Special versions to mark important points
  }
)

;; Track version tags for important milestones
(define-map version-tags
  { score-id: (string-ascii 36), tag-name: (string-ascii 30) }
  {
    branch-name: (string-ascii 30),
    version: uint,
    created-at: uint,
    created-by: principal,
    description: (string-ascii 100)
  }
)

;; Track branch count for each score
(define-map branch-counts
  { score-id: (string-ascii 36) }
  { count: uint }
)

;; Public Functions

;; Initialize version control for a new score
(define-public (initialize-version-control (score-id (string-ascii 36)))
  (let
    ((current-time u0))
    
    ;; Create the main branch
    (map-set score-branches
      { score-id: score-id, branch-name: "main" }
      {
        description: "Main branch created by the system",
        created-at: current-time,
        created-by: tx-sender,
        base-version: u0,
        latest-version: u0,
        is-merged: false,
        merge-version: none,
        parent-branch: none
      }
    )
    
    ;; Initialize branch count
    (map-set branch-counts
      { score-id: score-id }
      { count: u1 }
    )
    
    ;; Create initial version (empty score)
    (map-set score-versions
      { score-id: score-id, branch-name: "main", version: u1 }
      {
        content: "",
        delta-from-version: none,
        timestamp: current-time,
        editor: tx-sender,
        commit-message: "Initial",
        is-checkpoint: true
      }
    )
    
    ;; Update branch to reflect new latest version
    (map-set score-branches
      { score-id: score-id, branch-name: "main" }
      {
        description: "Main branch created by the system",
        created-at: current-time,
        created-by: tx-sender,
        base-version: u0,
        latest-version: u1,
        is-merged: false,
        merge-version: none,
        parent-branch: none
      }
    )
    
    (ok true)
  )
)

;; Create a new branch from an existing one
(define-public (create-branch 
              (score-id (string-ascii 36)) 
              (new-branch-name (string-ascii 30)) 
              (description (string-ascii 100)) 
              (source-branch (string-ascii 30)))
  (let
    ((current-time u0)
     (branch-data (map-get? score-branches { score-id: score-id, branch-name: source-branch }))
     (branch-count-data (map-get? branch-counts { score-id: score-id })))
    
    ;; Ensure the source branch exists
    (asserts! (is-some branch-data) ERR-BRANCH-NOT-FOUND)
    
    ;; Ensure the new branch doesn't already exist
    (asserts! (is-none (map-get? score-branches { score-id: score-id, branch-name: new-branch-name })) ERR-BRANCH-ALREADY-EXISTS)
    
    ;; Ensure we haven't reached the maximum branch limit
    (asserts! (< (get count (default-to { count: u0 } branch-count-data)) MAX-BRANCHES-PER-SCORE) ERR-BRANCH-LIMIT-REACHED)
    
    ;; Create the new branch
    (map-set score-branches
      { score-id: score-id, branch-name: new-branch-name }
      {
        description: description,
        created-at: current-time,
        created-by: tx-sender,
        base-version: (get latest-version (unwrap-panic branch-data)),
        latest-version: (get latest-version (unwrap-panic branch-data)),
        is-merged: false,
        merge-version: none,
        parent-branch: (some source-branch)
      }
    )
    
    ;; Increment branch count
    (map-set branch-counts
      { score-id: score-id }
      { count: (+ (get count (default-to { count: u0 } branch-count-data)) u1) }
    )
    
    (ok true)
  )
)

;; Save a new version in a branch
(define-public (save-version 
              (score-id (string-ascii 36)) 
              (branch-name (string-ascii 30)) 
              (content (string-ascii 1000)) 
              (commit-message (string-ascii 100)) 
              (is-checkpoint bool) 
              (delta-from-version (optional uint)))
  (let
    ((current-time u0)
     (branch-data (map-get? score-branches { score-id: score-id, branch-name: branch-name })))
    
    ;; Ensure the branch exists
    (asserts! (is-some branch-data) ERR-BRANCH-NOT-FOUND)
    
    ;; Create the next version number
    (let
      ((next-version (+ (get latest-version (unwrap-panic branch-data)) u1)))
      
      ;; Save the new version
      (map-set score-versions
        { score-id: score-id, branch-name: branch-name, version: next-version }
        {
          content: content,
          delta-from-version: delta-from-version,
          timestamp: current-time,
          editor: tx-sender,
          commit-message: commit-message,
          is-checkpoint: is-checkpoint
        }
      )
      
      ;; Update branch to reflect new latest version
      (map-set score-branches
        { score-id: score-id, branch-name: branch-name }
        (merge (unwrap-panic branch-data)
          { latest-version: next-version }
        )
      )
      
      (ok next-version)
    )
  )
)

;; Merge a branch back into its parent
(define-public (merge-branch 
              (score-id (string-ascii 36)) 
              (source-branch (string-ascii 30)) 
              (commit-message (string-ascii 100)))
  (let
    ((current-time u0)
     (source-branch-data (map-get? score-branches { score-id: score-id, branch-name: source-branch })))
    
    ;; Ensure the source branch exists and has a parent
    (asserts! (is-some source-branch-data) ERR-BRANCH-NOT-FOUND)
    (asserts! (is-some (get parent-branch (unwrap-panic source-branch-data))) ERR-INVALID-OPERATION)
    
    ;; Get parent branch data
    (let
      ((parent-branch-name (unwrap-panic (get parent-branch (unwrap-panic source-branch-data))))
       (parent-branch-data (map-get? score-branches { score-id: score-id, branch-name: parent-branch-name })))
      
      (asserts! (is-some parent-branch-data) ERR-BRANCH-NOT-FOUND)
      
      ;; Get latest content from source branch
      (let
        ((source-latest-version (get latest-version (unwrap-panic source-branch-data)))
         (source-content (get content (default-to 
           { content: "", delta-from-version: none, timestamp: u0, editor: CONTRACT-OWNER, commit-message: "get", is-checkpoint: false }
           (map-get? score-versions { score-id: score-id, branch-name: source-branch, version: source-latest-version })))))
         
         ;; Create new version in parent branch
         (let
           ((next-version (+ (get latest-version (unwrap-panic parent-branch-data)) u1)))
           
           ;; Save merged content to parent branch
           (map-set score-versions
             { score-id: score-id, branch-name: parent-branch-name, version: next-version }
             {
               content: source-content,
               delta-from-version: (some source-latest-version),
               timestamp: current-time,
               editor: tx-sender,
               commit-message: commit-message,
               is-checkpoint: true
             }
           )
           
           ;; Update parent branch to reflect new latest version
           (map-set score-branches
             { score-id: score-id, branch-name: parent-branch-name }
             (merge (unwrap-panic parent-branch-data)
               { latest-version: next-version }
             )
           )
           
           ;; Mark source branch as merged
           (map-set score-branches
             { score-id: score-id, branch-name: source-branch }
             (merge (unwrap-panic source-branch-data)
               { 
                 is-merged: true,
                 merge-version: (some next-version)
               }
             )
           )
           
           (ok next-version)
         )
      )
    )
  )
)

;; Create a named tag for an important version
(define-public (create-tag 
              (score-id (string-ascii 36)) 
              (tag-name (string-ascii 30)) 
              (branch-name (string-ascii 30)) 
              (version uint) 
              (description (string-ascii 100)))
  (let
    ((current-time u0)
     (branch-data (map-get? score-branches { score-id: score-id, branch-name: branch-name })))
    
    ;; Ensure the branch exists
    (asserts! (is-some branch-data) ERR-BRANCH-NOT-FOUND)
    
    ;; Ensure the version exists and is valid for this branch
    (asserts! (<= version (get latest-version (unwrap-panic branch-data))) ERR-VERSION-NOT-FOUND)
    
    ;; Create the tag
    (map-set version-tags
      { score-id: score-id, tag-name: tag-name }
      {
        branch-name: branch-name,
        version: version,
        created-at: current-time,
        created-by: tx-sender,
        description: description
      }
    )
    
    (ok true)
  )
)

;; Read-Only Functions

;; Get branch information
(define-read-only (get-branch-info (score-id (string-ascii 36)) (branch-name (string-ascii 30)))
  (map-get? score-branches { score-id: score-id, branch-name: branch-name })
)

;; Get all branches for a score
(define-read-only (get-branches (score-id (string-ascii 36)))
  (default-to 
    { count: u0 }
    (map-get? branch-counts { score-id: score-id })
  )
)

;; Get a specific version
(define-read-only (get-version 
                 (score-id (string-ascii 36)) 
                 (branch-name (string-ascii 30)) 
                 (version uint))
  (map-get? score-versions { score-id: score-id, branch-name: branch-name, version: version })
)

;; Get latest version in a branch
(define-read-only (get-latest-version (score-id (string-ascii 36)) (branch-name (string-ascii 30)))
  (let
    ((branch-data (map-get? score-branches { score-id: score-id, branch-name: branch-name })))
    (match branch-data
      branch-info (get latest-version branch-info)
      u0  ;; Return 0 if branch not found
    )
  )
)

;; Get a specific tag
(define-read-only (get-tag (score-id (string-ascii 36)) (tag-name (string-ascii 30)))
  (map-get? version-tags { score-id: score-id, tag-name: tag-name })
)

;; Check if a branch has been merged
(define-read-only (is-branch-merged (score-id (string-ascii 36)) (branch-name (string-ascii 30)))
  (let
    ((branch-data (map-get? score-branches { score-id: score-id, branch-name: branch-name })))
    (match branch-data
      branch-info (get is-merged branch-info)
      false  ;; Return false if branch not found
    )
  )
)

;; Helper function to compare versions
(define-private (compare-versions 
               (score-id (string-ascii 36)) 
               (branch-name-1 (string-ascii 30)) 
               (version-1 uint) 
               (branch-name-2 (string-ascii 30)) 
               (version-2 uint))
  (let
    ((version1-data (map-get? score-versions { score-id: score-id, branch-name: branch-name-1, version: version-1 }))
     (version2-data (map-get? score-versions { score-id: score-id, branch-name: branch-name-2, version: version-2 })))
    (and 
      (is-some version1-data)
      (is-some version2-data)
      (not (is-eq (get content (unwrap-panic version1-data)) (get content (unwrap-panic version2-data))))
    )
  )
)

;; Helper function to concatenate strings
(define-private (str-concat (a (string-ascii 36)) (b (string-ascii 36)))
  (unwrap-panic (as-max-len? (concat a b) u36))
)

;; Helper function to concatenate strings with a max length of 100
(define-private (str-concat-100 (a (string-ascii 50)) (b (string-ascii 50)))
  (unwrap-panic (as-max-len? (concat a b) u100))
)