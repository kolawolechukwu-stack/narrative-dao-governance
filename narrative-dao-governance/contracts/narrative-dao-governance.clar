;; NarrativeDAO - Story-Based Governance Platform
;; A simple implementation focusing on core narrative governance features

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-input (err u104))

;; Data Variables
(define-data-var story-id-nonce uint u0)
(define-data-var narrative-id-nonce uint u0)
(define-data-var min-narrative-length uint u10)

;; Data Maps
;; Stories represent governance proposals as narratives
(define-map stories
  { story-id: uint }
  {
    title: (string-ascii 100),
    creator: principal,
    status: (string-ascii 20), ;; "active", "completed", "abandoned"
    timeline: uint, ;; which timeline this story belongs to
    created-at: uint,
    total-contributions: uint
  }
)

;; Narrative contributions to stories
(define-map narrative-contributions
  { narrative-id: uint }
  {
    story-id: uint,
    contributor: principal,
    content-hash: (buff 32), ;; hash of the narrative content
    contribution-type: (string-ascii 20), ;; "path", "character", "outcome"
    emotional-weight: uint, ;; 1-10 sentiment score
    created-at: uint,
    endorsed-count: uint
  }
)

;; Participant roles and reputation
(define-map participant-roles
  { participant: principal }
  {
    role: (string-ascii 20), ;; "narrator", "character", "critic", "moderator"
    reputation-score: uint,
    narratives-contributed: uint,
    stories-created: uint,
    endorsements-received: uint
  }
)

;; Story endorsements (like voting but narrative-based)
(define-map story-endorsements
  { story-id: uint, endorser: principal }
  { endorsed: bool, narrative-id: (optional uint) }
)

;; Timeline management for parallel governance paths
(define-map timelines
  { timeline-id: uint }
  {
    name: (string-ascii 50),
    description: (string-ascii 200),
    active: bool,
    story-count: uint
  }
)

;; Read-only functions
(define-read-only (get-story (story-id uint))
  (map-get? stories { story-id: story-id })
)

(define-read-only (get-narrative (narrative-id uint))
  (map-get? narrative-contributions { narrative-id: narrative-id })
)

(define-read-only (get-participant-role (participant principal))
  (map-get? participant-roles { participant: participant })
)

(define-read-only (get-timeline (timeline-id uint))
  (map-get? timelines { timeline-id: timeline-id })
)

(define-read-only (has-endorsed-story (story-id uint) (endorser principal))
  (match (map-get? story-endorsements { story-id: story-id, endorser: endorser })
    endorsement (get endorsed endorsement)
    false
  )
)

(define-read-only (get-story-endorsement-count (story-id uint))
  (match (get-story story-id)
    story-data (get total-contributions story-data)
    u0
  )
)

;; Private functions
(define-private (initialize-participant (participant principal))
  (map-set participant-roles
    { participant: participant }
    {
      role: "narrator",
      reputation-score: u1,
      narratives-contributed: u0,
      stories-created: u0,
      endorsements-received: u0
    }
  )
)

(define-private (update-participant-reputation (participant principal) (points uint))
  (match (map-get? participant-roles { participant: participant })
    current-role
    (map-set participant-roles
      { participant: participant }
      (merge current-role { reputation-score: (+ (get reputation-score current-role) points) })
    )
    (initialize-participant participant)
  )
)

;; Public functions
(define-public (create-timeline (name (string-ascii 50)) (description (string-ascii 200)))
  (let ((timeline-id (var-get story-id-nonce)))
    (map-set timelines
      { timeline-id: timeline-id }
      {
        name: name,
        description: description,
        active: true,
        story-count: u0
      }
    )
    (var-set story-id-nonce (+ timeline-id u1))
    (ok timeline-id)
  )
)

(define-public (create-story (title (string-ascii 100)) (timeline-id uint))
  (let ((new-story-id (var-get story-id-nonce)))
    ;; Verify timeline exists
    (match (get-timeline timeline-id)
      timeline-data
      (begin
        ;; Create the story
        (map-set stories
          { story-id: new-story-id }
          {
            title: title,
            creator: tx-sender,
            status: "active",
            timeline: timeline-id,
            created-at: block-height,
            total-contributions: u0
          }
        )
        
        ;; Update timeline story count
        (map-set timelines
          { timeline-id: timeline-id }
          (merge timeline-data { story-count: (+ (get story-count timeline-data) u1) })
        )
        
        ;; Initialize participant if needed
        (if (is-none (get-participant-role tx-sender))
          (initialize-participant tx-sender)
          true
        )
        
        ;; Update creator's stats
        (match (get-participant-role tx-sender)
          role-data
          (map-set participant-roles
            { participant: tx-sender }
            (merge role-data { stories-created: (+ (get stories-created role-data) u1) })
          )
          false
        )
        
        (var-set story-id-nonce (+ new-story-id u1))
        (ok new-story-id)
      )
      (err err-not-found)
    )
  )
)

(define-public (contribute-narrative 
  (story-id uint) 
  (content-hash (buff 32)) 
  (contribution-type (string-ascii 20))
  (emotional-weight uint))
  (let ((new-narrative-id (var-get narrative-id-nonce)))
    ;; Validate inputs
    (asserts! (<= emotional-weight u10) (err err-invalid-input))
    (asserts! (> emotional-weight u0) (err err-invalid-input))
    
    ;; Verify story exists and is active
    (match (get-story story-id)
      story-data
      (begin
        (asserts! (is-eq (get status story-data) "active") (err err-unauthorized))
        
        ;; Create narrative contribution
        (map-set narrative-contributions
          { narrative-id: new-narrative-id }
          {
            story-id: story-id,
            contributor: tx-sender,
            content-hash: content-hash,
            contribution-type: contribution-type,
            emotional-weight: emotional-weight,
            created-at: block-height,
            endorsed-count: u0
          }
        )
        
        ;; Update story contribution count
        (map-set stories
          { story-id: story-id }
          (merge story-data { total-contributions: (+ (get total-contributions story-data) u1) })
        )
        
        ;; Initialize participant if needed
        (if (is-none (get-participant-role tx-sender))
          (initialize-participant tx-sender)
          true
        )
        
        ;; Update contributor stats and reputation
        (match (get-participant-role tx-sender)
          role-data
          (map-set participant-roles
            { participant: tx-sender }
            (merge role-data { 
              narratives-contributed: (+ (get narratives-contributed role-data) u1),
              reputation-score: (+ (get reputation-score role-data) emotional-weight)
            })
          )
          false
        )
        
        (var-set narrative-id-nonce (+ new-narrative-id u1))
        (ok new-narrative-id)
      )
      (err err-not-found)
    )
  )
)

(define-public (endorse-story (story-id uint))
  (begin
    ;; Verify story exists
    (asserts! (is-some (get-story story-id)) (err err-not-found))
    
    ;; Verify not already endorsed
    (asserts! (not (has-endorsed-story story-id tx-sender)) (err err-already-exists))
    
    ;; Record endorsement
    (map-set story-endorsements
      { story-id: story-id, endorser: tx-sender }
      { endorsed: true, narrative-id: none }
    )
    
    ;; Initialize participant if needed
    (if (is-none (get-participant-role tx-sender))
      (initialize-participant tx-sender)
      true
    )
    
    ;; Update reputation of endorser
    (update-participant-reputation tx-sender u1)
    
    (ok true)
  )
)

(define-public (complete-story (story-id uint))
  (match (get-story story-id)
    story-data
    (begin
      ;; Only creator or high-reputation participants can complete stories
      (asserts! 
        (or 
          (is-eq tx-sender (get creator story-data))
          (match (get-participant-role tx-sender)
            role-data (>= (get reputation-score role-data) u50)
            false
          )
        )
        (err err-unauthorized)
      )
      
      ;; Update story status
      (map-set stories
        { story-id: story-id }
        (merge story-data { status: "completed" })
      )
      
      (ok true)
    )
    (err err-not-found)
  )
)

(define-public (assign-role (participant principal) (new-role (string-ascii 20)))
  (begin
    ;; Only contract owner can assign roles for now
    (asserts! (is-eq tx-sender contract-owner) (err err-owner-only))
    
    (match (get-participant-role participant)
      current-role
      (map-set participant-roles
        { participant: participant }
        (merge current-role { role: new-role })
      )
      (map-set participant-roles
        { participant: participant }
        {
          role: new-role,
          reputation-score: u1,
          narratives-contributed: u0,
          stories-created: u0,
          endorsements-received: u0
        }
      )
    )
    
    (ok true)
  )
)