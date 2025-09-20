;; ENHANCED GOVERNANCE PROPOSAL VETO SYSTEM SMART CONTRACT
;; A comprehensive decentralized governance mechanism enabling community-driven
;; proposal submission with designated veto authority oversight to prevent
;; malicious or harmful proposals from execution.
;; Features: Democratic voting, executive oversight, transparent tracking

;; SYSTEM CONSTANTS AND CONFIGURATION
;; Core system configuration constants
(define-constant GOVERNANCE-CONTRACT-OWNER-PRINCIPAL tx-sender)
(define-constant DEFAULT-MINIMUM-VOTING-PERIOD-IN-BLOCKS u1440)   ;; ~24 hours in blocks
(define-constant DEFAULT-MAXIMUM-VOTING-PERIOD-IN-BLOCKS u144000) ;; ~100 days in blocks

;; COMPREHENSIVE ERROR CODE DEFINITIONS
(define-constant ERR-ACCESS-DENIED-UNAUTHORIZED-USER (err u100))
(define-constant ERR-PROPOSAL-DOES-NOT-EXIST-IN-REGISTRY (err u101))
(define-constant ERR-PROPOSAL-ALREADY-MARKED-AS-VETOED (err u102))
(define-constant ERR-PROPOSAL-ALREADY-MARKED-AS-EXECUTED (err u103))
(define-constant ERR-PROPOSAL-ID-INVALID-OR-OUT-OF-RANGE (err u104))
(define-constant ERR-VETO-AUTHORITY-ALREADY-EXISTS-IN-REGISTRY (err u105))
(define-constant ERR-VETO-AUTHORITY-NOT-FOUND-IN-REGISTRY (err u106))
(define-constant ERR-PROPOSAL-VOTING-DEADLINE-HAS-PASSED (err u107))
(define-constant ERR-PROPOSAL-DURATION-OUTSIDE-ALLOWED-RANGE (err u108))
(define-constant ERR-USER-ALREADY-SUBMITTED-VOTE-FOR-PROPOSAL (err u109))
(define-constant ERR-VOTING-NOT-CURRENTLY-ALLOWED-FOR-PROPOSAL (err u110))
(define-constant ERR-PRINCIPAL-ADDRESS-INVALID-OR-MALFORMED (err u111))
(define-constant ERR-PROPOSAL-CONTENT-CANNOT-BE-EMPTY-STRING (err u112))

;; GLOBAL STATE VARIABLES
(define-data-var total-number-of-proposals-ever-created uint u0)
(define-data-var minimum-allowed-proposal-voting-duration-blocks uint DEFAULT-MINIMUM-VOTING-PERIOD-IN-BLOCKS)
(define-data-var maximum-allowed-proposal-voting-duration-blocks uint DEFAULT-MAXIMUM-VOTING-PERIOD-IN-BLOCKS)

;; DATA STRUCTURE DEFINITIONS
;; Main proposal registry with comprehensive tracking information
(define-map governance-proposal-comprehensive-registry
  { proposal-unique-identification-number: uint }
  {
    proposal-display-title-text: (string-ascii 100),
    proposal-detailed-description-content: (string-ascii 500),
    original-proposal-creator-principal-address: principal,
    proposal-creation-block-height-timestamp: uint,
    proposal-voting-deadline-block-height-timestamp: uint,
    proposal-has-been-vetoed-by-authority: bool,
    veto-authority-principal-who-vetoed-proposal: (optional principal),
    block-height-when-proposal-was-vetoed: (optional uint),
    proposal-has-been-successfully-executed: bool,
    block-height-when-proposal-was-executed: (optional uint),
    total-number-of-community-members-who-voted: uint
  }
)

;; Registry for managing authorized veto authorities
(define-map authorized-veto-authorities-management-registry
  { veto-authority-principal-wallet-address: principal }
  {
    authority-registered-by-contract-owner-address: principal,
    veto-authority-registration-block-height-timestamp: uint,
    veto-authority-currently-active-status-flag: bool
  }
)

;; Individual voting records for community member participation
(define-map community-member-individual-voting-history
  { 
    proposal-unique-identification-number: uint, 
    community-member-voter-principal-address: principal 
  }
  { 
    voter-final-decision-yes-or-no: bool, 
    vote-submission-block-height-timestamp: uint 
  }
)

;; Aggregated voting tallies for proposal outcome tracking
(define-map proposal-aggregate-voting-results-summary
  { proposal-unique-identification-number: uint }
  { 
    total-number-of-yes-votes-received: uint, 
    total-number-of-no-votes-received: uint 
  }
)

;; PRIVATE UTILITY AND VALIDATION FUNCTIONS
(define-private (verify-proposal-id-exists-in-system (proposal-id-to-validate uint))
  (and 
    (> proposal-id-to-validate u0) 
    (<= proposal-id-to-validate (var-get total-number-of-proposals-ever-created))
  )
)

(define-private (verify-principal-address-is-valid-format (principal-address-to-check principal))
  ;; Validates principal is not zero address and properly formatted
  (not (is-eq principal-address-to-check 'SP000000000000000000002Q6VF78))
)

(define-private (update-proposal-vote-count-tallies (target-proposal-id uint) (is-yes-vote bool))
  (let ((current-vote-tallies (retrieve-proposal-voting-summary-data target-proposal-id)))
    (map-set proposal-aggregate-voting-results-summary
      { proposal-unique-identification-number: target-proposal-id }
      (if is-yes-vote
        { 
          total-number-of-yes-votes-received: (+ (get total-number-of-yes-votes-received current-vote-tallies) u1), 
          total-number-of-no-votes-received: (get total-number-of-no-votes-received current-vote-tallies) 
        }
        { 
          total-number-of-yes-votes-received: (get total-number-of-yes-votes-received current-vote-tallies), 
          total-number-of-no-votes-received: (+ (get total-number-of-no-votes-received current-vote-tallies) u1) 
        }
      )
    )
  )
)

(define-private (verify-proposal-is-currently-accepting-votes (proposal-id-to-check uint))
  (match (map-get? governance-proposal-comprehensive-registry { proposal-unique-identification-number: proposal-id-to-check })
    retrieved-proposal-data
    (and
      (not (get proposal-has-been-vetoed-by-authority retrieved-proposal-data))
      (not (get proposal-has-been-successfully-executed retrieved-proposal-data))
      (<= stacks-block-height (get proposal-voting-deadline-block-height-timestamp retrieved-proposal-data))
    )
    false
  )
)

;; READ-ONLY PUBLIC QUERY FUNCTIONS
(define-read-only (get-complete-proposal-information (proposal-id-to-query uint))
  (map-get? governance-proposal-comprehensive-registry { proposal-unique-identification-number: proposal-id-to-query })
)

(define-read-only (get-veto-authority-registration-information (authority-principal principal))
  (map-get? authorized-veto-authorities-management-registry { veto-authority-principal-wallet-address: authority-principal })
)

(define-read-only (get-total-number-of-proposals-created-so-far)
  (var-get total-number-of-proposals-ever-created)
)

(define-read-only (get-community-member-vote-record (proposal-id uint) (voter-principal principal))
  (map-get? community-member-individual-voting-history 
    { 
      proposal-unique-identification-number: proposal-id, 
      community-member-voter-principal-address: voter-principal 
    }
  )
)

(define-read-only (retrieve-proposal-voting-summary-data (proposal-id-to-query uint))
  (default-to 
    { total-number-of-yes-votes-received: u0, total-number-of-no-votes-received: u0 }
    (map-get? proposal-aggregate-voting-results-summary { proposal-unique-identification-number: proposal-id-to-query })
  )
)

(define-read-only (check-if-veto-authority-is-currently-active (authority-principal principal))
  (match (map-get? authorized-veto-authorities-management-registry { veto-authority-principal-wallet-address: authority-principal })
    authority-data (get veto-authority-currently-active-status-flag authority-data)
    false
  )
)

(define-read-only (check-if-proposal-is-currently-accepting-votes (proposal-id-to-check uint))
  (verify-proposal-is-currently-accepting-votes proposal-id-to-check)
)

(define-read-only (get-current-proposal-duration-configuration-limits)
  {
    minimum-voting-duration-in-blocks: (var-get minimum-allowed-proposal-voting-duration-blocks),
    maximum-voting-duration-in-blocks: (var-get maximum-allowed-proposal-voting-duration-blocks)
  }
)

(define-read-only (generate-comprehensive-proposal-status-report (proposal-id-for-report uint))
  (match (map-get? governance-proposal-comprehensive-registry { proposal-unique-identification-number: proposal-id-for-report })
    retrieved-proposal-information
    (let ((voting-results-summary (retrieve-proposal-voting-summary-data proposal-id-for-report)))
      (ok {
        proposal-identification-number: proposal-id-for-report,
        proposal-title-display-text: (get proposal-display-title-text retrieved-proposal-information),
        original-proposal-creator-address: (get original-proposal-creator-principal-address retrieved-proposal-information),
        creation-timestamp-block-height: (get proposal-creation-block-height-timestamp retrieved-proposal-information),
        voting-deadline-timestamp-block-height: (get proposal-voting-deadline-block-height-timestamp retrieved-proposal-information),
        proposal-currently-vetoed-status: (get proposal-has-been-vetoed-by-authority retrieved-proposal-information),
        authority-who-vetoed-proposal: (get veto-authority-principal-who-vetoed-proposal retrieved-proposal-information),
        proposal-currently-executed-status: (get proposal-has-been-successfully-executed retrieved-proposal-information),
        proposal-currently-accepting-votes: (verify-proposal-is-currently-accepting-votes proposal-id-for-report),
        total-yes-votes-currently-received: (get total-number-of-yes-votes-received voting-results-summary),
        total-no-votes-currently-received: (get total-number-of-no-votes-received voting-results-summary),
        total-community-participants-who-voted: (get total-number-of-community-members-who-voted retrieved-proposal-information)
      })
    )
    ERR-PROPOSAL-DOES-NOT-EXIST-IN-REGISTRY
  )
)

;; VETO AUTHORITY MANAGEMENT FUNCTIONS
(define-public (register-new-veto-authority-in-system (new-authority-principal principal))
  (let ((validated-authority-principal new-authority-principal))
    (asserts! (is-eq tx-sender GOVERNANCE-CONTRACT-OWNER-PRINCIPAL) ERR-ACCESS-DENIED-UNAUTHORIZED-USER)
    (asserts! (verify-principal-address-is-valid-format validated-authority-principal) ERR-PRINCIPAL-ADDRESS-INVALID-OR-MALFORMED)
    (asserts! 
      (is-none (map-get? authorized-veto-authorities-management-registry { veto-authority-principal-wallet-address: validated-authority-principal })) 
      ERR-VETO-AUTHORITY-ALREADY-EXISTS-IN-REGISTRY
    )
    (map-set authorized-veto-authorities-management-registry
      { veto-authority-principal-wallet-address: validated-authority-principal }
      {
        authority-registered-by-contract-owner-address: tx-sender,
        veto-authority-registration-block-height-timestamp: stacks-block-height,
        veto-authority-currently-active-status-flag: true
      }
    )
    (ok true)
  )
)

(define-public (deactivate-existing-veto-authority-access (authority-principal-to-deactivate principal))
  (let ((validated-authority-principal authority-principal-to-deactivate))
    (asserts! (is-eq tx-sender GOVERNANCE-CONTRACT-OWNER-PRINCIPAL) ERR-ACCESS-DENIED-UNAUTHORIZED-USER)
    (asserts! (verify-principal-address-is-valid-format validated-authority-principal) ERR-PRINCIPAL-ADDRESS-INVALID-OR-MALFORMED)
    (asserts! 
      (is-some (map-get? authorized-veto-authorities-management-registry { veto-authority-principal-wallet-address: validated-authority-principal })) 
      ERR-VETO-AUTHORITY-NOT-FOUND-IN-REGISTRY
    )
    (map-set authorized-veto-authorities-management-registry
      { veto-authority-principal-wallet-address: validated-authority-principal }
      {
        authority-registered-by-contract-owner-address: GOVERNANCE-CONTRACT-OWNER-PRINCIPAL,
        veto-authority-registration-block-height-timestamp: stacks-block-height,
        veto-authority-currently-active-status-flag: false
      }
    )
    (ok true)
  )
)

;; PROPOSAL LIFECYCLE MANAGEMENT FUNCTIONS
(define-public (create-and-submit-new-governance-proposal 
  (proposal-title-input (string-ascii 100)) 
  (proposal-description-input (string-ascii 500)) 
  (desired-voting-duration-in-blocks uint)
)
  (let (
    (new-proposal-id-number (+ (var-get total-number-of-proposals-ever-created) u1))
    (validated-proposal-title proposal-title-input)
    (validated-proposal-description proposal-description-input)
    (validated-voting-duration desired-voting-duration-in-blocks)
  )
    (asserts! 
      (>= validated-voting-duration (var-get minimum-allowed-proposal-voting-duration-blocks)) 
      ERR-PROPOSAL-DURATION-OUTSIDE-ALLOWED-RANGE
    )
    (asserts! 
      (<= validated-voting-duration (var-get maximum-allowed-proposal-voting-duration-blocks)) 
      ERR-PROPOSAL-DURATION-OUTSIDE-ALLOWED-RANGE
    )
    (asserts! (> (len validated-proposal-title) u0) ERR-PROPOSAL-CONTENT-CANNOT-BE-EMPTY-STRING)
    (asserts! (> (len validated-proposal-description) u0) ERR-PROPOSAL-CONTENT-CANNOT-BE-EMPTY-STRING)
    
    (map-set governance-proposal-comprehensive-registry
      { proposal-unique-identification-number: new-proposal-id-number }
      {
        proposal-display-title-text: validated-proposal-title,
        proposal-detailed-description-content: validated-proposal-description,
        original-proposal-creator-principal-address: tx-sender,
        proposal-creation-block-height-timestamp: stacks-block-height,
        proposal-voting-deadline-block-height-timestamp: (+ stacks-block-height validated-voting-duration),
        proposal-has-been-vetoed-by-authority: false,
        veto-authority-principal-who-vetoed-proposal: none,
        block-height-when-proposal-was-vetoed: none,
        proposal-has-been-successfully-executed: false,
        block-height-when-proposal-was-executed: none,
        total-number-of-community-members-who-voted: u0
      }
    )
    
    (map-set proposal-aggregate-voting-results-summary
      { proposal-unique-identification-number: new-proposal-id-number }
      { total-number-of-yes-votes-received: u0, total-number-of-no-votes-received: u0 }
    )
    
    (var-set total-number-of-proposals-ever-created new-proposal-id-number)
    (ok new-proposal-id-number)
  )
)

(define-public (submit-community-member-vote-for-proposal (target-proposal-id uint) (vote-decision-yes-or-no bool))
  (let (
    (retrieved-proposal-data (unwrap! (map-get? governance-proposal-comprehensive-registry { proposal-unique-identification-number: target-proposal-id }) ERR-PROPOSAL-DOES-NOT-EXIST-IN-REGISTRY))
    (validated-proposal-id target-proposal-id)
    (validated-vote-decision vote-decision-yes-or-no)
  )
    (asserts! (verify-proposal-id-exists-in-system validated-proposal-id) ERR-PROPOSAL-ID-INVALID-OR-OUT-OF-RANGE)
    (asserts! (verify-proposal-is-currently-accepting-votes validated-proposal-id) ERR-PROPOSAL-VOTING-DEADLINE-HAS-PASSED)
    (asserts! 
      (is-none (map-get? community-member-individual-voting-history { 
        proposal-unique-identification-number: validated-proposal-id, 
        community-member-voter-principal-address: tx-sender 
      })) 
      ERR-USER-ALREADY-SUBMITTED-VOTE-FOR-PROPOSAL
    )
    
    (map-set community-member-individual-voting-history
      { 
        proposal-unique-identification-number: validated-proposal-id, 
        community-member-voter-principal-address: tx-sender 
      }
      { 
        voter-final-decision-yes-or-no: validated-vote-decision, 
        vote-submission-block-height-timestamp: stacks-block-height 
      }
    )
    
    (update-proposal-vote-count-tallies validated-proposal-id validated-vote-decision)
    
    (map-set governance-proposal-comprehensive-registry
      { proposal-unique-identification-number: validated-proposal-id }
      (merge retrieved-proposal-data { 
        total-number-of-community-members-who-voted: (+ (get total-number-of-community-members-who-voted retrieved-proposal-data) u1) 
      })
    )
    
    (ok true)
  )
)

(define-public (execute-veto-action-against-proposal (target-proposal-id-to-veto uint))
  (let (
    (retrieved-proposal-data (unwrap! (map-get? governance-proposal-comprehensive-registry { proposal-unique-identification-number: target-proposal-id-to-veto }) ERR-PROPOSAL-DOES-NOT-EXIST-IN-REGISTRY))
    (validated-proposal-id target-proposal-id-to-veto)
  )
    (asserts! (verify-proposal-id-exists-in-system validated-proposal-id) ERR-PROPOSAL-ID-INVALID-OR-OUT-OF-RANGE)
    (asserts! (check-if-veto-authority-is-currently-active tx-sender) ERR-ACCESS-DENIED-UNAUTHORIZED-USER)
    (asserts! (not (get proposal-has-been-vetoed-by-authority retrieved-proposal-data)) ERR-PROPOSAL-ALREADY-MARKED-AS-VETOED)
    (asserts! (not (get proposal-has-been-successfully-executed retrieved-proposal-data)) ERR-PROPOSAL-ALREADY-MARKED-AS-EXECUTED)
    
    (map-set governance-proposal-comprehensive-registry
      { proposal-unique-identification-number: validated-proposal-id }
      (merge retrieved-proposal-data
        {
          proposal-has-been-vetoed-by-authority: true,
          veto-authority-principal-who-vetoed-proposal: (some tx-sender),
          block-height-when-proposal-was-vetoed: (some stacks-block-height)
        }
      )
    )
    
    (ok true)
  )
)

(define-public (finalize-and-execute-approved-proposal (target-proposal-id-to-execute uint))
  (let (
    (retrieved-proposal-data (unwrap! (map-get? governance-proposal-comprehensive-registry { proposal-unique-identification-number: target-proposal-id-to-execute }) ERR-PROPOSAL-DOES-NOT-EXIST-IN-REGISTRY))
    (validated-proposal-id target-proposal-id-to-execute)
  )
    (asserts! (verify-proposal-id-exists-in-system validated-proposal-id) ERR-PROPOSAL-ID-INVALID-OR-OUT-OF-RANGE)
    (asserts! (is-eq tx-sender (get original-proposal-creator-principal-address retrieved-proposal-data)) ERR-ACCESS-DENIED-UNAUTHORIZED-USER)
    (asserts! (not (get proposal-has-been-vetoed-by-authority retrieved-proposal-data)) ERR-PROPOSAL-ALREADY-MARKED-AS-VETOED)
    (asserts! (not (get proposal-has-been-successfully-executed retrieved-proposal-data)) ERR-PROPOSAL-ALREADY-MARKED-AS-EXECUTED)
    (asserts! (> stacks-block-height (get proposal-voting-deadline-block-height-timestamp retrieved-proposal-data)) ERR-VOTING-NOT-CURRENTLY-ALLOWED-FOR-PROPOSAL)
    
    (map-set governance-proposal-comprehensive-registry
      { proposal-unique-identification-number: validated-proposal-id }
      (merge retrieved-proposal-data
        {
          proposal-has-been-successfully-executed: true,
          block-height-when-proposal-was-executed: (some stacks-block-height)
        }
      )
    )
    
    (ok true)
  )
)

;; SYSTEM ADMINISTRATION AND CONFIGURATION FUNCTIONS
(define-public (update-proposal-voting-duration-system-constraints (new-minimum-duration-blocks uint) (new-maximum-duration-blocks uint))
  (begin
    (asserts! (is-eq tx-sender GOVERNANCE-CONTRACT-OWNER-PRINCIPAL) ERR-ACCESS-DENIED-UNAUTHORIZED-USER)
    (asserts! (< new-minimum-duration-blocks new-maximum-duration-blocks) ERR-PROPOSAL-DURATION-OUTSIDE-ALLOWED-RANGE)
    (var-set minimum-allowed-proposal-voting-duration-blocks new-minimum-duration-blocks)
    (var-set maximum-allowed-proposal-voting-duration-blocks new-maximum-duration-blocks)
    (ok true)
  )
)

;; CONTRACT INITIALIZATION SEQUENCE
;; Initialize contract with deployer as the primary veto authority
(map-set authorized-veto-authorities-management-registry
  { veto-authority-principal-wallet-address: GOVERNANCE-CONTRACT-OWNER-PRINCIPAL }
  {
    authority-registered-by-contract-owner-address: GOVERNANCE-CONTRACT-OWNER-PRINCIPAL,
    veto-authority-registration-block-height-timestamp: stacks-block-height,
    veto-authority-currently-active-status-flag: true
  }
)