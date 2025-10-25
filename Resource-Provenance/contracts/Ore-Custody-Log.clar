;; Mineral Supply Chain Provenance System
;; 
;; A comprehensive blockchain-based tracking system for mineral extraction,
;; processing, quality assurance, transportation, and delivery. This contract
;; ensures complete transparency and traceability from mine to market by
;; maintaining an immutable record of custody transfers, status updates, and
;; quality verifications throughout the entire supply chain lifecycle.

;; ERROR CONSTANTS
(define-constant ERR-OWNER-ONLY (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-UNAUTHORIZED-ACCESS (err u102))
(define-constant ERR-INVALID-STATUS-CODE (err u103))
(define-constant ERR-ALREADY-EXISTS (err u104))
(define-constant ERR-INVALID-QUANTITY (err u105))
(define-constant ERR-INVALID-PARTICIPANT-ROLE (err u106))
(define-constant ERR-PARTICIPANT-INACTIVE (err u107))
(define-constant ERR-WRONG-CUSTODY-HOLDER (err u108))
(define-constant ERR-INVALID-INPUT (err u109))

;; AUTHORIZATION CONSTANTS
(define-constant deployer-address tx-sender)

;; SUPPLY CHAIN STATUS CONSTANTS
(define-constant STAGE-EXTRACTED u1)
(define-constant STAGE-PROCESSED u2)
(define-constant STAGE-QUALITY-VERIFIED u3)
(define-constant STAGE-IN-TRANSIT u4)
(define-constant STAGE-DELIVERED u5)

;; PARTICIPANT ROLE CONSTANTS
(define-constant ROLE-MINING-OPERATOR u1)
(define-constant ROLE-PROCESSING-FACILITY u2)
(define-constant ROLE-QUALITY-ASSURANCE u3)
(define-constant ROLE-LOGISTICS-PROVIDER u4)
(define-constant ROLE-END-RECEIVER u5)

;; STATE VARIABLES
(define-data-var total-mineral-batches uint u0)
(define-data-var total-registered-participants uint u0)

;; DATA STRUCTURES - PARTICIPANT REGISTRY
(define-map participant-registry
  { participant-identifier: uint }
  {
    wallet-address: principal,
    organization-name: (string-ascii 50),
    assigned-role: uint,
    is-active: bool,
    registration-block: uint
  }
)

(define-map address-to-participant-mapping
  { wallet-address: principal }
  { participant-identifier: uint }
)

;; DATA STRUCTURES - MINERAL BATCH TRACKING
(define-map mineral-batch-registry
  { batch-identifier: uint }
  {
    mineral-classification: (string-ascii 30),
    batch-quantity: uint,
    measurement-unit: (string-ascii 10),
    extraction-location: (string-ascii 100),
    current-stage: uint,
    custody-holder-address: principal,
    originating-miner: principal,
    creation-block: uint,
    last-modification-block: uint
  }
)

;; DATA STRUCTURES - AUDIT TRAIL
(define-map supply-chain-audit-log
  { batch-identifier: uint, event-sequence: uint }
  {
    stage-status: uint,
    responsible-party: principal,
    geographical-location: (string-ascii 100),
    block-timestamp: uint,
    event-description: (string-ascii 200)
  }
)

(define-map audit-event-counter
  { batch-identifier: uint }
  { total-events: uint }
)

;; READ-ONLY QUERY FUNCTIONS
(define-read-only (get-participant-details (participant-identifier uint))
  (map-get? participant-registry { participant-identifier: participant-identifier })
)

(define-read-only (lookup-participant-by-address (wallet-address principal))
  (match (map-get? address-to-participant-mapping { wallet-address: wallet-address })
    mapping-entry (map-get? participant-registry { participant-identifier: (get participant-identifier mapping-entry) })
    none
  )
)

(define-read-only (get-mineral-batch-info (batch-identifier uint))
  (map-get? mineral-batch-registry { batch-identifier: batch-identifier })
)

(define-read-only (get-audit-event (batch-identifier uint) (event-sequence uint))
  (map-get? supply-chain-audit-log { batch-identifier: batch-identifier, event-sequence: event-sequence })
)

(define-read-only (get-total-audit-events (batch-identifier uint))
  (default-to 
    { total-events: u0 }
    (map-get? audit-event-counter { batch-identifier: batch-identifier })
  )
)

(define-read-only (get-total-batches-created)
  (var-get total-mineral-batches)
)

(define-read-only (get-total-participants-registered)
  (var-get total-registered-participants)
)

;; VALIDATION HELPER FUNCTIONS
(define-read-only (validate-supply-chain-stage (stage-code uint))
  (or 
    (is-eq stage-code STAGE-EXTRACTED)
    (or
      (is-eq stage-code STAGE-PROCESSED)
      (or
        (is-eq stage-code STAGE-QUALITY-VERIFIED)
        (or
          (is-eq stage-code STAGE-IN-TRANSIT)
          (is-eq stage-code STAGE-DELIVERED)
        )
      )
    )
  )
)

(define-read-only (validate-participant-role (role-code uint))
  (or 
    (is-eq role-code ROLE-MINING-OPERATOR)
    (or
      (is-eq role-code ROLE-PROCESSING-FACILITY)
      (or
        (is-eq role-code ROLE-QUALITY-ASSURANCE)
        (or
          (is-eq role-code ROLE-LOGISTICS-PROVIDER)
          (is-eq role-code ROLE-END-RECEIVER)
        )
      )
    )
  )
)

;; Validate that a string is not empty
(define-read-only (validate-non-empty-string (input (string-ascii 200)))
  (> (len input) u0)
)

;; Validate that a participant identifier is within valid range
(define-read-only (validate-participant-id (participant-id uint))
  (and (> participant-id u0) (<= participant-id (var-get total-registered-participants)))
)

;; Validate that a batch identifier is within valid range
(define-read-only (validate-batch-id (batch-id uint))
  (and (> batch-id u0) (<= batch-id (var-get total-mineral-batches)))
)

;; Validate that a principal address is valid (not the zero address)
(define-read-only (validate-principal-address (address principal))
  (not (is-eq address (as-contract tx-sender)))
)

;; AUTHORIZATION HELPER FUNCTIONS
(define-private (verify-deployer-authorization)
  (is-eq tx-sender deployer-address)
)

(define-private (verify-participant-active-status (participant-info (optional {
    wallet-address: principal,
    organization-name: (string-ascii 50),
    assigned-role: uint,
    is-active: bool,
    registration-block: uint
  })))
  (match participant-info
    participant-data (get is-active participant-data)
    false
  )
)

(define-private (verify-role-authorization-for-stage (participant-role uint) (target-stage uint))
  (or
    (and (is-eq target-stage STAGE-PROCESSED) (is-eq participant-role ROLE-PROCESSING-FACILITY))
    (or
      (and (is-eq target-stage STAGE-QUALITY-VERIFIED) (is-eq participant-role ROLE-QUALITY-ASSURANCE))
      (or
        (and (is-eq target-stage STAGE-IN-TRANSIT) (is-eq participant-role ROLE-LOGISTICS-PROVIDER))
        (and (is-eq target-stage STAGE-DELIVERED) (is-eq participant-role ROLE-END-RECEIVER))
      )
    )
  )
)

;; AUDIT TRAIL MANAGEMENT
(define-private (append-audit-event 
  (batch-identifier uint)
  (stage-status uint)
  (geographical-location (string-ascii 100))
  (event-description (string-ascii 200))
)
  (let
    (
      (current-event-count (get total-events (get-total-audit-events batch-identifier)))
      (next-event-sequence (+ current-event-count u1))
    )
    (begin
      ;; Note: batch-identifier is validated by caller functions
      ;; stage-status is validated by caller functions
      ;; geographical-location and event-description are user inputs stored as-is for audit trail
      (map-set supply-chain-audit-log
        { batch-identifier: batch-identifier, event-sequence: next-event-sequence }
        {
          stage-status: stage-status,
          responsible-party: tx-sender,
          geographical-location: geographical-location,
          block-timestamp: stacks-block-height,
          event-description: event-description
        }
      )
      (map-set audit-event-counter
        { batch-identifier: batch-identifier }
        { total-events: next-event-sequence }
      )
      next-event-sequence
    )
  )
)

;; PARTICIPANT MANAGEMENT FUNCTIONS
(define-public (register-supply-chain-participant 
  (wallet-address principal)
  (organization-name (string-ascii 50))
  (assigned-role uint)
)
  (begin
    (asserts! (verify-deployer-authorization) ERR-OWNER-ONLY)
    (asserts! (validate-participant-role assigned-role) ERR-INVALID-PARTICIPANT-ROLE)
    ;; Validate that the wallet address doesn't already exist
    (asserts! (is-none (map-get? address-to-participant-mapping { wallet-address: wallet-address })) ERR-ALREADY-EXISTS)
    ;; Validate organization name is not empty
    (asserts! (> (len organization-name) u0) ERR-INVALID-INPUT)
    ;; Validate that the wallet address is not tx-sender (deployer can't register themselves as a participant)
    (asserts! (not (is-eq wallet-address tx-sender)) ERR-INVALID-INPUT)
    
    (let
      (
        (new-participant-id (+ (var-get total-registered-participants) u1))
        ;; Create validated wallet address binding
        (validated-address wallet-address)
      )
      ;; Note: wallet-address is now validated above
      ;; organization-name is validated above and bounded by type system
      ;; assigned-role is validated above
      (map-set participant-registry
        { participant-identifier: new-participant-id }
        {
          wallet-address: validated-address,
          organization-name: organization-name,
          assigned-role: assigned-role,
          is-active: true,
          registration-block: stacks-block-height
        }
      )
      (map-set address-to-participant-mapping
        { wallet-address: validated-address }
        { participant-identifier: new-participant-id }
      )
      (var-set total-registered-participants new-participant-id)
      (ok new-participant-id)
    )
  )
)

(define-public (revoke-participant-access (participant-identifier uint))
  (begin
    (asserts! (verify-deployer-authorization) ERR-OWNER-ONLY)
    ;; Validate participant ID is in valid range
    (asserts! (validate-participant-id participant-identifier) ERR-INVALID-INPUT)
    
    (match (map-get? participant-registry { participant-identifier: participant-identifier })
      existing-participant
        (begin
          (map-set participant-registry
            { participant-identifier: participant-identifier }
            (merge existing-participant { is-active: false })
          )
          (ok true)
        )
      ERR-NOT-FOUND
    )
  )
)

(define-public (reactivate-participant-access (participant-identifier uint))
  (begin
    (asserts! (verify-deployer-authorization) ERR-OWNER-ONLY)
    ;; Validate participant ID is in valid range
    (asserts! (validate-participant-id participant-identifier) ERR-INVALID-INPUT)
    
    (match (map-get? participant-registry { participant-identifier: participant-identifier })
      existing-participant
        (begin
          (map-set participant-registry
            { participant-identifier: participant-identifier }
            (merge existing-participant { is-active: true })
          )
          (ok true)
        )
      ERR-NOT-FOUND
    )
  )
)

;; MINERAL BATCH MANAGEMENT FUNCTIONS
(define-public (initiate-mineral-batch
  (mineral-classification (string-ascii 30))
  (batch-quantity uint)
  (measurement-unit (string-ascii 10))
  (extraction-location (string-ascii 100))
  (event-description (string-ascii 200))
)
  (begin
    ;; Validate quantity
    (asserts! (> batch-quantity u0) ERR-INVALID-QUANTITY)
    ;; Validate non-empty strings
    (asserts! (> (len mineral-classification) u0) ERR-INVALID-INPUT)
    (asserts! (> (len measurement-unit) u0) ERR-INVALID-INPUT)
    (asserts! (> (len extraction-location) u0) ERR-INVALID-INPUT)
    (asserts! (> (len event-description) u0) ERR-INVALID-INPUT)
    
    (match (lookup-participant-by-address tx-sender)
      participant-record
        (begin
          (asserts! (get is-active participant-record) ERR-PARTICIPANT-INACTIVE)
          (asserts! (is-eq (get assigned-role participant-record) ROLE-MINING-OPERATOR) ERR-UNAUTHORIZED-ACCESS)
          
          (let
            (
              (new-batch-id (+ (var-get total-mineral-batches) u1))
            )
            ;; Note: All string inputs are validated above and bounded by type system
            ;; tx-sender is inherently trusted as the transaction originator
            (map-set mineral-batch-registry
              { batch-identifier: new-batch-id }
              {
                mineral-classification: mineral-classification,
                batch-quantity: batch-quantity,
                measurement-unit: measurement-unit,
                extraction-location: extraction-location,
                current-stage: STAGE-EXTRACTED,
                custody-holder-address: tx-sender,
                originating-miner: tx-sender,
                creation-block: stacks-block-height,
                last-modification-block: stacks-block-height
              }
            )
            (var-set total-mineral-batches new-batch-id)
            (append-audit-event new-batch-id STAGE-EXTRACTED extraction-location event-description)
            (ok new-batch-id)
          )
        )
      ERR-UNAUTHORIZED-ACCESS
    )
  )
)

(define-public (advance-batch-stage
  (batch-identifier uint)
  (next-stage uint)
  (geographical-location (string-ascii 100))
  (event-description (string-ascii 200))
)
  (begin
    ;; Validate inputs
    (asserts! (validate-supply-chain-stage next-stage) ERR-INVALID-STATUS-CODE)
    (asserts! (validate-batch-id batch-identifier) ERR-INVALID-INPUT)
    (asserts! (> (len geographical-location) u0) ERR-INVALID-INPUT)
    (asserts! (> (len event-description) u0) ERR-INVALID-INPUT)
    
    (match (lookup-participant-by-address tx-sender)
      participant-record
        (begin
          (asserts! (get is-active participant-record) ERR-PARTICIPANT-INACTIVE)
          
          (match (get-mineral-batch-info batch-identifier)
            batch-record
              (begin
                (asserts! 
                  (verify-role-authorization-for-stage (get assigned-role participant-record) next-stage)
                  ERR-UNAUTHORIZED-ACCESS
                )
                
                ;; Note: batch-identifier is validated above
                ;; geographical-location and event-description are validated and used in audit trail
                (map-set mineral-batch-registry
                  { batch-identifier: batch-identifier }
                  (merge batch-record {
                    current-stage: next-stage,
                    custody-holder-address: tx-sender,
                    last-modification-block: stacks-block-height
                  })
                )
                (append-audit-event batch-identifier next-stage geographical-location event-description)
                (ok true)
              )
            ERR-NOT-FOUND
          )
        )
      ERR-UNAUTHORIZED-ACCESS
    )
  )
)

(define-public (transfer-batch-custody
  (batch-identifier uint)
  (new-custody-holder principal)
  (geographical-location (string-ascii 100))
  (event-description (string-ascii 200))
)
  (begin
    ;; Validate inputs
    (asserts! (validate-batch-id batch-identifier) ERR-INVALID-INPUT)
    (asserts! (> (len geographical-location) u0) ERR-INVALID-INPUT)
    (asserts! (> (len event-description) u0) ERR-INVALID-INPUT)
    ;; Ensure new custody holder is not the same as current sender
    (asserts! (not (is-eq new-custody-holder tx-sender)) ERR-INVALID-INPUT)
    
    (match (lookup-participant-by-address tx-sender)
      sender-participant-record
        (begin
          (asserts! (get is-active sender-participant-record) ERR-PARTICIPANT-INACTIVE)
          
          (match (lookup-participant-by-address new-custody-holder)
            receiver-participant-record
              (begin
                (asserts! (get is-active receiver-participant-record) ERR-PARTICIPANT-INACTIVE)
                
                (match (get-mineral-batch-info batch-identifier)
                  batch-record
                    (begin
                      (asserts! (is-eq (get custody-holder-address batch-record) tx-sender) ERR-WRONG-CUSTODY-HOLDER)
                      
                      ;; Note: batch-identifier is validated above
                      ;; new-custody-holder is validated to be an active participant
                      ;; geographical-location and event-description are validated and used in audit trail
                      (map-set mineral-batch-registry
                        { batch-identifier: batch-identifier }
                        (merge batch-record {
                          custody-holder-address: new-custody-holder,
                          last-modification-block: stacks-block-height
                        })
                      )
                      (append-audit-event batch-identifier (get current-stage batch-record) geographical-location event-description)
                      (ok true)
                    )
                  ERR-NOT-FOUND
                )
              )
            ERR-INVALID-PARTICIPANT-ROLE
          )
        )
      ERR-UNAUTHORIZED-ACCESS
    )
  )
)

(define-public (adjust-batch-quantity
  (batch-identifier uint)
  (updated-quantity uint)
  (event-description (string-ascii 200))
)
  (begin
    ;; Validate inputs
    (asserts! (> updated-quantity u0) ERR-INVALID-QUANTITY)
    (asserts! (validate-batch-id batch-identifier) ERR-INVALID-INPUT)
    (asserts! (> (len event-description) u0) ERR-INVALID-INPUT)
    
    (match (lookup-participant-by-address tx-sender)
      participant-record
        (begin
          (asserts! (get is-active participant-record) ERR-PARTICIPANT-INACTIVE)
          (asserts! 
            (or 
              (is-eq (get assigned-role participant-record) ROLE-PROCESSING-FACILITY)
              (is-eq (get assigned-role participant-record) ROLE-QUALITY-ASSURANCE)
            )
            ERR-UNAUTHORIZED-ACCESS
          )
          
          (match (get-mineral-batch-info batch-identifier)
            batch-record
              (begin
                (asserts! (is-eq (get custody-holder-address batch-record) tx-sender) ERR-WRONG-CUSTODY-HOLDER)
                
                ;; Note: batch-identifier is validated above
                ;; updated-quantity is validated above
                ;; event-description is validated and used in audit trail
                (map-set mineral-batch-registry
                  { batch-identifier: batch-identifier }
                  (merge batch-record {
                    batch-quantity: updated-quantity,
                    last-modification-block: stacks-block-height
                  })
                )
                (append-audit-event 
                  batch-identifier 
                  (get current-stage batch-record) 
                  "" 
                  event-description
                )
                (ok true)
              )
            ERR-NOT-FOUND
          )
        )
      ERR-UNAUTHORIZED-ACCESS
    )
  )
)