;; Matrix Decentralized Identity Protocol
;; A simplified implementation for Stacks blockchain

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-validator (err u104))
(define-constant err-credential-expired (err u105))

;; Data Variables
(define-data-var validator-threshold uint u3)

;; Data Maps

;; Identity Anchors - Core immutable identity
(define-map identity-anchors
    principal
    {
        created-at: uint,
        commitment-hash: (buff 32),
        is-active: bool
    }
)

;; Credentials - Dynamic attributes
(define-map credentials
    {identity: principal, credential-id: uint}
    {
        credential-type: (string-ascii 50),
        commitment: (buff 32),
        issued-at: uint,
        expires-at: uint,
        validator: principal,
        is-valid: bool
    }
)

;; Credential counter per identity
(define-map credential-counters
    principal
    uint
)

;; Approved Validators
(define-map validators
    principal
    {
        is-approved: bool,
        approved-at: uint,
        credential-types: (list 10 (string-ascii 50))
    }
)

;; Reputation Vectors
(define-map reputation-scores
    principal
    {
        score: uint,
        total-verifications: uint,
        last-updated: uint
    }
)

;; Verification Proofs (simplified zk-proof storage)
(define-map verification-proofs
    {identity: principal, proof-id: uint}
    {
        proof-hash: (buff 32),
        verified-at: uint,
        verifier: principal,
        proof-type: (string-ascii 50)
    }
)

;; Read-only functions

(define-read-only (get-identity-anchor (identity principal))
    (map-get? identity-anchors identity)
)

(define-read-only (get-credential (identity principal) (credential-id uint))
    (map-get? credentials {identity: identity, credential-id: credential-id})
)

(define-read-only (get-reputation-score (identity principal))
    (map-get? reputation-scores identity)
)

(define-read-only (is-validator (validator principal))
    (match (map-get? validators validator)
        validator-info (get is-approved validator-info)
        false
    )
)

(define-read-only (get-credential-count (identity principal))
    (default-to u0 (map-get? credential-counters identity))
)

(define-read-only (is-credential-valid (identity principal) (credential-id uint))
    (match (map-get? credentials {identity: identity, credential-id: credential-id})
        credential (and 
            (get is-valid credential)
            (>= (get expires-at credential) block-height)
        )
        false
    )
)

;; Public functions

;; Create Identity Anchor
(define-public (create-identity-anchor (commitment-hash (buff 32)))
    (let
        (
            (identity tx-sender)
        )
        (asserts! (is-none (map-get? identity-anchors identity)) err-already-exists)
        (map-set identity-anchors
            identity
            {
                created-at: block-height,
                commitment-hash: commitment-hash,
                is-active: true
            }
        )
        (map-set reputation-scores
            identity
            {
                score: u0,
                total-verifications: u0,
                last-updated: block-height
            }
        )
        (ok true)
    )
)

;; Issue Credential (validator only)
(define-public (issue-credential 
    (identity principal) 
    (credential-type (string-ascii 50))
    (commitment (buff 32))
    (expires-at uint))
    (let
        (
            (validator tx-sender)
            (current-count (get-credential-count identity))
            (new-credential-id (+ current-count u1))
        )
        (asserts! (is-some (map-get? identity-anchors identity)) err-not-found)
        (asserts! (is-validator validator) err-invalid-validator)
        (asserts! (> expires-at block-height) err-credential-expired)
        
        (map-set credentials
            {identity: identity, credential-id: new-credential-id}
            {
                credential-type: credential-type,
                commitment: commitment,
                issued-at: block-height,
                expires-at: expires-at,
                validator: validator,
                is-valid: true
            }
        )
        (map-set credential-counters identity new-credential-id)
        (ok new-credential-id)
    )
)

;; Verify Credential with Proof
(define-public (verify-credential-with-proof
    (identity principal)
    (credential-id uint)
    (proof-hash (buff 32))
    (proof-type (string-ascii 50)))
    (let
        (
            (verifier tx-sender)
        )
        (asserts! (is-credential-valid identity credential-id) err-not-found)
        
        ;; Update reputation
        (match (map-get? reputation-scores identity)
            current-rep (map-set reputation-scores
                identity
                {
                    score: (+ (get score current-rep) u1),
                    total-verifications: (+ (get total-verifications current-rep) u1),
                    last-updated: block-height
                }
            )
            false
        )
        (ok true)
    )
)

;; Revoke Credential
(define-public (revoke-credential (identity principal) (credential-id uint))
    (let
        (
            (credential-data (unwrap! (map-get? credentials {identity: identity, credential-id: credential-id}) err-not-found))
        )
        (asserts! (or 
            (is-eq tx-sender identity)
            (is-eq tx-sender (get validator credential-data))
        ) err-unauthorized)
        
        (map-set credentials
            {identity: identity, credential-id: credential-id}
            (merge credential-data {is-valid: false})
        )
        (ok true)
    )
)

;; Admin functions

;; Add Validator
(define-public (add-validator 
    (validator principal)
    (credential-types (list 10 (string-ascii 50))))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set validators
            validator
            {
                is-approved: true,
                approved-at: block-height,
                credential-types: credential-types
            }
        )
        (ok true)
    )
)

;; Remove Validator
(define-public (remove-validator (validator principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (match (map-get? validators validator)
            validator-info (map-set validators
                validator
                (merge validator-info {is-approved: false})
            )
            false
        )
        (ok true)
    )
)

;; Update Validator Threshold
(define-public (set-validator-threshold (new-threshold uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (var-set validator-threshold new-threshold)
        (ok true)
    )
)

;; Deactivate Identity
(define-public (deactivate-identity)
    (let
        (
            (identity tx-sender)
            (anchor-data (unwrap! (map-get? identity-anchors identity) err-not-found))
        )
        (map-set identity-anchors
            identity
            (merge anchor-data {is-active: false})
        )
        (ok true)
    )
)