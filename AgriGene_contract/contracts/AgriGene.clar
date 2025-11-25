;; title: AgriGene
;; version: 1.0.0
;; summary: IP registry for tokenizing plant breeding and agricultural variety development rights
;; description: This contract manages intellectual property rights for plant varieties,
;;              allowing breeders to register, tokenize, and transfer agricultural variety development rights.

;; traits
;;

;; token definitions
;; NFT representing unique IP rights for plant varieties
(define-non-fungible-token variety-ip-rights uint)

;; constants
;;
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-registered (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-input (err u104))
(define-constant err-transfer-failed (err u105))
(define-constant err-already-approved (err u106))

;; data vars
;;
(define-data-var variety-id-nonce uint u0)

;; data maps
;;

;; Map variety ID to variety details
(define-map varieties
  uint
  {
    name: (string-ascii 100),
    species: (string-ascii 50),
    breeder: principal,
    registration-date: uint,
    description: (string-utf8 500),
    genetic-traits: (string-utf8 300),
    status: (string-ascii 20)
  }
)

;; Map variety ID to license details
(define-map licenses
  uint
  {
    license-type: (string-ascii 30),
    exclusive: bool,
    royalty-percentage: uint,
    expiration-block: (optional uint)
  }
)

;; Map variety name to ID for uniqueness check
(define-map variety-name-to-id (string-ascii 100) uint)

;; Map variety ID to approved operators
(define-map approved-operators
  { variety-id: uint, operator: principal }
  bool
)

;; public functions
;;

;; Register a new plant variety and mint IP rights NFT
(define-public (register-variety
  (name (string-ascii 100))
  (species (string-ascii 50))
  (description (string-utf8 500))
  (genetic-traits (string-utf8 300))
  (license-type (string-ascii 30))
  (exclusive bool)
  (royalty-percentage uint)
  (expiration-block (optional uint)))

  (let
    (
      (new-variety-id (+ (var-get variety-id-nonce) u1))
      (registration-block stacks-block-height)
    )

    ;; Verify variety name is not already registered
    (asserts! (is-none (map-get? variety-name-to-id name)) err-already-registered)

    ;; Verify royalty percentage is reasonable (0-100%)
    (asserts! (<= royalty-percentage u100) err-invalid-input)

    ;; Store variety details
    (map-set varieties new-variety-id
      {
        name: name,
        species: species,
        breeder: tx-sender,
        registration-date: registration-block,
        description: description,
        genetic-traits: genetic-traits,
        status: "active"
      }
    )

    ;; Store license details
    (map-set licenses new-variety-id
      {
        license-type: license-type,
        exclusive: exclusive,
        royalty-percentage: royalty-percentage,
        expiration-block: expiration-block
      }
    )

    ;; Map name to ID
    (map-set variety-name-to-id name new-variety-id)

    ;; Mint NFT to breeder
    (try! (nft-mint? variety-ip-rights new-variety-id tx-sender))

    ;; Increment nonce
    (var-set variety-id-nonce new-variety-id)

    (ok new-variety-id)
  )
)

;; Transfer IP rights to another principal
(define-public (transfer-ip-rights (variety-id uint) (recipient principal))
  (let
    (
      (current-owner (unwrap! (nft-get-owner? variety-ip-rights variety-id) err-not-found))
    )

    ;; Verify sender is current owner
    (asserts! (is-eq tx-sender current-owner) err-unauthorized)

    ;; Transfer NFT
    (try! (nft-transfer? variety-ip-rights variety-id tx-sender recipient))

    (ok true)
  )
)

;; Update variety status (e.g., active, deprecated, revoked)
(define-public (update-variety-status (variety-id uint) (new-status (string-ascii 20)))
  (let
    (
      (variety-data (unwrap! (map-get? varieties variety-id) err-not-found))
      (owner (unwrap! (nft-get-owner? variety-ip-rights variety-id) err-not-found))
    )

    ;; Only owner can update status
    (asserts! (is-eq tx-sender owner) err-unauthorized)

    ;; Update variety with new status
    (ok (map-set varieties variety-id
      (merge variety-data { status: new-status })
    ))
  )
)

;; Update license terms
(define-public (update-license-terms
  (variety-id uint)
  (license-type (string-ascii 30))
  (exclusive bool)
  (royalty-percentage uint)
  (expiration-block (optional uint)))

  (let
    (
      (owner (unwrap! (nft-get-owner? variety-ip-rights variety-id) err-not-found))
    )

    ;; Only owner can update license
    (asserts! (is-eq tx-sender owner) err-unauthorized)

    ;; Verify royalty percentage
    (asserts! (<= royalty-percentage u100) err-invalid-input)

    ;; Update license
    (ok (map-set licenses variety-id
      {
        license-type: license-type,
        exclusive: exclusive,
        royalty-percentage: royalty-percentage,
        expiration-block: expiration-block
      }
    ))
  )
)

;; Approve an operator to manage IP rights on behalf of owner
(define-public (approve-operator (variety-id uint) (operator principal))
  (let
    (
      (owner (unwrap! (nft-get-owner? variety-ip-rights variety-id) err-not-found))
    )

    ;; Only owner can approve operators
    (asserts! (is-eq tx-sender owner) err-unauthorized)

    ;; Cannot approve yourself
    (asserts! (not (is-eq operator tx-sender)) err-invalid-input)

    ;; Set approval
    (ok (map-set approved-operators
      { variety-id: variety-id, operator: operator }
      true
    ))
  )
)

;; Revoke operator approval
(define-public (revoke-operator (variety-id uint) (operator principal))
  (let
    (
      (owner (unwrap! (nft-get-owner? variety-ip-rights variety-id) err-not-found))
    )

    ;; Only owner can revoke operators
    (asserts! (is-eq tx-sender owner) err-unauthorized)

    ;; Remove approval
    (ok (map-delete approved-operators
      { variety-id: variety-id, operator: operator }
    ))
  )
)

;; Transfer IP rights by approved operator
(define-public (transfer-by-operator (variety-id uint) (from principal) (to principal))
  (let
    (
      (owner (unwrap! (nft-get-owner? variety-ip-rights variety-id) err-not-found))
      (is-approved (default-to false
        (map-get? approved-operators { variety-id: variety-id, operator: tx-sender })))
    )

    ;; Verify from is current owner
    (asserts! (is-eq from owner) err-unauthorized)

    ;; Verify sender is approved operator
    (asserts! is-approved err-unauthorized)

    ;; Transfer NFT
    (try! (nft-transfer? variety-ip-rights variety-id from to))

    (ok true)
  )
)

;; read only functions
;;

;; Get variety details
(define-read-only (get-variety-details (variety-id uint))
  (ok (map-get? varieties variety-id))
)

;; Get license details
(define-read-only (get-license-details (variety-id uint))
  (ok (map-get? licenses variety-id))
)

;; Get variety ID by name
(define-read-only (get-variety-id-by-name (name (string-ascii 100)))
  (ok (map-get? variety-name-to-id name))
)

;; Get IP rights owner
(define-read-only (get-ip-rights-owner (variety-id uint))
  (ok (nft-get-owner? variety-ip-rights variety-id))
)

;; Check if operator is approved
(define-read-only (is-operator-approved (variety-id uint) (operator principal))
  (ok (default-to false
    (map-get? approved-operators { variety-id: variety-id, operator: operator })))
)

;; Get current variety ID nonce
(define-read-only (get-variety-count)
  (ok (var-get variety-id-nonce))
)

;; Get combined variety and license information
(define-read-only (get-complete-variety-info (variety-id uint))
  (ok {
    variety: (map-get? varieties variety-id),
    license: (map-get? licenses variety-id),
    owner: (nft-get-owner? variety-ip-rights variety-id)
  })
)

;; private functions
;;
