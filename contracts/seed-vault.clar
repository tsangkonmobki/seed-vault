;; SeedVault - Decentralized Seed Bank
;; One-contract implementation (no traits, no cross-contract calls)
;; Purpose: Register seed accessions, manage inventory, open/close simple offers
;; Note: Offers are informational only (no token/STX movement).

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Constants (error codes and fixed strings)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-constant ERR_UNAUTHORIZED u100)
(define-constant ERR_NOT_FOUND u101)
(define-constant ERR_ALREADY_EXISTS u102)         ;; reserved (unused)
(define-constant ERR_INVALID_INPUT u103)
(define-constant ERR_INACTIVE u104)
(define-constant ERR_INSUFFICIENT_QTY u105)
(define-constant ERR_BAD_OFFER_STATUS u106)
(define-constant ERR_PAUSED u107)
(define-constant ERR_ALREADY_INITIALIZED u108)

(define-constant STATUS_OPEN "open")
(define-constant STATUS_FILLED "filled")
(define-constant STATUS_CANCELLED "cancelled")

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Data variables
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Monotonic identifiers for seeds and offers
(define-data-var next-seed-id uint u1)
(define-data-var next-offer-id uint u1)

;; Contract paused flag; when true, state-changing entrypoints are blocked
(define-data-var paused bool false)

;; Optional admin who can toggle pause and transfer admin
(define-data-var admin (optional principal) none)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Data maps
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Seed record: core metadata and inventory
;; - traits is a bounded list to keep storage bounded per record
(define-map seeds
  { id: uint }
  {
    owner: principal,
    name: (string-ascii 64),
    species: (string-ascii 64),
    origin: (string-ascii 64),
    harvest-year: uint,
    storage: (string-ascii 32),
    germination: uint,               ;; expected 0..100
    quantity: uint,                  ;; current available quantity
    unit: (string-ascii 16),         ;; e.g. "pack", "gram"
    active: bool,                    ;; listing active/inactive
    created-at: uint,
    updated-at: uint,
    traits: (list 8 (string-ascii 32))
  }
)

;; Offer record: informational listing (no on-chain settlement)
(define-map offers
  { id: uint }
  {
    seed-id: uint,
    seller: principal,
    units: uint,
    price-ustx: uint,
    status: (string-ascii 16),       ;; "open", "filled", "cancelled"
    created-at: uint,
    updated-at: uint
  }
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Internal helpers (private)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-private (now) (ok u0))

(define-private (ensure-not-paused)
  (if (var-get paused)
      (err ERR_PAUSED)
      (ok true)
  )
)

(define-private (is-admin (who principal))
  (match (var-get admin)
    admin-opt (is-eq admin-opt who)
    false
  )
)

(define-private (assert-admin)
  (if (is-admin tx-sender)
      (ok true)
      (err ERR_UNAUTHORIZED)
  )
)

(define-private (fetch-seed (seed-id uint))
  (match (map-get? seeds { id: seed-id })
    seedr (ok seedr)
    (err ERR_NOT_FOUND)
  )
)

(define-private (fetch-offer (offer-id uint))
  (match (map-get? offers { id: offer-id })
    offer (ok offer)
    (err ERR_NOT_FOUND)
  )
)

(define-private (assert-seed-owner (seed-id uint) (who principal))
  (match (fetch-seed seed-id)
    seedr (if (is-eq who (get owner seedr))
              (ok true)
              (err ERR_UNAUTHORIZED))
    err-code (err err-code)
  )
)

(define-private (set-seed (seed-id uint) (rec { owner: principal,
                                                name: (string-ascii 64),
                                                species: (string-ascii 64),
                                                origin: (string-ascii 64),
                                                harvest-year: uint,
                                                storage: (string-ascii 32),
                                                germination: uint,
                                                quantity: uint,
                                                unit: (string-ascii 16),
                                                active: bool,
                                                created-at: uint,
                                                updated-at: uint,
                                                traits: (list 8 (string-ascii 32))
                                              }))
  (begin
    (map-set seeds { id: seed-id } rec)
    (ok true)
  )
)

(define-private (set-offer (offer-id uint) (rec { seed-id: uint,
                                                  seller: principal,
                                                  units: uint,
                                                  price-ustx: uint,
                                                  status: (string-ascii 16),
                                                  created-at: uint,
                                                  updated-at: uint }))
  (begin
    (map-set offers { id: offer-id } rec)
    (ok true)
  )
)

(define-private (validate-germination (g uint))
  (if (<= u0 g)
      (if (<= g u100)
          (ok true)
          (err ERR_INVALID_INPUT)
      )
      (err ERR_INVALID_INPUT)
  )
)

(define-private (uint-sub (a uint) (b uint))
  (if (>= a b)
      (ok (- a b))
      (err ERR_INSUFFICIENT_QTY)
  )
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Admin entrypoints
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; First-come setup: the first caller can claim admin exactly once.
(define-public (claim-admin)
  (begin
    (if (is-some (var-get admin))
        (err ERR_ALREADY_INITIALIZED)
        (begin
          (var-set admin (some tx-sender))
          (ok true)
        )
    )
  )
)

(define-public (transfer-admin (to principal))
  (if (is-ok (assert-admin))
      (begin
        (var-set admin (some to))
        (ok true)
      )
      (err ERR_UNAUTHORIZED)
  )
)

(define-public (set-paused (on bool))
  (if (is-ok (assert-admin))
      (begin
        (var-set paused on)
        (ok on)
      )
      (err ERR_UNAUTHORIZED)
  )
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Seed management
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-public (register-seed (name (string-ascii 64))
                              (species (string-ascii 64))
                              (origin (string-ascii 64))
                              (harvest-year uint)
                              (storage (string-ascii 32))
                              (germination uint)
                              (quantity uint)
                              (unit (string-ascii 16))
                              (traits (list 8 (string-ascii 32))))
  (let ((paused-check (ensure-not-paused)))
    (if (is-ok paused-check)
(let ((gchk (validate-germination germination))
              (sid (var-get next-seed-id))
              (nowv u0))
          (if (is-ok gchk)
              (begin
                (map-set seeds { id: sid }
                  {
                    owner: tx-sender,
                    name: name,
                    species: species,
                    origin: origin,
                    harvest-year: harvest-year,
                    storage: storage,
                    germination: germination,
                    quantity: quantity,
                    unit: unit,
                    active: true,
                    created-at: nowv,
                    updated-at: nowv,
                    traits: traits
                  }
                )
                (var-set next-seed-id (+ sid u1))
                (ok sid)
              )
              (err ERR_INVALID_INPUT)
          )
        )
        (err ERR_PAUSED)
    )
  )
)

(define-public (update-seed-metadata (seed-id uint)
                                     (name (string-ascii 64))
                                     (species (string-ascii 64))
                                     (origin (string-ascii 64))
                                     (harvest-year uint)
                                     (storage (string-ascii 32))
                                     (germination uint)
                                     (unit (string-ascii 16))
                                     (traits (list 8 (string-ascii 32))))
  (let ((paused-check (ensure-not-paused)))
    (if (is-ok paused-check)
        (match (fetch-seed seed-id)
          seedr (if (is-ok (validate-germination germination))
                    (if (is-ok (assert-seed-owner seed-id tx-sender))
                        (begin
                          (map-set seeds { id: seed-id }
                            {
                              owner: (get owner seedr),
                              name: name,
                              species: species,
                              origin: origin,
                              harvest-year: harvest-year,
                              storage: storage,
                              germination: germination,
                              quantity: (get quantity seedr),
                              unit: unit,
                              active: (get active seedr),
                              created-at: (get created-at seedr),
                              updated-at: u0,
                              traits: traits
                            }
                          )
                          (ok true)
                        )
                        (err ERR_UNAUTHORIZED))
                    (err ERR_INVALID_INPUT))
          err-code (err err-code)
        )
        (err ERR_PAUSED)
    )
  )
)

(define-public (set-seed-active (seed-id uint) (active bool))
  (let ((paused-check (ensure-not-paused)))
    (if (is-ok paused-check)
        (match (fetch-seed seed-id)
          seedr (if (is-ok (assert-seed-owner seed-id tx-sender))
                    (begin
                      (map-set seeds { id: seed-id }
                        {
                          owner: (get owner seedr),
                          name: (get name seedr),
                          species: (get species seedr),
                          origin: (get origin seedr),
                          harvest-year: (get harvest-year seedr),
                          storage: (get storage seedr),
                          germination: (get germination seedr),
                          quantity: (get quantity seedr),
                          unit: (get unit seedr),
                          active: active,
                          created-at: (get created-at seedr),
                          updated-at: u0,
                          traits: (get traits seedr)
                        }
                      )
                      (ok active)
                    )
                    (err ERR_UNAUTHORIZED))
          err-code (err err-code)
        )
        (err ERR_PAUSED)
    )
  )
)

(define-public (add-quantity (seed-id uint) (units uint))
  (let ((paused-check (ensure-not-paused)))
    (if (is-ok paused-check)
        (match (fetch-seed seed-id)
          seedr (if (is-ok (assert-seed-owner seed-id tx-sender))
                    (begin
                      (map-set seeds { id: seed-id }
                        {
                          owner: (get owner seedr),
                          name: (get name seedr),
                          species: (get species seedr),
                          origin: (get origin seedr),
                          harvest-year: (get harvest-year seedr),
                          storage: (get storage seedr),
                          germination: (get germination seedr),
                          quantity: (+ (get quantity seedr) units),
                          unit: (get unit seedr),
                          active: (get active seedr),
                          created-at: (get created-at seedr),
                          updated-at: u0,
                          traits: (get traits seedr)
                        }
                      )
                      (ok (+ (get quantity seedr) units))
                    )
                    (err ERR_UNAUTHORIZED))
          err-code (err err-code)
        )
        (err ERR_PAUSED)
    )
  )
)

(define-public (consume-quantity (seed-id uint) (units uint))
  (let ((paused-check (ensure-not-paused)))
    (if (is-ok paused-check)
        (match (fetch-seed seed-id)
          seedr (if (is-ok (assert-seed-owner seed-id tx-sender))
                    (match (uint-sub (get quantity seedr) units)
                      newq (begin
                             (map-set seeds { id: seed-id }
                               {
                                 owner: (get owner seedr),
                                 name: (get name seedr),
                                 species: (get species seedr),
                                 origin: (get origin seedr),
                                 harvest-year: (get harvest-year seedr),
                                 storage: (get storage seedr),
                                 germination: (get germination seedr),
                                 quantity: newq,
                                 unit: (get unit seedr),
                                 active: (get active seedr),
                                 created-at: (get created-at seedr),
                                 updated-at: u0,
                                 traits: (get traits seedr)
                               }
                             )
                             (ok newq)
                           )
                      errc (err errc))
                    (err ERR_UNAUTHORIZED))
          err-code (err err-code)
        )
        (err ERR_PAUSED)
    )
  )
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Offers (informational)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-public (open-offer (seed-id uint) (units uint) (price-ustx uint))
  (let ((paused-check (ensure-not-paused)))
    (if (is-ok paused-check)
        (match (fetch-seed seed-id)
          seedr (if (is-ok (assert-seed-owner seed-id tx-sender))
                    (if (get active seedr)
                        (match (uint-sub (get quantity seedr) units)
                          newq (let ((oid (var-get next-offer-id)))
                                 ;; reserve units by deducting from seed quantity
                                 (map-set seeds { id: seed-id }
                                   {
                                     owner: (get owner seedr),
                                     name: (get name seedr),
                                     species: (get species seedr),
                                     origin: (get origin seedr),
                                     harvest-year: (get harvest-year seedr),
                                     storage: (get storage seedr),
                                     germination: (get germination seedr),
                                     quantity: newq,
                                     unit: (get unit seedr),
                                     active: (get active seedr),
                                     created-at: (get created-at seedr),
                                     updated-at: u0,
                                     traits: (get traits seedr)
                                   }
                                 )
                                 (map-set offers { id: oid }
                                   {
                                     seed-id: seed-id,
                                     seller: tx-sender,
                                     units: units,
                                     price-ustx: price-ustx,
                                     status: STATUS_OPEN,
                                     created-at: u0,
                                     updated-at: u0
                                   }
                                 )
                                 (var-set next-offer-id (+ oid u1))
                                 (ok oid)
                               )
                          errc (err errc))
                        (err ERR_INACTIVE))
                    (err ERR_UNAUTHORIZED))
          err-code (err err-code)
        )
        (err ERR_PAUSED)
    )
  )
)

(define-private (offer-has-status (offer (tuple (seed-id uint)
                                               (seller principal)
                                               (units uint)
                                               (price-ustx uint)
                                               (status (string-ascii 16))
                                               (created-at uint)
                                               (updated-at uint)))
                                   (status (string-ascii 16)))
  (is-eq (get status offer) status)
)

(define-public (cancel-offer (offer-id uint))
  (let ((paused-check (ensure-not-paused)))
    (if (is-ok paused-check)
        (match (fetch-offer offer-id)
          offer (match (fetch-seed (get seed-id offer))
                  seedr (if (is-eq tx-sender (get seller offer))
                            (if (offer-has-status offer STATUS_OPEN)
                                (begin
                                  ;; return reserved units to the seed quantity
                                  (map-set seeds { id: (get seed-id offer) }
                                    {
                                      owner: (get owner seedr),
                                      name: (get name seedr),
                                      species: (get species seedr),
                                      origin: (get origin seedr),
                                      harvest-year: (get harvest-year seedr),
                                      storage: (get storage seedr),
                                      germination: (get germination seedr),
                                      quantity: (+ (get quantity seedr) (get units offer)),
                                      unit: (get unit seedr),
                                      active: (get active seedr),
                                      created-at: (get created-at seedr),
                                      updated-at: u0,
                                      traits: (get traits seedr)
                                    }
                                  )
                                  (map-set offers { id: offer-id }
                                    {
                                      seed-id: (get seed-id offer),
                                      seller: (get seller offer),
                                      units: (get units offer),
                                      price-ustx: (get price-ustx offer),
                                      status: STATUS_CANCELLED,
                                      created-at: (get created-at offer),
                                      updated-at: u0
                                    }
                                  )
                                  (ok true)
                                )
                                (err ERR_BAD_OFFER_STATUS))
                            (err ERR_UNAUTHORIZED))
                  errc (err errc))
          err-code (err err-code)
        )
        (err ERR_PAUSED)
    )
  )
)

(define-public (mark-offer-filled (offer-id uint))
  (let ((paused-check (ensure-not-paused)))
    (if (is-ok paused-check)
        (match (fetch-offer offer-id)
          offer (if (is-eq tx-sender (get seller offer))
                    (if (offer-has-status offer STATUS_OPEN)
                        (begin
                          ;; quantity already reserved at open; just mark filled
                          (map-set offers { id: offer-id }
                            {
                              seed-id: (get seed-id offer),
                              seller: (get seller offer),
                              units: (get units offer),
                              price-ustx: (get price-ustx offer),
                              status: STATUS_FILLED,
                              created-at: (get created-at offer),
                              updated-at: u0
                            }
                          )
                          (ok true)
                        )
                        (err ERR_BAD_OFFER_STATUS))
                    (err ERR_UNAUTHORIZED))
          err-code (err err-code)
        )
        (err ERR_PAUSED)
    )
  )
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Read-only views
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-read-only (get-seed (seed-id uint))
  (map-get? seeds { id: seed-id })
)

(define-read-only (get-offer (offer-id uint))
  (map-get? offers { id: offer-id })
)

(define-read-only (get-next-ids)
  { next-seed-id: (var-get next-seed-id),
    next-offer-id: (var-get next-offer-id) }
)

(define-read-only (is-paused)
  (var-get paused)
)

(define-read-only (get-admin)
  (var-get admin)
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; End of contract
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
