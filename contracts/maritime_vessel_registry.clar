;; title: maritime_vessel_registry
;; version: 1.0.0
;; summary: Smart contract for Maritime Vessel Registry

;; Error constants
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-ALREADY-EXISTS (err u409))
(define-constant ERR-INVALID-INPUT (err u400))
(define-constant ERR-EXPIRED-REGISTRATION (err u410))

;; Data structures for vessel information
(define-map vessels
  { imo: (buff 7) }
  {
    vessel-name: (string-ascii 100),
    vessel-type: (string-ascii 50),
    flag-state: (string-ascii 50),
    gross-tonnage: uint,
    net-tonnage: uint,
    length-meters: uint,
    breadth-meters: uint,
    owner-address: principal,
    registration-block: uint,
    expiry-block: uint,
    is-active: bool
  }
)

(define-map vessel-certifications
  { imo: (buff 7), cert-type: (string-ascii 30) }
  {
    cert-number: (string-ascii 50),
    issue-date: uint,
    expiry-date: uint,
    issuing-authority: (string-ascii 100),
    is-valid: bool
  }
)

(define-map port-clearances
  { imo: (buff 7), port-code: (string-ascii 5) }
  {
    clearance-date: uint,
    clearance-expiry: uint,
    port-authority: principal,
    is-cleared: bool
  }
)

(define-data-var contract-owner principal tx-sender)
(define-data-var total-registered-vessels uint u0)

;; Register a new maritime vessel
(define-public (register-vessel
  (imo (buff 7))
  (vessel-name (string-ascii 100))
  (vessel-type (string-ascii 50))
  (flag-state (string-ascii 50))
  (gross-tonnage uint)
  (net-tonnage uint)
  (length-meters uint)
  (breadth-meters uint)
  (registration-years uint)
)
  (let (
    (caller tx-sender)
    (current-block burn-block-height)
    (expiry-block (+ current-block (* registration-years u52560)))
  )
    (asserts! (is-eq (var-get contract-owner) caller) ERR-UNAUTHORIZED)
    (asserts! (is-none (map-get? vessels { imo: imo })) ERR-ALREADY-EXISTS)
    (asserts! (> gross-tonnage u0) ERR-INVALID-INPUT)
    
    (map-set vessels
      { imo: imo }
      {
        vessel-name: vessel-name,
        vessel-type: vessel-type,
        flag-state: flag-state,
        gross-tonnage: gross-tonnage,
        net-tonnage: net-tonnage,
        length-meters: length-meters,
        breadth-meters: breadth-meters,
        owner-address: caller,
        registration-block: current-block,
        expiry-block: expiry-block,
        is-active: true
      }
    )
    
    (var-set total-registered-vessels (+ (var-get total-registered-vessels) u1))
    (ok { imo: imo, expiry-block: expiry-block })
  )
)

;; Issue or update a vessel certification
(define-public (issue-certification
  (imo (buff 7))
  (cert-type (string-ascii 30))
  (cert-number (string-ascii 50))
  (validity-years uint)
)
  (let (
    (current-block burn-block-height)
    (expiry-date (+ current-block (* validity-years u52560)))
    (vessel (unwrap! (map-get? vessels { imo: imo }) ERR-NOT-FOUND))
  )
    (asserts! (is-eq (var-get contract-owner) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (get is-active vessel) ERR-EXPIRED-REGISTRATION)
    
    (map-set vessel-certifications
      { imo: imo, cert-type: cert-type }
      {
        cert-number: cert-number,
        issue-date: current-block,
        expiry-date: expiry-date,
        issuing-authority: "authority",
        is-valid: true
      }
    )
    (ok { imo: imo, cert-type: cert-type, expiry-date: expiry-date })
  )
)

;; Grant port clearance for a vessel
(define-public (grant-port-clearance
  (imo (buff 7))
  (port-code (string-ascii 5))
  (clearance-days uint)
)
  (let (
    (current-block burn-block-height)
    (clearance-expiry (+ current-block (* clearance-days u144)))
    (vessel (unwrap! (map-get? vessels { imo: imo }) ERR-NOT-FOUND))
  )
    (asserts! (get is-active vessel) ERR-EXPIRED-REGISTRATION)
    
    (map-set port-clearances
      { imo: imo, port-code: port-code }
      {
        clearance-date: current-block,
        clearance-expiry: clearance-expiry,
        port-authority: tx-sender,
        is-cleared: true
      }
    )
    (ok { imo: imo, port-code: port-code, clearance-expiry: clearance-expiry })
  )
)

;; Renew vessel registration
(define-public (renew-registration
  (imo (buff 7))
  (additional-years uint)
)
  (let (
    (current-block burn-block-height)
    (vessel (unwrap! (map-get? vessels { imo: imo }) ERR-NOT-FOUND))
    (new-expiry (+ (get expiry-block vessel) (* additional-years u52560)))
  )
    (asserts! (is-eq (get owner-address vessel) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (> additional-years u0) ERR-INVALID-INPUT)
    
    (map-set vessels
      { imo: imo }
      (merge vessel { expiry-block: new-expiry })
    )
    (ok { imo: imo, new-expiry: new-expiry })
  )
)

;; Deactivate vessel registration
(define-public (deactivate-vessel (imo (buff 7)))
  (let (
    (vessel (unwrap! (map-get? vessels { imo: imo }) ERR-NOT-FOUND))
  )
    (asserts! (is-eq (get owner-address vessel) tx-sender) ERR-UNAUTHORIZED)
    
    (map-set vessels
      { imo: imo }
      (merge vessel { is-active: false })
    )
    (ok { imo: imo, status: "deactivated" })
  )
)

;; Query vessel information
(define-read-only (get-vessel-info (imo (buff 7)))
  (map-get? vessels { imo: imo })
)

;; Query vessel certification status
(define-read-only (get-certification
  (imo (buff 7))
  (cert-type (string-ascii 30))
)
  (map-get? vessel-certifications { imo: imo, cert-type: cert-type })
)

;; Query port clearance status
(define-read-only (get-port-clearance
  (imo (buff 7))
  (port-code (string-ascii 5))
)
  (map-get? port-clearances { imo: imo, port-code: port-code })
)

;; Get total number of registered vessels
(define-read-only (get-total-vessels)
  (var-get total-registered-vessels)
)
