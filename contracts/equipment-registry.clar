;; EquipNet Equipment Registry Contract
;; Manages equipment tokenization, ownership, and asset lifecycle

;; =============================================================================
;; CONSTANTS
;; =============================================================================

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-EQUIPMENT-EXISTS (err u101))
(define-constant ERR-EQUIPMENT-NOT-FOUND (err u102))
(define-constant ERR-INVALID-PRICE (err u103))
(define-constant ERR-INVALID-DEPRECIATION-RATE (err u104))
(define-constant ERR-NOT-OWNER (err u105))
(define-constant ERR-EQUIPMENT-NOT-AVAILABLE (err u106))
(define-constant ERR-INVALID-STATUS (err u107))
(define-constant ERR-TRANSFER-FAILED (err u108))
(define-constant ERR-INVALID-VALUATION (err u109))
(define-constant ERR-SERIAL-NUMBER-EXISTS (err u110))

;; Equipment status constants
(define-constant STATUS-AVAILABLE u1)
(define-constant STATUS-IN-USE u2)
(define-constant STATUS-MAINTENANCE u3)
(define-constant STATUS-FINANCED u4)
(define-constant STATUS-RETIRED u5)

;; Depreciation calculation constants
(define-constant DEPRECIATION-SCALE u10000) ;; For percentage calculations
(define-constant MONTHS-PER-YEAR u12)
(define-constant MAX-DEPRECIATION-RATE u5000) ;; 50% per year max

;; Contract owner
(define-constant CONTRACT-OWNER tx-sender)

;; =============================================================================
;; DATA MAPS AND VARIABLES
;; =============================================================================

;; Equipment counter for unique IDs
(define-data-var equipment-id-counter uint u0)

;; Equipment registry
(define-map equipment
  { equipment-id: uint }
  {
    token-symbol: (string-ascii 12),
    name: (string-ascii 100),
    category: (string-ascii 50),
    manufacturer: (string-ascii 50),
    model: (string-ascii 50),
    serial-number: (string-ascii 100),
    purchase-price: uint,
    current-value: uint,
    owner: principal,
    location: (string-ascii 200),
    acquisition-date: uint,
    depreciation-rate: uint,
    insurance-value: uint,
    status: uint,
    last-valuation-date: uint,
    total-revenue: uint,
    maintenance-cost: uint,
    utilization-hours: uint
  }
)

;; Serial number to equipment ID mapping (prevents duplicates)
(define-map serial-number-registry
  { serial-number: (string-ascii 100) }
  { equipment-id: uint }
)

;; Equipment ownership history for audit trail
(define-map ownership-history
  { equipment-id: uint, transfer-id: uint }
  {
    from-owner: principal,
    to-owner: principal,
    transfer-date: uint,
    transfer-price: uint,
    transfer-reason: (string-ascii 100)
  }
)

;; Transfer counter for unique transfer IDs
(define-data-var transfer-id-counter uint u0)

;; Equipment administrators
(define-map equipment-admins
  { principal: principal }
  { authorized: bool, granted-by: principal, granted-at: uint }
)

;; Equipment valuators (authorized to update valuations)
(define-map equipment-valuators
  { principal: principal }
  { authorized: bool, granted-by: principal, granted-at: uint }
)

;; Owner to equipment count mapping
(define-map owner-equipment-count
  { owner: principal }
  { count: uint }
)

;; Equipment utilization tracking
(define-map utilization-records
  { equipment-id: uint, period: uint }
  {
    hours-used: uint,
    revenue-generated: uint,
    maintenance-performed: bool,
    efficiency-rating: uint
  }
)

;; =============================================================================
;; PRIVATE FUNCTIONS
;; =============================================================================

;; Check if caller is contract owner
(define-private (is-contract-owner)
  (is-eq tx-sender CONTRACT-OWNER)
)

;; Check if caller is equipment admin
(define-private (is-equipment-admin (caller principal))
  (default-to false 
    (get authorized (map-get? equipment-admins { principal: caller }))
  )
)

;; Check if caller is equipment valuator
(define-private (is-equipment-valuator (caller principal))
  (default-to false 
    (get authorized (map-get? equipment-valuators { principal: caller }))
  )
)

;; Calculate depreciated value based on age and depreciation rate
(define-private (calculate-depreciated-value 
  (purchase-price uint) 
  (acquisition-date uint) 
  (depreciation-rate uint)
)
  (let
    (
      (months-owned (/ (- stacks-block-height acquisition-date) u144)) ;; Assuming ~144 blocks per day, ~30 days per month
      (years-owned (/ months-owned MONTHS-PER-YEAR))
      (total-depreciation (/ (* purchase-price depreciation-rate years-owned) DEPRECIATION-SCALE))
    )
    (if (> total-depreciation purchase-price)
      u0
      (- purchase-price total-depreciation)
    )
  )
)

;; Update owner equipment count
(define-private (update-owner-count (owner principal) (change int))
  (let
    (
      (current-count (default-to u0 (get count (map-get? owner-equipment-count { owner: owner }))))
      (new-count (if (> change 0) 
                   (+ current-count (to-uint change))
                   (if (>= current-count (to-uint (- 0 change)))
                     (- current-count (to-uint (- 0 change)))
                     u0)))
    )
    (map-set owner-equipment-count
      { owner: owner }
      { count: new-count }
    )
  )
)

;; Record ownership transfer
(define-private (record-transfer 
  (equipment-id uint) 
  (from-owner principal) 
  (to-owner principal) 
  (price uint) 
  (reason (string-ascii 100))
)
  (let
    (
      (new-transfer-id (+ (var-get transfer-id-counter) u1))
    )
    (begin
      (map-set ownership-history
        { equipment-id: equipment-id, transfer-id: new-transfer-id }
        {
          from-owner: from-owner,
          to-owner: to-owner,
          transfer-date: stacks-block-height,
          transfer-price: price,
          transfer-reason: reason
        }
      )
      (var-set transfer-id-counter new-transfer-id)
      true
    )
  )
)

;; =============================================================================
;; READ-ONLY FUNCTIONS
;; =============================================================================

;; Get equipment by ID
(define-read-only (get-equipment (equipment-id uint))
  (map-get? equipment { equipment-id: equipment-id })
)

;; Get equipment ID by serial number
(define-read-only (get-equipment-by-serial (serial-number (string-ascii 100)))
  (match (map-get? serial-number-registry { serial-number: serial-number })
    registry-entry (map-get? equipment { equipment-id: (get equipment-id registry-entry) })
    none
  )
)

;; Check if serial number exists
(define-read-only (serial-number-exists (serial-number (string-ascii 100)))
  (is-some (map-get? serial-number-registry { serial-number: serial-number }))
)

;; Get current equipment count
(define-read-only (get-equipment-count)
  (var-get equipment-id-counter)
)

;; Get equipment current value with depreciation
(define-read-only (get-current-value (equipment-id uint))
  (match (map-get? equipment { equipment-id: equipment-id })
    equip-data (calculate-depreciated-value 
                 (get purchase-price equip-data)
                 (get acquisition-date equip-data)
                 (get depreciation-rate equip-data))
    u0
  )
)

;; Check if equipment is available for financing
(define-read-only (is-equipment-available (equipment-id uint))
  (match (map-get? equipment { equipment-id: equipment-id })
    equip-data (is-eq (get status equip-data) STATUS-AVAILABLE)
    false
  )
)

;; Get owner's equipment count
(define-read-only (get-owner-equipment-count (owner principal))
  (default-to u0 (get count (map-get? owner-equipment-count { owner: owner })))
)

;; Get ownership transfer history
(define-read-only (get-transfer-history (equipment-id uint) (transfer-id uint))
  (map-get? ownership-history { equipment-id: equipment-id, transfer-id: transfer-id })
)

;; Get equipment utilization data
(define-read-only (get-utilization-record (equipment-id uint) (period uint))
  (map-get? utilization-records { equipment-id: equipment-id, period: period })
)

;; Check authorization status
(define-read-only (is-authorized-admin (principal principal))
  (or (is-eq principal CONTRACT-OWNER) (is-equipment-admin principal))
)

;; =============================================================================
;; PUBLIC FUNCTIONS
;; =============================================================================

;; Initialize contract with first admin
(define-public (initialize)
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (map-set equipment-admins 
      { principal: CONTRACT-OWNER }
      { 
        authorized: true, 
        granted-by: CONTRACT-OWNER, 
        granted-at: stacks-block-height 
      }
    )
    (ok true)
  )
)

;; Add equipment administrator
(define-public (add-equipment-admin (new-admin principal))
  (begin
    (asserts! (or (is-contract-owner) (is-equipment-admin tx-sender)) ERR-NOT-AUTHORIZED)
    (map-set equipment-admins 
      { principal: new-admin }
      {
        authorized: true,
        granted-by: tx-sender,
        granted-at: stacks-block-height
      }
    )
    (ok true)
  )
)

;; Add equipment valuator
(define-public (add-equipment-valuator (valuator principal))
  (begin
    (asserts! (or (is-contract-owner) (is-equipment-admin tx-sender)) ERR-NOT-AUTHORIZED)
    (map-set equipment-valuators 
      { principal: valuator }
      {
        authorized: true,
        granted-by: tx-sender,
        granted-at: stacks-block-height
      }
    )
    (ok true)
  )
)

;; Register new equipment
(define-public (register-equipment
  (token-symbol (string-ascii 12))
  (name (string-ascii 100))
  (category (string-ascii 50))
  (manufacturer (string-ascii 50))
  (model (string-ascii 50))
  (serial-number (string-ascii 100))
  (purchase-price uint)
  (location (string-ascii 200))
  (depreciation-rate uint)
  (insurance-value uint)
)
  (let
    (
      (new-equipment-id (+ (var-get equipment-id-counter) u1))
    )
    (begin
      ;; Validate inputs
      (asserts! (> purchase-price u0) ERR-INVALID-PRICE)
      (asserts! (<= depreciation-rate MAX-DEPRECIATION-RATE) ERR-INVALID-DEPRECIATION-RATE)
      (asserts! (not (serial-number-exists serial-number)) ERR-SERIAL-NUMBER-EXISTS)
      
      ;; Register equipment
      (map-set equipment
        { equipment-id: new-equipment-id }
        {
          token-symbol: token-symbol,
          name: name,
          category: category,
          manufacturer: manufacturer,
          model: model,
          serial-number: serial-number,
          purchase-price: purchase-price,
          current-value: purchase-price,
          owner: tx-sender,
          location: location,
          acquisition-date: stacks-block-height,
          depreciation-rate: depreciation-rate,
          insurance-value: insurance-value,
          status: STATUS-AVAILABLE,
          last-valuation-date: stacks-block-height,
          total-revenue: u0,
          maintenance-cost: u0,
          utilization-hours: u0
        }
      )
      
      ;; Register serial number
      (map-set serial-number-registry
        { serial-number: serial-number }
        { equipment-id: new-equipment-id }
      )
      
      ;; Update owner count
      (update-owner-count tx-sender 1)
      
      ;; Update counter
      (var-set equipment-id-counter new-equipment-id)
      
      (ok new-equipment-id)
    )
  )
)

;; Transfer equipment ownership
(define-public (transfer-equipment 
  (equipment-id uint) 
  (new-owner principal) 
  (transfer-price uint)
  (reason (string-ascii 100))
)
  (let
    (
      (equip-data (unwrap! (map-get? equipment { equipment-id: equipment-id }) ERR-EQUIPMENT-NOT-FOUND))
    )
    (begin
      ;; Check authorization
      (asserts! (is-eq tx-sender (get owner equip-data)) ERR-NOT-OWNER)
      (asserts! (is-eq (get status equip-data) STATUS-AVAILABLE) ERR-EQUIPMENT-NOT-AVAILABLE)
      
      ;; Record transfer
      (record-transfer equipment-id (get owner equip-data) new-owner transfer-price reason)
      
      ;; Update equipment ownership
      (map-set equipment
        { equipment-id: equipment-id }
        (merge equip-data {
          owner: new-owner,
          current-value: transfer-price,
          last-valuation-date: stacks-block-height
        })
      )
      
      ;; Update owner counts
      (update-owner-count (get owner equip-data) -1)
      (update-owner-count new-owner 1)
      
      (ok true)
    )
  )
)

;; Update equipment status
(define-public (update-equipment-status (equipment-id uint) (new-status uint))
  (let
    (
      (equip-data (unwrap! (map-get? equipment { equipment-id: equipment-id }) ERR-EQUIPMENT-NOT-FOUND))
    )
    (begin
      ;; Check authorization (owner or admin)
      (asserts! 
        (or 
          (is-eq tx-sender (get owner equip-data))
          (is-equipment-admin tx-sender)
        ) 
        ERR-NOT-AUTHORIZED
      )
      
      ;; Validate status
      (asserts! 
        (or 
          (is-eq new-status STATUS-AVAILABLE)
          (is-eq new-status STATUS-IN-USE)
          (is-eq new-status STATUS-MAINTENANCE)
          (is-eq new-status STATUS-FINANCED)
          (is-eq new-status STATUS-RETIRED)
        )
        ERR-INVALID-STATUS
      )
      
      ;; Update status
      (map-set equipment
        { equipment-id: equipment-id }
        (merge equip-data { status: new-status })
      )
      
      (ok true)
    )
  )
)

;; Update equipment valuation
(define-public (update-valuation (equipment-id uint) (new-value uint))
  (let
    (
      (equip-data (unwrap! (map-get? equipment { equipment-id: equipment-id }) ERR-EQUIPMENT-NOT-FOUND))
    )
    (begin
      ;; Check authorization (owner, admin, or valuator)
      (asserts! 
        (or 
          (is-eq tx-sender (get owner equip-data))
          (is-equipment-admin tx-sender)
          (is-equipment-valuator tx-sender)
        ) 
        ERR-NOT-AUTHORIZED
      )
      
      (asserts! (> new-value u0) ERR-INVALID-VALUATION)
      
      ;; Update valuation
      (map-set equipment
        { equipment-id: equipment-id }
        (merge equip-data {
          current-value: new-value,
          last-valuation-date: stacks-block-height
        })
      )
      
      (ok true)
    )
  )
)

;; Record equipment utilization
(define-public (record-utilization 
  (equipment-id uint) 
  (period uint) 
  (hours-used uint) 
  (revenue-generated uint)
  (maintenance-performed bool)
  (efficiency-rating uint)
)
  (let
    (
      (equip-data (unwrap! (map-get? equipment { equipment-id: equipment-id }) ERR-EQUIPMENT-NOT-FOUND))
    )
    (begin
      ;; Check authorization
      (asserts! 
        (or 
          (is-eq tx-sender (get owner equip-data))
          (is-equipment-admin tx-sender)
        ) 
        ERR-NOT-AUTHORIZED
      )
      
      ;; Record utilization data
      (map-set utilization-records
        { equipment-id: equipment-id, period: period }
        {
          hours-used: hours-used,
          revenue-generated: revenue-generated,
          maintenance-performed: maintenance-performed,
          efficiency-rating: efficiency-rating
        }
      )
      
      ;; Update equipment totals
      (map-set equipment
        { equipment-id: equipment-id }
        (merge equip-data {
          total-revenue: (+ (get total-revenue equip-data) revenue-generated),
          utilization-hours: (+ (get utilization-hours equip-data) hours-used)
        })
      )
      
      (ok true)
    )
  )
)

