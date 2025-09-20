;; Public Facility Asset Management System
;; Manages condition assessment, work orders, contractor coordination, and budget tracking

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-INVALID-ASSET (err u101))
(define-constant ERR-NOT-FOUND (err u102))
(define-constant ERR-INSUFFICIENT-BUDGET (err u103))
(define-constant ERR-INVALID-STATUS (err u104))
(define-constant ERR-ALREADY-ASSIGNED (err u105))

;; Data variables
(define-data-var facility-manager principal tx-sender)
(define-data-var next-asset-id uint u1)
(define-data-var next-work-order-id uint u1)
(define-data-var total-budget uint u10000000000) ;; 10,000 STX initial budget

;; Asset condition levels
(define-constant CONDITION-EXCELLENT u5)
(define-constant CONDITION-GOOD u4)
(define-constant CONDITION-FAIR u3)
(define-constant CONDITION-POOR u2)
(define-constant CONDITION-CRITICAL u1)

;; Work order statuses
(define-constant STATUS-PENDING u0)
(define-constant STATUS-ASSIGNED u1)
(define-constant STATUS-IN-PROGRESS u2)
(define-constant STATUS-COMPLETED u3)
(define-constant STATUS-CANCELLED u4)

;; Priority levels
(define-constant PRIORITY-LOW u1)
(define-constant PRIORITY-MEDIUM u2)
(define-constant PRIORITY-HIGH u3)
(define-constant PRIORITY-EMERGENCY u4)

;; Data maps
(define-map facility-assets
  { asset-id: uint }
  {
    asset-name: (string-ascii 100),
    asset-type: (string-ascii 50),
    location: (string-ascii 200),
    installation-date: uint,
    last-inspection: uint,
    condition-level: uint,
    maintenance-cost: uint,
    responsible-dept: (string-ascii 50)
  }
)

(define-map work-orders
  { work-order-id: uint }
  {
    asset-id: uint,
    description: (string-ascii 300),
    work-type: (string-ascii 50),
    priority: uint,
    estimated-cost: uint,
    status: uint,
    created-at: uint,
    assigned-contractor: (optional principal),
    completion-date: (optional uint)
  }
)

(define-map authorized-contractors
  { contractor: principal }
  {
    company-name: (string-ascii 100),
    specialties: (string-ascii 200),
    rating: uint,
    active: bool
  }
)

(define-map inspection-reports
  { report-id: uint }
  {
    asset-id: uint,
    inspector: principal,
    inspection-date: uint,
    condition-rating: uint,
    findings: (string-ascii 500),
    recommendations: (string-ascii 300)
  }
)

(define-map budget-allocations
  { department: (string-ascii 50) }
  {
    allocated-amount: uint,
    spent-amount: uint,
    fiscal-year: uint
  }
)

(define-map contractor-assignments
  { contractor: principal }
  { active-work-orders: (list 20 uint) }
)

;; Public functions
(define-public (register-asset (asset-name (string-ascii 100)) (asset-type (string-ascii 50)) (location (string-ascii 200)) (responsible-dept (string-ascii 50)))
  (let
    (
      (asset-id (var-get next-asset-id))
    )
    (asserts! (is-eq tx-sender (var-get facility-manager)) ERR-NOT-AUTHORIZED)
    (asserts! (> (len asset-name) u0) ERR-INVALID-ASSET)
    (asserts! (> (len location) u0) ERR-INVALID-ASSET)
    
    ;; Register new asset
    (map-set facility-assets
      { asset-id: asset-id }
      {
        asset-name: asset-name,
        asset-type: asset-type,
        location: location,
        installation-date: stacks-block-height,
        last-inspection: stacks-block-height,
        condition-level: CONDITION-GOOD,
        maintenance-cost: u0,
        responsible-dept: responsible-dept
      }
    )
    
    ;; Increment asset ID
    (var-set next-asset-id (+ asset-id u1))
    
    (ok asset-id)
  )
)

(define-public (create-work-order (asset-id uint) (description (string-ascii 300)) (work-type (string-ascii 50)) (priority uint) (estimated-cost uint))
  (let
    (
      (work-order-id (var-get next-work-order-id))
      (asset (unwrap! (map-get? facility-assets { asset-id: asset-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-authorized-staff tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (<= priority PRIORITY-EMERGENCY) ERR-INVALID-ASSET)
    (asserts! (>= priority PRIORITY-LOW) ERR-INVALID-ASSET)
    (asserts! (> (len description) u0) ERR-INVALID-ASSET)
    
    ;; Create work order
    (map-set work-orders
      { work-order-id: work-order-id }
      {
        asset-id: asset-id,
        description: description,
        work-type: work-type,
        priority: priority,
        estimated-cost: estimated-cost,
        status: STATUS-PENDING,
        created-at: stacks-block-height,
        assigned-contractor: none,
        completion-date: none
      }
    )
    
    ;; Increment work order ID
    (var-set next-work-order-id (+ work-order-id u1))
    
    (ok work-order-id)
  )
)

(define-public (assign-contractor (work-order-id uint) (contractor principal))
  (let
    (
      (work-order (unwrap! (map-get? work-orders { work-order-id: work-order-id }) ERR-NOT-FOUND))
      (contractor-info (unwrap! (map-get? authorized-contractors { contractor: contractor }) ERR-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (var-get facility-manager)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status work-order) STATUS-PENDING) ERR-INVALID-STATUS)
    (asserts! (get active contractor-info) ERR-NOT-AUTHORIZED)
    
    ;; Check budget availability
    (asserts! (>= (var-get total-budget) (get estimated-cost work-order)) ERR-INSUFFICIENT-BUDGET)
    
    ;; Update work order with contractor assignment
    (map-set work-orders
      { work-order-id: work-order-id }
      (merge work-order {
        status: STATUS-ASSIGNED,
        assigned-contractor: (some contractor)
      })
    )
    
    ;; Update contractor assignments
    (let
      (
        (current-assignments (default-to (list) (get active-work-orders (map-get? contractor-assignments { contractor: contractor }))))
        (updated-assignments (unwrap! (as-max-len? (append current-assignments work-order-id) u20) ERR-ALREADY-ASSIGNED))
      )
      (map-set contractor-assignments { contractor: contractor } { active-work-orders: updated-assignments })
    )
    
    (ok true)
  )
)

(define-public (update-work-order-status (work-order-id uint) (new-status uint))
  (let
    (
      (work-order (unwrap! (map-get? work-orders { work-order-id: work-order-id }) ERR-NOT-FOUND))
    )
    (asserts! (or (is-eq tx-sender (var-get facility-manager)) 
                  (is-eq (some tx-sender) (get assigned-contractor work-order))) ERR-NOT-AUTHORIZED)
    (asserts! (<= new-status STATUS-CANCELLED) ERR-INVALID-STATUS)
    
    ;; Update work order status
    (map-set work-orders
      { work-order-id: work-order-id }
      (merge work-order {
        status: new-status,
        completion-date: (if (is-eq new-status STATUS-COMPLETED) (some stacks-block-height) (get completion-date work-order))
      })
    )
    
    ;; If completed, deduct from budget
    (if (is-eq new-status STATUS-COMPLETED)
      (var-set total-budget (- (var-get total-budget) (get estimated-cost work-order)))
      true
    )
    
    (ok true)
  )
)

(define-public (conduct-inspection (asset-id uint) (condition-rating uint) (findings (string-ascii 500)) (recommendations (string-ascii 300)))
  (let
    (
      (asset (unwrap! (map-get? facility-assets { asset-id: asset-id }) ERR-NOT-FOUND))
      (report-id asset-id) ;; Use asset ID as report ID for simplicity
    )
    (asserts! (is-authorized-staff tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (<= condition-rating CONDITION-EXCELLENT) ERR-INVALID-ASSET)
    (asserts! (>= condition-rating CONDITION-CRITICAL) ERR-INVALID-ASSET)
    
    ;; Create inspection report
    (map-set inspection-reports
      { report-id: report-id }
      {
        asset-id: asset-id,
        inspector: tx-sender,
        inspection-date: stacks-block-height,
        condition-rating: condition-rating,
        findings: findings,
        recommendations: recommendations
      }
    )
    
    ;; Update asset condition
    (map-set facility-assets
      { asset-id: asset-id }
      (merge asset {
        last-inspection: stacks-block-height,
        condition-level: condition-rating
      })
    )
    
    (ok report-id)
  )
)

(define-public (register-contractor (contractor principal) (company-name (string-ascii 100)) (specialties (string-ascii 200)))
  (begin
    (asserts! (is-eq tx-sender (var-get facility-manager)) ERR-NOT-AUTHORIZED)
    (asserts! (> (len company-name) u0) ERR-INVALID-ASSET)
    
    (map-set authorized-contractors
      { contractor: contractor }
      {
        company-name: company-name,
        specialties: specialties,
        rating: u3, ;; Default rating
        active: true
      }
    )
    
    (ok true)
  )
)

(define-public (allocate-budget (department (string-ascii 50)) (amount uint) (fiscal-year uint))
  (begin
    (asserts! (is-eq tx-sender (var-get facility-manager)) ERR-NOT-AUTHORIZED)
    (asserts! (> amount u0) ERR-INVALID-ASSET)
    
    (map-set budget-allocations
      { department: department }
      {
        allocated-amount: amount,
        spent-amount: u0,
        fiscal-year: fiscal-year
      }
    )
    
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-asset (asset-id uint))
  (map-get? facility-assets { asset-id: asset-id })
)

(define-read-only (get-work-order (work-order-id uint))
  (map-get? work-orders { work-order-id: work-order-id })
)

(define-read-only (get-inspection-report (report-id uint))
  (map-get? inspection-reports { report-id: report-id })
)

(define-read-only (get-contractor-info (contractor principal))
  (map-get? authorized-contractors { contractor: contractor })
)

(define-read-only (get-budget-allocation (department (string-ascii 50)))
  (map-get? budget-allocations { department: department })
)

(define-read-only (get-contractor-assignments (contractor principal))
  (map-get? contractor-assignments { contractor: contractor })
)

(define-read-only (get-total-budget)
  (var-get total-budget)
)

(define-read-only (is-authorized-staff (user principal))
  (or (is-eq user (var-get facility-manager)) 
      (is-some (map-get? authorized-contractors { contractor: user })))
)

(define-read-only (needs-maintenance (asset-id uint))
  (match (map-get? facility-assets { asset-id: asset-id })
    some-asset (<= (get condition-level some-asset) CONDITION-FAIR)
    false
  )
)
