;; Agricultural Legal Services Contract

(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_TRANSACTION_NOT_FOUND (err u101))
(define-constant ERR_WATER_RIGHT_NOT_FOUND (err u102))
(define-constant ERR_ESTATE_PLAN_NOT_FOUND (err u103))
(define-constant ERR_INVALID_STATUS (err u104))

(define-data-var next-transaction-id uint u1)
(define-data-var next-water-right-id uint u1)
(define-data-var next-estate-plan-id uint u1)

(define-map land-transactions
  uint
  {
    seller: principal,
    buyer: principal,
    property-description: (string-ascii 300),
    purchase-price: uint,
    acreage: uint,
    transaction-type: (string-ascii 50),
    legal-counsel: principal,
    contract-date: uint,
    closing-date: (optional uint),
    status: (string-ascii 20),
    title-clear: bool
  }
)

(define-map water-rights
  uint
  {
    owner: principal,
    water-source: (string-ascii 200),
    allocation-amount: uint,
    priority-date: uint,
    usage-type: (string-ascii 50),
    geographical-bounds: (string-ascii 300),
    regulatory-status: (string-ascii 30),
    legal-representative: principal,
    documentation-date: uint
  }
)

(define-map estate-plans
  uint
  {
    client: principal,
    plan-type: (string-ascii 50),
    beneficiaries: (list 10 principal),
    asset-description: (string-ascii 500),
    succession-plan: (string-ascii 400),
    tax-strategy: (string-ascii 300),
    created-by: principal,
    creation-date: uint,
    last-updated: uint,
    execution-status: (string-ascii 20)
  }
)

(define-map regulatory-compliance
  {client: principal, regulation-type: (string-ascii 50)}
  {
    compliance-status: bool,
    last-audit-date: uint,
    next-review-date: uint,
    violations: uint,
    corrective-actions: (string-ascii 400),
    legal-advisor: principal
  }
)

(define-map authorized-attorneys principal bool)

(define-public (add-attorney (attorney principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (ok (map-set authorized-attorneys attorney true))
  )
)

(define-public (initiate-land-transaction
  (buyer principal)
  (property-description (string-ascii 300))
  (purchase-price uint)
  (acreage uint)
  (transaction-type (string-ascii 50))
  (closing-date (optional uint))
)
  (begin
    (asserts! (default-to false (map-get? authorized-attorneys tx-sender)) ERR_NOT_AUTHORIZED)
    (let ((transaction-id (var-get next-transaction-id)))
      (map-set land-transactions transaction-id {
        seller: tx-sender,
        buyer: buyer,
        property-description: property-description,
        purchase-price: purchase-price,
        acreage: acreage,
        transaction-type: transaction-type,
        legal-counsel: tx-sender,
        contract-date: stacks-block-height,
        closing-date: closing-date,
        status: "PENDING",
        title-clear: false
      })
      (var-set next-transaction-id (+ transaction-id u1))
      (ok transaction-id)
    )
  )
)

(define-public (document-water-rights
  (water-source (string-ascii 200))
  (allocation-amount uint)
  (priority-date uint)
  (usage-type (string-ascii 50))
  (geographical-bounds (string-ascii 300))
  (regulatory-status (string-ascii 30))
)
  (begin
    (asserts! (default-to false (map-get? authorized-attorneys tx-sender)) ERR_NOT_AUTHORIZED)
    (let ((water-right-id (var-get next-water-right-id)))
      (map-set water-rights water-right-id {
        owner: tx-sender,
        water-source: water-source,
        allocation-amount: allocation-amount,
        priority-date: priority-date,
        usage-type: usage-type,
        geographical-bounds: geographical-bounds,
        regulatory-status: regulatory-status,
        legal-representative: tx-sender,
        documentation-date: stacks-block-height
      })
      (var-set next-water-right-id (+ water-right-id u1))
      (ok water-right-id)
    )
  )
)

(define-public (create-estate-plan
  (client principal)
  (plan-type (string-ascii 50))
  (beneficiaries (list 10 principal))
  (asset-description (string-ascii 500))
  (succession-plan (string-ascii 400))
  (tax-strategy (string-ascii 300))
)
  (begin
    (asserts! (default-to false (map-get? authorized-attorneys tx-sender)) ERR_NOT_AUTHORIZED)
    (let ((estate-plan-id (var-get next-estate-plan-id)))
      (map-set estate-plans estate-plan-id {
        client: client,
        plan-type: plan-type,
        beneficiaries: beneficiaries,
        asset-description: asset-description,
        succession-plan: succession-plan,
        tax-strategy: tax-strategy,
        created-by: tx-sender,
        creation-date: stacks-block-height,
        last-updated: stacks-block-height,
        execution-status: "ACTIVE"
      })
      (var-set next-estate-plan-id (+ estate-plan-id u1))
      (ok estate-plan-id)
    )
  )
)

(define-public (update-compliance-status
  (client principal)
  (regulation-type (string-ascii 50))
  (compliance-status bool)
  (next-review-date uint)
  (violations uint)
  (corrective-actions (string-ascii 400))
)
  (begin
    (asserts! (default-to false (map-get? authorized-attorneys tx-sender)) ERR_NOT_AUTHORIZED)
    (ok (map-set regulatory-compliance {client: client, regulation-type: regulation-type} {
      compliance-status: compliance-status,
      last-audit-date: stacks-block-height,
      next-review-date: next-review-date,
      violations: violations,
      corrective-actions: corrective-actions,
      legal-advisor: tx-sender
    }))
  )
)

(define-public (update-transaction-status
  (transaction-id uint)
  (new-status (string-ascii 20))
  (title-clear bool)
)
  (let ((transaction-data (unwrap! (map-get? land-transactions transaction-id) ERR_TRANSACTION_NOT_FOUND)))
    (asserts! (is-eq tx-sender (get legal-counsel transaction-data)) ERR_NOT_AUTHORIZED)
    (ok (map-set land-transactions transaction-id
      (merge transaction-data {
        status: new-status,
        title-clear: title-clear
      })
    ))
  )
)

(define-read-only (get-transaction-details (transaction-id uint))
  (map-get? land-transactions transaction-id)
)

(define-read-only (get-water-rights-info (water-right-id uint))
  (map-get? water-rights water-right-id)
)

(define-read-only (get-estate-plan (estate-plan-id uint))
  (map-get? estate-plans estate-plan-id)
)

(define-read-only (get-compliance-status (client principal) (regulation-type (string-ascii 50)))
  (map-get? regulatory-compliance {client: client, regulation-type: regulation-type})
)

(define-read-only (is-authorized-attorney (attorney principal))
  (default-to false (map-get? authorized-attorneys attorney))
)
