;; Retail Supply Chain Distribution Management Contract
;; Vendor collaboration, inventory allocation, replenishment optimization, and logistics coordination

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-VENDOR-NOT-FOUND (err u101))
(define-constant ERR-PRODUCT-NOT-FOUND (err u102))
(define-constant ERR-INSUFFICIENT-INVENTORY (err u103))
(define-constant ERR-INVALID-QUANTITY (err u104))
(define-constant ERR-ORDER-NOT-FOUND (err u105))
(define-constant ERR-INVALID-STATUS (err u106))
(define-constant ERR-SHIPMENT-NOT-FOUND (err u107))

;; Contract owner
(define-constant CONTRACT-OWNER tx-sender)

;; Order status
(define-constant STATUS-PENDING u1)
(define-constant STATUS-CONFIRMED u2)
(define-constant STATUS-SHIPPED u3)
(define-constant STATUS-DELIVERED u4)
(define-constant STATUS-CANCELLED u5)

;; Vendor status
(define-constant VENDOR-ACTIVE u1)
(define-constant VENDOR-SUSPENDED u2)
(define-constant VENDOR-TERMINATED u3)

;; Product categories
(define-constant CATEGORY-ELECTRONICS u1)
(define-constant CATEGORY-CLOTHING u2)
(define-constant CATEGORY-HOME u3)
(define-constant CATEGORY-BEAUTY u4)
(define-constant CATEGORY-SPORTS u5)

;; Data variables
(define-data-var vendor-counter uint u0)
(define-data-var product-counter uint u0)
(define-data-var order-counter uint u0)
(define-data-var shipment-counter uint u0)

;; Vendor management map
(define-map vendors
  { vendor-id: uint }
  {
    vendor-name: (string-ascii 100),
    contact-person: principal,
    status: uint,
    performance-rating: uint,
    total-orders: uint,
    on-time-delivery: uint,
    quality-score: uint,
    contract-terms: (string-ascii 200),
    last-evaluation: uint
  }
)

;; Product catalog map
(define-map products
  { product-id: uint }
  {
    vendor-id: uint,
    product-name: (string-ascii 100),
    sku: (string-ascii 50),
    category: uint,
    unit-price: uint,
    current-stock: uint,
    reorder-level: uint,
    max-stock: uint,
    lead-time-days: uint,
    last-restocked: uint
  }
)

;; Purchase orders map
(define-map purchase-orders
  { order-id: uint }
  {
    vendor-id: uint,
    product-id: uint,
    quantity: uint,
    unit-price: uint,
    total-amount: uint,
    order-date: uint,
    expected-delivery: uint,
    status: uint,
    ordered-by: principal,
    notes: (string-ascii 200)
  }
)

;; Inventory allocation map
(define-map inventory-allocations
  { allocation-id: uint }
  {
    product-id: uint,
    store-location: (string-ascii 100),
    allocated-quantity: uint,
    allocated-date: uint,
    priority-level: uint,
    allocation-type: (string-ascii 50),
    status: uint
  }
)

;; Shipment tracking map
(define-map shipments
  { shipment-id: uint }
  {
    order-id: uint,
    tracking-number: (string-ascii 100),
    carrier: (string-ascii 50),
    ship-date: uint,
    estimated-arrival: uint,
    actual-arrival: (optional uint),
    status: uint,
    destination: (string-ascii 200),
    notes: (string-ascii 200)
  }
)

;; Replenishment recommendations map
(define-map replenishment-recs
  { product-id: uint }
  {
    recommended-quantity: uint,
    urgency-level: uint,
    projected-stockout: uint,
    seasonal-factor: uint,
    demand-trend: uint,
    last-updated: uint,
    auto-approved: bool
  }
)

;; Register new vendor
(define-public (register-vendor (vendor-name (string-ascii 100)) (contact-person principal) (contract-terms (string-ascii 200)))
  (let
    (
      (vendor-id (+ (var-get vendor-counter) u1))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (> (len vendor-name) u0) ERR-INVALID-STATUS)
    
    (map-set vendors
      { vendor-id: vendor-id }
      {
        vendor-name: vendor-name,
        contact-person: contact-person,
        status: VENDOR-ACTIVE,
        performance-rating: u50,
        total-orders: u0,
        on-time-delivery: u0,
        quality-score: u50,
        contract-terms: contract-terms,
        last-evaluation: stacks-block-height
      }
    )
    
    (var-set vendor-counter vendor-id)
    (ok vendor-id)
  )
)

;; Add product to catalog
(define-public (add-product (vendor-id uint) (product-name (string-ascii 100)) (sku (string-ascii 50)) (category uint) (unit-price uint) (reorder-level uint) (max-stock uint) (lead-time-days uint))
  (let
    (
      (product-id (+ (var-get product-counter) u1))
      (vendor (unwrap! (map-get? vendors { vendor-id: vendor-id }) ERR-VENDOR-NOT-FOUND))
    )
    (asserts! (or (is-eq tx-sender CONTRACT-OWNER) (is-eq tx-sender (get contact-person vendor))) ERR-NOT-AUTHORIZED)
    (asserts! (> unit-price u0) ERR-INVALID-QUANTITY)
    (asserts! (> reorder-level u0) ERR-INVALID-QUANTITY)
    
    (map-set products
      { product-id: product-id }
      {
        vendor-id: vendor-id,
        product-name: product-name,
        sku: sku,
        category: category,
        unit-price: unit-price,
        current-stock: u0,
        reorder-level: reorder-level,
        max-stock: max-stock,
        lead-time-days: lead-time-days,
        last-restocked: stacks-block-height
      }
    )
    
    (var-set product-counter product-id)
    (ok product-id)
  )
)

;; Create purchase order
(define-public (create-purchase-order (vendor-id uint) (product-id uint) (quantity uint) (notes (string-ascii 200)))
  (let
    (
      (order-id (+ (var-get order-counter) u1))
      (vendor (unwrap! (map-get? vendors { vendor-id: vendor-id }) ERR-VENDOR-NOT-FOUND))
      (product (unwrap! (map-get? products { product-id: product-id }) ERR-PRODUCT-NOT-FOUND))
      (total-amount (* quantity (get unit-price product)))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (> quantity u0) ERR-INVALID-QUANTITY)
    (asserts! (is-eq (get status vendor) VENDOR-ACTIVE) ERR-INVALID-STATUS)
    
    (map-set purchase-orders
      { order-id: order-id }
      {
        vendor-id: vendor-id,
        product-id: product-id,
        quantity: quantity,
        unit-price: (get unit-price product),
        total-amount: total-amount,
        order-date: stacks-block-height,
        expected-delivery: (+ stacks-block-height (get lead-time-days product)),
        status: STATUS-PENDING,
        ordered-by: tx-sender,
        notes: notes
      }
    )
    
    ;; Update vendor stats
    (map-set vendors
      { vendor-id: vendor-id }
      (merge vendor { total-orders: (+ (get total-orders vendor) u1) })
    )
    
    (var-set order-counter order-id)
    (ok order-id)
  )
)

;; Confirm order receipt and update inventory
(define-public (confirm-order-receipt (order-id uint) (actual-quantity uint))
  (let
    (
      (order (unwrap! (map-get? purchase-orders { order-id: order-id }) ERR-ORDER-NOT-FOUND))
      (product (unwrap! (map-get? products { product-id: (get product-id order) }) ERR-PRODUCT-NOT-FOUND))
      (vendor (unwrap! (map-get? vendors { vendor-id: (get vendor-id order) }) ERR-VENDOR-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status order) STATUS-SHIPPED) ERR-INVALID-STATUS)
    (asserts! (> actual-quantity u0) ERR-INVALID-QUANTITY)
    
    ;; Update order status
    (map-set purchase-orders
      { order-id: order-id }
      (merge order { status: STATUS-DELIVERED })
    )
    
    ;; Update product inventory
    (map-set products
      { product-id: (get product-id order) }
      (merge product {
        current-stock: (+ (get current-stock product) actual-quantity),
        last-restocked: stacks-block-height
      })
    )
    
    ;; Update vendor performance
    (let
      (
        (on-time (if (<= stacks-block-height (get expected-delivery order)) true false))
      )
      (map-set vendors
        { vendor-id: (get vendor-id order) }
        (merge vendor {
          on-time-delivery: (if on-time (+ (get on-time-delivery vendor) u1) (get on-time-delivery vendor))
        })
      )
    )
    
    (ok true)
  )
)

;; Allocate inventory to store location
(define-public (allocate-inventory (product-id uint) (store-location (string-ascii 100)) (quantity uint) (priority-level uint) (allocation-type (string-ascii 50)))
  (let
    (
      (allocation-id (+ (var-get order-counter) u1))
      (product (unwrap! (map-get? products { product-id: product-id }) ERR-PRODUCT-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (>= (get current-stock product) quantity) ERR-INSUFFICIENT-INVENTORY)
    (asserts! (> quantity u0) ERR-INVALID-QUANTITY)
    
    ;; Create allocation
    (map-set inventory-allocations
      { allocation-id: allocation-id }
      {
        product-id: product-id,
        store-location: store-location,
        allocated-quantity: quantity,
        allocated-date: stacks-block-height,
        priority-level: priority-level,
        allocation-type: allocation-type,
        status: STATUS-CONFIRMED
      }
    )
    
    ;; Update product stock
    (map-set products
      { product-id: product-id }
      (merge product { current-stock: (- (get current-stock product) quantity) })
    )
    
    (ok allocation-id)
  )
)

;; Generate replenishment recommendations
(define-public (generate-replenishment-rec (product-id uint) (seasonal-factor uint) (demand-trend uint))
  (let
    (
      (product (unwrap! (map-get? products { product-id: product-id }) ERR-PRODUCT-NOT-FOUND))
      (current-stock (get current-stock product))
      (reorder-level (get reorder-level product))
      (max-stock (get max-stock product))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    
    (let
      (
        (base-quantity (- max-stock current-stock))
        (seasonal-adjustment (/ (* base-quantity seasonal-factor) u100))
        (trend-adjustment (/ (* base-quantity demand-trend) u100))
        (recommended-quantity (+ base-quantity seasonal-adjustment trend-adjustment))
        (urgency (if (<= current-stock reorder-level) u3 (if (<= current-stock (* reorder-level u2)) u2 u1)))
        (projected-stockout (+ stacks-block-height (/ current-stock (if (> demand-trend u0) demand-trend u1))))
      )
      
      (map-set replenishment-recs
        { product-id: product-id }
        {
          recommended-quantity: recommended-quantity,
          urgency-level: urgency,
          projected-stockout: projected-stockout,
          seasonal-factor: seasonal-factor,
          demand-trend: demand-trend,
          last-updated: stacks-block-height,
          auto-approved: (>= urgency u3)
        }
      )
      
      (ok recommended-quantity)
    )
  )
)

;; Create shipment record
(define-public (create-shipment (order-id uint) (tracking-number (string-ascii 100)) (carrier (string-ascii 50)) (estimated-arrival uint) (destination (string-ascii 200)))
  (let
    (
      (shipment-id (+ (var-get shipment-counter) u1))
      (order (unwrap! (map-get? purchase-orders { order-id: order-id }) ERR-ORDER-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status order) STATUS-CONFIRMED) ERR-INVALID-STATUS)
    (asserts! (> estimated-arrival stacks-block-height) ERR-INVALID-STATUS)
    
    (map-set shipments
      { shipment-id: shipment-id }
      {
        order-id: order-id,
        tracking-number: tracking-number,
        carrier: carrier,
        ship-date: stacks-block-height,
        estimated-arrival: estimated-arrival,
        actual-arrival: none,
        status: STATUS-SHIPPED,
        destination: destination,
        notes: ""
      }
    )
    
    ;; Update order status
    (map-set purchase-orders
      { order-id: order-id }
      (merge order { status: STATUS-SHIPPED })
    )
    
    (var-set shipment-counter shipment-id)
    (ok shipment-id)
  )
)

;; Update vendor performance rating
(define-public (update-vendor-rating (vendor-id uint) (performance-rating uint) (quality-score uint))
  (let
    (
      (vendor (unwrap! (map-get? vendors { vendor-id: vendor-id }) ERR-VENDOR-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (<= performance-rating u100) ERR-INVALID-STATUS)
    (asserts! (<= quality-score u100) ERR-INVALID-STATUS)
    
    (map-set vendors
      { vendor-id: vendor-id }
      (merge vendor {
        performance-rating: performance-rating,
        quality-score: quality-score,
        last-evaluation: stacks-block-height
      })
    )
    
    (ok true)
  )
)

;; Get vendor details
(define-read-only (get-vendor (vendor-id uint))
  (map-get? vendors { vendor-id: vendor-id })
)

;; Get product details
(define-read-only (get-product (product-id uint))
  (map-get? products { product-id: product-id })
)

;; Get purchase order
(define-read-only (get-purchase-order (order-id uint))
  (map-get? purchase-orders { order-id: order-id })
)

;; Get inventory allocation
(define-read-only (get-allocation (allocation-id uint))
  (map-get? inventory-allocations { allocation-id: allocation-id })
)

;; Get shipment details
(define-read-only (get-shipment (shipment-id uint))
  (map-get? shipments { shipment-id: shipment-id })
)

;; Get replenishment recommendation
(define-read-only (get-replenishment-rec (product-id uint))
  (map-get? replenishment-recs { product-id: product-id })
)

;; Get vendor count
(define-read-only (get-vendor-count)
  (var-get vendor-counter)
)

;; Get product count
(define-read-only (get-product-count)
  (var-get product-counter)
)

;; Get order count
(define-read-only (get-order-count)
  (var-get order-counter)
)
