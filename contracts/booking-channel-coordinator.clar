;; title: booking-channel-coordinator
;; version: 1.0.0
;; summary: Coordinate hotel bookings across distribution channels
;; description: Manage inventory allocation, track channel performance, optimize channel mix, and ensure rate parity

;; constants
(define-constant ERR-NOT-AUTHORIZED (err u200))
(define-constant ERR-INVALID-CHANNEL (err u201))
(define-constant ERR-CHANNEL-NOT-FOUND (err u202))
(define-constant ERR-INSUFFICIENT-INVENTORY (err u203))
(define-constant ERR-INVALID-ALLOCATION (err u204))
(define-constant ERR-RATE-PARITY-VIOLATION (err u205))
(define-constant ERR-INVALID-COMMISSION (err u206))
(define-constant ERR-BOOKING-NOT-FOUND (err u207))
(define-constant ERR-INVALID-DATE-RANGE (err u208))
(define-constant ERR-CHANNEL-INACTIVE (err u209))

(define-constant CONTRACT-OWNER tx-sender)
(define-constant MAX-COMMISSION-RATE u5000) ;; 50% maximum commission
(define-constant MIN-COMMISSION-RATE u100)  ;; 1% minimum commission
(define-constant MAX-ALLOCATION-PERCENTAGE u100) ;; 100% max allocation
(define-constant RATE-PARITY-TOLERANCE u500) ;; 5% rate parity tolerance

;; data vars
(define-data-var total-channels uint u0)
(define-data-var total-bookings uint u0)
(define-data-var total-commission-paid uint u0)
(define-data-var average-conversion-rate uint u0)
(define-data-var best-performing-channel uint u0)

;; data maps
;; Channel registration and configuration
(define-map booking-channels
  { channel-id: uint }
  {
    name: (string-ascii 50),
    channel-type: (string-ascii 20), ;; OTA, GDS, Direct, Corporate
    commission-rate: uint,
    is-active: bool,
    priority-score: uint,
    contact-info: (string-ascii 100),
    registration-date: uint
  }
)

;; Inventory allocation per channel and room type
(define-map inventory-allocation
  { channel-id: uint, room-type-id: uint, date: uint }
  {
    allocated-rooms: uint,
    booked-rooms: uint,
    remaining-rooms: uint,
    allocation-percentage: uint,
    last-updated: uint
  }
)

;; Rate parity tracking across channels
(define-map rate-parity
  { channel-id: uint, room-type-id: uint, date: uint }
  {
    published-rate: uint,
    base-rate: uint,
    rate-difference: uint,
    is-compliant: bool,
    last-checked: uint
  }
)

;; Booking records with channel attribution
(define-map channel-bookings
  { booking-id: uint }
  {
    channel-id: uint,
    room-type-id: uint,
    booking-date: uint,
    check-in-date: uint,
    check-out-date: uint,
    room-rate: uint,
    commission-amount: uint,
    guest-count: uint,
    booking-status: (string-ascii 20)
  }
)

;; Channel performance metrics
(define-map channel-performance
  { channel-id: uint, period: uint }
  {
    total-bookings: uint,
    total-revenue: uint,
    conversion-rate: uint,
    average-booking-value: uint,
    commission-paid: uint,
    roi-score: uint,
    performance-rank: uint
  }
)

;; Inventory distribution rules
(define-map distribution-rules
  { room-type-id: uint }
  {
    total-inventory: uint,
    direct-allocation: uint,
    ota-allocation: uint,
    gds-allocation: uint,
    corporate-allocation: uint,
    last-updated: uint
  }
)

;; Channel analytics and insights
(define-map channel-analytics
  { channel-id: uint, date: uint }
  {
    searches: uint,
    views: uint,
    bookings: uint,
    cancellations: uint,
    no-shows: uint,
    customer-satisfaction: uint,
    repeat-bookings: uint
  }
)

;; public functions

;; Register a new booking channel
(define-public (register-channel (channel-id uint) (name (string-ascii 50)) (channel-type (string-ascii 20)) (commission-rate uint) (contact-info (string-ascii 100)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (and (>= commission-rate MIN-COMMISSION-RATE) (<= commission-rate MAX-COMMISSION-RATE)) ERR-INVALID-COMMISSION)
    (asserts! (is-none (map-get? booking-channels { channel-id: channel-id })) ERR-INVALID-CHANNEL)
    
    (map-set booking-channels
      { channel-id: channel-id }
      {
        name: name,
        channel-type: channel-type,
        commission-rate: commission-rate,
        is-active: true,
        priority-score: u50, ;; Default priority
        contact-info: contact-info,
        registration-date: stacks-block-height
      }
    )
    
    (var-set total-channels (+ (var-get total-channels) u1))
    (ok true)
  )
)

;; Allocate inventory to specific channels
(define-public (allocate-inventory (channel-id uint) (room-type-id uint) (date uint) (allocated-rooms uint) (allocation-percentage uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (map-get? booking-channels { channel-id: channel-id })) ERR-CHANNEL-NOT-FOUND)
    (asserts! (<= allocation-percentage MAX-ALLOCATION-PERCENTAGE) ERR-INVALID-ALLOCATION)
    
    (let (
      (channel-data (unwrap! (map-get? booking-channels { channel-id: channel-id }) ERR-CHANNEL-NOT-FOUND))
    )
      (asserts! (get is-active channel-data) ERR-CHANNEL-INACTIVE)
      
      (ok (map-set inventory-allocation
        { channel-id: channel-id, room-type-id: room-type-id, date: date }
        {
          allocated-rooms: allocated-rooms,
          booked-rooms: u0,
          remaining-rooms: allocated-rooms,
          allocation-percentage: allocation-percentage,
          last-updated: stacks-block-height
        }
      ))
    )
  )
)

;; Process a booking through a channel
(define-public (process-booking (booking-id uint) (channel-id uint) (room-type-id uint) (check-in-date uint) (check-out-date uint) (room-rate uint) (guest-count uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (map-get? booking-channels { channel-id: channel-id })) ERR-CHANNEL-NOT-FOUND)
    (asserts! (< check-in-date check-out-date) ERR-INVALID-DATE-RANGE)
    
    (let (
      (channel-data (unwrap! (map-get? booking-channels { channel-id: channel-id }) ERR-CHANNEL-NOT-FOUND))
      (commission-amount (calculate-commission room-rate (get commission-rate channel-data)))
      (inventory-data (map-get? inventory-allocation { channel-id: channel-id, room-type-id: room-type-id, date: check-in-date }))
    )
      (asserts! (get is-active channel-data) ERR-CHANNEL-INACTIVE)
      
      ;; Check inventory availability
      (match inventory-data
        existing-inventory (begin
          (asserts! (> (get remaining-rooms existing-inventory) u0) ERR-INSUFFICIENT-INVENTORY)
          ;; Update inventory allocation
          (map-set inventory-allocation
            { channel-id: channel-id, room-type-id: room-type-id, date: check-in-date }
            (merge existing-inventory {
              booked-rooms: (+ (get booked-rooms existing-inventory) u1),
              remaining-rooms: (- (get remaining-rooms existing-inventory) u1)
            })
          )
        )
        ;; No allocation found, check if we can still book
        (asserts! false ERR-INSUFFICIENT-INVENTORY)
      )
      
      ;; Record the booking
      (map-set channel-bookings
        { booking-id: booking-id }
        {
          channel-id: channel-id,
          room-type-id: room-type-id,
          booking-date: stacks-block-height,
          check-in-date: check-in-date,
          check-out-date: check-out-date,
          room-rate: room-rate,
          commission-amount: commission-amount,
          guest-count: guest-count,
          booking-status: "confirmed"
        }
      )
      
      ;; Update global metrics
      (var-set total-bookings (+ (var-get total-bookings) u1))
      (var-set total-commission-paid (+ (var-get total-commission-paid) commission-amount))
      
      (ok booking-id)
    )
  )
)

;; Update rate parity information
(define-public (update-rate-parity (channel-id uint) (room-type-id uint) (date uint) (published-rate uint) (base-rate uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (map-get? booking-channels { channel-id: channel-id })) ERR-CHANNEL-NOT-FOUND)
    
    (let (
      (rate-difference (if (>= published-rate base-rate) 
                        (- published-rate base-rate)
                        (- base-rate published-rate)))
      (is-compliant (check-rate-parity-compliance published-rate base-rate))
    )
      (ok (map-set rate-parity
        { channel-id: channel-id, room-type-id: room-type-id, date: date }
        {
          published-rate: published-rate,
          base-rate: base-rate,
          rate-difference: rate-difference,
          is-compliant: is-compliant,
          last-checked: stacks-block-height
        }
      ))
    )
  )
)

;; Update channel performance metrics
(define-public (update-channel-performance (channel-id uint) (period uint) (bookings uint) (revenue uint) (conversion-rate uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (map-get? booking-channels { channel-id: channel-id })) ERR-CHANNEL-NOT-FOUND)
    
    (let (
      (channel-data (unwrap! (map-get? booking-channels { channel-id: channel-id }) ERR-CHANNEL-NOT-FOUND))
      (commission-rate (get commission-rate channel-data))
      (commission-paid (calculate-commission revenue commission-rate))
      (avg-booking-value (if (> bookings u0) (/ revenue bookings) u0))
      (roi-score (calculate-channel-roi revenue commission-paid))
    )
      (ok (map-set channel-performance
        { channel-id: channel-id, period: period }
        {
          total-bookings: bookings,
          total-revenue: revenue,
          conversion-rate: conversion-rate,
          average-booking-value: avg-booking-value,
          commission-paid: commission-paid,
          roi-score: roi-score,
          performance-rank: u0 ;; To be calculated separately
        }
      ))
    )
  )
)

;; Set distribution rules for room types
(define-public (set-distribution-rules (room-type-id uint) (total-inventory uint) (direct-pct uint) (ota-pct uint) (gds-pct uint) (corporate-pct uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (+ direct-pct ota-pct gds-pct corporate-pct) u100) ERR-INVALID-ALLOCATION)
    
    (ok (map-set distribution-rules
      { room-type-id: room-type-id }
      {
        total-inventory: total-inventory,
        direct-allocation: (/ (* total-inventory direct-pct) u100),
        ota-allocation: (/ (* total-inventory ota-pct) u100),
        gds-allocation: (/ (* total-inventory gds-pct) u100),
        corporate-allocation: (/ (* total-inventory corporate-pct) u100),
        last-updated: stacks-block-height
      }
    ))
  )
)

;; Cancel a booking
(define-public (cancel-booking (booking-id uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    
    (match (map-get? channel-bookings { booking-id: booking-id })
      booking-data (begin
        ;; Update booking status
        (map-set channel-bookings
          { booking-id: booking-id }
          (merge booking-data { booking-status: "cancelled" })
        )
        
        ;; Return inventory to channel allocation
        (let (
          (channel-id (get channel-id booking-data))
          (room-type-id (get room-type-id booking-data))
          (check-in-date (get check-in-date booking-data))
        )
          (match (map-get? inventory-allocation { channel-id: channel-id, room-type-id: room-type-id, date: check-in-date })
            inventory-data (map-set inventory-allocation
              { channel-id: channel-id, room-type-id: room-type-id, date: check-in-date }
              (merge inventory-data {
                booked-rooms: (- (get booked-rooms inventory-data) u1),
                remaining-rooms: (+ (get remaining-rooms inventory-data) u1)
              })
            )
            true ;; No inventory data found, skip update
          )
        )
        (ok true)
      )
      ERR-BOOKING-NOT-FOUND
    )
  )
)

;; read only functions

;; Get channel information
(define-read-only (get-channel (channel-id uint))
  (map-get? booking-channels { channel-id: channel-id })
)

;; Get inventory allocation
(define-read-only (get-inventory-allocation (channel-id uint) (room-type-id uint) (date uint))
  (map-get? inventory-allocation { channel-id: channel-id, room-type-id: room-type-id, date: date })
)

;; Get rate parity information
(define-read-only (get-rate-parity (channel-id uint) (room-type-id uint) (date uint))
  (map-get? rate-parity { channel-id: channel-id, room-type-id: room-type-id, date: date })
)

;; Get booking details
(define-read-only (get-booking (booking-id uint))
  (map-get? channel-bookings { booking-id: booking-id })
)

;; Get channel performance
(define-read-only (get-channel-performance (channel-id uint) (period uint))
  (map-get? channel-performance { channel-id: channel-id, period: period })
)

;; Get distribution rules
(define-read-only (get-distribution-rules (room-type-id uint))
  (map-get? distribution-rules { room-type-id: room-type-id })
)

;; Get total metrics
(define-read-only (get-total-channels)
  (var-get total-channels)
)

(define-read-only (get-total-bookings)
  (var-get total-bookings)
)

(define-read-only (get-total-commission-paid)
  (var-get total-commission-paid)
)

;; Calculate channel ROI
(define-read-only (calculate-channel-roi-public (revenue uint) (commission uint))
  (calculate-channel-roi revenue commission)
)

;; private functions

;; Calculate commission amount
(define-private (calculate-commission (room-rate uint) (commission-rate uint))
  (/ (* room-rate commission-rate) u10000) ;; Commission rate is in basis points
)

;; Check if rates comply with parity rules
(define-private (check-rate-parity-compliance (published-rate uint) (base-rate uint))
  (let (
    (rate-difference (if (>= published-rate base-rate)
                      (- published-rate base-rate)
                      (- base-rate published-rate)))
    (tolerance-amount (/ (* base-rate RATE-PARITY-TOLERANCE) u10000))
  )
    (<= rate-difference tolerance-amount)
  )
)

;; Calculate channel ROI score
(define-private (calculate-channel-roi (revenue uint) (commission uint))
  (if (> commission u0)
    (let (
      (net-revenue (- revenue commission))
      (roi-percentage (/ (* net-revenue u100) commission))
    )
      (if (> roi-percentage u500) u100 ;; Cap at 100 for very high ROI
        (/ roi-percentage u5) ;; Scale down to 0-100 range
      )
    )
    u0
  )
)

