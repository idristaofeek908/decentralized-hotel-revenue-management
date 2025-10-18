;; title: dynamic-pricing-optimizer
;; version: 1.0.0
;; summary: Optimize hotel room pricing and revenue strategies
;; description: Analyze demand patterns, adjust rates dynamically, coordinate with booking channels, and maximize revenue per available room

;; constants
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-INVALID-ROOM-TYPE (err u101))
(define-constant ERR-INVALID-PRICE (err u102))
(define-constant ERR-ROOM-NOT-FOUND (err u103))
(define-constant ERR-INVALID-DATE (err u104))
(define-constant ERR-INSUFFICIENT-INVENTORY (err u105))
(define-constant ERR-INVALID-DEMAND-FACTOR (err u106))
(define-constant ERR-INVALID-SEASON-MULTIPLIER (err u107))

(define-constant CONTRACT-OWNER tx-sender)
(define-constant MAX-PRICE u100000) ;; Maximum price in cents
(define-constant MIN-PRICE u5000)   ;; Minimum price in cents  
(define-constant BASE-DEMAND-FACTOR u100) ;; Base demand factor (100%)
(define-constant MAX-DEMAND-FACTOR u300)  ;; Maximum demand factor (300%)

;; data vars
(define-data-var total-revenue uint u0)
(define-data-var total-bookings uint u0)
(define-data-var average-daily-rate uint u0)
(define-data-var revenue-per-room uint u0)
(define-data-var occupancy-rate uint u0)
(define-data-var pricing-algorithm-version uint u1)

;; data maps
;; Room type configuration
(define-map room-types
  { room-type-id: uint }
  {
    name: (string-ascii 50),
    base-price: uint,
    capacity: uint,
    amenities-score: uint,
    is-active: bool
  }
)

;; Dynamic pricing data
(define-map room-pricing
  { room-type-id: uint, date: uint }
  {
    current-price: uint,
    demand-factor: uint,
    season-multiplier: uint,
    competitor-avg-price: uint,
    booking-pace: uint,
    last-updated: uint
  }
)

;; Demand patterns tracking
(define-map demand-patterns
  { date: uint }
  {
    total-searches: uint,
    total-bookings: uint,
    conversion-rate: uint,
    average-lead-time: uint,
    market-demand-score: uint
  }
)

;; Revenue tracking by room type and date
(define-map revenue-tracking
  { room-type-id: uint, date: uint }
  {
    rooms-sold: uint,
    total-revenue: uint,
    average-rate: uint,
    occupancy-percentage: uint
  }
)

;; Seasonal pricing multipliers
(define-map seasonal-multipliers
  { season-id: uint }
  {
    name: (string-ascii 30),
    start-date: uint,
    end-date: uint,
    multiplier: uint,
    is-active: bool
  }
)

;; Competitor pricing data
(define-map competitor-pricing
  { competitor-id: uint, date: uint }
  {
    name: (string-ascii 50),
    average-price: uint,
    occupancy-rate: uint,
    last-updated: uint
  }
)

;; public functions

;; Initialize a new room type
(define-public (create-room-type (room-type-id uint) (name (string-ascii 50)) (base-price uint) (capacity uint) (amenities-score uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (and (>= base-price MIN-PRICE) (<= base-price MAX-PRICE)) ERR-INVALID-PRICE)
    (asserts! (> capacity u0) ERR-INVALID-ROOM-TYPE)
    (ok (map-set room-types
      { room-type-id: room-type-id }
      {
        name: name,
        base-price: base-price,
        capacity: capacity,
        amenities-score: amenities-score,
        is-active: true
      }
    ))
  )
)

;; Update room pricing based on demand and market conditions
(define-public (update-room-pricing (room-type-id uint) (date uint) (demand-factor uint) (season-multiplier uint) (competitor-avg-price uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (map-get? room-types { room-type-id: room-type-id })) ERR-ROOM-NOT-FOUND)
    (asserts! (and (>= demand-factor u50) (<= demand-factor MAX-DEMAND-FACTOR)) ERR-INVALID-DEMAND-FACTOR)
    (asserts! (and (>= season-multiplier u50) (<= season-multiplier u200)) ERR-INVALID-SEASON-MULTIPLIER)
    
    (let (
      (room-data (unwrap! (map-get? room-types { room-type-id: room-type-id }) ERR-ROOM-NOT-FOUND))
      (base-price (get base-price room-data))
      (calculated-price (calculate-optimal-price base-price demand-factor season-multiplier competitor-avg-price))
    )
      (ok (map-set room-pricing
        { room-type-id: room-type-id, date: date }
        {
          current-price: calculated-price,
          demand-factor: demand-factor,
          season-multiplier: season-multiplier,
          competitor-avg-price: competitor-avg-price,
          booking-pace: u0,
          last-updated: stacks-block-height
        }
      ))
    )
  )
)

;; Record a booking and update revenue metrics
(define-public (record-booking (room-type-id uint) (date uint) (final-price uint) (rooms-booked uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (map-get? room-types { room-type-id: room-type-id })) ERR-ROOM-NOT-FOUND)
    (asserts! (and (>= final-price MIN-PRICE) (<= final-price MAX-PRICE)) ERR-INVALID-PRICE)
    
    (let (
      (booking-revenue (* final-price rooms-booked))
      (current-revenue (var-get total-revenue))
      (current-bookings (var-get total-bookings))
      (existing-revenue (default-to 
        { rooms-sold: u0, total-revenue: u0, average-rate: u0, occupancy-percentage: u0 }
        (map-get? revenue-tracking { room-type-id: room-type-id, date: date })
      ))
    )
      ;; Update global revenue metrics
      (var-set total-revenue (+ current-revenue booking-revenue))
      (var-set total-bookings (+ current-bookings rooms-booked))
      
      ;; Update room-specific revenue tracking
      (map-set revenue-tracking
        { room-type-id: room-type-id, date: date }
        {
          rooms-sold: (+ (get rooms-sold existing-revenue) rooms-booked),
          total-revenue: (+ (get total-revenue existing-revenue) booking-revenue),
          average-rate: (if (> (+ (get rooms-sold existing-revenue) rooms-booked) u0)
                         (/ (+ (get total-revenue existing-revenue) booking-revenue)
                            (+ (get rooms-sold existing-revenue) rooms-booked))
                         u0),
          occupancy-percentage: (calculate-occupancy-rate room-type-id (+ (get rooms-sold existing-revenue) rooms-booked))
        }
      )
      
      (ok true)
    )
  )
)

;; Update demand patterns based on market data
(define-public (update-demand-patterns (date uint) (searches uint) (bookings uint) (avg-lead-time uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (> searches u0) ERR-INVALID-DATE)
    
    (let (
      (conversion-rate (if (> searches u0) (/ (* bookings u100) searches) u0))
      (demand-score (calculate-market-demand-score searches bookings conversion-rate))
    )
      (ok (map-set demand-patterns
        { date: date }
        {
          total-searches: searches,
          total-bookings: bookings,
          conversion-rate: conversion-rate,
          average-lead-time: avg-lead-time,
          market-demand-score: demand-score
        }
      ))
    )
  )
)

;; Create seasonal pricing multiplier
(define-public (create-seasonal-multiplier (season-id uint) (name (string-ascii 30)) (start-date uint) (end-date uint) (multiplier uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (< start-date end-date) ERR-INVALID-DATE)
    (asserts! (and (>= multiplier u50) (<= multiplier u300)) ERR-INVALID-SEASON-MULTIPLIER)
    
    (ok (map-set seasonal-multipliers
      { season-id: season-id }
      {
        name: name,
        start-date: start-date,
        end-date: end-date,
        multiplier: multiplier,
        is-active: true
      }
    ))
  )
)

;; Update competitor pricing data
(define-public (update-competitor-pricing (competitor-id uint) (name (string-ascii 50)) (date uint) (avg-price uint) (occupancy uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (and (>= avg-price MIN-PRICE) (<= avg-price MAX-PRICE)) ERR-INVALID-PRICE)
    
    (ok (map-set competitor-pricing
      { competitor-id: competitor-id, date: date }
      {
        name: name,
        average-price: avg-price,
        occupancy-rate: occupancy,
        last-updated: stacks-block-height
      }
    ))
  )
)

;; read only functions

;; Get current pricing for a room type on a specific date
(define-read-only (get-current-pricing (room-type-id uint) (date uint))
  (map-get? room-pricing { room-type-id: room-type-id, date: date })
)

;; Get room type information
(define-read-only (get-room-type (room-type-id uint))
  (map-get? room-types { room-type-id: room-type-id })
)

;; Get revenue tracking data
(define-read-only (get-revenue-data (room-type-id uint) (date uint))
  (map-get? revenue-tracking { room-type-id: room-type-id, date: date })
)

;; Get demand patterns for a date
(define-read-only (get-demand-patterns (date uint))
  (map-get? demand-patterns { date: date })
)

;; Get total revenue metrics
(define-read-only (get-total-revenue)
  (var-get total-revenue)
)

;; Get total bookings
(define-read-only (get-total-bookings)
  (var-get total-bookings)
)

;; Get average daily rate
(define-read-only (get-average-daily-rate)
  (if (> (var-get total-bookings) u0)
    (/ (var-get total-revenue) (var-get total-bookings))
    u0
  )
)

;; Get seasonal multiplier
(define-read-only (get-seasonal-multiplier (season-id uint))
  (map-get? seasonal-multipliers { season-id: season-id })
)

;; Get competitor pricing
(define-read-only (get-competitor-pricing (competitor-id uint) (date uint))
  (map-get? competitor-pricing { competitor-id: competitor-id, date: date })
)

;; Calculate recommended price based on demand and competition
(define-read-only (calculate-recommended-price (room-type-id uint) (demand-factor uint) (season-multiplier uint) (competitor-avg-price uint))
  (match (map-get? room-types { room-type-id: room-type-id })
    room-data (let (
      (base-price (get base-price room-data))
      (recommended-price (calculate-optimal-price base-price demand-factor season-multiplier competitor-avg-price))
    )
      (some recommended-price)
    )
    none
  )
)

;; private functions

;; Calculate optimal price using demand, seasonality, and competition
(define-private (calculate-optimal-price (base-price uint) (demand-factor uint) (season-multiplier uint) (competitor-avg-price uint))
  (let (
    ;; Apply demand factor (50-300% of base)
    (demand-adjusted (/ (* base-price demand-factor) u100))
    ;; Apply seasonal multiplier (50-200% adjustment)
    (season-adjusted (/ (* demand-adjusted season-multiplier) u100))
    ;; Consider competitor pricing (weighted average: 70% our calculation, 30% competition)
    (competition-weighted (/ (+ (* season-adjusted u70) (* competitor-avg-price u30)) u100))
    ;; Ensure price stays within bounds
    (final-price (if (< competition-weighted MIN-PRICE) MIN-PRICE
                   (if (> competition-weighted MAX-PRICE) MAX-PRICE
                     competition-weighted)))
  )
    final-price
  )
)

;; Calculate occupancy rate for a room type
(define-private (calculate-occupancy-rate (room-type-id uint) (rooms-sold uint))
  (match (map-get? room-types { room-type-id: room-type-id })
    room-data (let (
      (capacity (get capacity room-data))
    )
      (if (> capacity u0)
        (/ (* rooms-sold u100) capacity)
        u0
      )
    )
    u0
  )
)

;; Calculate market demand score based on search and booking patterns
(define-private (calculate-market-demand-score (searches uint) (bookings uint) (conversion-rate uint))
  (let (
    ;; Base score from search volume (normalized to 0-100 scale)
    (search-score (if (> searches u1000) u100 (/ (* searches u100) u1000)))
    ;; Conversion rate bonus (0-50 points)
    (conversion-bonus (/ conversion-rate u2))
    ;; Combined demand score (max 150 points)
    (total-score (+ search-score conversion-bonus))
  )
    (if (> total-score u150) u150 total-score)
  )
)

