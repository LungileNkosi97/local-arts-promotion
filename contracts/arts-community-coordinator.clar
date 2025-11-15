;; Arts Community Coordinator Contract
;; Manages artist profiles, exhibitions, art education, and arts funding

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-input (err u104))
(define-constant err-insufficient-funds (err u105))
(define-constant err-full (err u106))

;; Data Variables
(define-data-var artist-id-nonce uint u0)
(define-data-var exhibition-id-nonce uint u0)
(define-data-var class-id-nonce uint u0)
(define-data-var grant-id-nonce uint u0)
(define-data-var venue-id-nonce uint u0)
(define-data-var arts-fund uint u0)

;; Data Maps

;; Artist profiles
(define-map artists
  { artist-id: uint }
  {
    address: principal,
    name: (string-ascii 100),
    medium: (string-ascii 50),
    portfolio-link: (string-ascii 200),
    exhibitions-count: uint,
    verified: bool,
    active: bool,
    registration-block: uint
  }
)

(define-map artist-by-address
  { address: principal }
  { artist-id: uint }
)

;; Exhibition venues
(define-map venues
  { venue-id: uint }
  {
    name: (string-ascii 100),
    location: (string-ascii 200),
    capacity: uint,
    active: bool
  }
)

;; Exhibitions
(define-map exhibitions
  { exhibition-id: uint }
  {
    artist-id: uint,
    venue-id: uint,
    title: (string-ascii 100),
    description: (string-ascii 300),
    start-block: uint,
    end-block: uint,
    attendees: uint,
    status: (string-ascii 20)
  }
)

;; Art education classes
(define-map classes
  { class-id: uint }
  {
    instructor-id: uint,
    title: (string-ascii 100),
    description: (string-ascii 300),
    max-students: uint,
    enrolled-students: uint,
    start-block: uint,
    duration-blocks: uint,
    active: bool
  }
)

;; Class enrollments
(define-map enrollments
  { class-id: uint, artist-id: uint }
  {
    enrolled-block: uint,
    completed: bool
  }
)

;; Arts funding grants
(define-map grants
  { grant-id: uint }
  {
    recipient-id: uint,
    amount: uint,
    purpose: (string-ascii 200),
    distributed: bool,
    distribution-block: uint
  }
)

;; Exhibition participants
(define-map exhibition-artists
  { exhibition-id: uint, artist-id: uint }
  {
    joined-block: uint
  }
)

;; Read-only functions

(define-read-only (get-artist (artist-id uint))
  (map-get? artists { artist-id: artist-id })
)

(define-read-only (get-artist-by-address (address principal))
  (match (map-get? artist-by-address { address: address })
    entry (map-get? artists { artist-id: (get artist-id entry) })
    none
  )
)

(define-read-only (get-exhibition (exhibition-id uint))
  (map-get? exhibitions { exhibition-id: exhibition-id })
)

(define-read-only (get-venue (venue-id uint))
  (map-get? venues { venue-id: venue-id })
)

(define-read-only (get-class (class-id uint))
  (map-get? classes { class-id: class-id })
)

(define-read-only (get-grant (grant-id uint))
  (map-get? grants { grant-id: grant-id })
)

(define-read-only (get-arts-fund)
  (ok (var-get arts-fund))
)

;; Public functions

;; Register as an artist
(define-public (register-artist 
    (name (string-ascii 100)) 
    (medium (string-ascii 50)) 
    (portfolio-link (string-ascii 200)))
  (let
    (
      (artist-id (var-get artist-id-nonce))
      (caller tx-sender)
    )
    (asserts! (is-none (map-get? artist-by-address { address: caller })) err-already-exists)
    
    (map-set artists
      { artist-id: artist-id }
      {
        address: caller,
        name: name,
        medium: medium,
        portfolio-link: portfolio-link,
        exhibitions-count: u0,
        verified: false,
        active: true,
        registration-block: stacks-block-height
      }
    )
    
    (map-set artist-by-address
      { address: caller }
      { artist-id: artist-id }
    )
    
    (var-set artist-id-nonce (+ artist-id u1))
    (ok artist-id)
  )
)

;; Verify an artist
(define-public (verify-artist (artist-id uint))
  (let
    (
      (artist (unwrap! (map-get? artists { artist-id: artist-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set artists
      { artist-id: artist-id }
      (merge artist { verified: true })
    )
    
    (ok true)
  )
)

;; Add a venue
(define-public (add-venue 
    (name (string-ascii 100)) 
    (location (string-ascii 200)) 
    (capacity uint))
  (let
    (
      (venue-id (var-get venue-id-nonce))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> capacity u0) err-invalid-input)
    
    (map-set venues
      { venue-id: venue-id }
      {
        name: name,
        location: location,
        capacity: capacity,
        active: true
      }
    )
    
    (var-set venue-id-nonce (+ venue-id u1))
    (ok venue-id)
  )
)

;; Create an exhibition
(define-public (create-exhibition 
    (venue-id uint) 
    (title (string-ascii 100)) 
    (description (string-ascii 300)) 
    (start-block uint) 
    (end-block uint))
  (let
    (
      (exhibition-id (var-get exhibition-id-nonce))
      (caller tx-sender)
      (artist-lookup (unwrap! (map-get? artist-by-address { address: caller }) err-not-found))
      (artist-id (get artist-id artist-lookup))
      (artist (unwrap! (map-get? artists { artist-id: artist-id }) err-not-found))
      (venue (unwrap! (map-get? venues { venue-id: venue-id }) err-not-found))
    )
    (asserts! (get active venue) err-invalid-input)
    (asserts! (< start-block end-block) err-invalid-input)
    
    (map-set exhibitions
      { exhibition-id: exhibition-id }
      {
        artist-id: artist-id,
        venue-id: venue-id,
        title: title,
        description: description,
        start-block: start-block,
        end-block: end-block,
        attendees: u0,
        status: "upcoming"
      }
    )
    
    (map-set exhibition-artists
      { exhibition-id: exhibition-id, artist-id: artist-id }
      {
        joined-block: stacks-block-height
      }
    )
    
    (map-set artists
      { artist-id: artist-id }
      (merge artist { exhibitions-count: (+ (get exhibitions-count artist) u1) })
    )
    
    (var-set exhibition-id-nonce (+ exhibition-id u1))
    (ok exhibition-id)
  )
)

;; Join an exhibition as additional artist
(define-public (join-exhibition (exhibition-id uint))
  (let
    (
      (caller tx-sender)
      (artist-lookup (unwrap! (map-get? artist-by-address { address: caller }) err-not-found))
      (artist-id (get artist-id artist-lookup))
      (exhibition (unwrap! (map-get? exhibitions { exhibition-id: exhibition-id }) err-not-found))
    )
    (asserts! (is-eq (get status exhibition) "upcoming") err-invalid-input)
    (asserts! (is-none (map-get? exhibition-artists { exhibition-id: exhibition-id, artist-id: artist-id })) err-already-exists)
    
    (map-set exhibition-artists
      { exhibition-id: exhibition-id, artist-id: artist-id }
      {
        joined-block: stacks-block-height
      }
    )
    
    (ok true)
  )
)

;; Create an art class
(define-public (create-class 
    (title (string-ascii 100)) 
    (description (string-ascii 300)) 
    (max-students uint) 
    (start-block uint) 
    (duration-blocks uint))
  (let
    (
      (class-id (var-get class-id-nonce))
      (caller tx-sender)
      (artist-lookup (unwrap! (map-get? artist-by-address { address: caller }) err-not-found))
      (artist-id (get artist-id artist-lookup))
      (artist (unwrap! (map-get? artists { artist-id: artist-id }) err-not-found))
    )
    (asserts! (get verified artist) err-unauthorized)
    (asserts! (> max-students u0) err-invalid-input)
    
    (map-set classes
      { class-id: class-id }
      {
        instructor-id: artist-id,
        title: title,
        description: description,
        max-students: max-students,
        enrolled-students: u0,
        start-block: start-block,
        duration-blocks: duration-blocks,
        active: true
      }
    )
    
    (var-set class-id-nonce (+ class-id u1))
    (ok class-id)
  )
)

;; Enroll in a class
(define-public (enroll-in-class (class-id uint))
  (let
    (
      (caller tx-sender)
      (artist-lookup (unwrap! (map-get? artist-by-address { address: caller }) err-not-found))
      (artist-id (get artist-id artist-lookup))
      (class (unwrap! (map-get? classes { class-id: class-id }) err-not-found))
    )
    (asserts! (get active class) err-invalid-input)
    (asserts! (< (get enrolled-students class) (get max-students class)) err-full)
    (asserts! (is-none (map-get? enrollments { class-id: class-id, artist-id: artist-id })) err-already-exists)
    
    (map-set enrollments
      { class-id: class-id, artist-id: artist-id }
      {
        enrolled-block: stacks-block-height,
        completed: false
      }
    )
    
    (map-set classes
      { class-id: class-id }
      (merge class { enrolled-students: (+ (get enrolled-students class) u1) })
    )
    
    (ok true)
  )
)

;; Complete a class
(define-public (complete-class (class-id uint) (artist-id uint))
  (let
    (
      (caller tx-sender)
      (class (unwrap! (map-get? classes { class-id: class-id }) err-not-found))
      (instructor (unwrap! (map-get? artists { artist-id: (get instructor-id class) }) err-not-found))
      (enrollment (unwrap! (map-get? enrollments { class-id: class-id, artist-id: artist-id }) err-not-found))
    )
    (asserts! (is-eq caller (get address instructor)) err-unauthorized)
    
    (map-set enrollments
      { class-id: class-id, artist-id: artist-id }
      (merge enrollment { completed: true })
    )
    
    (ok true)
  )
)

;; Fund arts pool
(define-public (fund-arts-pool (amount uint))
  (begin
    (asserts! (> amount u0) err-invalid-input)
    (var-set arts-fund (+ (var-get arts-fund) amount))
    (ok true)
  )
)

;; Distribute grant
(define-public (distribute-grant 
    (artist-id uint) 
    (amount uint) 
    (purpose (string-ascii 200)))
  (let
    (
      (grant-id (var-get grant-id-nonce))
      (artist (unwrap! (map-get? artists { artist-id: artist-id }) err-not-found))
      (current-fund (var-get arts-fund))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (>= current-fund amount) err-insufficient-funds)
    (asserts! (> amount u0) err-invalid-input)
    
    (map-set grants
      { grant-id: grant-id }
      {
        recipient-id: artist-id,
        amount: amount,
        purpose: purpose,
        distributed: true,
        distribution-block: stacks-block-height
      }
    )
    
    (var-set arts-fund (- current-fund amount))
    (var-set grant-id-nonce (+ grant-id u1))
    (ok grant-id)
  )
)

;; Update exhibition status
(define-public (update-exhibition-status (exhibition-id uint) (new-status (string-ascii 20)))
  (let
    (
      (exhibition (unwrap! (map-get? exhibitions { exhibition-id: exhibition-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set exhibitions
      { exhibition-id: exhibition-id }
      (merge exhibition { status: new-status })
    )
    
    (ok true)
  )
)

;; Record exhibition attendance
(define-public (record-attendance (exhibition-id uint) (attendee-count uint))
  (let
    (
      (exhibition (unwrap! (map-get? exhibitions { exhibition-id: exhibition-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set exhibitions
      { exhibition-id: exhibition-id }
      (merge exhibition { attendees: (+ (get attendees exhibition) attendee-count) })
    )
    
    (ok true)
  )
)

;; title: arts-community-coordinator
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

