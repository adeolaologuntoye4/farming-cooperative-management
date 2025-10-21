;; Farming Cooperative Crop Planner
;; Comprehensive crop planning and resource allocation system for agricultural cooperatives
;; Coordinates crop rotations, resource sharing, and collective marketing

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-MEMBER-NOT-FOUND (err u101))
(define-constant ERR-INVALID-INPUT (err u102))
(define-constant ERR-RESOURCE-NOT-AVAILABLE (err u103))
(define-constant ERR-SEASON-NOT-FOUND (err u104))
(define-constant ERR-ALREADY-EXISTS (err u105))
(define-constant ERR-INSUFFICIENT-FUNDS (err u106))
(define-constant ERR-INVALID-DATE (err u107))

;; Crop Types
(define-constant CROP-CORN u1)
(define-constant CROP-WHEAT u2)
(define-constant CROP-SOYBEANS u3)
(define-constant CROP-RICE u4)
(define-constant CROP-VEGETABLES u5)
(define-constant CROP-FRUITS u6)

;; Resource Types
(define-constant RESOURCE-TRACTOR u1)
(define-constant RESOURCE-HARVESTER u2)
(define-constant RESOURCE-IRRIGATION u3)
(define-constant RESOURCE-LABOR u4)
(define-constant RESOURCE-SEEDS u5)
(define-constant RESOURCE-FERTILIZER u6)

;; Data Maps and Variables

;; Cooperative member registry
(define-map cooperative-members
  { member: principal }
  {
    name: (string-ascii 100),
    farm-size: uint, ;; in acres
    location: (string-ascii 100),
    join-date: uint,
    ownership-percentage: uint, ;; percentage of cooperative ownership
    active: bool,
    total-contributions: uint,
    crops-grown: (list 10 uint)
  }
)

;; Crop planning seasons
(define-map farming-seasons
  { season-id: uint }
  {
    name: (string-ascii 50),
    start-date: uint,
    end-date: uint,
    total-acreage: uint,
    planned-crops: (list 20 uint),
    coordinator: principal,
    active: bool
  }
)

;; Individual farm crop plans
(define-map crop-plans
  { member: principal, season-id: uint }
  {
    allocated-acreage: uint,
    crop-types: (list 5 uint),
    expected-yield: uint,
    resource-needs: (list 10 uint),
    planting-date: uint,
    harvest-date: uint,
    status: (string-ascii 30) ;; "planned", "planted", "growing", "harvested"
  }
)

;; Shared resource inventory
(define-map cooperative-resources
  { resource-id: uint }
  {
    resource-type: uint,
    name: (string-ascii 100),
    owner: principal, ;; member who contributed the resource
    available: bool,
    maintenance-date: uint,
    usage-cost: uint, ;; cost per hour/day
    total-hours: uint
  }
)

;; Resource booking and scheduling
(define-map resource-bookings
  { booking-id: uint }
  {
    resource-id: uint,
    member: principal,
    start-date: uint,
    end-date: uint,
    hours-booked: uint,
    total-cost: uint,
    status: (string-ascii 20), ;; "booked", "in-use", "completed", "cancelled"
    purpose: (string-ascii 200)
  }
)

;; Financial tracking for cooperative
(define-map financial-records
  { record-id: uint }
  {
    transaction-type: (string-ascii 50), ;; "income", "expense", "profit-share", "contribution"
    amount: uint,
    member: (optional principal),
    date: uint,
    description: (string-ascii 300),
    season-id: uint
  }
)

;; Market coordination and sales
(define-map market-contracts
  { contract-id: uint }
  {
    buyer: (string-ascii 100),
    crop-type: uint,
    quantity: uint, ;; in tons or bushels
    price-per-unit: uint,
    delivery-date: uint,
    participating-members: (list 20 principal),
    contract-status: (string-ascii 30), ;; "negotiated", "signed", "delivered", "paid"
    total-value: uint
  }
)

;; Profit sharing calculations
(define-map profit-shares
  { member: principal, season-id: uint }
  {
    contribution-score: uint, ;; based on land, labor, resources contributed
    sales-percentage: uint,
    profit-amount: uint,
    expenses-share: uint,
    net-profit: uint,
    paid: bool
  }
)

;; Democratic voting for cooperative decisions
(define-map cooperative-votes
  { proposal-id: uint }
  {
    title: (string-ascii 200),
    description: (string-ascii 500),
    proposer: principal,
    voting-start: uint,
    voting-end: uint,
    yes-votes: uint,
    no-votes: uint,
    total-voting-power: uint,
    passed: bool,
    executed: bool
  }
)

;; Member votes on proposals
(define-map member-votes
  { proposal-id: uint, member: principal }
  {
    vote: bool, ;; true for yes, false for no
    voting-power: uint,
    vote-date: uint
  }
)

;; Counters for unique IDs
(define-data-var next-season-id uint u1)
(define-data-var next-resource-id uint u1)
(define-data-var next-booking-id uint u1)
(define-data-var next-record-id uint u1)
(define-data-var next-contract-id uint u1)
(define-data-var next-proposal-id uint u1)

;; Cooperative statistics
(define-data-var total-members uint u0)
(define-data-var total-acreage uint u0)
(define-data-var cooperative-treasury uint u0)

;; Private Functions

;; Check if caller is a cooperative member
(define-private (is-member (member principal))
  (match (map-get? cooperative-members { member: member })
    member-data (get active member-data)
    false
  )
)

;; Calculate member's voting power based on ownership percentage
(define-private (get-voting-power (member principal))
  (match (map-get? cooperative-members { member: member })
    member-data (get ownership-percentage member-data)
    u0
  )
)

;; Calculate profit share based on contributions
(define-private (calculate-contribution-score (member principal) (season-id uint))
  u100 ;; simplified for now
)

;; Public Functions

;; Join the farming cooperative
(define-public (join-cooperative 
    (name (string-ascii 100)) 
    (farm-size uint) 
    (location (string-ascii 100))
    (ownership-percentage uint)
  )
  (begin
    (asserts! (not (is-member tx-sender)) ERR-ALREADY-EXISTS)
    (asserts! (> farm-size u0) ERR-INVALID-INPUT)
    (asserts! (<= ownership-percentage u100) ERR-INVALID-INPUT)
    
    (map-set cooperative-members
      { member: tx-sender }
      {
        name: name,
        farm-size: farm-size,
        location: location,
        join-date: block-height,
        ownership-percentage: ownership-percentage,
        active: true,
        total-contributions: u0,
        crops-grown: (list)
      }
    )
    
    (var-set total-members (+ (var-get total-members) u1))
    (var-set total-acreage (+ (var-get total-acreage) farm-size))
    
    (ok true)
  )
)

;; Create a new farming season
(define-public (create-season
    (name (string-ascii 50))
    (start-date uint)
    (end-date uint)
  )
  (let (
    (season-id (var-get next-season-id))
  )
    (asserts! (is-member tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (> end-date start-date) ERR-INVALID-DATE)
    
    (map-set farming-seasons
      { season-id: season-id }
      {
        name: name,
        start-date: start-date,
        end-date: end-date,
        total-acreage: u0,
        planned-crops: (list),
        coordinator: tx-sender,
        active: true
      }
    )
    
    (var-set next-season-id (+ season-id u1))
    (ok season-id)
  )
)

;; Plan crops for a specific season
(define-public (plan-crops
    (season-id uint)
    (allocated-acreage uint)
    (crop-types (list 5 uint))
    (expected-yield uint)
    (planting-date uint)
    (harvest-date uint)
  )
  (let (
    (member-data (unwrap! (map-get? cooperative-members { member: tx-sender }) ERR-MEMBER-NOT-FOUND))
    (season-data (unwrap! (map-get? farming-seasons { season-id: season-id }) ERR-SEASON-NOT-FOUND))
  )
    (asserts! (get active member-data) ERR-NOT-AUTHORIZED)
    (asserts! (get active season-data) ERR-SEASON-NOT-FOUND)
    (asserts! (<= allocated-acreage (get farm-size member-data)) ERR-INVALID-INPUT)
    (asserts! (> harvest-date planting-date) ERR-INVALID-DATE)
    
    (map-set crop-plans
      { member: tx-sender, season-id: season-id }
      {
        allocated-acreage: allocated-acreage,
        crop-types: crop-types,
        expected-yield: expected-yield,
        resource-needs: (list),
        planting-date: planting-date,
        harvest-date: harvest-date,
        status: "planned"
      }
    )
    
    (ok true)
  )
)

;; Register shared equipment or resource
(define-public (register-resource
    (resource-type uint)
    (name (string-ascii 100))
    (usage-cost uint)
  )
  (let (
    (resource-id (var-get next-resource-id))
  )
    (asserts! (is-member tx-sender) ERR-NOT-AUTHORIZED)
    
    (map-set cooperative-resources
      { resource-id: resource-id }
      {
        resource-type: resource-type,
        name: name,
        owner: tx-sender,
        available: true,
        maintenance-date: block-height,
        usage-cost: usage-cost,
        total-hours: u0
      }
    )
    
    ;; Update member's contribution score
    (let (
      (member-data (unwrap! (map-get? cooperative-members { member: tx-sender }) ERR-MEMBER-NOT-FOUND))
    )
      (map-set cooperative-members
        { member: tx-sender }
        (merge member-data {
          total-contributions: (+ (get total-contributions member-data) usage-cost)
        })
      )
    )
    
    (var-set next-resource-id (+ resource-id u1))
    (ok resource-id)
  )
)

;; Book a resource for specific dates
(define-public (book-resource
    (resource-id uint)
    (start-date uint)
    (end-date uint)
    (hours-needed uint)
    (purpose (string-ascii 200))
  )
  (let (
    (booking-id (var-get next-booking-id))
    (resource-data (unwrap! (map-get? cooperative-resources { resource-id: resource-id }) ERR-RESOURCE-NOT-AVAILABLE))
    (total-cost (* hours-needed (get usage-cost resource-data)))
  )
    (asserts! (is-member tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (get available resource-data) ERR-RESOURCE-NOT-AVAILABLE)
    (asserts! (> end-date start-date) ERR-INVALID-DATE)
    
    (map-set resource-bookings
      { booking-id: booking-id }
      {
        resource-id: resource-id,
        member: tx-sender,
        start-date: start-date,
        end-date: end-date,
        hours-booked: hours-needed,
        total-cost: total-cost,
        status: "booked",
        purpose: purpose
      }
    )
    
    (var-set next-booking-id (+ booking-id u1))
    (ok booking-id)
  )
)

;; Create market contract for collective sales
(define-public (create-market-contract
    (buyer (string-ascii 100))
    (crop-type uint)
    (quantity uint)
    (price-per-unit uint)
    (delivery-date uint)
  )
  (let (
    (contract-id (var-get next-contract-id))
    (total-value (* quantity price-per-unit))
  )
    (asserts! (is-member tx-sender) ERR-NOT-AUTHORIZED)
    
    (map-set market-contracts
      { contract-id: contract-id }
      {
        buyer: buyer,
        crop-type: crop-type,
        quantity: quantity,
        price-per-unit: price-per-unit,
        delivery-date: delivery-date,
        participating-members: (list tx-sender),
        contract-status: "negotiated",
        total-value: total-value
      }
    )
    
    (var-set next-contract-id (+ contract-id u1))
    (ok contract-id)
  )
)

;; Distribute profits at end of season
(define-public (distribute-profits (season-id uint))
  (let (
    (season-data (unwrap! (map-get? farming-seasons { season-id: season-id }) ERR-SEASON-NOT-FOUND))
    (member-data (unwrap! (map-get? cooperative-members { member: tx-sender }) ERR-MEMBER-NOT-FOUND))
    (contribution-score (calculate-contribution-score tx-sender season-id))
  )
    (asserts! (is-eq tx-sender (get coordinator season-data)) ERR-NOT-AUTHORIZED)
    
    ;; Calculate profit share based on contribution score
    (let (
      (profit-percentage (/ (* contribution-score u100) (var-get total-members)))
      (profit-amount (/ (* (var-get cooperative-treasury) profit-percentage) u100))
    )
      (map-set profit-shares
        { member: tx-sender, season-id: season-id }
        {
          contribution-score: contribution-score,
          sales-percentage: profit-percentage,
          profit-amount: profit-amount,
          expenses-share: u0, ;; calculated separately
          net-profit: profit-amount,
          paid: false
        }
      )
    )
    
    (ok true)
  )
)

;; Create proposal for cooperative vote
(define-public (create-proposal
    (title (string-ascii 200))
    (description (string-ascii 500))
    (voting-duration uint)
  )
  (let (
    (proposal-id (var-get next-proposal-id))
  )
    (asserts! (is-member tx-sender) ERR-NOT-AUTHORIZED)
    
    (map-set cooperative-votes
      { proposal-id: proposal-id }
      {
        title: title,
        description: description,
        proposer: tx-sender,
        voting-start: block-height,
        voting-end: (+ block-height voting-duration),
        yes-votes: u0,
        no-votes: u0,
        total-voting-power: u0,
        passed: false,
        executed: false
      }
    )
    
    (var-set next-proposal-id (+ proposal-id u1))
    (ok proposal-id)
  )
)

;; Vote on cooperative proposal
(define-public (vote-on-proposal (proposal-id uint) (vote bool))
  (let (
    (proposal-data (unwrap! (map-get? cooperative-votes { proposal-id: proposal-id }) ERR-INVALID-INPUT))
    (voting-power (get-voting-power tx-sender))
  )
    (asserts! (is-member tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (< block-height (get voting-end proposal-data)) ERR-INVALID-INPUT)
    (asserts! (is-none (map-get? member-votes { proposal-id: proposal-id, member: tx-sender })) ERR-ALREADY-EXISTS)
    
    ;; Record the vote
    (map-set member-votes
      { proposal-id: proposal-id, member: tx-sender }
      {
        vote: vote,
        voting-power: voting-power,
        vote-date: block-height
      }
    )
    
    ;; Update proposal vote counts
    (map-set cooperative-votes
      { proposal-id: proposal-id }
      (merge proposal-data {
        yes-votes: (if vote (+ (get yes-votes proposal-data) voting-power) (get yes-votes proposal-data)),
        no-votes: (if vote (get no-votes proposal-data) (+ (get no-votes proposal-data) voting-power)),
        total-voting-power: (+ (get total-voting-power proposal-data) voting-power)
      })
    )
    
    (ok true)
  )
)

;; Read-only functions

;; Get member information
(define-read-only (get-member-info (member principal))
  (ok (map-get? cooperative-members { member: member }))
)

;; Get season information
(define-read-only (get-season-info (season-id uint))
  (ok (map-get? farming-seasons { season-id: season-id }))
)

;; Get crop plan for member and season
(define-read-only (get-crop-plan (member principal) (season-id uint))
  (ok (map-get? crop-plans { member: member, season-id: season-id }))
)

;; Get resource information
(define-read-only (get-resource-info (resource-id uint))
  (ok (map-get? cooperative-resources { resource-id: resource-id }))
)

;; Get market contract details
(define-read-only (get-market-contract (contract-id uint))
  (ok (map-get? market-contracts { contract-id: contract-id }))
)

;; Get cooperative statistics
(define-read-only (get-cooperative-stats)
  (ok {
    total-members: (var-get total-members),
    total-acreage: (var-get total-acreage),
    cooperative-treasury: (var-get cooperative-treasury)
  })
)

;; Get proposal information
(define-read-only (get-proposal-info (proposal-id uint))
  (ok (map-get? cooperative-votes { proposal-id: proposal-id }))
)
