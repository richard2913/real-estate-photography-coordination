
;; title: real-estate-photography
;; version: 1.0.0
;; summary: Real Estate Photography Coordination Smart Contract
;; description: A comprehensive system for managing real estate photography workflows,
;;              including photographer scheduling, image management, virtual tours, and listing syndication.

;; constants
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-INVALID-STATUS (err u102))
(define-constant ERR-ALREADY-EXISTS (err u103))
(define-constant ERR-INVALID-PARAMS (err u104))
(define-constant ERR-INSUFFICIENT-PAYMENT (err u105))

(define-constant CONTRACT-OWNER tx-sender)

;; Photo shoot statuses
(define-constant STATUS-REQUESTED u0)
(define-constant STATUS-SCHEDULED u1)
(define-constant STATUS-IN-PROGRESS u2)
(define-constant STATUS-PHOTOS-TAKEN u3)
(define-constant STATUS-EDITING u4)
(define-constant STATUS-COMPLETED u5)
(define-constant STATUS-CANCELLED u6)

;; data vars
(define-data-var shoot-id-counter uint u0)
(define-data-var photographer-id-counter uint u0)
(define-data-var property-id-counter uint u0)

;; data maps

;; Properties map - stores property information
(define-map properties
  { property-id: uint }
  {
    agent: principal,
    address: (string-ascii 256),
    property-type: (string-ascii 64),
    square-footage: uint,
    bedrooms: uint,
    bathrooms: uint,
    listing-price: uint,
    created-at: uint
  }
)

;; Photographers map - stores photographer profiles
(define-map photographers
  { photographer-id: uint }
  {
    photographer: principal,
    name: (string-ascii 128),
    specialties: (string-ascii 256),
    rate-per-hour: uint,
    availability-status: bool,
    rating: uint,
    total-shoots: uint,
    created-at: uint
  }
)

;; Photo shoots map - main workflow tracking
(define-map photo-shoots
  { shoot-id: uint }
  {
    property-id: uint,
    photographer-id: uint,
    agent: principal,
    photographer: principal,
    scheduled-date: uint,
    duration-hours: uint,
    total-cost: uint,
    status: uint,
    photos-count: uint,
    virtual-tour-url: (optional (string-ascii 256)),
    editing-notes: (optional (string-ascii 512)),
    completion-date: (optional uint),
    created-at: uint
  }
)

;; Images map - stores image metadata
(define-map images
  { shoot-id: uint, image-index: uint }
  {
    image-url: (string-ascii 256),
    image-type: (string-ascii 32),
    is-edited: bool,
    editing-status: (string-ascii 64),
    thumbnail-url: (optional (string-ascii 256)),
    uploaded-at: uint
  }
)

;; Listing syndication map - tracks where properties are listed
(define-map listing-syndications
  { property-id: uint, platform: (string-ascii 64) }
  {
    listing-url: (string-ascii 256),
    syndicated-at: uint,
    status: (string-ascii 32),
    last-updated: uint
  }
)

;; Payment tracking
(define-map payments
  { shoot-id: uint }
  {
    amount-paid: uint,
    payment-date: uint,
    payment-status: (string-ascii 32)
  }
)

;; public functions

;; Register a new photographer
(define-public (register-photographer (name (string-ascii 128)) (specialties (string-ascii 256)) (rate-per-hour uint))
  (let ((photographer-id (+ (var-get photographer-id-counter) u1)))
    (asserts! (> (len name) u0) ERR-INVALID-PARAMS)
    (asserts! (> rate-per-hour u0) ERR-INVALID-PARAMS)
    (map-insert photographers
      { photographer-id: photographer-id }
      {
        photographer: tx-sender,
        name: name,
        specialties: specialties,
        rate-per-hour: rate-per-hour,
        availability-status: true,
        rating: u5,
        total-shoots: u0,
        created-at: stacks-block-height
      }
    )
    (var-set photographer-id-counter photographer-id)
    (ok photographer-id)
  )
)

;; Register a new property
(define-public (register-property 
    (address (string-ascii 256)) 
    (property-type (string-ascii 64)) 
    (square-footage uint) 
    (bedrooms uint) 
    (bathrooms uint) 
    (listing-price uint))
  (let ((property-id (+ (var-get property-id-counter) u1)))
    (asserts! (> (len address) u0) ERR-INVALID-PARAMS)
    (asserts! (> listing-price u0) ERR-INVALID-PARAMS)
    (map-insert properties
      { property-id: property-id }
      {
        agent: tx-sender,
        address: address,
        property-type: property-type,
        square-footage: square-footage,
        bedrooms: bedrooms,
        bathrooms: bathrooms,
        listing-price: listing-price,
        created-at: stacks-block-height
      }
    )
    (var-set property-id-counter property-id)
    (ok property-id)
  )
)

;; Schedule a photo shoot
(define-public (schedule-photo-shoot 
    (property-id uint) 
    (photographer-id uint) 
    (scheduled-date uint) 
    (duration-hours uint))
  (let 
    (
      (shoot-id (+ (var-get shoot-id-counter) u1))
      (property (unwrap! (map-get? properties { property-id: property-id }) ERR-NOT-FOUND))
      (photographer-info (unwrap! (map-get? photographers { photographer-id: photographer-id }) ERR-NOT-FOUND))
      (total-cost (* (get rate-per-hour photographer-info) duration-hours))
    )
    (asserts! (is-eq tx-sender (get agent property)) ERR-UNAUTHORIZED)
    (asserts! (get availability-status photographer-info) ERR-INVALID-STATUS)
    (asserts! (> duration-hours u0) ERR-INVALID-PARAMS)
    (asserts! (> scheduled-date stacks-block-height) ERR-INVALID-PARAMS)
    
    (map-insert photo-shoots
      { shoot-id: shoot-id }
      {
        property-id: property-id,
        photographer-id: photographer-id,
        agent: tx-sender,
        photographer: (get photographer photographer-info),
        scheduled-date: scheduled-date,
        duration-hours: duration-hours,
        total-cost: total-cost,
        status: STATUS-SCHEDULED,
        photos-count: u0,
        virtual-tour-url: none,
        editing-notes: none,
        completion-date: none,
        created-at: stacks-block-height
      }
    )
    (var-set shoot-id-counter shoot-id)
    (ok shoot-id)
  )
)

;; Update photo shoot status (photographer only)
(define-public (update-shoot-status (shoot-id uint) (new-status uint))
  (let ((shoot (unwrap! (map-get? photo-shoots { shoot-id: shoot-id }) ERR-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get photographer shoot)) ERR-UNAUTHORIZED)
    (asserts! (<= new-status STATUS-CANCELLED) ERR-INVALID-STATUS)
    
    (map-set photo-shoots
      { shoot-id: shoot-id }
      (merge shoot { status: new-status })
    )
    (ok true)
  )
)

;; Upload photos after shoot
(define-public (upload-photos 
    (shoot-id uint) 
    (images-data (list 50 { image-url: (string-ascii 256), image-type: (string-ascii 32) })))
  (let 
    (
      (shoot (unwrap! (map-get? photo-shoots { shoot-id: shoot-id }) ERR-NOT-FOUND))
      (photos-count (len images-data))
    )
    (asserts! (is-eq tx-sender (get photographer shoot)) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status shoot) STATUS-IN-PROGRESS) ERR-INVALID-STATUS)
    (asserts! (> photos-count u0) ERR-INVALID-PARAMS)
    
    ;; Process each image
    (fold process-image-upload images-data { shoot-id: shoot-id, index: u0 })
    
    ;; Update shoot with photo count and status
    (map-set photo-shoots
      { shoot-id: shoot-id }
      (merge shoot { 
        photos-count: photos-count,
        status: STATUS-PHOTOS-TAKEN
      })
    )
    (ok photos-count)
  )
)

;; Mark editing complete and add virtual tour
(define-public (complete-editing 
    (shoot-id uint) 
    (virtual-tour-url (string-ascii 256)) 
    (editing-notes (string-ascii 512)))
  (let ((shoot (unwrap! (map-get? photo-shoots { shoot-id: shoot-id }) ERR-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get photographer shoot)) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status shoot) STATUS-EDITING) ERR-INVALID-STATUS)
    
    (map-set photo-shoots
      { shoot-id: shoot-id }
      (merge shoot {
        status: STATUS-COMPLETED,
        virtual-tour-url: (some virtual-tour-url),
        editing-notes: (some editing-notes),
        completion-date: (some stacks-block-height)
      })
    )
    (ok true)
  )
)

;; Syndicate listing to platforms
(define-public (syndicate-listing 
    (property-id uint) 
    (platform (string-ascii 64)) 
    (listing-url (string-ascii 256)))
  (let ((property (unwrap! (map-get? properties { property-id: property-id }) ERR-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get agent property)) ERR-UNAUTHORIZED)
    (asserts! (> (len platform) u0) ERR-INVALID-PARAMS)
    (asserts! (> (len listing-url) u0) ERR-INVALID-PARAMS)
    
    (map-insert listing-syndications
      { property-id: property-id, platform: platform }
      {
        listing-url: listing-url,
        syndicated-at: stacks-block-height,
        status: "active",
        last-updated: stacks-block-height
      }
    )
    (ok true)
  )
)

;; Process payment for photo shoot
(define-public (process-payment (shoot-id uint))
  (let ((shoot (unwrap! (map-get? photo-shoots { shoot-id: shoot-id }) ERR-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get agent shoot)) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status shoot) STATUS-COMPLETED) ERR-INVALID-STATUS)
    
    (map-insert payments
      { shoot-id: shoot-id }
      {
        amount-paid: (get total-cost shoot),
        payment-date: stacks-block-height,
        payment-status: "completed"
      }
    )
    (ok true)
  )
)

;; read only functions

;; Get property details
(define-read-only (get-property (property-id uint))
  (map-get? properties { property-id: property-id })
)

;; Get photographer details
(define-read-only (get-photographer (photographer-id uint))
  (map-get? photographers { photographer-id: photographer-id })
)

;; Get photo shoot details
(define-read-only (get-photo-shoot (shoot-id uint))
  (map-get? photo-shoots { shoot-id: shoot-id })
)

;; Get image details
(define-read-only (get-image (shoot-id uint) (image-index uint))
  (map-get? images { shoot-id: shoot-id, image-index: image-index })
)

;; Get listing syndication details
(define-read-only (get-listing-syndication (property-id uint) (platform (string-ascii 64)))
  (map-get? listing-syndications { property-id: property-id, platform: platform })
)

;; Get payment details
(define-read-only (get-payment (shoot-id uint))
  (map-get? payments { shoot-id: shoot-id })
)

;; Get current counters
(define-read-only (get-counters)
  {
    total-properties: (var-get property-id-counter),
    total-photographers: (var-get photographer-id-counter),
    total-shoots: (var-get shoot-id-counter)
  }
)

;; private functions

;; Helper function to process image uploads
(define-private (process-image-upload 
    (image-data { image-url: (string-ascii 256), image-type: (string-ascii 32) }) 
    (context { shoot-id: uint, index: uint }))
  (begin
    (map-insert images
      { shoot-id: (get shoot-id context), image-index: (get index context) }
      {
        image-url: (get image-url image-data),
        image-type: (get image-type image-data),
        is-edited: false,
        editing-status: "pending",
        thumbnail-url: none,
        uploaded-at: stacks-block-height
      }
    )
    { shoot-id: (get shoot-id context), index: (+ (get index context) u1) }
  )
)

