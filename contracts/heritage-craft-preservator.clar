;; Heritage Craft Preservator
;; Manages traditional craft skill documentation and master craftsperson profiles

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-input (err u104))
(define-constant err-not-master (err u105))
(define-constant err-apprenticeship-full (err u106))

;; Data Variables
(define-data-var craftsperson-nonce uint u0)
(define-data-var skill-nonce uint u0)
(define-data-var apprenticeship-nonce uint u0)
(define-data-var min-mastery-level uint u80)

;; Data Maps
(define-map craftspeople
    principal
    {
        name: (string-ascii 100),
        craft-type: (string-ascii 50),
        mastery-level: uint,
        years-experience: uint,
        registered-at: uint,
        apprentices-trained: uint,
        verified: bool,
        heritage-lineage: (string-ascii 200)
    }
)

(define-map craft-skills
    uint
    {
        skill-name: (string-ascii 100),
        craft-type: (string-ascii 50),
        master: principal,
        description-hash: (string-ascii 64),
        difficulty-level: uint,
        documented-at: uint,
        preservation-priority: uint
    }
)

(define-map apprenticeships
    uint
    {
        master: principal,
        apprentice: principal,
        craft-type: (string-ascii 50),
        status: (string-ascii 20),
        started-at: uint,
        completed-at: (optional uint),
        skills-learned: uint,
        proficiency-score: uint
    }
)

(define-map skill-transfers
    {apprenticeship-id: uint, skill-id: uint}
    {
        transfer-date: uint,
        proficiency-achieved: uint,
        verified: bool
    }
)

(define-map craft-products
    uint
    {
        craftsperson: principal,
        product-name: (string-ascii 100),
        craft-type: (string-ascii 50),
        image-hash: (string-ascii 64),
        price: uint,
        available: bool,
        created-at: uint
    }
)

(define-map workshops
    uint
    {
        master: principal,
        title: (string-ascii 200),
        craft-type: (string-ascii 50),
        capacity: uint,
        enrolled: uint,
        scheduled-at: uint,
        status: (string-ascii 20)
    }
)

;; Read-only functions
(define-read-only (get-craftsperson (craftsperson-address principal))
    (map-get? craftspeople craftsperson-address)
)

(define-read-only (get-skill (skill-id uint))
    (map-get? craft-skills skill-id)
)

(define-read-only (get-apprenticeship (apprenticeship-id uint))
    (map-get? apprenticeships apprenticeship-id)
)

(define-read-only (get-skill-transfer (apprenticeship-id uint) (skill-id uint))
    (map-get? skill-transfers {apprenticeship-id: apprenticeship-id, skill-id: skill-id})
)

(define-read-only (get-craftsperson-nonce)
    (ok (var-get craftsperson-nonce))
)

(define-read-only (get-skill-nonce)
    (ok (var-get skill-nonce))
)

(define-read-only (is-master-craftsperson (craftsperson principal))
    (match (map-get? craftspeople craftsperson)
        craft-data (and (get verified craft-data) (>= (get mastery-level craft-data) (var-get min-mastery-level)))
        false
    )
)

;; Public functions

;; Register as craftsperson
(define-public (register-craftsperson 
    (name (string-ascii 100)) 
    (craft-type (string-ascii 50))
    (years-experience uint)
    (heritage-lineage (string-ascii 200)))
    (let
        (
            (caller tx-sender)
        )
        (asserts! (is-none (map-get? craftspeople caller)) err-already-exists)
        (asserts! (> (len name) u0) err-invalid-input)
        (asserts! (> (len craft-type) u0) err-invalid-input)
        
        (map-set craftspeople caller {
            name: name,
            craft-type: craft-type,
            mastery-level: (if (> (* years-experience u10) u100) u100 (* years-experience u10)),
            years-experience: years-experience,
            registered-at: stacks-block-height,
            apprentices-trained: u0,
            verified: false,
            heritage-lineage: heritage-lineage
        })
        (var-set craftsperson-nonce (+ (var-get craftsperson-nonce) u1))
        (ok true)
    )
)

;; Verify craftsperson (owner only)
(define-public (verify-craftsperson (craftsperson principal))
    (let
        (
            (craft-data (unwrap! (map-get? craftspeople craftsperson) err-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set craftspeople craftsperson
            (merge craft-data {verified: true})
        )
        (ok true)
    )
)

;; Document skill
(define-public (document-skill
    (skill-name (string-ascii 100))
    (craft-type (string-ascii 50))
    (description-hash (string-ascii 64))
    (difficulty-level uint)
    (preservation-priority uint))
    (let
        (
            (caller tx-sender)
            (craft-data (unwrap! (map-get? craftspeople caller) err-not-master))
            (skill-id (var-get skill-nonce))
        )
        (asserts! (get verified craft-data) err-not-master)
        (asserts! (> (len skill-name) u0) err-invalid-input)
        (asserts! (<= difficulty-level u10) err-invalid-input)
        (asserts! (<= preservation-priority u10) err-invalid-input)
        
        (map-set craft-skills skill-id {
            skill-name: skill-name,
            craft-type: craft-type,
            master: caller,
            description-hash: description-hash,
            difficulty-level: difficulty-level,
            documented-at: stacks-block-height,
            preservation-priority: preservation-priority
        })
        
        (var-set skill-nonce (+ skill-id u1))
        (ok skill-id)
    )
)

;; Create apprenticeship
(define-public (create-apprenticeship (master principal) (craft-type (string-ascii 50)))
    (let
        (
            (caller tx-sender)
            (master-data (unwrap! (map-get? craftspeople master) err-not-master))
            (apprenticeship-id (var-get apprenticeship-nonce))
        )
        (asserts! (not (is-eq caller master)) err-invalid-input)
        (asserts! (get verified master-data) err-not-master)
        (asserts! (>= (get mastery-level master-data) (var-get min-mastery-level)) err-not-master)
        
        (map-set apprenticeships apprenticeship-id {
            master: master,
            apprentice: caller,
            craft-type: craft-type,
            status: "pending",
            started-at: stacks-block-height,
            completed-at: none,
            skills-learned: u0,
            proficiency-score: u0
        })
        
        (var-set apprenticeship-nonce (+ apprenticeship-id u1))
        (ok apprenticeship-id)
    )
)

;; Accept apprenticeship
(define-public (accept-apprenticeship (apprenticeship-id uint))
    (let
        (
            (caller tx-sender)
            (apprenticeship-data (unwrap! (map-get? apprenticeships apprenticeship-id) err-not-found))
        )
        (asserts! (is-eq caller (get master apprenticeship-data)) err-unauthorized)
        (asserts! (is-eq (get status apprenticeship-data) "pending") err-invalid-input)
        
        (map-set apprenticeships apprenticeship-id
            (merge apprenticeship-data {status: "active"})
        )
        (ok true)
    )
)

;; Record skill transfer
(define-public (record-skill-transfer (apprenticeship-id uint) (skill-id uint) (proficiency uint))
    (let
        (
            (caller tx-sender)
            (apprenticeship-data (unwrap! (map-get? apprenticeships apprenticeship-id) err-not-found))
            (skill-data (unwrap! (map-get? craft-skills skill-id) err-not-found))
        )
        (asserts! (is-eq caller (get master apprenticeship-data)) err-unauthorized)
        (asserts! (is-eq (get status apprenticeship-data) "active") err-invalid-input)
        (asserts! (<= proficiency u100) err-invalid-input)
        
        (map-set skill-transfers
            {apprenticeship-id: apprenticeship-id, skill-id: skill-id}
            {
                transfer-date: stacks-block-height,
                proficiency-achieved: proficiency,
                verified: true
            }
        )
        
        (map-set apprenticeships apprenticeship-id
            (merge apprenticeship-data {
                skills-learned: (+ (get skills-learned apprenticeship-data) u1),
                proficiency-score: (/ (+ (* (get proficiency-score apprenticeship-data) (get skills-learned apprenticeship-data)) proficiency)
                                      (+ (get skills-learned apprenticeship-data) u1))
            })
        )
        (ok true)
    )
)

;; Complete apprenticeship
(define-public (complete-apprenticeship (apprenticeship-id uint))
    (let
        (
            (caller tx-sender)
            (apprenticeship-data (unwrap! (map-get? apprenticeships apprenticeship-id) err-not-found))
            (master-data (unwrap! (map-get? craftspeople (get master apprenticeship-data)) err-not-found))
        )
        (asserts! (is-eq caller (get master apprenticeship-data)) err-unauthorized)
        (asserts! (is-eq (get status apprenticeship-data) "active") err-invalid-input)
        (asserts! (>= (get skills-learned apprenticeship-data) u3) err-invalid-input)
        
        (map-set apprenticeships apprenticeship-id
            (merge apprenticeship-data {
                status: "completed",
                completed-at: (some stacks-block-height)
            })
        )
        
        (map-set craftspeople (get master apprenticeship-data)
            (merge master-data {apprentices-trained: (+ (get apprentices-trained master-data) u1)})
        )
        (ok true)
    )
)

;; Update mastery level
(define-public (update-mastery-level (craftsperson principal) (new-level uint))
    (let
        (
            (craft-data (unwrap! (map-get? craftspeople craftsperson) err-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= new-level u100) err-invalid-input)
        
        (map-set craftspeople craftsperson
            (merge craft-data {mastery-level: new-level})
        )
        (ok true)
    )
)

;; Update minimum mastery level (owner only)
(define-public (update-min-mastery (new-min uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= new-min u100) err-invalid-input)
        (var-set min-mastery-level new-min)
        (ok true)
    )
)
