;; Weave - Decentralized Volunteer Coordination Platform
;; A smart contract for managing volunteer opportunities, verifications, and reputation

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-params (err u104))
(define-constant err-already-verified (err u105))
(define-constant err-not-completed (err u106))

;; Data Variables
(define-data-var next-opportunity-id uint u0)
(define-data-var next-activity-id uint u0)

;; Data Maps

;; Volunteer Opportunities
(define-map opportunities
    { opportunity-id: uint }
    {
        organization: principal,
        title: (string-ascii 100),
        description: (string-ascii 500),
        required-skills: (list 5 (string-ascii 50)),
        impact-points: uint,
        active: bool,
        verification-type: (string-ascii 20),
        created-at: uint
    }
)

;; Volunteer Activities (completed work)
(define-map activities
    { activity-id: uint }
    {
        opportunity-id: uint,
        volunteer: principal,
        status: (string-ascii 20), ;; "pending", "verified", "rejected"
        impact-points-earned: uint,
        verification-data: (string-ascii 200),
        verified-by: (optional principal),
        completed-at: uint,
        verified-at: (optional uint)
    }
)

;; Volunteer Profiles (Skill Graph & Reputation)
(define-map volunteer-profiles
    { volunteer: principal }
    {
        total-impact-points: uint,
        activities-completed: uint,
        skills: (list 10 (string-ascii 50)),
        reputation-score: uint,
        joined-at: uint
    }
)

;; Organization Registry
(define-map organizations
    { organization: principal }
    {
        name: (string-ascii 100),
        verified: bool,
        total-opportunities: uint,
        stake-amount: uint,
        registered-at: uint
    }
)

;; Volunteer -> Opportunity Applications
(define-map opportunity-applications
    { opportunity-id: uint, volunteer: principal }
    { applied-at: uint, accepted: bool }
)

;; Read-only functions

(define-read-only (get-opportunity (opportunity-id uint))
    (map-get? opportunities { opportunity-id: opportunity-id })
)

(define-read-only (get-activity (activity-id uint))
    (map-get? activities { activity-id: activity-id })
)

(define-read-only (get-volunteer-profile (volunteer principal))
    (map-get? volunteer-profiles { volunteer: volunteer })
)

(define-read-only (get-organization (organization principal))
    (map-get? organizations { organization: organization })
)

(define-read-only (get-volunteer-application (opportunity-id uint) (volunteer principal))
    (map-get? opportunity-applications { opportunity-id: opportunity-id, volunteer: volunteer })
)

(define-read-only (get-next-opportunity-id)
    (var-get next-opportunity-id)
)

(define-read-only (get-next-activity-id)
    (var-get next-activity-id)
)

;; Public functions

;; Register as an organization
(define-public (register-organization (name (string-ascii 100)) (stake-amount uint))
    (let
        (
            (caller tx-sender)
        )
        (asserts! (is-none (map-get? organizations { organization: caller })) err-already-exists)
        (asserts! (> stake-amount u0) err-invalid-params)
        
        (try! (stx-transfer? stake-amount caller (as-contract tx-sender)))
        
        (ok (map-set organizations
            { organization: caller }
            {
                name: name,
                verified: false,
                total-opportunities: u0,
                stake-amount: stake-amount,
                registered-at: block-height
            }
        ))
    )
)

;; Create a volunteer opportunity
(define-public (create-opportunity 
    (title (string-ascii 100))
    (description (string-ascii 500))
    (required-skills (list 5 (string-ascii 50)))
    (impact-points uint)
    (verification-type (string-ascii 20))
)
    (let
        (
            (caller tx-sender)
            (opportunity-id (var-get next-opportunity-id))
            (org-data (unwrap! (map-get? organizations { organization: caller }) err-unauthorized))
        )
        (asserts! (> impact-points u0) err-invalid-params)
        
        (map-set opportunities
            { opportunity-id: opportunity-id }
            {
                organization: caller,
                title: title,
                description: description,
                required-skills: required-skills,
                impact-points: impact-points,
                active: true,
                verification-type: verification-type,
                created-at: block-height
            }
        )
        
        (map-set organizations
            { organization: caller }
            (merge org-data { total-opportunities: (+ (get total-opportunities org-data) u1) })
        )
        
        (var-set next-opportunity-id (+ opportunity-id u1))
        (ok opportunity-id)
    )
)

;; Register as a volunteer (create profile)
(define-public (register-volunteer (skills (list 10 (string-ascii 50))))
    (let
        (
            (caller tx-sender)
        )
        (asserts! (is-none (map-get? volunteer-profiles { volunteer: caller })) err-already-exists)
        
        (ok (map-set volunteer-profiles
            { volunteer: caller }
            {
                total-impact-points: u0,
                activities-completed: u0,
                skills: skills,
                reputation-score: u100, ;; Start with base reputation
                joined-at: block-height
            }
        ))
    )
)

;; Apply to a volunteer opportunity
(define-public (apply-to-opportunity (opportunity-id uint))
    (let
        (
            (caller tx-sender)
            (opportunity (unwrap! (map-get? opportunities { opportunity-id: opportunity-id }) err-not-found))
        )
        (asserts! (is-some (map-get? volunteer-profiles { volunteer: caller })) err-unauthorized)
        (asserts! (get active opportunity) err-invalid-params)
        (asserts! (is-none (map-get? opportunity-applications { opportunity-id: opportunity-id, volunteer: caller })) err-already-exists)
        
        (ok (map-set opportunity-applications
            { opportunity-id: opportunity-id, volunteer: caller }
            { applied-at: block-height, accepted: false }
        ))
    )
)

;; Organization accepts volunteer application
(define-public (accept-volunteer (opportunity-id uint) (volunteer principal))
    (let
        (
            (caller tx-sender)
            (opportunity (unwrap! (map-get? opportunities { opportunity-id: opportunity-id }) err-not-found))
            (application (unwrap! (map-get? opportunity-applications { opportunity-id: opportunity-id, volunteer: volunteer }) err-not-found))
        )
        (asserts! (is-eq caller (get organization opportunity)) err-unauthorized)
        
        (ok (map-set opportunity-applications
            { opportunity-id: opportunity-id, volunteer: volunteer }
            (merge application { accepted: true })
        ))
    )
)

;; Submit completed volunteer activity
(define-public (submit-activity (opportunity-id uint) (verification-data (string-ascii 200)))
    (let
        (
            (caller tx-sender)
            (activity-id (var-get next-activity-id))
            (opportunity (unwrap! (map-get? opportunities { opportunity-id: opportunity-id }) err-not-found))
            (application (unwrap! (map-get? opportunity-applications { opportunity-id: opportunity-id, volunteer: caller }) err-not-found))
        )
        (asserts! (get accepted application) err-unauthorized)
        
        (map-set activities
            { activity-id: activity-id }
            {
                opportunity-id: opportunity-id,
                volunteer: caller,
                status: "pending",
                impact-points-earned: u0,
                verification-data: verification-data,
                verified-by: none,
                completed-at: block-height,
                verified-at: none
            }
        )
        
        (var-set next-activity-id (+ activity-id u1))
        (ok activity-id)
    )
)

;; Verify completed volunteer activity (by organization or automated system)
(define-public (verify-activity (activity-id uint) (approved bool))
    (let
        (
            (caller tx-sender)
            (activity (unwrap! (map-get? activities { activity-id: activity-id }) err-not-found))
            (opportunity (unwrap! (map-get? opportunities { opportunity-id: (get opportunity-id activity) }) err-not-found))
            (volunteer-profile (unwrap! (map-get? volunteer-profiles { volunteer: (get volunteer activity) }) err-not-found))
        )
        (asserts! (is-eq caller (get organization opportunity)) err-unauthorized)
        (asserts! (is-eq (get status activity) "pending") err-already-verified)
        
        (if approved
            (begin
                ;; Update activity as verified
                (map-set activities
                    { activity-id: activity-id }
                    (merge activity {
                        status: "verified",
                        impact-points-earned: (get impact-points opportunity),
                        verified-by: (some caller),
                        verified-at: (some block-height)
                    })
                )
                
                ;; Update volunteer profile
                (map-set volunteer-profiles
                    { volunteer: (get volunteer activity) }
                    {
                        total-impact-points: (+ (get total-impact-points volunteer-profile) (get impact-points opportunity)),
                        activities-completed: (+ (get activities-completed volunteer-profile) u1),
                        skills: (get skills volunteer-profile),
                        reputation-score: (+ (get reputation-score volunteer-profile) u10), ;; Increase reputation
                        joined-at: (get joined-at volunteer-profile)
                    }
                )
                (ok true)
            )
            (begin
                ;; Reject activity
                (map-set activities
                    { activity-id: activity-id }
                    (merge activity {
                        status: "rejected",
                        verified-by: (some caller),
                        verified-at: (some block-height)
                    })
                )
                (ok false)
            )
        )
    )
)

;; Update volunteer skills
(define-public (update-skills (new-skills (list 10 (string-ascii 50))))
    (let
        (
            (caller tx-sender)
            (profile (unwrap! (map-get? volunteer-profiles { volunteer: caller }) err-not-found))
        )
        (ok (map-set volunteer-profiles
            { volunteer: caller }
            (merge profile { skills: new-skills })
        ))
    )
)

;; Deactivate opportunity
(define-public (deactivate-opportunity (opportunity-id uint))
    (let
        (
            (caller tx-sender)
            (opportunity (unwrap! (map-get? opportunities { opportunity-id: opportunity-id }) err-not-found))
        )
        (asserts! (is-eq caller (get organization opportunity)) err-unauthorized)
        
        (ok (map-set opportunities
            { opportunity-id: opportunity-id }
            (merge opportunity { active: false })
        ))
    )
)