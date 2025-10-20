;; PropertyLedger: Decentralized Real Estate Property Registry
;; Version: 1.0.0

(define-constant ERR-UNAUTHORIZED-ACCESS (err u1))
(define-constant ERR-PROPERTY-NOT-EXISTS (err u2))
(define-constant ERR-ALREADY-LISTED (err u3))
(define-constant ERR-INVALID-STATE (err u4))
(define-constant ERR-INVALID-VALUATION (err u5))
(define-constant ERR-INVALID-PROPERTY-TYPE (err u6))
(define-constant ERR-INVALID-CONDITION (err u7))
(define-constant ERR-INVALID-PROPERTY-NAME (err u8))
(define-constant ERR-INVALID-DETAILS (err u9))

(define-constant MIN-VALUATION u50000)

(define-data-var next-property-id uint u1)

(define-map real-estate-properties
    uint
    {
        owner: principal,
        property-name: (string-utf8 50),
        details: (string-utf8 200),
        property-type: (string-utf8 15),
        condition: (string-utf8 10),
        registry-status: (string-utf8 15),
        valuation-usd: uint
    }
)

(define-private (validate-property-type (property-type (string-utf8 15)))
    (or 
        (is-eq property-type u"Residential")
        (is-eq property-type u"Commercial")
        (is-eq property-type u"Industrial")
        (is-eq property-type u"Agricultural")
        (is-eq property-type u"Mixed-Use")
        (is-eq property-type u"Vacant-Land")
    )
)

(define-private (validate-condition (condition (string-utf8 10)))
    (or 
        (is-eq condition u"Excellent")
        (is-eq condition u"Good")
        (is-eq condition u"Fair")
        (is-eq condition u"Poor")
        (is-eq condition u"Renovation")
    )
)

(define-private (validate-text-content (text (string-utf8 200)) (min-length uint) (max-length uint))
    (let 
        (
            (text-length (len text))
        )
        (and 
            (>= text-length min-length)
            (<= text-length max-length)
        )
    )
)

(define-public (register-property 
    (property-name (string-utf8 50))
    (details (string-utf8 200))
    (property-type (string-utf8 15))
    (condition (string-utf8 10))
    (valuation-usd uint)
)
    (let
        (
            (property-id (var-get next-property-id))
        )
        (asserts! (validate-text-content property-name u3 u50) ERR-INVALID-PROPERTY-NAME)
        (asserts! (validate-text-content details u10 u200) ERR-INVALID-DETAILS)
        (asserts! (>= valuation-usd MIN-VALUATION) ERR-INVALID-VALUATION)
        (asserts! (validate-property-type property-type) ERR-INVALID-PROPERTY-TYPE)
        (asserts! (validate-condition condition) ERR-INVALID-CONDITION)
        
        (map-set real-estate-properties property-id {
            owner: tx-sender,
            property-name: property-name,
            details: details,
            property-type: property-type,
            condition: condition,
            registry-status: u"active",
            valuation-usd: valuation-usd
        })
        (var-set next-property-id (+ property-id u1))
        (ok property-id)
    )
)

(define-public (unregister-property (property-id uint))
    (let
        (
            (property (unwrap! (map-get? real-estate-properties property-id) ERR-PROPERTY-NOT-EXISTS))
        )
        (asserts! (is-eq tx-sender (get owner property)) ERR-UNAUTHORIZED-ACCESS)
        (asserts! (is-eq (get registry-status property) u"active") ERR-INVALID-STATE)
        (ok (map-set real-estate-properties property-id (merge property { registry-status: u"archived" })))
    )
)

(define-read-only (get-property (property-id uint))
    (ok (map-get? real-estate-properties property-id))
)

(define-read-only (get-owner (property-id uint))
    (ok (get owner (unwrap! (map-get? real-estate-properties property-id) ERR-PROPERTY-NOT-EXISTS)))
)