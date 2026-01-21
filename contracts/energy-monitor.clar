
;; title: energy-monitor
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-INVALID-READING u400)

;; data vars
;;

(define-data-var next-facility-id uint u0)
(define-data-var next-reading-id uint u0)
(define-data-var next-equipment-id uint u0)
(define-data-var total-consumption uint u0)

;; data maps
;;

(define-map facilities
  { id: uint }
  { facility-name: (string-ascii 256), location: (string-ascii 128), square-feet: uint, baseline-consumption: uint }
)

(define-map energy-readings
  { id: uint }
  { facility-id: uint, timestamp: uint, consumption-kwh: uint, temperature: uint }
)

(define-map equipment-efficiency
  { id: uint }
  { facility-id: uint, equipment-type: (string-ascii 128), efficiency-rating: uint, annual-savings: uint }
)

;; public functions
;;

(define-public (register-facility (name (string-ascii 256)) (location (string-ascii 128)) (sqft uint) (baseline uint))
  (let ((new-id (var-get next-facility-id)))
    (begin
      (map-set facilities { id: new-id }
        { facility-name: name, location: location, square-feet: sqft, baseline-consumption: baseline }
      )
      (var-set next-facility-id (+ new-id u1))
      (ok new-id)
    )
  )
)

(define-public (record-energy-reading (facility-id uint) (kwh uint) (temp uint))
  (match (map-get? facilities { id: facility-id })
    facility
      (let ((reading-id (var-get next-reading-id)))
        (begin
          (map-set energy-readings { id: reading-id }
            { facility-id: facility-id, timestamp: burn-block-height, consumption-kwh: kwh, temperature: temp }
          )
          (var-set next-reading-id (+ reading-id u1))
          (var-set total-consumption (+ (var-get total-consumption) kwh))
          (ok reading-id)
        )
      )
    (err ERR-NOT-FOUND)
  )
)

(define-public (log-equipment-optimization (facility-id uint) (equipment (string-ascii 128)) (efficiency uint) (savings uint))
  (match (map-get? facilities { id: facility-id })
    facility
      (let ((eq-id (var-get next-equipment-id)))
        (begin
          (map-set equipment-efficiency { id: eq-id }
            { facility-id: facility-id, equipment-type: equipment, efficiency-rating: efficiency, annual-savings: savings }
          )
          (var-set next-equipment-id (+ eq-id u1))
          (ok eq-id)
        )
      )
    (err ERR-NOT-FOUND)
  )
)

;; read only functions
;;

(define-read-only (get-facility (id uint))
  (map-get? facilities { id: id })
)

(define-read-only (get-reading (id uint))
  (map-get? energy-readings { id: id })
)

(define-read-only (get-equipment (id uint))
  (map-get? equipment-efficiency { id: id })
)

(define-read-only (get-total-consumption)
  (ok (var-get total-consumption))
)

(define-read-only (get-facility-baseline (facility-id uint))
  (match (map-get? facilities { id: facility-id })
    facility (ok (get baseline-consumption facility))
    (err ERR-NOT-FOUND)
  )
)

;; private functions
;;

