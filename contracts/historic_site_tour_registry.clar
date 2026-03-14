;; title: historic_site_tour_registry
;; version: 1.0.0
;; summary: Smart contract for Historic Site Tour Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)

(define-data-var next-site-id uint u1)
(define-data-var next-tour-id uint u1)

(define-map sites
  { site-id: uint }
  {
    name: (string-ascii 100),
    location: (string-ascii 200),
    description: (string-ascii 500),
    owner: principal,
    created-at: uint,
    active: bool
  }
)

(define-map tours
  { tour-id: uint }
  {
    site-id: uint,
    guide-name: (string-ascii 100),
    scheduled-date: uint,
    max-capacity: uint,
    current-attendees: uint,
    price: uint,
    active: bool
  }
)

(define-map tour-attendees
  { tour-id: uint, attendee: principal }
  { registered-at: uint }
)

(define-read-only (get-site (site-id uint))
  (map-get? sites { site-id: site-id })
)

(define-read-only (get-tour (tour-id uint))
  (map-get? tours { tour-id: tour-id })
)

(define-read-only (get-tour-attendee-count (tour-id uint))
  (match (map-get? tours { tour-id: tour-id })
    tour (ok (get current-attendees tour))
    (err ERR-NOT-FOUND)
  )
)

(define-public (register-historic-site (name (string-ascii 100)) (location (string-ascii 200)) (description (string-ascii 500)))
  (let ((site-id (var-get next-site-id)))
    (map-set sites
      { site-id: site-id }
      {
        name: name,
        location: location,
        description: description,
        owner: tx-sender,
        created-at: burn-block-height,
        active: true
      }
    )
    (var-set next-site-id (+ site-id u1))
    (ok site-id)
  )
)

(define-public (schedule-tour (site-id uint) (guide-name (string-ascii 100)) (scheduled-date uint) (max-capacity uint) (price uint))
  (match (map-get? sites { site-id: site-id })
    site
    (if (is-eq (get owner site) tx-sender)
      (let ((tour-id (var-get next-tour-id)))
        (map-set tours
          { tour-id: tour-id }
          {
            site-id: site-id,
            guide-name: guide-name,
            scheduled-date: scheduled-date,
            max-capacity: max-capacity,
            current-attendees: u0,
            price: price,
            active: true
          }
        )
        (var-set next-tour-id (+ tour-id u1))
        (ok tour-id)
      )
      (err ERR-UNAUTHORIZED)
    )
    (err ERR-NOT-FOUND)
  )
)

(define-public (register-for-tour (tour-id uint))
  (match (map-get? tours { tour-id: tour-id })
    tour
    (if (>= (get current-attendees tour) (get max-capacity tour))
      (err ERR-INVALID-INPUT)
      (match (map-get? tour-attendees { tour-id: tour-id, attendee: tx-sender })
        existing
        (err ERR-ALREADY-EXISTS)
        (begin
          (map-set tour-attendees
            { tour-id: tour-id, attendee: tx-sender }
            { registered-at: burn-block-height }
          )
          (map-set tours
            { tour-id: tour-id }
            (merge tour { current-attendees: (+ (get current-attendees tour) u1) })
          )
          (ok true)
        )
      )
    )
    (err ERR-NOT-FOUND)
  )
)

(define-public (deactivate-site (site-id uint))
  (match (map-get? sites { site-id: site-id })
    site
    (if (is-eq (get owner site) tx-sender)
      (begin
        (map-set sites
          { site-id: site-id }
          (merge site { active: false })
        )
        (ok true)
      )
      (err ERR-UNAUTHORIZED)
    )
    (err ERR-NOT-FOUND)
  )
)

(define-public (cancel-tour (tour-id uint))
  (match (map-get? tours { tour-id: tour-id })
    tour
    (match (map-get? sites { site-id: (get site-id tour) })
      site
      (if (is-eq (get owner site) tx-sender)
        (begin
          (map-set tours
            { tour-id: tour-id }
            (merge tour { active: false })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
    (err ERR-NOT-FOUND)
  )
)
