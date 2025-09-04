
;; title: healthcare-coordination
;; version: 1.0.0
;; summary: Home Healthcare Coordination Platform
;; description: A comprehensive smart contract for managing patient care, caregiver scheduling,
;;              medication management, family communication, and health status monitoring.

;; Error constants
(define-constant ERR_NOT_AUTHORIZED (err u401))
(define-constant ERR_NOT_FOUND (err u404))
(define-constant ERR_INVALID_INPUT (err u400))
(define-constant ERR_ALREADY_EXISTS (err u409))
(define-constant ERR_APPOINTMENT_CONFLICT (err u422))

;; Status constants
(define-constant STATUS_ACTIVE u1)
(define-constant STATUS_INACTIVE u2)
(define-constant STATUS_COMPLETED u3)
(define-constant STATUS_CANCELLED u4)

;; Data variables
(define-data-var patient-counter uint u0)
(define-data-var caregiver-counter uint u0)
(define-data-var appointment-counter uint u0)
(define-data-var medication-counter uint u0)

;; Patient profile data map
(define-map patients
  { patient-id: uint }
  {
    name: (string-ascii 64),
    age: uint,
    address: (string-ascii 128),
    emergency-contact: (string-ascii 128),
    medical-conditions: (string-ascii 256),
    authorized-family: (list 5 principal),
    status: uint,
    created-by: principal
  }
)

;; Caregiver profile data map
(define-map caregivers
  { caregiver-id: uint }
  {
    name: (string-ascii 64),
    specialization: (string-ascii 64),
    contact: (string-ascii 128),
    availability: (string-ascii 256),
    rating: uint,
    status: uint,
    registered-by: principal
  }
)

;; Appointment scheduling data map
(define-map appointments
  { appointment-id: uint }
  {
    patient-id: uint,
    caregiver-id: uint,
    date-time: uint,
    duration: uint,
    service-type: (string-ascii 128),
    notes: (string-ascii 256),
    status: uint,
    created-by: principal
  }
)

;; Medication management data map
(define-map medications
  { medication-id: uint }
  {
    patient-id: uint,
    name: (string-ascii 64),
    dosage: (string-ascii 32),
    frequency: (string-ascii 32),
    start-date: uint,
    end-date: uint,
    instructions: (string-ascii 256),
    prescribed-by: principal,
    status: uint
  }
)

;; Health status monitoring data map
(define-map health-records
  { record-id: uint }
  {
    patient-id: uint,
    vital-signs: (string-ascii 128),
    symptoms: (string-ascii 256),
    recorded-date: uint,
    recorded-by: principal,
    notes: (string-ascii 256)
  }
)

;; Family communication messages data map
(define-map family-messages
  { message-id: uint }
  {
    patient-id: uint,
    sender: principal,
    message: (string-ascii 512),
    timestamp: uint,
    message-type: (string-ascii 32)
  }
)

;; Authorization maps
(define-map patient-authorized-family
  { patient-id: uint, family-member: principal }
  { authorized: bool }
)

;; Public functions

;; Register a new patient
(define-public (register-patient (name (string-ascii 64)) (age uint) (address (string-ascii 128)) 
                                (emergency-contact (string-ascii 128)) (medical-conditions (string-ascii 256))
                                (authorized-family (list 5 principal)))
  (let (
    (patient-id (+ (var-get patient-counter) u1))
  )
    (map-set patients 
      { patient-id: patient-id }
      {
        name: name,
        age: age,
        address: address,
        emergency-contact: emergency-contact,
        medical-conditions: medical-conditions,
        authorized-family: authorized-family,
        status: STATUS_ACTIVE,
        created-by: tx-sender
      }
    )
    (var-set patient-counter patient-id)
    ;; Authorize family members
    (map authorize-family-member authorized-family)
    (ok patient-id)
  )
)

;; Register a new caregiver
(define-public (register-caregiver (name (string-ascii 64)) (specialization (string-ascii 64))
                                  (contact (string-ascii 128)) (availability (string-ascii 256)))
  (let (
    (caregiver-id (+ (var-get caregiver-counter) u1))
  )
    (map-set caregivers
      { caregiver-id: caregiver-id }
      {
        name: name,
        specialization: specialization,
        contact: contact,
        availability: availability,
        rating: u5,
        status: STATUS_ACTIVE,
        registered-by: tx-sender
      }
    )
    (var-set caregiver-counter caregiver-id)
    (ok caregiver-id)
  )
)

;; Schedule an appointment
(define-public (schedule-appointment (patient-id uint) (caregiver-id uint) (date-time uint)
                                   (duration uint) (service-type (string-ascii 128)) (notes (string-ascii 256)))
  (let (
    (appointment-id (+ (var-get appointment-counter) u1))
    (patient (unwrap! (map-get? patients { patient-id: patient-id }) ERR_NOT_FOUND))
    (caregiver (unwrap! (map-get? caregivers { caregiver-id: caregiver-id }) ERR_NOT_FOUND))
  )
    (asserts! (or (is-eq tx-sender (get created-by patient))
                  (is-authorized-family-member patient-id tx-sender)) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status patient) STATUS_ACTIVE) ERR_INVALID_INPUT)
    (asserts! (is-eq (get status caregiver) STATUS_ACTIVE) ERR_INVALID_INPUT)
    
    (map-set appointments
      { appointment-id: appointment-id }
      {
        patient-id: patient-id,
        caregiver-id: caregiver-id,
        date-time: date-time,
        duration: duration,
        service-type: service-type,
        notes: notes,
        status: STATUS_ACTIVE,
        created-by: tx-sender
      }
    )
    (var-set appointment-counter appointment-id)
    (ok appointment-id)
  )
)

;; Add medication for a patient
(define-public (add-medication (patient-id uint) (name (string-ascii 64)) (dosage (string-ascii 32))
                              (frequency (string-ascii 32)) (start-date uint) (end-date uint)
                              (instructions (string-ascii 256)))
  (let (
    (medication-id (+ (var-get medication-counter) u1))
    (patient (unwrap! (map-get? patients { patient-id: patient-id }) ERR_NOT_FOUND))
  )
    (asserts! (or (is-eq tx-sender (get created-by patient))
                  (is-authorized-family-member patient-id tx-sender)) ERR_NOT_AUTHORIZED)
    
    (map-set medications
      { medication-id: medication-id }
      {
        patient-id: patient-id,
        name: name,
        dosage: dosage,
        frequency: frequency,
        start-date: start-date,
        end-date: end-date,
        instructions: instructions,
        prescribed-by: tx-sender,
        status: STATUS_ACTIVE
      }
    )
    (var-set medication-counter medication-id)
    (ok medication-id)
  )
)

;; Record health status
(define-public (record-health-status (patient-id uint) (vital-signs (string-ascii 128))
                                   (symptoms (string-ascii 256)) (notes (string-ascii 256)))
  (let (
    (record-id (+ (var-get medication-counter) u1))
    (patient (unwrap! (map-get? patients { patient-id: patient-id }) ERR_NOT_FOUND))
  )
    (asserts! (or (is-eq tx-sender (get created-by patient))
                  (is-authorized-family-member patient-id tx-sender)) ERR_NOT_AUTHORIZED)
    
    (map-set health-records
      { record-id: record-id }
      {
        patient-id: patient-id,
        vital-signs: vital-signs,
        symptoms: symptoms,
        recorded-date: stacks-block-height,
        recorded-by: tx-sender,
        notes: notes
      }
    )
    (ok record-id)
  )
)

;; Send family message
(define-public (send-family-message (patient-id uint) (message (string-ascii 512)) (message-type (string-ascii 32)))
  (let (
    (message-id (+ (var-get appointment-counter) u1))
    (patient (unwrap! (map-get? patients { patient-id: patient-id }) ERR_NOT_FOUND))
  )
    (asserts! (or (is-eq tx-sender (get created-by patient))
                  (is-authorized-family-member patient-id tx-sender)) ERR_NOT_AUTHORIZED)
    
    (map-set family-messages
      { message-id: message-id }
      {
        patient-id: patient-id,
        sender: tx-sender,
        message: message,
        timestamp: stacks-block-height,
        message-type: message-type
      }
    )
    (ok message-id)
  )
)

;; Update appointment status
(define-public (update-appointment-status (appointment-id uint) (new-status uint))
  (let (
    (appointment (unwrap! (map-get? appointments { appointment-id: appointment-id }) ERR_NOT_FOUND))
  )
    (asserts! (is-eq tx-sender (get created-by appointment)) ERR_NOT_AUTHORIZED)
    (asserts! (or (is-eq new-status STATUS_COMPLETED) (is-eq new-status STATUS_CANCELLED)) ERR_INVALID_INPUT)
    
    (map-set appointments
      { appointment-id: appointment-id }
      (merge appointment { status: new-status })
    )
    (ok true)
  )
)

;; Read-only functions

;; Get patient information
(define-read-only (get-patient (patient-id uint))
  (map-get? patients { patient-id: patient-id })
)

;; Get caregiver information
(define-read-only (get-caregiver (caregiver-id uint))
  (map-get? caregivers { caregiver-id: caregiver-id })
)

;; Get appointment details
(define-read-only (get-appointment (appointment-id uint))
  (map-get? appointments { appointment-id: appointment-id })
)

;; Get medication information
(define-read-only (get-medication (medication-id uint))
  (map-get? medications { medication-id: medication-id })
)

;; Get health record
(define-read-only (get-health-record (record-id uint))
  (map-get? health-records { record-id: record-id })
)

;; Get family message
(define-read-only (get-family-message (message-id uint))
  (map-get? family-messages { message-id: message-id })
)

;; Check if family member is authorized
(define-read-only (is-authorized-family-member (patient-id uint) (family-member principal))
  (default-to false (get authorized (map-get? patient-authorized-family { patient-id: patient-id, family-member: family-member })))
)

;; Get current counters
(define-read-only (get-counters)
  {
    patients: (var-get patient-counter),
    caregivers: (var-get caregiver-counter),
    appointments: (var-get appointment-counter),
    medications: (var-get medication-counter)
  }
)

;; Private functions

;; Helper function to authorize family members
(define-private (authorize-family-member (family-member principal))
  (let (
    (patient-id (var-get patient-counter))
  )
    (map-set patient-authorized-family
      { patient-id: patient-id, family-member: family-member }
      { authorized: true }
    )
    true
  )
)

