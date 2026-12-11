; TOLAC eligibility screening 
; The system should support clinician counseling, 
; not independently authorize a delivery plan as the ultimate decision 
; to undergo TOLAC or a repeat cesarean delivery 
; should be made by the patient in consultation with her obstetrician or obstetric care provider.

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; FACT TEMPLATES
;; not-collected is just a internal placeholder rather than an answer option with complete-information assumption
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(deftemplate patient
  (slot name (type STRING))
  (slot prior-csections (type INTEGER)
    (range 0 20) (default ?NONE))
  ; List one uterine incision per previous C-section.
  (multislot uterine-incisions (type SYMBOL)
    (allowed-symbols low-transverse low-vertical classical t-incision unknown)
    (cardinality 0 20) (default))

  ; Ever had uterine rupture / extensive transfundal surgery / placenta-previa.
  (slot prior-uterine-rupture (type SYMBOL)
    (allowed-symbols yes no not-collected) (default not-collected))
  (slot extensive-transfundal-surgery (type SYMBOL)
    (allowed-symbols yes no not-collected) (default not-collected))
  (slot placenta-previa (type SYMBOL)
    (allowed-symbols yes no not-collected) (default not-collected))

  ; Other clinician-confirmed contraindication to vaginal delivery.
  (slot other-vaginal-contraindication (type SYMBOL)
    (allowed-symbols yes no not-collected) (default not-collected))
  (slot current-twin-pregnancy (type SYMBOL)
    (allowed-symbols yes no not-collected) (default not-collected))
  (slot eligible-for-vaginal-twin-delivery (type SYMBOL)
    (allowed-symbols yes no not-collected) (default not-collected))
    ;; not-collected could also mean not applicable if no for current-twin-pregnancy

  ; High clinical suspicion of a classical incision, if scar is unknown.
  (slot suspected-classical-scar (type SYMBOL)
    (allowed-symbols yes no not-collected) (default not-collected))

  ; Capability of the planned delivery facility.
  (slot emergency-csection-available (type SYMBOL)
    (allowed-symbols yes no not-collected) (default not-collected))

  ; Preserve the user's numeric types and ranges. Allow the symbol not-collected
  ; because these measurements are not collected until Stage 3.
  (slot bmi (type NUMBER SYMBOL)
    (range 10 100) (allowed-symbols not-collected) (default not-collected))
  (slot gestational-weeks (type INTEGER SYMBOL)
    (range 0 45) (allowed-symbols not-collected) (default not-collected))
  (slot estimated-fetal-weight-g (type NUMBER SYMBOL)
    (range 100 7000) (allowed-symbols not-collected) (default not-collected))
  (slot prior-vaginal-delivery (type SYMBOL)
    (allowed-symbols yes no not-collected) (default not-collected)))

; One patient can have multiple findings.
(deftemplate finding
  (slot category (type SYMBOL)
    (allowed-symbols inclusion review blocker dataerror not-applicable
      counseling facility-warning not-collected))
  (slot message (type STRING) ))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; TEMPLATES TO TRACK WHICH STAGE THE PATIENT REACHED AND WHAT IS THE FINAL DECISION
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; This fact records progress. Stage1-status passed means ready to assess, NOT eligible.
(deftemplate stage_reached
  (slot stage1-status (allowed-symbols pending passed outside-scope dataerror))
  (slot stage2-status (allowed-symbols pending blocker-found no-blocker-found)))

; One final decision per patient per assessment run.
(deftemplate decision
  (slot status (type SYMBOL)
    (allowed-symbols potential-candidate not-candidate individualized-review-needed
      insufficient-information not-applicable data-error pending)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; STAGE 1: Prior cesarean history 
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(defrule initialize
  (declare (salience 1000))
    =>
    (assert (stage_reached (stage1-status pending) (stage2-status pending)))
    (assert (decision (status pending))))


(defrule reading_input_initial
  (declare (salience 999))
    =>
    (printout t "Enter patient name: ")
    (bind ?name (readline))
    (printout t "Enter number of previous cesarean deliveries (0-20): ")
    (bind ?num_csections (read))
    (printout t "Enter type of uterine incision for each previous cesarean delivery/deliveries (low-transverse low-vertical classical t-incision unknown): ")
    (bind ?incision_type (explode$ (readline))) 

    (assert (patient (name ?name) (prior-csections ?num_csections) (uterine-incisions ?incision_type) )))
    
(defrule no-prior-csection
  (declare (salience 50))
  (patient (prior-csections 0))
  =>
  (assert (finding (category not-applicable)
                   (message "No prior cesarean: TOLAC assessment is not applicable."))))

(defrule inconsistent-incision-history
  (declare (salience 50))
  (patient (prior-csections ?n)
           (uterine-incisions $?incisions))
  (test (neq ?n (length$ ?incisions)))
  =>
  (assert (finding (category dataerror)
                   (message "Data error: Num of csection and Num of incision doesn't match."))))

(defrule more-than-two-prior-csections
  (declare (salience 50))
  (patient (prior-csections ?n&:(> ?n 2)))
  =>
  (assert (finding (category review)
                   (message "Three or more prior cesareans: limited evidence available, individualized candidate assessment required."))))

(defrule one-prior-low-transverse
  ;set priority to the rule
  (declare (salience 50)) 
  (patient (prior-csections 1)
           (uterine-incisions low-transverse))
  =>
  (assert (finding (category inclusion)
                   (message "One prior low-transverse cesarean: should be counseled about and offered TOLAC conditional on absence of contraindications"))))

(defrule two-prior-low-transverse
  (declare (salience 50))
  (patient (prior-csections 2)
           (uterine-incisions low-transverse low-transverse))
  =>
  (assert (finding (category review)
                   (message "Two prior low-transverse cesareans: individualized candidate assessment required."))))

(defrule prior-low-vertical-scar
  (declare (salience 50))
  (patient (prior-csections 1)
           (uterine-incisions low-vertical))
  =>
  (assert (finding (category review)
                   (message "Prior low-vertical incision: TOLAC may be considered."))))

(defrule prior-unknown-scar
  (declare (salience 50))
  (patient (prior-csections 1)
           (uterine-incisions unknown))
  =>
  (assert (finding (category review)
                   (message "Unknown uterine incision: TOLAC may be considered if no high suspicion of classical scar."))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; STAGE 1 assessment finished, update 'finding', 'stage_reached', and 'decision'
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(defrule stage1-check-dataerror "Rule to define a person who have a data error"
      (declare (salience 45))
      (finding (category dataerror))
      ?f1 <-(stage_reached (stage1-status pending) (stage2-status pending))
      ?f2 <-(decision (status pending))
    =>
    (modify ?f1 (stage1-status dataerror))
    (modify ?f2 (status data-error)))

(defrule stage1-check-outofscope "Rule to define a person who are outside scope"
      (declare (salience 44))
      (finding (category not-applicable))
      ?f1 <-(stage_reached (stage1-status pending) (stage2-status pending))
      ?f2 <-(decision (status pending))
    =>
    (modify ?f1 (stage1-status outside-scope))
    (modify ?f2 (status not-applicable)))

(defrule stage1-check-inclusion "Rule to define a person who should be included after stage1"
      (declare (salience 44))
      (finding (category inclusion))
      ?f1 <-(stage_reached (stage1-status pending) (stage2-status pending))
      ?f2 <-(decision (status pending))
    =>
    (modify ?f1 (stage1-status passed))
    (modify ?f2 (status potential-candidate)))
    
(defrule stage1-check-review "Rule to define a person who should be further reviewed"
      (declare (salience 43))
      (finding (category review))
      ?f1 <-(stage_reached (stage1-status pending) (stage2-status pending))
      ?f2 <-(decision (status pending))
    =>
    (modify ?f1 (stage1-status passed))
    (modify ?f2 (status individualized-review-needed)))

(defrule stage1-other-conditions
      (declare (salience 42))

      (patient (prior-csections ?n))
      (test (> ?n 0))

      ?f1 <- (stage_reached (stage1-status pending))

      (not (finding (category dataerror)))
      (not (finding (category not-applicable)))
  =>
  (modify ?f1 (stage1-status passed)))


(defrule stage1-possibly-eligible
    (declare (salience 41))
    (stage_reached (stage1-status passed))
    =>
    (printout t "___________" crlf)
    (printout t "This patient passed stage1 prior cesarean delivery assessment. Ready for the stage2 contraindications assessment." crlf)
    (printout t "___________" crlf)
    (assert (start_stage2 yes))
)

(defrule stage1-not-eligible-inclusion
    (declare (salience 41))
    (stage_reached (stage1-status dataerror | outside-scope))
    =>
    (printout t "___________" crlf)
    (printout t "This patient didn't pass stage1 prior cesarean delivery assessment. NOT eligible for the stage2 contraindications assessment." crlf)
    (printout t "___________" crlf)
    (assert (assessment-completed yes))
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; STAGE 2: Contraindications
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;collect information for stage2

(defrule reading_input_stage2
  (declare (salience 40))
  (start_stage2 yes)
  (stage_reached (stage1-status passed) (stage2-status pending))
  (not (stage2-input-completed yes))
  ?p <- (patient (prior-csections ?n) (uterine-incisions $?incisions))
    =>
    (if (and (eq ?n 1)
         (member$ unknown ?incisions))
         then
         (printout t "If you had one prior c-section with unknown scar, and with highly suspicious of a classical uterine incision? (yes no)")
         (bind ?suspected-classical-scar (read))
         else
         (bind ?suspected-classical-scar not-collected))
         ;; here not-collected means not-applicable

    (printout t "Has the patient ever had experienced uterine rupture? (yes no)")
    (bind ?prior-uterine-rupture (read))
    (printout t "Has the patient ever had an extensive transfundal uterine surgery? (yes no)")
    (bind ?extensive-transfundal-surgery (read))
    (printout t "Is the patient currently have a placenta previa? (yes no)")
    (bind ?placenta-previa (read))
    (printout t "Is the patient currently have a twin pregnancy? (yes no)")
    (bind ?current-twin-pregnancy (read))
    (if (eq ?current-twin-pregnancy yes)
      then
        (printout t "If so, is the patient an appropriate candidate for twin vaginal delivery? (yes no)")
        (bind ?eligible-for-vaginal-twin-delivery (read))
      else
        (bind ?eligible-for-vaginal-twin-delivery not-collected))
    (printout t "Are there any other vaginal contraindications? (yes no)")
    (bind ?other-vaginal-contraindication (read))

    (modify ?p (suspected-classical-scar ?suspected-classical-scar) (prior-uterine-rupture ?prior-uterine-rupture) 
      (extensive-transfundal-surgery ?extensive-transfundal-surgery) (placenta-previa ?placenta-previa) 
      (current-twin-pregnancy ?current-twin-pregnancy) (eligible-for-vaginal-twin-delivery ?eligible-for-vaginal-twin-delivery) 
      (other-vaginal-contraindication ?other-vaginal-contraindication)) 
    (assert (stage2-input-completed yes)))


(defrule unknown-scar-with-suspected-classical-incision
  (declare (salience 40))
  (stage2-input-completed yes)
  (stage_reached (stage1-status passed) (stage2-status pending))
  (patient (prior-csections 1)
           (uterine-incisions unknown)
           (suspected-classical-scar yes))
  =>
  (assert (finding (category blocker)
                   (message "One prior c-section with high suspicion of a classical uterine incision: TOLAC is not recommended."))))

(defrule high-risk-uterine-incision
  (declare (salience 40))
  (stage2-input-completed yes)
  (stage_reached (stage1-status passed) (stage2-status pending))
  (patient (uterine-incisions $?incisions))
  (test (or (member$ classical ?incisions)
            (member$ t-incision ?incisions)))
  =>
  (assert (finding (category blocker)
                   (message "Prior classical or T-shaped uterine incision: not generally a planned TOLAC candidate."))))

(defrule previous-uterine-rupture
  (declare (salience 40))
  (stage2-input-completed yes)
  (stage_reached (stage1-status passed) (stage2-status pending))
  (patient (prior-uterine-rupture yes))
  =>
  (assert (finding (category blocker)
                   (message "Prior uterine rupture: not generally a planned TOLAC candidate."))))

(defrule previous-extensive-transfundal-surgery
  (declare (salience 40))
  (stage2-input-completed yes)
  (stage_reached (stage1-status passed) (stage2-status pending))
  (patient (extensive-transfundal-surgery yes))
  =>
  (assert (finding (category blocker)
                   (message "Extensive transfundal surgery: not generally a planned TOLAC candidate."))))

(defrule current-placenta-previa
  (declare (salience 40))
  (stage2-input-completed yes)
  (stage_reached (stage1-status passed) (stage2-status pending))
  (patient (placenta-previa yes))
  =>
  (assert (finding (category blocker)
                   (message "Confirmed current placenta previa contraindicates planned vaginal delivery."))))

(defrule other-vaginal-delivery-contraindication
  (declare (salience 40))
  (stage2-input-completed yes)
  (stage_reached (stage1-status passed) (stage2-status pending))
  (patient (other-vaginal-contraindication yes))
  =>
  (assert (finding (category blocker)
                   (message "Other current contraindication to vaginal delivery."))))

(defrule twins-not-appropriate-for-vaginal-birth
  (declare (salience 40))
  (stage2-input-completed yes)
  (stage_reached (stage1-status passed) (stage2-status pending))
  (patient (current-twin-pregnancy yes)
           (eligible-for-vaginal-twin-delivery no))
  =>
  (assert (finding (category blocker)
                   (message "Vaginal twin delivery judged inappropriate; planned TOLAC not recommended."))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; STAGE 2 assessment finished, update 'finding', 'stage_reached', and 'decision'
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(defrule stage2-check-exclusion "Rule to define a person who should be excluded after stage2"
      (declare (salience 35))
      (stage2-input-completed yes)
      (finding (category blocker))
      ?f1 <-(stage_reached  (stage1-status passed) (stage2-status pending))
      ?f2 <-(decision (status potential-candidate|individualized-review-needed|pending))
    =>
    (modify ?f1  (stage2-status blocker-found))
    (modify ?f2 (status not-candidate)))
    
(defrule stage2-check-review "Rule to define a person who should not be excluded after stage2"
      (declare (salience 35))
      (stage2-input-completed yes)
      (not (finding (category blocker)))
      ?f1 <-(stage_reached  (stage1-status passed) (stage2-status pending))
      ?f2 <-(decision (status ?status)) 
    =>
    (modify ?f1  (stage2-status no-blocker-found))
    (if (eq ?status pending)
      then
        (modify ?f2  (status individualized-review-needed))))
;; use if then for decision, so all patient will apply rule to f1 and certain patients apply rule to f2


(defrule stage2-not-eligible-inclusion
    (declare (salience 34))
    (stage_reached  (stage2-status blocker-found))
    =>
    (printout t "___________" crlf)
    (printout t "This patient didn't pass stage2 contraindication assessment." crlf)
    (printout t "___________" crlf)
    (assert (assessment-completed yes))
)

(defrule stage2-possibly-eligible
    (declare (salience 34))
    (stage_reached (stage2-status no-blocker-found))
    =>
    (printout t "___________" crlf)
    (printout t "This patient passed stage2 contraindication assessment. Ready for stage3 counseling advice" crlf)
    (printout t "___________" crlf)
    (assert (start_stage3 yes))
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; STAGE 3 Counseling (NOT exclusions)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;collect additional information
;;these measurements are not collected until Stage 3
 
(defrule reading_input_stage3
  (declare (salience 20))
  (start_stage3 yes)
  (stage_reached (stage1-status passed) (stage2-status no-blocker-found))
  (not (stage3-input-completed yes))
  ?p <- (patient)
    =>
    (printout t "Note that most of the following measurements are not collected until Stage 3")
    (printout t "___________" crlf)
    (printout t "Enter the patient's bmi:")
    (bind ?bmi (read))
    (printout t "Enter the patient's gestational-week:")
    (bind ?gestational-weeks (read))
    (printout t "Enter the estimated fetal weight in grams. For twin pregnancies, enter the estimated weight of the larger fetus in grams:")
    (bind ?estimated-fetal-weight-g (read))
    (printout t "Ever had a prior vaginal delivery? (yes no)")
    (bind ?prior-vaginal-delivery (read))
    (printout t "Is the planned delivery facility capable of performing an emergency cesarean delivery? (yes no) ")
    (bind ?emergency-csection-available (read))
    
    (modify ?p (bmi ?bmi) (gestational-weeks ?gestational-weeks) (estimated-fetal-weight-g ?estimated-fetal-weight-g) 
      (prior-vaginal-delivery ?prior-vaginal-delivery) (emergency-csection-available ?emergency-csection-available))
    (assert (stage3-input-completed yes)))

(defrule elevated-bmi
  (declare (salience 20))
  (stage3-input-completed yes)
  (patient (bmi ?b))
  (test (and (numberp ?b) (>= ?b 30)))
  =>
  (assert (finding (category counseling)
                   (message "BMI >=30: discuss effect on VBAC success; not a sole exclusion."))))

(defrule beyond-40-weeks
  (declare (salience 20))
  (stage3-input-completed yes)
  (patient (gestational-weeks ?wk))
  (test (and (numberp ?wk) (> ?wk 40)))
  =>
  (assert (finding (category counseling)
                   (message "Gestation >40 weeks: may lower VBAC success; not a sole exclusion."))))

(defrule suspected-macrosomia
  (declare (salience 20))
  (stage3-input-completed yes)
  (patient (estimated-fetal-weight-g ?wt))
  (test (and (numberp ?wt) (>= ?wt 4000)))
  =>
  (assert (finding (category counseling)
                   (message "Estimated fetal weight >=4000 g: consider measurement uncertainty and VBAC success; not a sole exclusion."))))

(defrule previous-vaginal-birth
  (declare (salience 20))
  (stage3-input-completed yes)
  (patient (prior-vaginal-delivery yes))
  =>
  (assert (finding (category counseling)
                   (message "Prior vaginal birth generally favors VBAC success."))))

(defrule facility-warning
  (declare (salience 20))
  (stage3-input-completed yes)
  (patient (emergency-csection-available no))
  =>
  (assert (finding (category facility-warning)
                   (message "The planned delivery facility is not equipped for emergency cesarean delivery. Consider referral to an appropriately equipped facility."))))

(defrule stage3-completed
  (declare (salience 15))
  (stage3-input-completed yes)
  (not (assessment-completed yes))
  =>
  (assert (assessment-completed yes)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; STAGE 4 final decision
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(defrule decision-report
  (declare (salience 10))
  (assessment-completed yes)
  (decision (status ?status))
  =>
  (printout t "The TOLAC assessment has finished" crlf)
  (printout t "Final decision: " ?status crlf))

(defrule finding-report
  (declare (salience 5))
  (assessment-completed yes)
  (finding (category ?category)
         (message ?message))
  =>
  (printout t ?category ": " ?message crlf))
