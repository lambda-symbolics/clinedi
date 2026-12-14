;; Configurable Open Lisp License (COLL)
;;
;; You may copy and modify this template. Modified legal terms should not be
;; represented as the original COLL. Use of this template is at your own risk.

(defparameter *license*
  '((copyright . "Copyright 2026 Lambda Symbolics OÜ")
    (permissions . (use copy modify distribute sell sublicense))
    (conditions  . (retain-notice))
    (limitations . (no-warranty no-liability))))

(defun terms (kind)
  (cdr (assoc kind *license*)))

(defun license ()
  "Return an informational name followed by the authoritative license data."
  (let ((permissions (terms 'permissions))
        (conditions  (terms 'conditions)))
    (acons
     'variant
     (cond
       ((subsetp '(same-license disclose-source) conditions)
        "COLL-Copyleft")
       ((member 'same-license conditions)
        "COLL-ShareAlike")
       ((not (member 'distribute permissions))
        "COLL-NoDistribution")
       ((not (member 'sell permissions))
        "COLL-NoPaidDistribution")
       ((member 'retain-notice conditions)
        "COLL-Attribution")
       (t
        "COLL-Permissive"))
     *license*)))

;; LEGAL TERMS
;;
;; The literal value of *license* is authoritative. Evaluation is optional.
;; The variant returned by (license) is descriptive and has no legal effect.
;;
;; "Software" means the software and documentation carrying this license.
;; Active terms are the symbols listed in *license*. Unlisted terms do not apply.
;;
;; Subject to the active conditions                                                      |
|--------------------+------------------------------------------------------------------------------|
| =retain-notice=    | Include this complete license and copyright notice in every distributed copy |
| =disclose-source=  | When distributing compiled or transformed Software, provide corresponding source |
| =same-license=     | Distribute derivative works under the same active terms                      |
| =document-changes= | Clearly identify significant modifications and their date                    |
| =network-use=      | Providing remote network access to modified Software counts as distribution  |

** Limitations

| Symbol         | Meaning                                                    |
|----------------+------------------------------------------------------------|
| =no-warranty=  | Software is provided "AS IS", without warranty of any kind  |
| =no-liability= | Copyright holder is not liable for claims arising from use  |
| =no-trademark= | No trademark rights are granted beyond required notices     |

* Variants

The variant name is derived deterministically from the active permissions
and conditions, in the following priority order. The first matching rule
wins.

| Variant                    | Trigger                                                        | Roughly comparable to                          |
|----------------------------+----------------------------------------------------------------+------------------------------------------------|
| =COLL-Copyleft=            | conditions include both =same-license= and =disclose-source=   | GNU GPL                                        |
| =COLL-ShareAlike=          | conditions include =same-license= (without =disclose-source=)  | Creative Commons BY-SA (software analogue)     |
| =COLL-NoDistribution=      | =distribute= is not among the permissions                      | proprietary / personal-use source-available    |
| =COLL-NoPaidDistribution=  | =sell= is not among the permissions                            | non-commercial distribution licenses (e.g. CC BY-NC analogue) |
| =COLL-Attribution=         | conditions include =retain-notice=                             | MIT / ISC / 2-clause BSD                       |
| =COLL-Permissive=          | none of the above (typically no notice requirement)            | 0BSD / Unlicense / CC0                         |

The repository's default =LICENSE.lisp= configures =COLL-Attribution=:
full commercial permissions including =sublicense=, notice retention, and
standard warranty/liability disclaimers. With =sublicense= active, that
configuration is intended to track the practical grant of MIT / ISC /
2-clause BSD.

** Composition notes

Additional symbols refine a configuration without necessarily changing
the variant label:

- Adding =patent-grant= to an attribution-style grant produces terms
  closer to Apache License 2.0.
- Adding =document-changes= resembles Apache-style modification notice.
- Adding =network-use= to a copyleft configuration produces an effect
  comparable to the Affero GPL: remote network interaction is treated as
  distribution for purposes of the active conditions.

Because the variant classifier does not inspect these refinements, project
authors should still ship the concrete =*license*= value and cite the
variant only as a short name for that value.

* Using COLL for your own software

1. Copy =LICENSE.lisp= into your project.
2. Set the =copyright= string.
3. Select the =permissions=, =conditions=, and =limitations= you intend.
4. Confirm the descriptive variant with =(license)= if you evaluate the
   file, or by applying the table above.
5. Refer to the work as licensed under that *variant* (for example
   =COLL-Attribution=), and point readers at =LICENSE.lisp= for the
   authoritative terms.

You may copy and modify the COLL template. Modified legal terms must not
be represented as the original COLL. Use of this template is at your own
risk.

* Relationship to evaluation

Common Lisp evaluation is a convenience, not a requirement of the grant.
Recipients need not load or run =LICENSE.lisp=. Tools may evaluate
=(license)= to obtain a human-readable variant label, but compliance is
determined solely by the symbols present in =*license*= and the LEGAL
TERMS commentary in that file.

* License of this repository

This repository is distributed under =COLL-Attribution=. See
=LICENSE.lisp= for the authoritative terms.
