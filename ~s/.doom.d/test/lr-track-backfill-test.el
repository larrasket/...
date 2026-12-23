;;; lr-track-backfill-test.el --- Dated clock backfill tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'org-clock)
(require 'lr-track)

(defun lr-track-test--local-time (year month day hour minute)
  (float-time (encode-time 0 minute hour day month year)))

(ert-deftest lr-track-backfill-parses-a-dated-end-several-days-later ()
  (let ((start (lr-track-test--local-time 2026 12 3 18 0))
        (end (lr-track-test--local-time 2026 12 7 9 0)))
    (should (= (lr-track--parse-when "2026-12-06 14:30" start end)
               (lr-track-test--local-time 2026 12 6 14 30)))
    (should-not (lr-track--parse-when "2026-12-04 25:30" start end))
    (should-not (lr-track--parse-when "2026-12-08 08:00" start end))
    (should-not (lr-track--parse-when "2026-12-03 18:00" start end))
    (should-not (lr-track--parse-when "2026-11-31 09:00"
                                      (lr-track-test--local-time 2026 11 30 0 0) end))))

(ert-deftest lr-track-backfill-rollover-respects-the-next-local-day ()
  (let ((zone (getenv "TZ")))
    (unwind-protect
        (progn
          (set-time-zone-rule "America/New_York")
          (let ((start (lr-track-test--local-time 2026 3 7 23 0))
                (end (lr-track-test--local-time 2026 3 9 0 0)))
            (should (= (lr-track--parse-when "22:00" start end)
                       (lr-track-test--local-time 2026 3 8 22 0)))))
      (set-time-zone-rule zone))))

(ert-deftest lr-track-backfill-keeps-dates-visible-on-the-gauge ()
  (let* ((system-time-locale "C")
         (start (lr-track-test--local-time 2026 12 3 9 0))
         (end (lr-track-test--local-time 2026 12 7 9 0))
         (model (list :start start :now end :cursor start :width 48 :ascii t)))
    (should (string-match-p "Dec 03 09:00.*Dec 07 09:00"
                            (lr-track--tl-header model nil nil)))
    (should (string-match-p "12-0[4567]" (car (lr-track--tl-axis model))))))

(provide 'lr-track-backfill-test)
;;; lr-track-backfill-test.el ends here
