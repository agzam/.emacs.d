;;; modules/writing/autoload/sdcv.el -*- lexical-binding: t; -*-

(defun region-or-word-at-point-str ()
  "Return the selected region, or else the word at point, as a string."
  (let* ((bds (if (use-region-p)
                  (cons (region-beginning) (region-end))
                (bounds-of-thing-at-point 'word)))
         (p1 (car bds))
         (p2 (cdr bds)))
    (buffer-substring-no-properties p1 p2)))

;;;###autoload
(defun sdcv-search-at-point ()
  "Show the full sdcv entry for the region, or else the word at point."
  (interactive)
  (sdcv-search-pointer (region-or-word-at-point-str)))