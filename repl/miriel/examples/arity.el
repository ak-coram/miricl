;;; -*- lexical-binding: t; -*-

(defun tickets (groups size)
  "Compute the number of tickets for GROUPS of SIZE."
  (* groups size))

(tickets 6)
