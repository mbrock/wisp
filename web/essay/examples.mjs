// These forms also run in the transcript regression suite.
export const addition = `(+ 1 (accept 'integer
             "Which number should I increment?"))`;

export const receipt = `(let ((x (vector 41)))
  (present x 'receipt)
  (eq? x (accept 'receipt "Which receipt?")))`;
