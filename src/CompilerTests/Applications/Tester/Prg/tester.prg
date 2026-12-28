function start as Void
CREATE CURSOR abs_src (id I, small N(5), n9 N(9), n10 N(10), amount N(9,2), stamp T, memo M(4))
INSERT INTO abs_src VALUES (2,2,2,2,1.25,{^2024-02-29 12:34:56} ,"")
wait
RETURN
