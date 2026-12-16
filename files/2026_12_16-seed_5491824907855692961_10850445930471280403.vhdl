-- Seed: 5491824907855692961,10850445930471280403

entity t is
  port (mlwc : buffer real; gg : linkage string(4 to 4));
end t;

architecture vpu of t is
  
begin
  -- Single-driven assignments
  mlwc <= mlwc;
end vpu;



-- Seed after: 14790852072618503008,10850445930471280403
