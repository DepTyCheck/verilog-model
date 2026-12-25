-- Seed: 11399591583065726125,15087613411792430773

entity eabnovx is
  port (l : inout integer; io : inout boolean_vector(2 to 2));
end eabnovx;

architecture f of eabnovx is
  
begin
  -- Single-driven assignments
  l <= l;
  io <= (others => FALSE);
end f;



-- Seed after: 2687242356241357428,15087613411792430773
