-- Seed: 4599018634958546295,7483803100266808925

entity mif is
  port (l : in bit_vector(1 to 1); otapzc : inout character; hs : linkage integer);
end mif;

architecture vn of mif is
  
begin
  -- Single-driven assignments
  otapzc <= 'f';
end vn;



-- Seed after: 6833801825642609532,7483803100266808925
