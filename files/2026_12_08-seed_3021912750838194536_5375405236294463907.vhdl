-- Seed: 3021912750838194536,5375405236294463907

entity s is
  port (gv : out time; vikunqi : buffer time);
end s;

architecture x of s is
  
begin
  -- Single-driven assignments
  vikunqi <= 00232 us;
  gv <= 2#1_0# ms;
end x;



-- Seed after: 3316104219200595198,5375405236294463907
