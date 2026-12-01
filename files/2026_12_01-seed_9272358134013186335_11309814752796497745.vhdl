-- Seed: 9272358134013186335,11309814752796497745

entity huo is
  port (ig : out time; yq : inout boolean; colfopic : buffer integer);
end huo;

architecture k of huo is
  
begin
  -- Single-driven assignments
  yq <= yq;
  ig <= 2#1.1_1_0_1_0# us;
end k;



-- Seed after: 8767668480093783006,11309814752796497745
