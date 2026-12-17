-- Seed: 7551931920691852062,14000770986744136287

entity ptlpk is
  port (vqr : out time_vector(3 downto 3); jjjcj : out integer);
end ptlpk;

architecture dva of ptlpk is
  
begin
  -- Single-driven assignments
  jjjcj <= jjjcj;
  vqr <= (others => 2#0_1_1_1# ms);
end dva;



-- Seed after: 5999348011521121905,14000770986744136287
