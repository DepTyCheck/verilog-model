-- Seed: 13212206680450707763,3863183390627224675

entity d is
  port (yn : buffer real_vector(4 downto 1));
end d;

architecture pindn of d is
  
begin
  -- Single-driven assignments
  yn <= (2#0011.1_0_0_1_0#, 02143.4_4_4_3, 2#10100.10110#, 2.340);
end pindn;



-- Seed after: 7019660020804946964,3863183390627224675
