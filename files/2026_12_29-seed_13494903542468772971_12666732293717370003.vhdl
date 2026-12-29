-- Seed: 13494903542468772971,12666732293717370003

entity nwfxpo is
  port (jsb : inout integer; nrio : buffer time; gcub : in real_vector(2 downto 1));
end nwfxpo;

architecture mhq of nwfxpo is
  
begin
  -- Single-driven assignments
  nrio <= 1_2_3_0_4 fs;
  jsb <= 3;
end mhq;



-- Seed after: 17458523388082916526,12666732293717370003
