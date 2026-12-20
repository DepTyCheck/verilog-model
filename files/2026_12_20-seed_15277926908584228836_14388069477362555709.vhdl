-- Seed: 15277926908584228836,14388069477362555709

library ieee;
use ieee.std_logic_1164.all;

entity k is
  port (xsochixpw : out character; njqsxskx : out time_vector(0 downto 3); o : in time_vector(0 to 3); ypmrrkxclu : out std_logic);
end k;

architecture lluuwdhfpo of k is
  
begin
  -- Multi-driven assignments
  ypmrrkxclu <= 'X';
end lluuwdhfpo;

library ieee;
use ieee.std_logic_1164.all;

entity orsqljss is
  port (vc : linkage integer; ypq : inout real; ymmxrnjl : linkage std_logic; wliai : in integer);
end orsqljss;

library ieee;
use ieee.std_logic_1164.all;

architecture oavjqqojm of orsqljss is
  signal d : time_vector(0 to 3);
  signal zq : time_vector(0 downto 3);
  signal ojhkyig : character;
  signal lqhpaxfhvy : time_vector(0 downto 3);
  signal egoltwr : character;
  signal vv : time_vector(0 downto 3);
  signal ncibrffm : character;
  signal sph : std_logic;
  signal kopbswy : time_vector(0 to 3);
  signal gb : time_vector(0 downto 3);
  signal marezhqshx : character;
begin
  ohhv : entity work.k
    port map (xsochixpw => marezhqshx, njqsxskx => gb, o => kopbswy, ypmrrkxclu => sph);
  epen : entity work.k
    port map (xsochixpw => ncibrffm, njqsxskx => vv, o => kopbswy, ypmrrkxclu => sph);
  w : entity work.k
    port map (xsochixpw => egoltwr, njqsxskx => lqhpaxfhvy, o => kopbswy, ypmrrkxclu => sph);
  jime : entity work.k
    port map (xsochixpw => ojhkyig, njqsxskx => zq, o => d, ypmrrkxclu => sph);
  
  -- Single-driven assignments
  d <= (2#0_0_1_0_1# ms, 1 hr, 4.44 us, 10.0 us);
  ypq <= 4024.14243;
  kopbswy <= (8#2_4_6_7_0.2_4_1_7# ns, 2#1.11# ns, 2#0001# ps, 16#B.1# ms);
end oavjqqojm;



-- Seed after: 12162602549535184670,14388069477362555709
