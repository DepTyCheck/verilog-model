-- Seed: 9537461367296466277,5375405236294463907

library ieee;
use ieee.std_logic_1164.all;

entity ehou is
  port (zcyuczomv : buffer std_logic);
end ehou;

architecture a of ehou is
  
begin
  -- Multi-driven assignments
  zcyuczomv <= 'H';
end a;

entity vnf is
  port (cpxmgzntrr : out real);
end vnf;

library ieee;
use ieee.std_logic_1164.all;

architecture supehatipj of vnf is
  signal exphu : std_logic;
begin
  eanf : entity work.ehou
    port map (zcyuczomv => exphu);
  
  -- Multi-driven assignments
  exphu <= exphu;
  exphu <= 'X';
  exphu <= 'L';
  exphu <= '1';
end supehatipj;

entity rvdafis is
  port (kw : inout time);
end rvdafis;

library ieee;
use ieee.std_logic_1164.all;

architecture rfao of rvdafis is
  signal t : std_logic;
  signal srqjcpc : real;
begin
  oo : entity work.vnf
    port map (cpxmgzntrr => srqjcpc);
  kk : entity work.ehou
    port map (zcyuczomv => t);
  
  -- Single-driven assignments
  kw <= kw;
  
  -- Multi-driven assignments
  t <= 'Z';
end rfao;

entity vpu is
  port (cpmbuo : out time; buhbjih : linkage real; vn : inout integer);
end vpu;

library ieee;
use ieee.std_logic_1164.all;

architecture aaoujg of vpu is
  signal zuo : std_logic;
begin
  ryrrva : entity work.ehou
    port map (zcyuczomv => zuo);
  
  -- Multi-driven assignments
  zuo <= zuo;
  zuo <= zuo;
end aaoujg;



-- Seed after: 9539721695824181353,5375405236294463907
