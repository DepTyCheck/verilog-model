-- Seed: 2433786839052297787,9127757137519758991

library ieee;
use ieee.std_logic_1164.all;

entity nzl is
  port (hpksb : inout time; mgleorkzgu : buffer std_logic; btkpqa : linkage std_logic_vector(1 downto 4));
end nzl;

architecture uvhgj of nzl is
  
begin
  -- Single-driven assignments
  hpksb <= hpksb;
  
  -- Multi-driven assignments
  mgleorkzgu <= '0';
  mgleorkzgu <= mgleorkzgu;
  mgleorkzgu <= 'H';
end uvhgj;

library ieee;
use ieee.std_logic_1164.all;

entity josymkh is
  port (vsocgrv : linkage integer; vy : out std_logic; xwka : inout time; icaoerx : in time);
end josymkh;

library ieee;
use ieee.std_logic_1164.all;

architecture ecrwazc of josymkh is
  signal ejqyb : time;
  signal yitkz : std_logic_vector(1 downto 4);
  signal lj : std_logic;
  signal fjm : time;
  signal jun : std_logic_vector(1 downto 4);
  signal rhzj : time;
  signal w : std_logic_vector(1 downto 4);
  signal y : std_logic;
begin
  yuocek : entity work.nzl
    port map (hpksb => xwka, mgleorkzgu => y, btkpqa => w);
  bof : entity work.nzl
    port map (hpksb => rhzj, mgleorkzgu => vy, btkpqa => jun);
  l : entity work.nzl
    port map (hpksb => fjm, mgleorkzgu => lj, btkpqa => yitkz);
  ib : entity work.nzl
    port map (hpksb => ejqyb, mgleorkzgu => lj, btkpqa => w);
  
  -- Multi-driven assignments
  w <= w;
  y <= vy;
  yitkz <= (others => '0');
  lj <= 'U';
end ecrwazc;



-- Seed after: 6180710263070635659,9127757137519758991
