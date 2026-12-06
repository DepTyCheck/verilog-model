-- Seed: 14385252020666944808,15332573895350793837

library ieee;
use ieee.std_logic_1164.all;

entity syhouboucc is
  port (idzorajulm : in real_vector(3 to 4); fcr : buffer std_logic);
end syhouboucc;

architecture ovo of syhouboucc is
  
begin
  
end ovo;

library ieee;
use ieee.std_logic_1164.all;

entity vadiu is
  port (ria : linkage std_logic; pqiobmdg : buffer std_logic; ggg : out bit; hgsmh : inout integer);
end vadiu;

library ieee;
use ieee.std_logic_1164.all;

architecture zvr of vadiu is
  signal orrb : std_logic;
  signal l : real_vector(3 to 4);
begin
  xyixyrsi : entity work.syhouboucc
    port map (idzorajulm => l, fcr => orrb);
  ciggq : entity work.syhouboucc
    port map (idzorajulm => l, fcr => pqiobmdg);
  
  -- Single-driven assignments
  hgsmh <= 2#0_0#;
  l <= (3_1_1.20241, 4_3_0_2_4.1_2_0);
  
  -- Multi-driven assignments
  pqiobmdg <= pqiobmdg;
end zvr;

entity vn is
  port (oxunudmn : linkage real; kaozsra : in time);
end vn;

library ieee;
use ieee.std_logic_1164.all;

architecture hv of vn is
  signal lbvipr : real_vector(3 to 4);
  signal jbkpiqk : std_logic;
  signal ogupe : real_vector(3 to 4);
  signal knx : std_logic;
  signal ucb : real_vector(3 to 4);
begin
  wucodlsqw : entity work.syhouboucc
    port map (idzorajulm => ucb, fcr => knx);
  omlw : entity work.syhouboucc
    port map (idzorajulm => ogupe, fcr => jbkpiqk);
  pacbrkw : entity work.syhouboucc
    port map (idzorajulm => lbvipr, fcr => knx);
  
  -- Single-driven assignments
  ucb <= ucb;
  ogupe <= (103.3, 8#6731.4#);
end hv;



-- Seed after: 2984293018547247094,15332573895350793837
