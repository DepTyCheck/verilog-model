-- Seed: 15732767003949664250,2091696136730620127

library ieee;
use ieee.std_logic_1164.all;

entity qiehu is
  port (d : out std_logic_vector(2 downto 0); wnyufhof : in std_logic);
end qiehu;

architecture ne of qiehu is
  
begin
  -- Multi-driven assignments
  d <= "01Z";
  d <= ('X', 'Z', 'L');
end ne;

entity rs is
  port (eoqsr : inout boolean);
end rs;

library ieee;
use ieee.std_logic_1164.all;

architecture rudshusvl of rs is
  signal jmp : std_logic;
  signal cfcae : std_logic;
  signal dgeys : std_logic_vector(2 downto 0);
begin
  wmzhooht : entity work.qiehu
    port map (d => dgeys, wnyufhof => cfcae);
  dmekjf : entity work.qiehu
    port map (d => dgeys, wnyufhof => jmp);
  
  -- Single-driven assignments
  eoqsr <= FALSE;
  
  -- Multi-driven assignments
  cfcae <= cfcae;
  jmp <= cfcae;
  dgeys <= dgeys;
end rudshusvl;

library ieee;
use ieee.std_logic_1164.all;

entity q is
  port (khixfcnd : linkage real; hdf : buffer time; e : in time; c : linkage std_logic);
end q;

architecture l of q is
  
begin
  -- Single-driven assignments
  hdf <= 8#2_2_7_5_0# ms;
end l;



-- Seed after: 702692834239650065,2091696136730620127
