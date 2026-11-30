-- Seed: 4870854915827243051,7238686350823622105

library ieee;
use ieee.std_logic_1164.all;

entity ltsj is
  port (rkltiwrm : out std_logic_vector(1 to 4); lcrq : inout boolean);
end ltsj;

architecture ruzkst of ltsj is
  
begin
  -- Multi-driven assignments
  rkltiwrm <= "0-LZ";
  rkltiwrm <= ('W', '-', 'Z', '-');
  rkltiwrm <= ('H', 'H', '1', '1');
  rkltiwrm <= ('1', 'H', 'W', 'Z');
end ruzkst;

library ieee;
use ieee.std_logic_1164.all;

entity ncs is
  port (ozrsryctm : inout character; xsokf : buffer std_logic);
end ncs;

library ieee;
use ieee.std_logic_1164.all;

architecture lzfj of ncs is
  signal htotnbmh : boolean;
  signal qdrkpxsljj : std_logic_vector(1 to 4);
  signal amkushca : boolean;
  signal sckghiva : boolean;
  signal fixz : boolean;
  signal vqwfzha : std_logic_vector(1 to 4);
begin
  mfmui : entity work.ltsj
    port map (rkltiwrm => vqwfzha, lcrq => fixz);
  oczwjc : entity work.ltsj
    port map (rkltiwrm => vqwfzha, lcrq => sckghiva);
  gkkcgvpbcw : entity work.ltsj
    port map (rkltiwrm => vqwfzha, lcrq => amkushca);
  fbmu : entity work.ltsj
    port map (rkltiwrm => qdrkpxsljj, lcrq => htotnbmh);
  
  -- Single-driven assignments
  ozrsryctm <= 'r';
  
  -- Multi-driven assignments
  vqwfzha <= ('W', 'Z', 'H', 'X');
  xsokf <= 'U';
  qdrkpxsljj <= "WULH";
  xsokf <= xsokf;
end lzfj;

library ieee;
use ieee.std_logic_1164.all;

entity k is
  port (tjtoqtdvp : inout integer; hcqo : linkage integer; gz : linkage std_logic_vector(0 downto 3));
end k;

library ieee;
use ieee.std_logic_1164.all;

architecture w of k is
  signal hxqjhegq : std_logic;
  signal fnovlhrvc : character;
  signal cpm : character;
  signal gjpfqkmm : std_logic;
  signal imqvavnhi : character;
begin
  xqcjsosxs : entity work.ncs
    port map (ozrsryctm => imqvavnhi, xsokf => gjpfqkmm);
  ajystl : entity work.ncs
    port map (ozrsryctm => cpm, xsokf => gjpfqkmm);
  fe : entity work.ncs
    port map (ozrsryctm => fnovlhrvc, xsokf => hxqjhegq);
  
  -- Single-driven assignments
  tjtoqtdvp <= tjtoqtdvp;
end w;

library ieee;
use ieee.std_logic_1164.all;

entity dtig is
  port (s : linkage time; iqqlbhoo : inout real_vector(2 to 2); qtok : buffer time; mqzna : out std_logic_vector(4 downto 0));
end dtig;

library ieee;
use ieee.std_logic_1164.all;

architecture pegydpj of dtig is
  signal owbxpz : boolean;
  signal i : std_logic_vector(1 to 4);
begin
  uapewtq : entity work.ltsj
    port map (rkltiwrm => i, lcrq => owbxpz);
  
  -- Single-driven assignments
  qtok <= 1 min;
  iqqlbhoo <= (others => 1_4_4_2.2_1_2);
  
  -- Multi-driven assignments
  i <= ('H', '-', 'Z', 'Z');
  mqzna <= "L1LWL";
  mqzna <= ('L', 'X', 'H', 'H', 'X');
  mqzna <= mqzna;
end pegydpj;



-- Seed after: 2380664342762328370,7238686350823622105
