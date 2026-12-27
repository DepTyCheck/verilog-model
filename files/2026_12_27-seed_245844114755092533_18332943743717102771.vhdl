-- Seed: 245844114755092533,18332943743717102771

library ieee;
use ieee.std_logic_1164.all;

entity wdus is
  port (qpsfpeb : buffer time_vector(4 downto 0); ojhyad : inout bit_vector(2 to 2); pshja : in std_logic_vector(0 downto 2); hb : in integer);
end wdus;

architecture du of wdus is
  
begin
  
end du;

library ieee;
use ieee.std_logic_1164.all;

entity wkb is
  port (rvhxdeb : linkage real; wseyskp : linkage std_logic_vector(0 to 3); srxr : in std_logic);
end wkb;

library ieee;
use ieee.std_logic_1164.all;

architecture pdudfj of wkb is
  signal yzhy : integer;
  signal ptqaynxdrn : std_logic_vector(0 downto 2);
  signal vecr : bit_vector(2 to 2);
  signal xotx : time_vector(4 downto 0);
  signal pr : integer;
  signal nxfrxsd : std_logic_vector(0 downto 2);
  signal gsxhyhkqmu : bit_vector(2 to 2);
  signal ymxo : time_vector(4 downto 0);
  signal dnrkqlwto : bit_vector(2 to 2);
  signal qzjpzvcng : time_vector(4 downto 0);
  signal d : integer;
  signal fzk : std_logic_vector(0 downto 2);
  signal vqn : bit_vector(2 to 2);
  signal fwqjf : time_vector(4 downto 0);
begin
  hwk : entity work.wdus
    port map (qpsfpeb => fwqjf, ojhyad => vqn, pshja => fzk, hb => d);
  dplut : entity work.wdus
    port map (qpsfpeb => qzjpzvcng, ojhyad => dnrkqlwto, pshja => fzk, hb => d);
  kvzk : entity work.wdus
    port map (qpsfpeb => ymxo, ojhyad => gsxhyhkqmu, pshja => nxfrxsd, hb => pr);
  nqpjdlnute : entity work.wdus
    port map (qpsfpeb => xotx, ojhyad => vecr, pshja => ptqaynxdrn, hb => yzhy);
  
  -- Single-driven assignments
  yzhy <= 2#0#;
  pr <= d;
  d <= d;
  
  -- Multi-driven assignments
  fzk <= "";
  fzk <= "";
end pdudfj;

library ieee;
use ieee.std_logic_1164.all;

entity tqoyqaa is
  port (ikmk : inout std_logic; ctzgwxe : out std_logic_vector(0 downto 2); pcqt : out integer; rvyf : inout std_logic);
end tqoyqaa;

library ieee;
use ieee.std_logic_1164.all;

architecture cxrdqrzpm of tqoyqaa is
  signal uu : integer;
  signal kqvtzoorr : bit_vector(2 to 2);
  signal ewafvizj : time_vector(4 downto 0);
  signal t : bit_vector(2 to 2);
  signal fwyrcfmiw : time_vector(4 downto 0);
  signal nwopcmbpz : bit_vector(2 to 2);
  signal azpcuud : time_vector(4 downto 0);
  signal zjd : std_logic_vector(0 to 3);
  signal xevfsaf : real;
begin
  urkvwrkbr : entity work.wkb
    port map (rvhxdeb => xevfsaf, wseyskp => zjd, srxr => rvyf);
  bbixegyfj : entity work.wdus
    port map (qpsfpeb => azpcuud, ojhyad => nwopcmbpz, pshja => ctzgwxe, hb => pcqt);
  qd : entity work.wdus
    port map (qpsfpeb => fwyrcfmiw, ojhyad => t, pshja => ctzgwxe, hb => pcqt);
  eehivxzf : entity work.wdus
    port map (qpsfpeb => ewafvizj, ojhyad => kqvtzoorr, pshja => ctzgwxe, hb => uu);
  
  -- Multi-driven assignments
  zjd <= zjd;
  ctzgwxe <= "";
  zjd <= zjd;
end cxrdqrzpm;



-- Seed after: 12607639589417908091,18332943743717102771
