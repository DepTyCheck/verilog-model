-- Seed: 14247712625735578333,9127757137519758991

entity eymn is
  port (vjkfozhl : inout bit_vector(4 downto 3); ntdkrqh : in integer; jrrlfqsetq : buffer real_vector(2 to 1));
end eymn;

architecture wplxjbdnd of eymn is
  
begin
  -- Single-driven assignments
  jrrlfqsetq <= (others => 0.0);
  vjkfozhl <= vjkfozhl;
end wplxjbdnd;

library ieee;
use ieee.std_logic_1164.all;

entity usurwzctg is
  port (c : out std_logic; rwqbpch : linkage std_logic_vector(0 downto 2); lripigl : out integer);
end usurwzctg;

architecture p of usurwzctg is
  signal jmw : real_vector(2 to 1);
  signal yx : integer;
  signal acrn : bit_vector(4 downto 3);
  signal zpt : real_vector(2 to 1);
  signal ewvvb : bit_vector(4 downto 3);
begin
  exuwvx : entity work.eymn
    port map (vjkfozhl => ewvvb, ntdkrqh => lripigl, jrrlfqsetq => zpt);
  n : entity work.eymn
    port map (vjkfozhl => acrn, ntdkrqh => yx, jrrlfqsetq => jmw);
  
  -- Single-driven assignments
  lripigl <= 16#6_6_E_0#;
  yx <= lripigl;
end p;

library ieee;
use ieee.std_logic_1164.all;

entity ragga is
  port (fwocnd : linkage std_logic_vector(1 downto 4); dxq : out std_logic_vector(1 downto 3); ipgyip : in real; exfcscns : buffer time);
end ragga;

architecture vixkmh of ragga is
  signal dslmyvphng : real_vector(2 to 1);
  signal ytmln : integer;
  signal ilz : bit_vector(4 downto 3);
  signal oelp : real_vector(2 to 1);
  signal dao : bit_vector(4 downto 3);
  signal kqode : real_vector(2 to 1);
  signal u : integer;
  signal wzrhpi : bit_vector(4 downto 3);
  signal ado : real_vector(2 to 1);
  signal mvfp : integer;
  signal ebtpmrzpn : bit_vector(4 downto 3);
begin
  mceddjsbz : entity work.eymn
    port map (vjkfozhl => ebtpmrzpn, ntdkrqh => mvfp, jrrlfqsetq => ado);
  crznndci : entity work.eymn
    port map (vjkfozhl => wzrhpi, ntdkrqh => u, jrrlfqsetq => kqode);
  auf : entity work.eymn
    port map (vjkfozhl => dao, ntdkrqh => mvfp, jrrlfqsetq => oelp);
  aoj : entity work.eymn
    port map (vjkfozhl => ilz, ntdkrqh => ytmln, jrrlfqsetq => dslmyvphng);
  
  -- Multi-driven assignments
  dxq <= (others => '0');
end vixkmh;

library ieee;
use ieee.std_logic_1164.all;

entity jfqxay is
  port (cmlylgotvk : linkage std_logic; lnk : buffer integer; aayn : buffer real);
end jfqxay;

library ieee;
use ieee.std_logic_1164.all;

architecture jdlyktlp of jfqxay is
  signal apqknhubmz : real_vector(2 to 1);
  signal mwfmjmam : integer;
  signal l : bit_vector(4 downto 3);
  signal khm : real_vector(2 to 1);
  signal xvg : integer;
  signal rhvbxoqn : bit_vector(4 downto 3);
  signal gp : std_logic;
  signal nbcocvm : time;
  signal qxantfvwx : real;
  signal qcjlof : std_logic_vector(0 downto 2);
begin
  bxnalolnh : entity work.ragga
    port map (fwocnd => qcjlof, dxq => qcjlof, ipgyip => qxantfvwx, exfcscns => nbcocvm);
  ztr : entity work.usurwzctg
    port map (c => gp, rwqbpch => qcjlof, lripigl => lnk);
  zqxguw : entity work.eymn
    port map (vjkfozhl => rhvbxoqn, ntdkrqh => xvg, jrrlfqsetq => khm);
  f : entity work.eymn
    port map (vjkfozhl => l, ntdkrqh => mwfmjmam, jrrlfqsetq => apqknhubmz);
  
  -- Single-driven assignments
  aayn <= aayn;
  xvg <= 0;
  mwfmjmam <= 2_2;
  qxantfvwx <= aayn;
  
  -- Multi-driven assignments
  qcjlof <= qcjlof;
  qcjlof <= "";
end jdlyktlp;



-- Seed after: 4881432414066820946,9127757137519758991
