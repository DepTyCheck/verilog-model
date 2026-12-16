-- Seed: 14099816789544204306,10850445930471280403

library ieee;
use ieee.std_logic_1164.all;

entity yizxatb is
  port (qfzsoa : out std_logic; gzhsf : inout real_vector(4 downto 0); xmzdntdatd : buffer std_logic);
end yizxatb;

architecture deoypdwz of yizxatb is
  
begin
  -- Single-driven assignments
  gzhsf <= (21314.0_3, 220.2_1_4_3, 244.0, 2#1101.01#, 1_4_2_2_1.03104);
end deoypdwz;

entity xlljkxr is
  port (by : linkage real);
end xlljkxr;

library ieee;
use ieee.std_logic_1164.all;

architecture bjeetx of xlljkxr is
  signal ciqwchaj : std_logic;
  signal hcvseckyrj : real_vector(4 downto 0);
  signal bgiuecpkb : real_vector(4 downto 0);
  signal krlmrlnflu : real_vector(4 downto 0);
  signal uwnmw : std_logic;
begin
  jw : entity work.yizxatb
    port map (qfzsoa => uwnmw, gzhsf => krlmrlnflu, xmzdntdatd => uwnmw);
  jb : entity work.yizxatb
    port map (qfzsoa => uwnmw, gzhsf => bgiuecpkb, xmzdntdatd => uwnmw);
  zkb : entity work.yizxatb
    port map (qfzsoa => uwnmw, gzhsf => hcvseckyrj, xmzdntdatd => ciqwchaj);
  
  -- Multi-driven assignments
  ciqwchaj <= uwnmw;
  uwnmw <= 'W';
  uwnmw <= '0';
end bjeetx;

library ieee;
use ieee.std_logic_1164.all;

entity gdqnhuxo is
  port (xiaabnmgx : buffer integer; x : linkage std_logic; pijj : buffer integer);
end gdqnhuxo;

library ieee;
use ieee.std_logic_1164.all;

architecture gcxwzg of gdqnhuxo is
  signal hdmztryzps : std_logic;
  signal nqmh : real_vector(4 downto 0);
  signal skvoysoq : real_vector(4 downto 0);
  signal yps : std_logic;
  signal jbxkvlsjz : std_logic;
  signal tz : real_vector(4 downto 0);
  signal anhaian : std_logic;
  signal vzqfkqqgf : real_vector(4 downto 0);
  signal yi : std_logic;
begin
  p : entity work.yizxatb
    port map (qfzsoa => yi, gzhsf => vzqfkqqgf, xmzdntdatd => anhaian);
  wfka : entity work.yizxatb
    port map (qfzsoa => yi, gzhsf => tz, xmzdntdatd => jbxkvlsjz);
  mmysaskv : entity work.yizxatb
    port map (qfzsoa => yps, gzhsf => skvoysoq, xmzdntdatd => yi);
  kwltq : entity work.yizxatb
    port map (qfzsoa => yps, gzhsf => nqmh, xmzdntdatd => hdmztryzps);
  
  -- Single-driven assignments
  pijj <= pijj;
  xiaabnmgx <= 16#80E3B#;
  
  -- Multi-driven assignments
  yi <= yps;
end gcxwzg;

entity ppmzzu is
  port (bgqhpambt : linkage severity_level; iruitjvdtw : out integer);
end ppmzzu;

library ieee;
use ieee.std_logic_1164.all;

architecture yu of ppmzzu is
  signal mbdecumd : real_vector(4 downto 0);
  signal pgrcilkl : std_logic;
  signal axvcuzppue : real_vector(4 downto 0);
  signal mkyvdqks : std_logic;
  signal gllaakiir : std_logic;
  signal lcbzrmx : real_vector(4 downto 0);
  signal wrkxib : std_logic;
begin
  aiubchgyo : entity work.yizxatb
    port map (qfzsoa => wrkxib, gzhsf => lcbzrmx, xmzdntdatd => gllaakiir);
  rqabsgidyo : entity work.yizxatb
    port map (qfzsoa => mkyvdqks, gzhsf => axvcuzppue, xmzdntdatd => wrkxib);
  aay : entity work.yizxatb
    port map (qfzsoa => pgrcilkl, gzhsf => mbdecumd, xmzdntdatd => wrkxib);
  
  -- Single-driven assignments
  iruitjvdtw <= 1;
  
  -- Multi-driven assignments
  pgrcilkl <= 'U';
  gllaakiir <= wrkxib;
  wrkxib <= mkyvdqks;
end yu;



-- Seed after: 12706905708367197334,10850445930471280403
