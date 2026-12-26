-- Seed: 5030341799889840750,4483133019030050441

library ieee;
use ieee.std_logic_1164.all;

entity ixqvzlty is
  port (zdc : in time; i : linkage bit_vector(4 to 4); pthu : buffer std_logic_vector(4 downto 1));
end ixqvzlty;

architecture lneanyfslz of ixqvzlty is
  
begin
  
end lneanyfslz;

library ieee;
use ieee.std_logic_1164.all;

entity kvq is
  port (snhyvpmnw : in std_logic_vector(2 downto 2); qccrgcyzj : out std_logic; gonpcwdxq : out integer; fac : buffer integer_vector(2 to 0));
end kvq;

architecture sprhckzciv of kvq is
  
begin
  -- Single-driven assignments
  fac <= (others => 0);
  
  -- Multi-driven assignments
  qccrgcyzj <= '0';
  qccrgcyzj <= qccrgcyzj;
  qccrgcyzj <= qccrgcyzj;
  qccrgcyzj <= '1';
end sprhckzciv;

entity lfnkq is
  port (zqbknlct : buffer real);
end lfnkq;

library ieee;
use ieee.std_logic_1164.all;

architecture ewidq of lfnkq is
  signal fsk : bit_vector(4 to 4);
  signal bnqeyersq : integer_vector(2 to 0);
  signal tmrjrs : integer;
  signal o : std_logic;
  signal ag : std_logic_vector(2 downto 2);
  signal jbodbxzpqg : std_logic_vector(4 downto 1);
  signal ycos : bit_vector(4 to 4);
  signal urvzagxot : time;
  signal l : std_logic_vector(4 downto 1);
  signal r : bit_vector(4 to 4);
  signal pnm : time;
begin
  jyg : entity work.ixqvzlty
    port map (zdc => pnm, i => r, pthu => l);
  zsxthd : entity work.ixqvzlty
    port map (zdc => urvzagxot, i => ycos, pthu => jbodbxzpqg);
  s : entity work.kvq
    port map (snhyvpmnw => ag, qccrgcyzj => o, gonpcwdxq => tmrjrs, fac => bnqeyersq);
  uknet : entity work.ixqvzlty
    port map (zdc => pnm, i => fsk, pthu => l);
  
  -- Single-driven assignments
  pnm <= urvzagxot;
  urvzagxot <= pnm;
  zqbknlct <= 2#00.01#;
end ewidq;

entity rwol is
  port (q : linkage severity_level; wgalfxod : inout boolean; l : inout boolean_vector(4 to 2));
end rwol;

library ieee;
use ieee.std_logic_1164.all;

architecture paiagmhp of rwol is
  signal vcypmt : std_logic_vector(4 downto 1);
  signal bldfruqum : bit_vector(4 to 4);
  signal psjmnsdpiv : time;
  signal cd : integer_vector(2 to 0);
  signal sps : integer;
  signal rxkporqn : std_logic;
  signal rag : std_logic_vector(2 downto 2);
  signal mev : real;
begin
  dfnqwvn : entity work.lfnkq
    port map (zqbknlct => mev);
  nmwiizsrlv : entity work.kvq
    port map (snhyvpmnw => rag, qccrgcyzj => rxkporqn, gonpcwdxq => sps, fac => cd);
  jbtyld : entity work.ixqvzlty
    port map (zdc => psjmnsdpiv, i => bldfruqum, pthu => vcypmt);
  
  -- Multi-driven assignments
  vcypmt <= "0U0Z";
  rag <= (others => 'L');
  rag <= rag;
  rag <= rag;
end paiagmhp;



-- Seed after: 5375652370729147722,4483133019030050441
