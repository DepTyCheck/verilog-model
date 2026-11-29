-- Seed: 7866850299966933541,13336116871805595947

library ieee;
use ieee.std_logic_1164.all;

entity uwrstm is
  port (hqnqixj : buffer std_logic_vector(3 downto 3); wmi : linkage boolean_vector(3 to 3));
end uwrstm;

architecture lbneo of uwrstm is
  
begin
  -- Multi-driven assignments
  hqnqixj <= hqnqixj;
  hqnqixj <= "-";
end lbneo;

library ieee;
use ieee.std_logic_1164.all;

entity am is
  port (lpuroock : inout std_logic_vector(2 to 2); mpwoluv : in std_logic; wmcjaaftur : inout time; quq : inout real);
end am;

architecture rzrodsay of am is
  signal gkas : boolean_vector(3 to 3);
  signal vmqvzauwa : boolean_vector(3 to 3);
  signal yafifbjl : boolean_vector(3 to 3);
begin
  afxwaao : entity work.uwrstm
    port map (hqnqixj => lpuroock, wmi => yafifbjl);
  rkhriea : entity work.uwrstm
    port map (hqnqixj => lpuroock, wmi => vmqvzauwa);
  kktxsp : entity work.uwrstm
    port map (hqnqixj => lpuroock, wmi => gkas);
  
  -- Single-driven assignments
  quq <= quq;
  wmcjaaftur <= wmcjaaftur;
end rzrodsay;

entity lt is
  port (vpozr : buffer real);
end lt;

library ieee;
use ieee.std_logic_1164.all;

architecture xaawli of lt is
  signal xzuopgl : time;
  signal pqdoozu : std_logic;
  signal cka : std_logic_vector(2 to 2);
  signal igthnci : boolean_vector(3 to 3);
  signal yvxmqec : std_logic_vector(3 downto 3);
  signal lebocxu : boolean_vector(3 to 3);
  signal ztrqm : std_logic_vector(3 downto 3);
begin
  gnwlsaldv : entity work.uwrstm
    port map (hqnqixj => ztrqm, wmi => lebocxu);
  eilammajgr : entity work.uwrstm
    port map (hqnqixj => yvxmqec, wmi => igthnci);
  nkatqr : entity work.am
    port map (lpuroock => cka, mpwoluv => pqdoozu, wmcjaaftur => xzuopgl, quq => vpozr);
  
  -- Multi-driven assignments
  yvxmqec <= (others => 'L');
  cka <= ztrqm;
  pqdoozu <= '0';
end xaawli;

entity hpkddo is
  port (frcbw : linkage real; fvykdyc : inout time; pgkwolmisp : linkage string(2 downto 4); ytfetv : linkage time);
end hpkddo;

library ieee;
use ieee.std_logic_1164.all;

architecture tv of hpkddo is
  signal fhli : real;
  signal mu : real;
  signal myyegrssbt : time;
  signal biejjoar : std_logic;
  signal ft : boolean_vector(3 to 3);
  signal b : std_logic_vector(2 to 2);
  signal m : real;
begin
  agcef : entity work.lt
    port map (vpozr => m);
  hdv : entity work.uwrstm
    port map (hqnqixj => b, wmi => ft);
  artcgipy : entity work.am
    port map (lpuroock => b, mpwoluv => biejjoar, wmcjaaftur => myyegrssbt, quq => mu);
  wsyhs : entity work.am
    port map (lpuroock => b, mpwoluv => biejjoar, wmcjaaftur => fvykdyc, quq => fhli);
  
  -- Multi-driven assignments
  b <= b;
  b <= (others => 'Z');
  b <= "-";
  b <= b;
end tv;



-- Seed after: 12189183355493538641,13336116871805595947
