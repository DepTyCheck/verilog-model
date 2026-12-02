-- Seed: 5297930740661486897,2259663154338362583

library ieee;
use ieee.std_logic_1164.all;

entity mazdmfh is
  port (r : in integer; hpbbi : inout time_vector(4 to 2); f : out time; heoonwz : in std_logic_vector(2 downto 2));
end mazdmfh;

architecture lzoe of mazdmfh is
  
begin
  -- Single-driven assignments
  hpbbi <= hpbbi;
  f <= f;
end lzoe;

entity jchrhhfra is
  port (lmepf : buffer integer_vector(1 to 3); dzfym : in integer; pxnsprdx : buffer real);
end jchrhhfra;

library ieee;
use ieee.std_logic_1164.all;

architecture jjiiwv of jchrhhfra is
  signal plhklk : time;
  signal v : time_vector(4 to 2);
  signal umnimg : std_logic_vector(2 downto 2);
  signal ymasn : time;
  signal rlyjj : time_vector(4 to 2);
  signal okgoaerm : integer;
  signal lgzcia : time;
  signal iow : time_vector(4 to 2);
  signal ldikj : integer;
  signal nnm : std_logic_vector(2 downto 2);
  signal mlnqkd : time;
  signal skjazlpn : time_vector(4 to 2);
  signal bqkaiiqylz : integer;
begin
  lxquwz : entity work.mazdmfh
    port map (r => bqkaiiqylz, hpbbi => skjazlpn, f => mlnqkd, heoonwz => nnm);
  otgbuzwkql : entity work.mazdmfh
    port map (r => ldikj, hpbbi => iow, f => lgzcia, heoonwz => nnm);
  drqktotq : entity work.mazdmfh
    port map (r => okgoaerm, hpbbi => rlyjj, f => ymasn, heoonwz => umnimg);
  cutjl : entity work.mazdmfh
    port map (r => dzfym, hpbbi => v, f => plhklk, heoonwz => nnm);
  
  -- Single-driven assignments
  bqkaiiqylz <= dzfym;
  pxnsprdx <= 8#3.6_2#;
  ldikj <= dzfym;
  
  -- Multi-driven assignments
  nnm <= "1";
  nnm <= nnm;
  umnimg <= nnm;
  nnm <= umnimg;
end jjiiwv;



-- Seed after: 770075124642472923,2259663154338362583
