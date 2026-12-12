-- Seed: 2053223278024417612,17111002878717095789

library ieee;
use ieee.std_logic_1164.all;

entity ngbykd is
  port (s : buffer integer; wxhxhzlpz : buffer std_logic; naqzjlrk : out character);
end ngbykd;

architecture iro of ngbykd is
  
begin
  -- Single-driven assignments
  naqzjlrk <= 'v';
  s <= s;
  
  -- Multi-driven assignments
  wxhxhzlpz <= wxhxhzlpz;
  wxhxhzlpz <= wxhxhzlpz;
  wxhxhzlpz <= 'Z';
end iro;

library ieee;
use ieee.std_logic_1164.all;

entity jk is
  port (cg : out std_logic_vector(3 downto 2); jzid : in integer; nfsm : inout time; fonw : in bit_vector(3 downto 4));
end jk;

library ieee;
use ieee.std_logic_1164.all;

architecture hbpxqrahg of jk is
  signal fcsuwnqt : character;
  signal qtx : integer;
  signal ivn : character;
  signal hhz : integer;
  signal iyunjsw : character;
  signal ss : std_logic;
  signal igkwl : integer;
begin
  kfldcplk : entity work.ngbykd
    port map (s => igkwl, wxhxhzlpz => ss, naqzjlrk => iyunjsw);
  gi : entity work.ngbykd
    port map (s => hhz, wxhxhzlpz => ss, naqzjlrk => ivn);
  geghxmn : entity work.ngbykd
    port map (s => qtx, wxhxhzlpz => ss, naqzjlrk => fcsuwnqt);
  
  -- Single-driven assignments
  nfsm <= 4.4 fs;
  
  -- Multi-driven assignments
  cg <= ('0', 'H');
  cg <= ('Z', 'L');
  ss <= ss;
end hbpxqrahg;



-- Seed after: 7678007232067481536,17111002878717095789
