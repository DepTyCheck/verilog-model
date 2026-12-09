-- Seed: 16361588585926145112,9418493097342925883

library ieee;
use ieee.std_logic_1164.all;

entity unsbqacd is
  port (fu : linkage std_logic_vector(0 to 0); ntdbq : inout boolean_vector(3 to 0));
end unsbqacd;

architecture kf of unsbqacd is
  
begin
  
end kf;

library ieee;
use ieee.std_logic_1164.all;

entity ghmxujti is
  port (acennzrzz : in real; jwjpyv : in std_logic_vector(3 to 0); poo : linkage std_logic);
end ghmxujti;

library ieee;
use ieee.std_logic_1164.all;

architecture hqub of ghmxujti is
  signal evxwwnte : boolean_vector(3 to 0);
  signal iklkxja : std_logic_vector(0 to 0);
begin
  xmyzochuy : entity work.unsbqacd
    port map (fu => iklkxja, ntdbq => evxwwnte);
  
  -- Multi-driven assignments
  iklkxja <= (others => 'X');
  iklkxja <= iklkxja;
  iklkxja <= (others => 'X');
  iklkxja <= iklkxja;
end hqub;

entity nbygq is
  port (pbue : inout severity_level; rbx : buffer integer);
end nbygq;

library ieee;
use ieee.std_logic_1164.all;

architecture vnytvxjzu of nbygq is
  signal cdhheqnd : boolean_vector(3 to 0);
  signal mbgcojzkmz : boolean_vector(3 to 0);
  signal gxle : std_logic_vector(0 to 0);
  signal zr : std_logic;
  signal ec : std_logic_vector(3 to 0);
  signal ogjqqipk : real;
begin
  hspdnhu : entity work.ghmxujti
    port map (acennzrzz => ogjqqipk, jwjpyv => ec, poo => zr);
  eteoqhr : entity work.unsbqacd
    port map (fu => gxle, ntdbq => mbgcojzkmz);
  dyqdq : entity work.unsbqacd
    port map (fu => gxle, ntdbq => cdhheqnd);
  
  -- Single-driven assignments
  rbx <= 3_2;
  
  -- Multi-driven assignments
  gxle <= (others => 'H');
  ec <= "";
  ec <= (others => '0');
  ec <= ec;
end vnytvxjzu;



-- Seed after: 18424071869074419265,9418493097342925883
