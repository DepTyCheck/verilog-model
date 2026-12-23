-- Seed: 8589571691192835481,4264563900916752515

entity lfelpzzon is
  port (eyumbci : out boolean_vector(1 to 3); wdamxwjbo : out integer; kwzjnfkq : out integer);
end lfelpzzon;

architecture tb of lfelpzzon is
  
begin
  -- Single-driven assignments
  kwzjnfkq <= 3_2;
end tb;

library ieee;
use ieee.std_logic_1164.all;

entity o is
  port (rsruenb : buffer std_logic);
end o;

architecture hxizjymu of o is
  signal vnsswvf : integer;
  signal dt : integer;
  signal ygmifxovt : boolean_vector(1 to 3);
  signal yklgvaj : integer;
  signal jzh : integer;
  signal vieg : boolean_vector(1 to 3);
begin
  z : entity work.lfelpzzon
    port map (eyumbci => vieg, wdamxwjbo => jzh, kwzjnfkq => yklgvaj);
  vqrqin : entity work.lfelpzzon
    port map (eyumbci => ygmifxovt, wdamxwjbo => dt, kwzjnfkq => vnsswvf);
  
  -- Multi-driven assignments
  rsruenb <= rsruenb;
  rsruenb <= rsruenb;
  rsruenb <= 'W';
  rsruenb <= '0';
end hxizjymu;

library ieee;
use ieee.std_logic_1164.all;

entity bjqgju is
  port (wd : in std_logic; kduymc : linkage real; kqzaie : linkage std_logic_vector(4 downto 2));
end bjqgju;

architecture mkct of bjqgju is
  signal teywcdva : integer;
  signal eidc : integer;
  signal byqq : boolean_vector(1 to 3);
  signal ydr : integer;
  signal atdusubnix : integer;
  signal gzditndxbs : boolean_vector(1 to 3);
  signal oupfxt : integer;
  signal rrcnijihpu : integer;
  signal duyivmqya : boolean_vector(1 to 3);
begin
  zlkwyuxj : entity work.lfelpzzon
    port map (eyumbci => duyivmqya, wdamxwjbo => rrcnijihpu, kwzjnfkq => oupfxt);
  crti : entity work.lfelpzzon
    port map (eyumbci => gzditndxbs, wdamxwjbo => atdusubnix, kwzjnfkq => ydr);
  op : entity work.lfelpzzon
    port map (eyumbci => byqq, wdamxwjbo => eidc, kwzjnfkq => teywcdva);
end mkct;



-- Seed after: 670913400276848030,4264563900916752515
