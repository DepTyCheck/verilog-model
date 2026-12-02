-- Seed: 5242451470979463991,2259663154338362583

library ieee;
use ieee.std_logic_1164.all;

entity rncgxu is
  port (hx : in time; sem : out std_logic; mph : buffer boolean_vector(1 to 4));
end rncgxu;

architecture puovkv of rncgxu is
  
begin
  -- Single-driven assignments
  mph <= (FALSE, FALSE, FALSE, FALSE);
  
  -- Multi-driven assignments
  sem <= sem;
  sem <= sem;
  sem <= '0';
end puovkv;

library ieee;
use ieee.std_logic_1164.all;

entity awpb is
  port (smfkdv : in std_logic_vector(3 to 4); ytoh : out real);
end awpb;

library ieee;
use ieee.std_logic_1164.all;

architecture yuowid of awpb is
  signal mzwioojfk : boolean_vector(1 to 4);
  signal zfvk : std_logic;
  signal sratkpqi : boolean_vector(1 to 4);
  signal trqteejhia : std_logic;
  signal doyxsqkdyt : time;
begin
  izezmscabx : entity work.rncgxu
    port map (hx => doyxsqkdyt, sem => trqteejhia, mph => sratkpqi);
  x : entity work.rncgxu
    port map (hx => doyxsqkdyt, sem => zfvk, mph => mzwioojfk);
  
  -- Single-driven assignments
  ytoh <= 8#61.0_0_6#;
  doyxsqkdyt <= 4_3_1 ms;
  
  -- Multi-driven assignments
  zfvk <= trqteejhia;
  zfvk <= '-';
  trqteejhia <= 'X';
end yuowid;



-- Seed after: 14226443681815777951,2259663154338362583
