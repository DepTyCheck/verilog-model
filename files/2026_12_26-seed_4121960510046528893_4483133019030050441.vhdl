-- Seed: 4121960510046528893,4483133019030050441

entity eteqquaup is
  port (ngzm : linkage integer_vector(3 to 1); oolyzuny : in real_vector(4 downto 3); n : linkage real; efqetktdd : in integer_vector(2 downto 2));
end eteqquaup;

architecture iyjfk of eteqquaup is
  
begin
  
end iyjfk;

entity tywr is
  port (ui : inout real; zcnvczywu : buffer real);
end tywr;

architecture zjy of tywr is
  signal mgvjqbxxj : integer_vector(3 to 1);
  signal jaygthjs : integer_vector(3 to 1);
  signal usrtsuh : integer_vector(2 downto 2);
  signal h : real;
  signal ympf : real_vector(4 downto 3);
  signal ncjpxjdlgm : integer_vector(3 to 1);
begin
  dyu : entity work.eteqquaup
    port map (ngzm => ncjpxjdlgm, oolyzuny => ympf, n => h, efqetktdd => usrtsuh);
  unbtyz : entity work.eteqquaup
    port map (ngzm => jaygthjs, oolyzuny => ympf, n => ui, efqetktdd => usrtsuh);
  twctleki : entity work.eteqquaup
    port map (ngzm => mgvjqbxxj, oolyzuny => ympf, n => zcnvczywu, efqetktdd => usrtsuh);
  
  -- Single-driven assignments
  ympf <= ympf;
  usrtsuh <= usrtsuh;
end zjy;

entity udgd is
  port (nbtyzz : linkage integer);
end udgd;

architecture ksleurymym of udgd is
  signal tkm : integer_vector(2 downto 2);
  signal cgar : real;
  signal awpnjn : real_vector(4 downto 3);
  signal op : integer_vector(3 to 1);
begin
  iapxm : entity work.eteqquaup
    port map (ngzm => op, oolyzuny => awpnjn, n => cgar, efqetktdd => tkm);
  
  -- Single-driven assignments
  awpnjn <= (8#1_2_5_6_3.36#, 2#11.11010#);
  tkm <= (others => 1_3_0);
end ksleurymym;



-- Seed after: 17901343732856946746,4483133019030050441
