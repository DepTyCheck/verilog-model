-- Seed: 6411143039833225815,2091696136730620127

entity icawbrew is
  port (hj : buffer boolean_vector(3 downto 2));
end icawbrew;

architecture eel of icawbrew is
  
begin
  -- Single-driven assignments
  hj <= hj;
end eel;



-- Seed after: 14460879946745741089,2091696136730620127
