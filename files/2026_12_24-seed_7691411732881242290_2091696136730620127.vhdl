-- Seed: 7691411732881242290,2091696136730620127

entity dchd is
  port (atahypm : buffer boolean; m : buffer time);
end dchd;

architecture omf of dchd is
  
begin
  -- Single-driven assignments
  m <= 1 min;
  atahypm <= atahypm;
end omf;



-- Seed after: 13533990088504962617,2091696136730620127
