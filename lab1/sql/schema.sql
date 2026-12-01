-- ІС "Програмне забезпечення на мережі факультету"
DROP DATABASE IF EXISTS faculty_software;
CREATE DATABASE faculty_software CHARACTER SET utf8mb4 COLLATE utf8mb4_unicode_ci;
USE faculty_software;

-- вид програмного засобу (СКБД, IDE, офісний пакет, ...)
CREATE TABLE software_kinds (
  id          INT AUTO_INCREMENT PRIMARY KEY,
  name        VARCHAR(100) NOT NULL UNIQUE,
  description VARCHAR(255) NOT NULL DEFAULT ''
);

-- автори / розробники
CREATE TABLE developers (
  id           INT AUTO_INCREMENT PRIMARY KEY,
  full_name    VARCHAR(150) NOT NULL,
  organization VARCHAR(150) NOT NULL DEFAULT '',
  email        VARCHAR(150) NOT NULL DEFAULT ''
);

-- програмні засоби
CREATE TABLE software (
  id           INT AUTO_INCREMENT PRIMARY KEY,
  title        VARCHAR(150) NOT NULL,
  annotation   TEXT NOT NULL,
  kind_id      INT NOT NULL,
  version      VARCHAR(30) NOT NULL,
  license      VARCHAR(255) NOT NULL,          -- умови використання
  valid_from   DATE NOT NULL,                  -- початок терміну використання
  valid_until  DATE NULL,                      -- NULL = безстроково
  FOREIGN KEY (kind_id) REFERENCES software_kinds(id)
);

-- зв'язок ПЗ — автори (багато-до-багатьох)
CREATE TABLE software_developers (
  id           INT AUTO_INCREMENT PRIMARY KEY,
  software_id  INT NOT NULL,
  developer_id INT NOT NULL,
  role         VARCHAR(100) NOT NULL DEFAULT 'автор',
  FOREIGN KEY (software_id)  REFERENCES software(id)   ON DELETE CASCADE,
  FOREIGN KEY (developer_id) REFERENCES developers(id) ON DELETE CASCADE
);

-- де записаний дистрибутив
CREATE TABLE distributions (
  id          INT AUTO_INCREMENT PRIMARY KEY,
  software_id INT NOT NULL,
  server      VARCHAR(100) NOT NULL,
  path        VARCHAR(255) NOT NULL,
  size_mb     DOUBLE NOT NULL DEFAULT 0,
  FOREIGN KEY (software_id) REFERENCES software(id) ON DELETE CASCADE
);

-- користувачі мережі факультету
CREATE TABLE net_users (
  id          INT AUTO_INCREMENT PRIMARY KEY,
  full_name   VARCHAR(150) NOT NULL,
  user_group  VARCHAR(50)  NOT NULL,   -- академгрупа або кафедра
  login       VARCHAR(50)  NOT NULL UNIQUE,
  registered  DATE NOT NULL
);

-- оцінки користувачів (популярність)
CREATE TABLE ratings (
  id          INT AUTO_INCREMENT PRIMARY KEY,
  software_id INT NOT NULL,
  user_id     INT NOT NULL,
  score       INT NOT NULL CHECK (score BETWEEN 1 AND 5),
  comment     VARCHAR(255) NOT NULL DEFAULT '',
  FOREIGN KEY (software_id) REFERENCES software(id)  ON DELETE CASCADE,
  FOREIGN KEY (user_id)     REFERENCES net_users(id) ON DELETE CASCADE
);

-- журнал запусків (статистика використання)
CREATE TABLE usage_log (
  id          INT AUTO_INCREMENT PRIMARY KEY,
  software_id INT NOT NULL,
  user_id     INT NOT NULL,
  used_on     DATE NOT NULL,
  minutes     INT NOT NULL,
  FOREIGN KEY (software_id) REFERENCES software(id)  ON DELETE CASCADE,
  FOREIGN KEY (user_id)     REFERENCES net_users(id) ON DELETE CASCADE
);
